-- | Function body emission for top-level bindings (TCO loops, curried effect workers, partial eta, fallback).
module Purust.CodeGen.Bindings.FnBody
  ( FnBodyInput
  , emitFunctionBody
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (isAllCopyRecord, isStackEligibleRecord)
import Purust.CodeGen.Array.Analysis (collectHoistableLoopArrays, wrapHoistedLoopArraySlices)
import Purust.CodeGen.Array.ViewLoopAnalysis (hasHoistableAsciiStrs)
import Purust.CodeGen.Array.FlatRecFns (collectTopLevelFlatRecSliceParams)
import Purust.CodeGen.Array.FlatRecords (resolveFlatRec)
import Purust.CodeGen.Array.IntSliceCaps (collectTopLevelBoxedSliceParams, collectTopLevelIntSliceParams, collectTopLevelNumSliceParams)
import Purust.CodeGen.Expr.CpsDefuncEmit (tryEmitCpsDefunc)
import Purust.CodeGen.Expr.CtorHelperExpand (analyzeInvariantIntArrayParam, expandLocalCtorHelpers)
import Purust.CodeGen.Ir.Analysis (continuesLoop, paramIsInvariantInSelfCalls, selectInt32LoopVars, varyingLoopParams, wrapColdFallback, wrapInt32LoopBodies, wrapOutlineBranch)
import Purust.CodeGen.Ir.Core (boxedTyForUnboxed, buildCallBindingGroupAt, dedupArgs, exprSizeWithin, hasDirectUncurriedVarCall, hasTailSelfCall, inferTypeExpr, shapeFunctionType, tcoLoopHead, unboxRet)
import Purust.CodeGen.Ir.Simplify (hoistLoopAsciiStrs, tryCurriedEffectWorker)
import Purust.CodeGen.List.TrmcEmit (tryEmitTopTrmcSpine)
import Purust.CodeGen.Loop.Analysis (betaApplyTopLetRec, wrapClosedLoopCellWithSelf)
import Purust.CodeGen.Loop.ForkJoinRec (tryEmitForkJoinRec)
import Purust.CodeGen.Loop.InvariantRecHoist (hoistInvariantRecordFields)
import Purust.CodeGen.Loop.SliceBceEmit (tryWrapTcoSliceBce)
import Purust.CodeGen.Loop.TcoRecordParam (analyzeTcoScalarRecordParam)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.ReuseContextOps (clearBranchTargets, firstLazy, firstLazyOr)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, isEffectNode, leadingAbsArity, sanitizeIdent, stripCodegenWrappers, uncurriedFnSignature, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.ModuleValues as ModuleValues
import Purust.Opt.ArenaRegion.Emit (tryEmitArenaRegion)

type FnBodyInput =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , modNameStr :: String
  , allZeroArity :: Set.Set String
  , reuseContext :: ReuseContext
  , fnReuseContext :: ReuseContext
  , mergedArities :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , rawIdentName :: String
  , identName :: String
  , inferredType :: ExprType
  , expr :: NeutralExpr
  , isSelfRecursive :: Boolean
  , isGroupRecursive :: Boolean
  , threaded :: Boolean
  , mbLoop :: Maybe LoopContext
  , deduped :: Array String
  , argTypes :: Array ExprType
  , paramPairs :: Array (Tuple String ExprType)
  , retType :: ExprType
  , extracted :: Maybe (Tuple (Array String) NeutralExpr)
  , nativeOverride :: Maybe String
  , mbDirectEffName :: Maybe String
  , mbStrBorrow :: Maybe (Set.Set Int)
  , mbAdtBorrow :: Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  , mbValBorrow :: Maybe (Set.Set Int)
  , mbUnboxedRet :: Maybe UnboxedRetKind
  , mbFnAscii :: Maybe (Array Int)
  }

emitFunctionBody :: FnBodyInput -> Tuple String Boolean
emitFunctionBody inp = case inp.mbDirectEffName, inp.nativeOverride, inp.extracted of
  Just effName, _, _ ->
    let wrapCallArgs = Array.mapWithIndex (\i _ -> "__eff_a_" <> show i <> ".clone()") inp.argTypes
        wrapperExpr =
          "purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
          "    _u.drop_fast();\n    " <> effName <> "(" <> String.joinWith ", " wrapCallArgs <> ")\n})))"
    in Tuple wrapperExpr true
  Nothing, Just nativeMapBody, _ -> Tuple nativeMapBody false
  Nothing, Nothing, Just (Tuple _ body) -> emitExtractedFnBody inp body
  Nothing, Nothing, Nothing -> emitUnextractedFnBody inp

emitExtractedFnBody :: FnBodyInput -> NeutralExpr -> Tuple String Boolean
emitExtractedFnBody inp body =
  let
    specialized = firstLazy
      [ \_ -> if inp.isSelfRecursive then map (emitCurriedEffWorker inp) (tryCurriedEffectWorker inp.modNameStr inp.identName inp.rawIdentName inp.mergedArities inp.globalClassFields inp.bound inp.deduped inp.argTypes inp.retType body) else Nothing
      , \_ -> if inp.isSelfRecursive && isNothing inp.mbStrBorrow && isNothing inp.mbAdtBorrow && isNothing inp.mbValBorrow && isNothing inp.mbUnboxedRet then map (\c -> Tuple c true) (tryEmitTopTrmcSpine inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity inp.fnReuseContext inp.mergedArities inp.globalClassFields inp.bound inp.identName inp.deduped inp.argTypes inp.retType body) else Nothing
      , \_ -> if inp.isSelfRecursive && isNothing inp.mbValBorrow && isNothing inp.mbUnboxedRet then map (\c -> Tuple c true) (tryEmitCpsDefunc inp.emitExpr inp.renames inp.valueEnums inp.modNameStr inp.allZeroArity inp.fnReuseContext inp.mergedArities inp.globalClassFields inp.bound inp.identName inp.deduped inp.argTypes inp.retType body) else Nothing
      , \_ -> map (\c -> Tuple c true) (tryEmitForkJoinRec
          { emitExpr: inp.emitExpr, renames: inp.renames, valueEnums: inp.valueEnums, modNameStr: inp.modNameStr, allZeroArity: inp.allZeroArity
          , fnReuseContext: inp.fnReuseContext, mergedArities: inp.mergedArities, globalClassFields: inp.globalClassFields, bound: inp.bound
          , identName: inp.identName, isSelfRecursive: inp.isSelfRecursive, threaded: inp.threaded, mbLoop: inp.mbLoop, deduped: inp.deduped, argTypes: inp.argTypes
          , paramPairs: inp.paramPairs, retType: inp.retType, mbStrBorrow: inp.mbStrBorrow, mbAdtBorrow: inp.mbAdtBorrow
          , mbValBorrow: inp.mbValBorrow, mbUnboxedRet: inp.mbUnboxedRet
          } body)
      ]
  in case specialized of
    Just res -> res
    Nothing -> emitStandardFnBody inp body

emitCurriedEffWorker
  :: FnBodyInput
  -> { extraParams :: Array String, extraTypes :: Array ExprType, extraCount :: Int, workerBody :: NeutralExpr }
  -> Tuple String Boolean
emitCurriedEffWorker { emitExpr, renames, valueEnums, modNameStr, allZeroArity, fnReuseContext, mergedArities, globalClassFields, bound, identName, deduped, argTypes, retType } ew =
  let
    extraTypes = ew.extraTypes
    workerParams = deduped <> ew.extraParams
    workerTypes = argTypes <> extraTypes
    workerParamPairs = Array.zip workerParams workerTypes
    workerArities = Map.insert identName (Func workerTypes Any) mergedArities
    workerBound0 = Array.foldl (\b (Tuple nm ty) -> if nm == "_" then b else Map.insert (sanitizeIdent nm) ty b) bound workerParamPairs
    expandedWorkerBody = expandLocalCtorHelpers modNameStr fnReuseContext.localCtorHelpers fnReuseContext.localRecordHelpers ew.workerBody
    hoisted = hoistInvariantRecordFields renames modNameStr workerArities globalClassFields fnReuseContext.strBorrowFns workerBound0 identName workerParamPairs expandedWorkerBody
    workerBound = Array.foldl (\b d -> Map.insert d.varName d.ty b) workerBound0 hoisted.decls
    hoistReuse = fnReuseContext
      { borrowedStrVars = Array.foldl (\s d -> if d.isBorrowStr then Set.insert d.varName s else s) fnReuseContext.borrowedStrVars hoisted.decls
      }
    workerLoop = Just { name: identName, params: workerParams, view: Nothing, tco: true, impl: Just { name: "__purust_eff_worker", paramTypes: workerTypes, result: Any, borrowedStrCaps: Set.empty, borrowedRefCaps: Set.empty, borrowedRcCaps: Set.empty, borrowedFuncCaps: Set.empty }, captures: [], int32Vars: Set.empty }
    hoistedLive = Set.fromFoldable (map _.varName hoisted.decls)
    emitEffLoopBody curReuse _ =
      let raw = emitExpr renames valueEnums modNameStr allZeroArity curReuse workerLoop workerArities globalClassFields workerBound hoistedLive true hoisted.body
      in tcoLoopHead identName raw <> "\n        break " <> raw <> ";\n    }"
    workerParamSet = Set.fromFoldable (map sanitizeIdent workerParams)
    wrappedEffLoop = wrapClosedLoopCellWithSelf (Just identName) valueEnums modNameStr hoistReuse workerArities globalClassFields workerBound workerParamSet hoisted.body emitEffLoopBody
    workerBodyCode =
      if Array.null hoisted.decls then wrappedEffLoop
      else case hoisted.peelExit of
        Just pe ->
          let condReuse = clearBranchTargets fnReuseContext
              condAlive = Set.union (freeVariables pe.exitArm) (freeVariables hoisted.body)
              cRaw = emitExpr renames valueEnums modNameStr allZeroArity condReuse Nothing workerArities globalClassFields workerBound0 condAlive false pe.exitCond
              cTy = inferTypeExpr modNameStr workerArities globalClassFields workerBound0 pe.exitCond
              cCode = boxUnbox renames valueEnums globalClassFields modNameStr Boolean cTy cRaw
              eCode = emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext Nothing workerArities globalClassFields workerBound0 Set.empty true pe.exitArm
          in "if " <> cCode <> " {\n        " <> eCode <> "\n    } else {\n        " <> hoisted.declsCode <> wrappedEffLoop <> "\n    }"
        Nothing -> hoisted.declsCode <> wrappedEffLoop
    workerArgsDecl = String.joinWith ", " $ Array.zipWith
      (\nm ty -> (if nm == "_" then "" else "mut ") <> sanitizeIdent nm <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty)
      workerParams workerTypes
    workerFn =
      "fn __purust_eff_worker(" <> workerArgsDecl <> ") -> crate::UnknownType {\n" <>
      "    " <> workerBodyCode <> "\n}\n"
    callArgs = String.joinWith ", " $ Array.zipWith (\nm ty ->
      if Array.elem nm ew.extraParams then
        boxUnbox renames valueEnums globalClassFields modNameStr ty Any (sanitizeIdent nm <> ".clone()")
      else sanitizeIdent nm <> ".clone()"
    ) workerParams workerTypes
    innermostEff =
      "purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
      "    _u.drop_fast();\n    __purust_eff_worker(" <> callArgs <> ")\n})))"
    wrapClosures idx outerVars = case Array.index ew.extraParams idx of
      Nothing -> innermostEff
      Just ep ->
        let clones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") outerVars)
            inner = wrapClosures (idx + 1) (Array.snoc outerVars ep)
            fnExpr = "purust_core::Func1::Shared(std::rc::Rc::new(move |mut " <> ep <> ": crate::UnknownType| -> crate::UnknownType {\n" <> clones <> "    " <> inner <> "\n}))"
        in if idx == 0 then fnExpr else "purust_core::Value::Func1(" <> fnExpr <> ")"
    closureChain = wrapClosures 0 (Array.filter (_ /= "_") deduped)
    wrappedRet =
      if ew.extraCount == 0 then
        boxUnbox renames valueEnums globalClassFields modNameStr retType Any closureChain
      else
        boxUnbox renames valueEnums globalClassFields modNameStr retType (Func [ Any ] Any) closureChain
  in Tuple ("{\n" <> workerFn <> wrappedRet <> "\n}") true

emitStandardFnBody :: FnBodyInput -> NeutralExpr -> Tuple String Boolean
emitStandardFnBody { emitExpr, renames, valueEnums, modNameStr, allZeroArity, fnReuseContext, mergedArities, globalClassFields, bound, identName, isSelfRecursive, mbLoop, deduped, argTypes, paramPairs, retType, mbDirectEffName, mbUnboxedRet } body =
  let
    ufnShadowed = boundNames body
    ufnEntries = Array.catMaybes $ Array.mapWithIndex (\pIdx (Tuple pName pTy) ->
      let p = sanitizeIdent pName
      in if p == "_" || Set.member p ufnShadowed then Nothing
         else case uncurriedFnSignature pTy of
           Just sig ->
             let n = Array.length sig.argTypes
                 argStrs = map (codegenExprTypeWithValueEnums valueEnums modNameStr false) sig.argTypes
                 retS = codegenExprTypeWithValueEnums valueEnums modNameStr true sig.retType
                 allAny = Array.all (_ == "crate::UnknownType") argStrs && retS == "crate::UnknownType"
                 invariant = not isSelfRecursive || paramIsInvariantInSelfCalls modNameStr identName pIdx p body
             in if not allAny && n >= 1 && n <= maxNativeFunctionArity && invariant && hasDirectUncurriedVarCall p n body then
                  let funcTyStr = "purust_core::Func" <> show n <> "<" <> String.joinWith ", " (argStrs <> [ retS ]) <> ">"
                      vName = "__purust_ufn_" <> p
                  in Just { param: p, varName: vName, funcTyStr, argTypes: sig.argTypes, retType: sig.retType }
                else Nothing
           Nothing -> Nothing
    ) paramPairs
    ufnReuseContext =
      if Array.null ufnEntries then fnReuseContext
      else fnReuseContext { unwrappedUncurriedVars = Map.union (Map.fromFoldable (map (\e -> Tuple e.param { varName: e.varName, argTypes: e.argTypes, retType: e.retType }) ufnEntries)) fnReuseContext.unwrappedUncurriedVars }
    ufnDecls = String.joinWith "" (map (\e -> "let " <> e.varName <> ": std::option::Option<" <> e.funcTyStr <> "> = " <> e.param <> ".try_unwrap_typed_func();\n") ufnEntries)
    expandedTopBody =
      if isSelfRecursive && Array.null ufnEntries then
        expandLocalCtorHelpers modNameStr ufnReuseContext.localCtorHelpers ufnReuseContext.localRecordHelpers body
      else body
    topInvRec =
      if isSelfRecursive && Array.null ufnEntries && hasTailSelfCall modNameStr mbLoop expandedTopBody then
        hoistInvariantRecordFields renames modNameStr mergedArities globalClassFields ufnReuseContext.strBorrowFns bound identName paramPairs expandedTopBody
      else { decls: [], declsCode: "", body: expandedTopBody, peelExit: Nothing }
    topBoundAfterInv = Array.foldl (\b d -> Map.insert d.varName d.ty b) bound topInvRec.decls
    topScalarRecMb =
      if isSelfRecursive && Array.null ufnEntries && hasTailSelfCall modNameStr mbLoop topInvRec.body then
        analyzeTcoScalarRecordParam ufnReuseContext.typedRecordLayouts renames modNameStr ufnReuseContext.knownRecordShapes mergedArities globalClassFields topBoundAfterInv identName paramPairs topInvRec.body
      else Nothing
    effTopBody = case topScalarRecMb of
      Just sr -> sr.body
      Nothing -> topInvRec.body
    effDeduped = case topScalarRecMb of
      Just sr -> deduped <> sr.extraParams
      Nothing -> deduped
    effParamPairs = case topScalarRecMb of
      Just sr -> paramPairs <> sr.extraParamPairs
      Nothing -> paramPairs
    effBound = case topScalarRecMb of
      Just sr -> Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) topBoundAfterInv (sr.readOnlyBound <> sr.extraParamPairs)
      Nothing -> topBoundAfterInv
    effArities = case topScalarRecMb of
      Just sr -> Map.insert identName (Func (argTypes <> map (\(Tuple _ ty) -> ty) sr.extraParamPairs) retType) mergedArities
      Nothing -> mergedArities
    effMbLoop = case mbLoop, topScalarRecMb of
      Just l, Just sr -> Just (l { params = deduped <> sr.extraParams })
      _, _ -> mbLoop
    topInvIntArrMb =
      if isSelfRecursive && Array.null ufnEntries && hasTailSelfCall modNameStr effMbLoop effTopBody then
        case analyzeInvariantIntArrayParam modNameStr identName effParamPairs effTopBody of
          Just ia | not (Map.member ia.param ufnReuseContext.intArraySliceVars) -> Just ia
          _ -> Nothing
      else Nothing
    reuseWorkerDeadCells =
      if not isSelfRecursive && String.contains (Pattern "__purust_reuse") identName then
        case Array.last effParamPairs of
          Just (Tuple "__purust_cell" cellTy) ->
            let cellRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false cellTy
            in if (String.contains (Pattern "std::rc::Rc<crate::") cellRepr || String.contains (Pattern "std::rc::Rc<Purs_") cellRepr)
                  && not (Set.member "__purust_cell" (boundNames effTopBody))
               then Map.singleton cellRepr "__purust_cell"
               else Map.empty
          _ -> Map.empty
      else Map.empty
    topLoopReuse0 = ufnReuseContext
      { borrowedStrVars = Array.foldl (\s d -> if d.isBorrowStr then Set.insert d.varName s else s) ufnReuseContext.borrowedStrVars topInvRec.decls
      , deadCellCandidates = Map.union reuseWorkerDeadCells ufnReuseContext.deadCellCandidates
      , scalarizedRecExitVars = case topScalarRecMb of
          Just sr -> Map.insert sr.param { dirtyVar: sr.dirtyVar, structName: sr.structName, fields: sr.exitFields } ufnReuseContext.scalarizedRecExitVars
          Nothing -> ufnReuseContext.scalarizedRecExitVars
      }
    topVarying =
      if isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody then
        varyingLoopParams modNameStr identName effDeduped effTopBody
      else Set.empty
    topAsciiHoist =
      if isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody then
        hoistLoopAsciiStrs modNameStr topLoopReuse0 effBound topVarying effTopBody
      else { decls: "", reuse: topLoopReuse0 }
    -- Unbox loop-carried `Rc<Either>` / `Rc<Maybe>` state parameters into
    -- stack `Result<Value, Value>` / `Option<Value>` at loop entry so TCO
    -- iterations avoid per-step `Rc::new` + `Rc::try_unwrap` allocations while
    -- preserving the function's external ABI.
    tcoUnboxedAdtParams =
      if not (isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody) || topLoopReuse0.devMode then []
      else Array.mapMaybe (\(Tuple pRaw pTy) ->
        let p = sanitizeIdent pRaw
            repr = codegenExprTypeWithValueEnums valueEnums modNameStr false pTy
            eligible = p /= "_"
              && Set.member p topVarying
              && not (Map.member p topAsciiHoist.reuse.unboxedVars)
              && not (Map.member p topAsciiHoist.reuse.unboxedRecStateVars)
              && not (Map.member p topAsciiHoist.reuse.scalarizedRecExitVars)
              && not (Map.member p topAsciiHoist.reuse.directRecPtrVars)
              && not (Set.member p topAsciiHoist.reuse.borrowedAdtVars)
              && not (Set.member p topAsciiHoist.reuse.borrowedRcAdtVars)
              && not (Set.member p topAsciiHoist.reuse.borrowedRefValVars)
        in if not eligible then Nothing
           else if repr == "std::rc::Rc<Purs_Data_Either::Either>" || (modNameStr == "Data_Either" && repr == "std::rc::Rc<crate::Either>") then
             let ep = if modNameStr == "Data_Either" then "crate::Either" else "Purs_Data_Either::Either"
             in Just
               { param: p
               , kind: UnboxedEither Any Any
               , initCode: "let mut " <> p <> ": std::result::Result<crate::UnknownType, crate::UnknownType> = match std::rc::Rc::try_unwrap(" <> p <> ") { std::result::Result::Ok(" <> ep <> "::Right(__v)) => std::result::Result::Ok(__v), std::result::Result::Ok(" <> ep <> "::Left(__v)) => std::result::Result::Err(__v), std::result::Result::Err(__rc) => match __rc.as_ref() { " <> ep <> "::Right(__v) => std::result::Result::Ok(__v.clone()), " <> ep <> "::Left(__v) => std::result::Result::Err(__v.clone()) } };\n"
               }
           else if repr == "std::rc::Rc<Purs_Data_Maybe::Maybe>" || (modNameStr == "Data_Maybe" && repr == "std::rc::Rc<crate::Maybe>") then
             let mp = if modNameStr == "Data_Maybe" then "crate::Maybe" else "Purs_Data_Maybe::Maybe"
             in Just
               { param: p
               , kind: UnboxedMaybe Any
               , initCode: "let mut " <> p <> ": std::option::Option<crate::UnknownType> = match std::rc::Rc::try_unwrap(" <> p <> ") { std::result::Result::Ok(" <> mp <> "::Just(__v)) => std::option::Option::Some(__v), std::result::Result::Ok(" <> mp <> "::Nothing) => std::option::Option::None, std::result::Result::Err(__rc) => match __rc.as_ref() { " <> mp <> "::Just(__v) => std::option::Option::Some(__v.clone()), " <> mp <> "::Nothing => std::option::Option::None } };\n"
               }
           else Nothing
      ) effParamPairs
    tcoUnboxedClosedRecParams =
      if not (isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody) || topLoopReuse0.devMode then []
      else Array.mapMaybe (\(Tuple pRaw pTy) ->
        let p = sanitizeIdent pRaw
            repr = codegenExprTypeWithValueEnums valueEnums modNameStr false pTy
            eligible = p /= "_"
              && Set.member p topVarying
              && repr == "crate::UnknownType"
              && not (Map.member p topAsciiHoist.reuse.unboxedVars)
              && not (Map.member p topAsciiHoist.reuse.unboxedRecStateVars)
              && not (Map.member p topAsciiHoist.reuse.scalarizedRecExitVars)
              && not (Map.member p topAsciiHoist.reuse.directRecPtrVars)
              && not (Set.member p topAsciiHoist.reuse.borrowedAdtVars)
              && not (Set.member p topAsciiHoist.reuse.borrowedRcAdtVars)
              && not (Set.member p topAsciiHoist.reuse.borrowedRefValVars)
        in if not eligible then Nothing
           else case closedRecordStruct topAsciiHoist.reuse.typedRecordLayouts renames topAsciiHoist.reuse.knownRecordShapes pTy of
             Just rec
               | rec.structName /= "Record_a"
               , recFields <- Array.fromFoldable rec.fieldSet
               , isAllCopyRecord topAsciiHoist.reuse.typedRecordLayouts rec.structName recFields
               , isStackEligibleRecord topAsciiHoist.reuse.typedRecordLayouts rec.structName recFields ->
                   Just
                     { param: p
                     , structName: rec.structName
                     , fieldSet: rec.fieldSet
                     , initCode: "let mut " <> p <> ": purust_core::" <> rec.structName <> " = if let std::option::Option::Some(__ub_r) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> p <> ") { (*__ub_r).clone() } else { *" <> p <> ".__purust_materialize_" <> rec.structName <> "() };\n"
                     }
             _ -> Nothing
      ) effParamPairs
    topLoopReuse1 =
      if Array.null tcoUnboxedAdtParams then topAsciiHoist.reuse
      else topAsciiHoist.reuse { unboxedVars = Array.foldl (\m item -> Map.insert item.param item.kind m) topAsciiHoist.reuse.unboxedVars tcoUnboxedAdtParams }
    topLoopReuse =
      if Array.null tcoUnboxedClosedRecParams then topLoopReuse1
      else topLoopReuse1
        { directRecPtrVars = Array.foldl (\m item -> Map.insert item.param { structName: item.structName, fieldSet: item.fieldSet, ptrVar: "(&" <> item.param <> ")", isMut: false, stSlot: Nothing } m) topLoopReuse1.directRecPtrVars tcoUnboxedClosedRecParams
        , ownedDirectRecVars = Array.foldl (\m item -> Map.insert item.param item.param m) topLoopReuse1.ownedDirectRecVars tcoUnboxedClosedRecParams
        }
    topSrInitCode = topAsciiHoist.decls <> String.joinWith "" (map _.initCode tcoUnboxedAdtParams) <> String.joinWith "" (map _.initCode tcoUnboxedClosedRecParams) <> case topScalarRecMb of
      Just sr -> sr.initCode
      Nothing -> ""
    topInvLive = Set.fromFoldable (map _.varName topInvRec.decls)
    renderTopBodyWith curReuse lCtx =
      let loopLive = if isJust lCtx then topInvLive else Set.empty
          raw =
            if not isSelfRecursive && isNothing mbUnboxedRet && isNothing lCtx then
              case tryEmitArenaRegion emitExpr renames valueEnums modNameStr allZeroArity curReuse Nothing effArities globalClassFields effBound Set.empty effTopBody of
                Just arenaCode -> arenaCode
                Nothing -> emitExpr renames valueEnums modNameStr allZeroArity curReuse lCtx effArities globalClassFields effBound Set.empty false effTopBody
            else
              emitExpr renames valueEnums modNameStr allZeroArity curReuse lCtx effArities globalClassFields effBound loopLive false effTopBody
          bTy = inferTypeExpr modNameStr effArities globalClassFields effBound effTopBody
      in if continuesLoop modNameStr lCtx effTopBody || isJust mbUnboxedRet then raw
         else boxUnbox renames valueEnums globalClassFields modNameStr retType bTy raw
    i64Code = renderTopBodyWith topLoopReuse effMbLoop
    i32Names = if isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody then selectInt32LoopVars modNameStr identName effParamPairs [] effTopBody else []
    wrapLoop normalCode = tcoLoopHead identName normalCode <> "\n            break " <> normalCode <> ";\n        }"
    emitLoopWithBce curReuse lCtx =
      let fb = wrapLoop (renderTopBodyWith curReuse lCtx)
      in fromMaybe fb (tryWrapTcoSliceBce
           { emitExpr, renames, valueEnums, currentMod: modNameStr, allZeroArity, curReuse, lCtx
           , aritiesMap: effArities, globalClassFields, loopBound: effBound, loopLive: topInvLive
           , loopName: identName, params: effDeduped, varyingVars: topVarying, retType, mbUnboxedRet
           , body: effTopBody, fallbackLoopCode: fb
           })
    smallTopBody = exprSizeWithin 180 effTopBody
    maybeOutlineTop code = if smallTopBody then code else wrapOutlineBranch code
    wrapIntArrSlice emitCore = case topInvIntArrMb of
      Just ia ->
        let fastReuse8 = topLoopReuse { intArraySliceVars = Map.insert ia.param ia.sliceVar topLoopReuse.intArraySliceVars, byteSliceVars = Set.insert ia.param topLoopReuse.byteSliceVars, int32SliceVars = Set.delete ia.param topLoopReuse.int32SliceVars, polyIntSliceVars = Set.delete ia.param topLoopReuse.polyIntSliceVars }
            fastReuse32 = topLoopReuse { intArraySliceVars = Map.insert ia.param ia.sliceVar topLoopReuse.intArraySliceVars, byteSliceVars = Set.delete ia.param topLoopReuse.byteSliceVars, int32SliceVars = Set.insert ia.param topLoopReuse.int32SliceVars, polyIntSliceVars = Set.delete ia.param topLoopReuse.polyIntSliceVars }
            fastReuse64 = topLoopReuse { intArraySliceVars = Map.insert ia.param ia.sliceVar topLoopReuse.intArraySliceVars, byteSliceVars = Set.delete ia.param topLoopReuse.byteSliceVars, int32SliceVars = Set.delete ia.param topLoopReuse.int32SliceVars, polyIntSliceVars = Set.delete ia.param topLoopReuse.polyIntSliceVars }
            slowBranch = "if let std::option::Option::Some(" <> ia.sliceVar <> ") = (" <> ia.param <> ").int_array_slice_now() {\n        " <> emitCore fastReuse64 <> "\n    } else {\n        " <> emitCore topLoopReuse <> "\n    }"
        in "if let std::option::Option::Some(" <> ia.sliceVar <> ") = (" <> ia.param <> ").byte_array_slice_now() {\n        " <> emitCore fastReuse8 <> "\n    } else if let std::option::Option::Some(" <> ia.sliceVar <> ") = (" <> ia.param <> ").int32_array_slice_now() {\n        " <> maybeOutlineTop (emitCore fastReuse32) <> "\n    } else {\n        " <> wrapColdFallback slowBranch <> "\n    }"
      Nothing ->
        if isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody then
          wrapHoistedLoopArraySlices valueEnums modNameStr globalClassFields topLoopReuse effBound (varyingLoopParams modNameStr identName effDeduped effTopBody) effTopBody emitCore
        else emitCore topLoopReuse
    wrapInvPeel loopCore =
      let inner = topInvRec.declsCode <> topSrInitCode <> loopCore
      in case topInvRec.peelExit of
        Just pe | not (Array.null topInvRec.decls) ->
          let condReuse = clearBranchTargets ufnReuseContext
              condAlive = Set.union (freeVariables pe.exitArm) (freeVariables topInvRec.body)
              cRaw = emitExpr renames valueEnums modNameStr allZeroArity condReuse Nothing mergedArities globalClassFields bound condAlive false pe.exitCond
              cTy = inferTypeExpr modNameStr mergedArities globalClassFields bound pe.exitCond
              cCode = boxUnbox renames valueEnums globalClassFields modNameStr Boolean cTy cRaw
              eRaw = emitExpr renames valueEnums modNameStr allZeroArity ufnReuseContext Nothing mergedArities globalClassFields bound Set.empty false pe.exitArm
              eTy = inferTypeExpr modNameStr mergedArities globalClassFields bound pe.exitArm
              eCode = if isJust mbUnboxedRet then eRaw else boxUnbox renames valueEnums globalClassFields modNameStr retType eTy eRaw
          in "if " <> cCode <> " {\n        " <> eCode <> "\n    } else {\n        " <> inner <> "\n    }"
        _ -> inner
    topNonRecIntSlices =
      if isSelfRecursive || isJust mbDirectEffName || not (Array.null ufnEntries) then []
      else Array.filter (\s -> not (Map.member s.varName topLoopReuse.intArraySliceVars)) (collectTopLevelIntSliceParams valueEnums modNameStr effParamPairs effTopBody)
    topNonRecNumSlices =
      if isSelfRecursive || isJust mbDirectEffName || not (Array.null ufnEntries) then []
      else Array.filter (\s -> not (Map.member s.varName topLoopReuse.numArraySliceVars)) (collectTopLevelNumSliceParams valueEnums modNameStr effParamPairs effTopBody)
    topNonRecBoxedSlices =
      if isSelfRecursive || isJust mbDirectEffName || not (Array.null ufnEntries) then []
      else collectTopLevelBoxedSliceParams valueEnums modNameStr effParamPairs effTopBody
    topNonRecFlatRecSlices =
      if isSelfRecursive || isJust mbDirectEffName || not (Array.null ufnEntries) || not (Array.null topNonRecBoxedSlices) then []
      else collectTopLevelFlatRecSliceParams valueEnums modNameStr topLoopReuse renames effParamPairs effTopBody
    wrapNonRecNumSlices slices curReuse emitCore = case slices of
      [] -> emitCore curReuse
      [ s0 ] ->
        let rNum = curReuse { numArraySliceVars = Map.insert s0.varName s0.sliceVar curReuse.numArraySliceVars }
        in "if let std::option::Option::Some(" <> s0.sliceVar <> ") = (" <> s0.varName <> ").number_array_slice_now() {\n        " <> emitCore rNum <> "\n    } else {\n        " <> wrapColdFallback (emitCore curReuse) <> "\n    }"
      [ s0, s1 ] ->
        let rNum = curReuse { numArraySliceVars = Map.insert s1.varName s1.sliceVar (Map.insert s0.varName s0.sliceVar curReuse.numArraySliceVars) }
        in "if let (std::option::Option::Some(" <> s0.sliceVar <> "), std::option::Option::Some(" <> s1.sliceVar <> ")) = ((" <> s0.varName <> ").number_array_slice_now(), (" <> s1.varName <> ").number_array_slice_now()) {\n        " <> emitCore rNum <> "\n    } else {\n        " <> wrapColdFallback (emitCore curReuse) <> "\n    }"
      _ -> emitCore curReuse
    wrapNonRecFlatRecSlices slices curReuse emitCore = case slices of
      [ s0 ] ->
        let rFlat = curReuse { flatRecSliceVars = Map.insert s0.varName { structName: s0.structName, fieldSet: s0.fieldSet, sliceVar: s0.sliceVar } curReuse.flatRecSliceVars }
        in "if let std::option::Option::Some(" <> s0.sliceVar <> ") = (" <> s0.varName <> ").borrow_flat_records::<purust_core::" <> s0.structName <> ">() {\n        " <> emitCore rFlat <> "\n    } else {\n        " <> wrapColdFallback (emitCore curReuse) <> "\n    }"
      _ -> emitCore curReuse
    wrapNonRecBoxedSlices slices curReuse emitCore = case slices of
      [ s0 ] ->
        let rBox = curReuse { boxedArraySliceVars = Map.insert s0.varName s0.sliceVar curReuse.boxedArraySliceVars }
            mbFlatRec = Map.lookup s0.varName effBound >>= \t -> case unwrapType t of
              Array elTy -> resolveFlatRec curReuse renames elTy
              _ -> Nothing
        in case mbFlatRec of
          Just rec ->
            let fslVar = "__purust_fsl_" <> s0.varName
                rFlat = curReuse { flatRecSliceVars = Map.insert s0.varName { structName: rec.structName, fieldSet: rec.fieldSet, sliceVar: fslVar } curReuse.flatRecSliceVars }
            in "if let std::option::Option::Some(" <> fslVar <> ") = (" <> s0.varName <> ").borrow_flat_records::<purust_core::" <> rec.structName <> ">() {\n        " <> emitCore rFlat <> "\n    } else if let std::option::Option::Some(" <> s0.sliceVar <> ") = (" <> s0.varName <> ").boxed_array_slice_now() {\n        " <> emitCore rBox <> "\n    } else {\n        " <> wrapColdFallback (emitCore curReuse) <> "\n    }"
          Nothing ->
            "if let std::option::Option::Some(" <> s0.sliceVar <> ") = (" <> s0.varName <> ").boxed_array_slice_now() {\n        " <> emitCore rBox <> "\n    } else {\n        " <> wrapColdFallback (emitCore curReuse) <> "\n    }"
      _ -> emitCore curReuse
    wrapNonRecIntSlices slices curReuse emitCore = case slices of
      [] -> emitCore curReuse
      [ s0 ] ->
        let r8 = curReuse { intArraySliceVars = Map.insert s0.varName s0.sliceVar curReuse.intArraySliceVars, byteSliceVars = Set.insert s0.varName curReuse.byteSliceVars, int32SliceVars = Set.delete s0.varName curReuse.int32SliceVars, polyIntSliceVars = Set.delete s0.varName curReuse.polyIntSliceVars }
            r32 = curReuse { intArraySliceVars = Map.insert s0.varName s0.sliceVar curReuse.intArraySliceVars, byteSliceVars = Set.delete s0.varName curReuse.byteSliceVars, int32SliceVars = Set.insert s0.varName curReuse.int32SliceVars, polyIntSliceVars = Set.delete s0.varName curReuse.polyIntSliceVars }
            r64 = curReuse { intArraySliceVars = Map.insert s0.varName s0.sliceVar curReuse.intArraySliceVars, byteSliceVars = Set.delete s0.varName curReuse.byteSliceVars, int32SliceVars = Set.delete s0.varName curReuse.int32SliceVars, polyIntSliceVars = Set.delete s0.varName curReuse.polyIntSliceVars }
        in "if let std::option::Option::Some(" <> s0.sliceVar <> ") = (" <> s0.varName <> ").byte_array_slice_now() {\n        " <> emitCore r8 <> "\n    } else if let std::option::Option::Some(" <> s0.sliceVar <> ") = (" <> s0.varName <> ").int32_array_slice_now() {\n        " <> maybeOutlineTop (emitCore r32) <> "\n    } else if let std::option::Option::Some(" <> s0.sliceVar <> ") = (" <> s0.varName <> ").int_array_slice_now() {\n        " <> maybeOutlineTop (emitCore r64) <> "\n    } else {\n        " <> maybeOutlineTop (emitCore curReuse) <> "\n    }"
      [ s0, s1 ] ->
        let addOne mode r s = r
              { intArraySliceVars = Map.insert s.varName s.sliceVar r.intArraySliceVars
              , byteSliceVars = if mode == "u8" then Set.insert s.varName r.byteSliceVars else Set.delete s.varName r.byteSliceVars
              , int32SliceVars = if mode == "i32" then Set.insert s.varName r.int32SliceVars else Set.delete s.varName r.int32SliceVars
              , polyIntSliceVars = if mode == "poly" then Set.insert s.varName r.polyIntSliceVars else Set.delete s.varName r.polyIntSliceVars
              }
            r88 = addOne "u8" (addOne "u8" curReuse s0) s1
            r32 = addOne "i32" (addOne "i32" curReuse s0) s1
            r832 = addOne "i32" (addOne "u8" curReuse s0) s1
            rPoly = addOne "poly" (addOne "poly" curReuse s0) s1
        in "if let (std::option::Option::Some(" <> s0.sliceVar <> "), std::option::Option::Some(" <> s1.sliceVar <> ")) = ((" <> s0.varName <> ").byte_array_slice_now(), (" <> s1.varName <> ").byte_array_slice_now()) {\n        " <> emitCore r88 <> "\n    } else if let (std::option::Option::Some(" <> s0.sliceVar <> "), std::option::Option::Some(" <> s1.sliceVar <> ")) = ((" <> s0.varName <> ").int32_array_slice_now(), (" <> s1.varName <> ").int32_array_slice_now()) {\n        " <> maybeOutlineTop (emitCore r32) <> "\n    } else if let (std::option::Option::Some(" <> s0.sliceVar <> "), std::option::Option::Some(" <> s1.sliceVar <> ")) = ((" <> s0.varName <> ").byte_array_slice_now(), (" <> s1.varName <> ").int32_array_slice_now()) {\n        " <> maybeOutlineTop (emitCore r832) <> "\n    } else if let (std::option::Option::Some(" <> s0.sliceVar <> "), std::option::Option::Some(" <> s1.sliceVar <> ")) = ((" <> s0.varName <> ").int_slice_now(), (" <> s1.varName <> ").int_slice_now()) {\n        " <> maybeOutlineTop (emitCore rPoly) <> "\n    } else {\n        " <> maybeOutlineTop (emitCore curReuse) <> "\n    }"
      _ -> emitCore curReuse
    hasTopWrapper = not (Array.null topInvRec.decls) || isJust topScalarRecMb || isJust topInvIntArrMb || topAsciiHoist.decls /= "" || not (Array.null tcoUnboxedAdtParams) || not (Array.null tcoUnboxedClosedRecParams) || (isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody && (not (Map.isEmpty topLoopReuse.intArraySliceVars) || not (Map.isEmpty topLoopReuse.numArraySliceVars) || not (Array.null (collectHoistableLoopArrays valueEnums modNameStr globalClassFields topLoopReuse effBound topVarying effTopBody)) || hasHoistableAsciiStrs modNameStr topLoopReuse effBound topVarying [ effTopBody ]))
  in if Array.null i32Names then
    if hasTopWrapper then
      Tuple (ufnDecls <> wrapInvPeel (wrapIntArrSlice (\curReuse -> emitLoopWithBce curReuse effMbLoop))) true
    else if not (Array.null topNonRecIntSlices) || not (Array.null topNonRecNumSlices) || not (Array.null topNonRecBoxedSlices) || not (Array.null topNonRecFlatRecSlices) then
      Tuple (ufnDecls <> wrapNonRecIntSlices topNonRecIntSlices topLoopReuse (\r0 -> wrapNonRecNumSlices topNonRecNumSlices r0 (\r1 -> wrapNonRecBoxedSlices topNonRecBoxedSlices r1 (\r2 -> wrapNonRecFlatRecSlices topNonRecFlatRecSlices r2 (\curReuse -> renderTopBodyWith curReuse effMbLoop))))) false
    else if Array.null ufnEntries then Tuple i64Code false
    else if isSelfRecursive then Tuple (ufnDecls <> tcoLoopHead identName i64Code <> "\n            break " <> i64Code <> ";\n        }") true
    else Tuple (ufnDecls <> i64Code) false
  else
    let i32Loop = Just { name: identName, params: effDeduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.fromFoldable i32Names }
        emitBoth curReuse = wrapInt32LoopBodies i32Names (emitLoopWithBce curReuse i32Loop) (emitLoopWithBce curReuse effMbLoop)
    in Tuple (ufnDecls <> wrapInvPeel (wrapIntArrSlice emitBoth)) true

emitUnextractedFnBody :: FnBodyInput -> Tuple String Boolean
emitUnextractedFnBody { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext, mergedArities, globalClassFields, bound, identName, inferredType, expr, isSelfRecursive, isGroupRecursive, threaded, deduped, argTypes, retType, mbStrBorrow, mbUnboxedRet, mbFnAscii } =
  let
    prefixArity = leadingAbsArity expr
    remainingTypes = Array.drop prefixArity argTypes
    ownsEtaArgs (NeutralExpr syntax) = case syntax of
      Typed _ inner -> ownsEtaArgs inner
      Syn.TypeApp inner _ -> ownsEtaArgs inner
      CtorDef _ _ _ _ -> true
      Var (Qualified (Just _) _) -> true
      _ -> false
    trySelfRecPrefix _ =
      if isSelfRecursive && prefixArity > 0 && not (Array.null remainingTypes) && Array.length remainingTypes <= maxNativeFunctionArity then
        map (\(Tuple prefixParams body) ->
          -- Preserve the public ABI. Within this wrapper, the same name resolves
          -- to a worker returning the actual function value. Recursive calls use its native arity.
          let workerParams = dedupArgs prefixParams
              workerTypes = Array.take prefixArity argTypes
              workerReturn = Func remainingTypes retType
              workerType = Func workerTypes workerReturn
              workerArities = Map.insert identName workerType mergedArities
              workerBound = Map.fromFoldable (Array.zip workerParams workerTypes)
              workerLoop = Just { name: identName, params: workerParams, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
              workerBody = emitExpr renames valueEnums modNameStr allZeroArity reuseContext workerLoop workerArities globalClassFields workerBound Set.empty false body
              workerBodyType = inferTypeExpr modNameStr workerArities globalClassFields workerBound body
              workerCode = if continuesLoop modNameStr workerLoop body then workerBody
                else boxUnbox renames valueEnums globalClassFields modNameStr workerReturn workerBodyType workerBody
              workerArgs = String.joinWith ", " $ Array.zipWith
                (\name ty -> (if name == "_" then "" else "mut ") <> name <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false ty)
                workerParams workerTypes
              passedArgs = map (\name -> name <> ".clone()") deduped
              call = identName <> "(" <> String.joinWith ", " (Array.take prefixArity passedArgs) <> ")"
              fallback =
                "{\nfn " <> identName <> "(" <> workerArgs <> ") -> "
                <> codegenExprTypeWithValueEnums valueEnums modNameStr true workerReturn <> " {\n"
                <> "    " <> tcoLoopHead identName workerCode <> "\n        break " <> workerCode <> ";\n    }\n}\n"
                <> "(" <> call <> ")(" <> String.joinWith ", " (Array.drop prefixArity passedArgs) <> ")\n}"
          in case deduped, argTypes, retType of
            [ count, callback, seed ], [ Int, Func [ Int ] Int, Int ], Int
              | Set.member identName reuseContext.functionIterators ->
                Tuple ("if " <> count <> " >= 0 { let mut _function_count = " <> count <>
                "; let mut _function_result = " <> seed <> "; while _function_count > 0 { " <>
                "_function_result = (" <> callback <> ").invoke(_function_result); _function_count -= 1; } " <>
                "_function_result } else " <> fallback) true
            _, _, _ -> Tuple fallback false
        ) (extractAbsParams prefixArity expr)
      else Nothing
    -- Partial eta expansion: the binding body is a lambda with fewer parameters
    -- than the public arity (class accessors such as `\dict -> dict.add`).
    tryPartialEta _ =
      if not isSelfRecursive && prefixArity > 0 && prefixArity < Array.length argTypes then
        map (\(Tuple prefixParams body) ->
          let prefixTypes = Array.take prefixArity argTypes
              prefixNames = prefixParams
              prefixBound = Map.fromFoldable (Array.filter (\(Tuple name _) -> name /= "_") (Array.zip prefixNames prefixTypes))
              aliases = Array.mapWithIndex (\i name -> if name == "_" then "" else "    let " <> name <> " = a" <> show i <> ";\n") prefixNames
              argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remainingTypes
              sIdxSet = fromMaybe Set.empty mbStrBorrow
              asciiList = fromMaybe [] mbFnAscii
              asciiIdxSet = Set.fromFoldable asciiList
              asciiSym i = if Array.length asciiList == 1 then "__PURUST_ASCII_" <> show i else "__purust_ascii_" <> show i
              prefixBorrowed = Array.foldl (\s (Tuple i name) -> if name /= "_" && Set.member i sIdxSet then Set.insert (sanitizeIdent name) s else s) fnReuseContext.borrowedStrVars (Array.mapWithIndex Tuple prefixNames)
              prefixAscii = Array.foldl (\mp (Tuple i name) -> if name /= "_" && Set.member i asciiIdxSet then Map.insert (sanitizeIdent name) (asciiSym i) mp else mp) fnReuseContext.knownAsciiStrVars (Array.mapWithIndex Tuple prefixNames)
              lrAscii = Array.foldl (\mp i -> if Set.member (prefixArity + i) asciiIdxSet then Map.insert ("__purust_arg_" <> show i) (asciiSym (prefixArity + i)) mp else mp) prefixAscii (Array.range 0 (Array.length remainingTypes - 1))
              lrReuse = fnReuseContext
                { borrowedStrVars = Array.foldl (\s i -> if Set.member (prefixArity + i) sIdxSet then Set.insert ("__purust_arg_" <> show i) s else s) prefixBorrowed (Array.range 0 (Array.length remainingTypes - 1))
                , knownAsciiStrVars = lrAscii
                }
          in case betaApplyTopLetRec modNameStr mergedArities globalClassFields prefixBound retType argNames remainingTypes body of
            Just appliedLetRec ->
              let extBound = Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) prefixBound (Array.zip argNames remainingTypes)
                  moveArgs = Array.mapWithIndex (\i ty ->
                    let isBS = Set.member (prefixArity + i) sIdxSet
                        tyStr = if isBS then "&str" else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                    in "    let mut __purust_arg_" <> show i <> ": " <> tyStr <> " = a" <> show (prefixArity + i) <> ";\n") remainingTypes
                  bodyCode = emitExpr renames valueEnums modNameStr allZeroArity lrReuse Nothing mergedArities globalClassFields extBound Set.empty false appliedLetRec
                  actualTy = inferTypeExpr modNameStr mergedArities globalClassFields extBound appliedLetRec
                  finalBody = if isJust mbUnboxedRet then bodyCode else boxUnbox renames valueEnums globalClassFields modNameStr retType actualTy bodyCode
              in Tuple (foldMap identity moveArgs <> foldMap identity aliases <> finalBody) false
            Nothing ->
              let captures = Array.mapWithIndex (\i ty -> "    let __purust_arg_" <> show i <> ": " <>
                    codegenExprTypeWithValueEnums valueEnums modNameStr true ty <> " = a" <> show (prefixArity + i) <> ";\n") remainingTypes
                  bodyCode = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields prefixBound Set.empty false body
                  bodyBaseTy = if Array.length remainingTypes > 0 then Func remainingTypes retType else retType
                  bodyExpectedTy = shapeFunctionType modNameStr mergedArities globalClassFields prefixBound bodyBaseTy body
                  remainingArgs = Array.mapWithIndex (\i ty -> Tuple ty ("__purust_arg_" <> show i)) remainingTypes
                  Tuple actualRetTy callCode = buildCallBindingGroupAt renames valueEnums globalClassFields modNameStr remainingArgs bodyExpectedTy bodyCode 0
                  finalCall = case mbUnboxedRet of
                    Just uk -> unboxRet renames valueEnums globalClassFields modNameStr uk (boxUnbox renames valueEnums globalClassFields modNameStr (boxedTyForUnboxed uk) actualRetTy callCode)
                    Nothing -> boxUnbox renames valueEnums globalClassFields modNameStr retType actualRetTy callCode
              in Tuple (foldMap identity captures <> foldMap identity aliases <> finalCall) false
        ) (extractAbsParams prefixArity expr)
      else Nothing
    tryZeroPrefixLetRec _ =
      if isSelfRecursive then Nothing
      else
        let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) argTypes
            sIdxSet = fromMaybe Set.empty mbStrBorrow
            asciiList = fromMaybe [] mbFnAscii
            asciiIdxSet = Set.fromFoldable asciiList
            asciiSym i = if Array.length asciiList == 1 then "__PURUST_ASCII_" <> show i else "__purust_ascii_" <> show i
            lrReuse = fnReuseContext
              { borrowedStrVars = Array.foldl (\s i -> if Set.member i sIdxSet then Set.insert ("__purust_arg_" <> show i) s else s) fnReuseContext.borrowedStrVars (Array.range 0 (Array.length argTypes - 1))
              , knownAsciiStrVars = Array.foldl (\mp i -> if Set.member i asciiIdxSet then Map.insert ("__purust_arg_" <> show i) (asciiSym i) mp else mp) fnReuseContext.knownAsciiStrVars (Array.range 0 (Array.length argTypes - 1))
              }
        in map (\appliedLetRec ->
          let extBound = Map.fromFoldable (Array.zip argNames argTypes)
              moveArgs = Array.mapWithIndex (\i ty ->
                let isBS = Set.member i sIdxSet
                    tyStr = if isBS then "&str" else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                in "    let mut __purust_arg_" <> show i <> ": " <> tyStr <> " = " <> sanitizeIdent (fromMaybe ("a" <> show i) (Array.index deduped i)) <> ";\n") argTypes
              bodyCode = emitExpr renames valueEnums modNameStr allZeroArity lrReuse Nothing mergedArities globalClassFields extBound Set.empty false appliedLetRec
              actualTy = inferTypeExpr modNameStr mergedArities globalClassFields extBound appliedLetRec
              finalBody = if isJust mbUnboxedRet then bodyCode else boxUnbox renames valueEnums globalClassFields modNameStr retType actualTy bodyCode
          in Tuple (foldMap identity moveArgs <> finalBody) false
        ) (betaApplyTopLetRec modNameStr mergedArities globalClassFields Map.empty retType argNames argTypes expr)
    tryEqAlias _ = case Map.lookup identName reuseContext.localEqAliases >>= \d -> Map.lookup d reuseContext.localEqWorkers, deduped of
      Just eqW, [ p0, p1 ]
        | Array.length argTypes == 2
        , codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Array.index argTypes 0)) == "std::rc::Rc<" <> eqW.enumName <> ">"
        , codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Array.index argTypes 1)) == "std::rc::Rc<" <> eqW.enumName <> ">" ->
            let eqFn = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
                eqCall = eqFn <> "(" <> sanitizeIdent p0 <> ".as_ref(), " <> sanitizeIdent p1 <> ".as_ref())"
            in Just (Tuple (boxUnbox renames valueEnums globalClassFields modNameStr retType Boolean eqCall) false)
      _, _ -> Nothing
    emitGeneralEta _ =
      let shapeTypeToAST :: ExprType -> NeutralExpr -> ExprType
          shapeTypeToAST _ typed@(NeutralExpr (Typed _ _)) =
            inferTypeExpr modNameStr mergedArities globalClassFields bound typed
          shapeTypeToAST _ typed@(NeutralExpr (Syn.TypeApp _ _)) =
            inferTypeExpr modNameStr mergedArities globalClassFields bound typed
          shapeTypeToAST currentTy (NeutralExpr (Abs params body)) =
            let expectedArgs = extractAllArgTypes currentTy
                arity = NonEmptyArray.length params
                paramTys = Array.take arity expectedArgs
                restArgs = Array.drop arity expectedArgs
                retTy = extractFinalRetType currentTy
                bodyExpectedTy = if Array.length restArgs > 0 then Func restArgs retTy else retTy
            in Func paramTys (shapeTypeToAST bodyExpectedTy body)
          shapeTypeToAST currentTy (NeutralExpr (UncurriedAbs params body)) =
            let expectedArgs = extractAllArgTypes currentTy
                arity = Array.length params
                paramTys = Array.take arity expectedArgs
                restArgs = Array.drop arity expectedArgs
                retTy = extractFinalRetType currentTy
                bodyExpectedTy = if Array.length restArgs > 0 then Func restArgs retTy else retTy
            in Func paramTys (shapeTypeToAST bodyExpectedTy body)
          shapeTypeToAST currentTy (NeutralExpr (Let _ _ _ body)) = shapeTypeToAST currentTy body
          shapeTypeToAST currentTy _ = currentTy
          fnTy = shapeTypeToAST inferredType expr
          exprFvs = freeVariables expr
          fnRustTy = codegenExprTypeWithValueEnums valueEnums modNameStr true fnTy
          isCafFnExpr =
            not isGroupRecursive
              && not (isEffectNode expr)
              && Set.isEmpty exprFvs
              && fnRustTy /= ""
              && fnRustTy /= "()"
              && case stripCodegenWrappers expr of
                   NeutralExpr (Let _ _ _ _) -> true
                   NeutralExpr (LetRec _ _ _) -> true
                   NeutralExpr (App _ _) -> true
                   NeutralExpr (UncurriedApp _ _) -> true
                   NeutralExpr (Branch _ _) -> true
                   _ -> false
          fnCode = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields (if isCafFnExpr then Map.empty else bound) Set.empty false expr
          argsCodeAndType = Array.mapWithIndex (\i p -> let ty = fromMaybe Any (Array.index argTypes i) in Tuple ty
            (sanitizeIdent p <> if not isSelfRecursive && not (Set.member (sanitizeIdent p) exprFvs) then "" else if ownsEtaArgs expr then "" else ".clone()")) deduped
      in if isCafFnExpr then
           let actualFnTy = inferTypeExpr modNameStr mergedArities globalClassFields Map.empty expr
               fnCodeForCell = boxUnbox renames valueEnums globalClassFields modNameStr fnTy actualFnTy fnCode
               Tuple actualRetTy callCode = buildCallBindingGroupAt renames valueEnums globalClassFields modNameStr argsCodeAndType fnTy "__purust_caf_fn" 0
               finalCall = case mbUnboxedRet of
                 Just uk -> unboxRet renames valueEnums globalClassFields modNameStr uk (boxUnbox renames valueEnums globalClassFields modNameStr (boxedTyForUnboxed uk) actualRetTy callCode)
                 Nothing -> boxUnbox renames valueEnums globalClassFields modNameStr retType actualRetTy callCode
               canInvokeByRef = case unwrapType fnTy of
                 Func fArgs _ ->
                   let ar = Array.length fArgs
                   in ar > 0 && ar <= maxNativeFunctionArity && Array.length argsCodeAndType >= ar
                 _ -> false
           in if canInvokeByRef then
                Tuple ("{\n" <> ModuleValues.memoizedWithRef threaded identName fnRustTy fnCodeForCell "__purust_caf_fn" finalCall <> "\n}") false
              else
                let memoCell = ModuleValues.memoizedBody threaded identName fnRustTy fnCodeForCell
                in Tuple ("{\n    let __purust_caf_fn: " <> fnRustTy <> " = {\n" <> memoCell <> "\n    };\n    " <> finalCall <> "\n}") false
         else
           let Tuple actualRetTy callCode = buildCallBindingGroupAt renames valueEnums globalClassFields modNameStr argsCodeAndType fnTy fnCode 0
               finalCall = case mbUnboxedRet of
                 Just uk -> unboxRet renames valueEnums globalClassFields modNameStr uk (boxUnbox renames valueEnums globalClassFields modNameStr (boxedTyForUnboxed uk) actualRetTy callCode)
                 Nothing -> boxUnbox renames valueEnums globalClassFields modNameStr retType actualRetTy callCode
           in Tuple finalCall false
  in firstLazyOr [ trySelfRecPrefix, tryPartialEta, tryZeroPrefixLetRec, tryEqAlias ] emitGeneralEta
