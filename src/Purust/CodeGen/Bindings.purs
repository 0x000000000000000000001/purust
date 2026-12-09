-- | Top-level binding group emission (workers, unboxed/borrowed/HO companions, module values).
module Purust.CodeGen.Bindings
  ( codegenBindingGroup
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.ModuleValues as ModuleValues
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName, Prop(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Partial.Unsafe (unsafeCrashWith)
import Purust.CodeGen.Types (LinearLoopMapKind(..), UnboxedRetKind(..), ReuseContext, EmitExprFn)
import Purust.CodeGen.TypeRepr (stWorkerRetRustType, stWorkerApplyTargetRet, stArrParamRustType, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, extractAbsParams, leadingAbsArity, uncurriedFnSignature, boundNames, stripCodegenWrappers, freeVariables, sanitizeIdent, unboxedRetRustType, boxUnboxedRet, hoistInvariantRecordFields)
import Purust.CodeGen.IrCore (hasTailSelfCall, buildCallBindingGroupAt, shapeFunctionType, exprSizeWithin, hasDirectUncurriedVarCall, extractUncurriedAbs, printAST, inferTypeExpr, dedupArgs)
import Purust.CodeGen.IrAnalysis (continuesLoop, paramIsInvariantInSelfCalls, selectInt32LoopVars, wrapInt32LoopBodies, varyingLoopParams, expandSmallDirectEffCalls, analyzeTcoScalarRecordParam)
import Purust.CodeGen.IrSimplify (hoistLoopAsciiStrs, tryBranchEtaLift, tryCurriedEffectWorker)
import Purust.CodeGen.ArrayAnalysis (collectHoistableLoopArrays, wrapHoistedLoopArraySlices, wrapSTWorkerLockBlock, expandLocalCtorHelpers, analyzeInvariantIntArrayParam)
import Purust.CodeGen.LoopAnalysis (betaApplyTopLetRec, wrapClosedLoopCellWithSelf, wrapClosedLoopCellWithSelfParams)
import Purust.CodeGen.AbsEmit (genAbs, tryEmitAdaptedAbs)
import Purust.CodeGen.ListEmit (tryEmitTopTrmcSpine)
import Purust.CodeGen.EffectEmit (emitSTCountedLoop, tryEmitCpsDefunc)

codegenBindingGroup :: EmitExprFn -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> ModuleName -> String -> Set.Set String -> ReuseContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> BackendBindingGroup Ident NeutralExpr -> { code :: String, arities :: Map.Map String ExprType }
codegenBindingGroup emitExpr options valueEnums _ modNameStr allZeroArity reuseContext aritiesMap globalClassFields group =
  let renames = options.fieldRenames
  in if Array.null group.bindings then { code: "", arities: aritiesMap } else
    let
      isSelfRecursive = group.recursive && Array.length group.bindings == 1
      groupArities = Map.fromFoldable $ map (\(Tuple ident expr) -> 
        let rawIdentName = case ident of
              Ident i -> sanitizeIdent i
            identName = modNameStr <> "_" <> rawIdentName
            inferredTy = inferTypeExpr modNameStr aritiesMap globalClassFields Map.empty expr
        in Tuple identName inferredTy
      ) group.bindings
      
      mergedArities = Map.union aritiesMap groupArities
      
      code = foldMap (\(Tuple ident expr) ->
      let
        rawIdentName = case ident of
          Ident i -> sanitizeIdent i
        identName = modNameStr <> "_" <> rawIdentName
        inferredType = fromMaybe Any (Map.lookup identName mergedArities)
        innerExpr = case expr of
           NeutralExpr (Typed _ inner) -> inner
           _ -> expr
        ownsEtaArgs (NeutralExpr syntax) = case syntax of
          Typed _ inner -> ownsEtaArgs inner
          Syn.TypeApp inner _ -> ownsEtaArgs inner
          CtorDef _ _ _ _ -> true
          Var (Qualified (Just _) _) -> true
          _ -> false
        { paramsCode, retCode, bodyCode, isFunc, alreadyWrappedLoop, borrowCompanion, hoCompanion, effCompanion } =
          let allArgTypes = extractAllArgTypes inferredType
          in if Array.length allArgTypes > 0 then
            let
              retType = extractFinalRetType inferredType
              argTypes = allArgTypes
              extracted = case extractAbsParams (Array.length argTypes) innerExpr of
                Just res -> Just res
                Nothing | isSelfRecursive ->
                  tryBranchEtaLift modNameStr identName rawIdentName mergedArities globalClassFields argTypes innerExpr
                Nothing -> Nothing
              paramsArr = case extracted of
                Just (Tuple p _) -> p
                Nothing -> Array.mapWithIndex (\i _ -> "a" <> show i) argTypes
              deduped = dedupArgs paramsArr
              mbLoop = if isSelfRecursive then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty } else Nothing
              paramPairs = Array.zip deduped argTypes
              pCode = String.joinWith ", " $ map (\(Tuple pName ty) ->
                let p = sanitizeIdent pName in
                (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) paramPairs
              bound = Map.fromFoldable (map (\(Tuple k v) -> Tuple (if k == "_" then "_" else sanitizeIdent k) v) paramPairs)
              nativeOverride =
                if reuseContext.hasStandardMap then MapIntrinsics.overrideMapBinding rawIdentName deduped
                else if reuseContext.hasStandardListTypes then ListIntrinsics.overrideListTypesBinding rawIdentName deduped
                else if reuseContext.hasStandardListMod then ListIntrinsics.overrideListBinding rawIdentName deduped
                else Nothing
              mbDirectEff = case nativeOverride, extracted of
                Nothing, Just (Tuple _ effBody) ->
                  map (\info -> { info, effBody }) (Map.lookup identName reuseContext.directEffFns)
                _, _ -> Nothing
              mbStrBorrow = if isJust nativeOverride || isJust mbDirectEff || rawIdentName == "main" || Set.member identName reuseContext.privateWorkers
                then Nothing
                else Map.lookup identName reuseContext.strBorrowFns
              mbAdtBorrow = if isJust nativeOverride || isJust mbDirectEff || isJust mbStrBorrow || rawIdentName == "main"
                then Nothing
                else Map.lookup identName reuseContext.adtBorrowFns
              mbUnboxedRet = if isJust nativeOverride || isJust mbDirectEff || isJust mbAdtBorrow || rawIdentName == "main" || Set.member identName reuseContext.privateWorkers || Set.member identName reuseContext.functionIterators
                then Nothing
                else Map.lookup identName reuseContext.unboxedRetFns
              fnReuseContext0 = case mbStrBorrow, mbAdtBorrow of
                Just sIdxs, _ ->
                  let sNames = Set.fromFoldable $ Array.mapMaybe (\i ->
                        if Set.member i sIdxs then map sanitizeIdent (Array.index deduped i) else Nothing
                      ) (Array.range 0 (Array.length deduped - 1))
                  in reuseContext { borrowedStrVars = Set.union reuseContext.borrowedStrVars sNames }
                Nothing, Just ab ->
                  case Array.index deduped ab.paramIdx of
                    Just pNm | pNm /= "_" ->
                      if ab.rcBorrow
                        then reuseContext { borrowedRcAdtVars = Set.insert (sanitizeIdent pNm) reuseContext.borrowedRcAdtVars }
                        else reuseContext { borrowedAdtVars = Set.insert (sanitizeIdent pNm) reuseContext.borrowedAdtVars }
                    _ -> reuseContext
                Nothing, Nothing -> reuseContext
              mbUnboxedAscii = case mbUnboxedRet, mbStrBorrow of
                Just _, Just _ -> Map.lookup identName reuseContext.unboxedAsciiFns
                _, _ -> Nothing
              mbSborrowAscii = case mbUnboxedRet, mbStrBorrow of
                Nothing, Just _ -> Map.lookup identName reuseContext.sborrowAsciiFns
                _, _ -> Nothing
              mbFnAscii = case mbUnboxedAscii of
                Just xs -> Just xs
                Nothing -> mbSborrowAscii
              fnAsciiMap = case mbFnAscii of
                Just aIdxs -> Map.fromFoldable $ Array.mapMaybe (\i ->
                  map (\pNm -> Tuple (sanitizeIdent pNm) ("__purust_ascii_" <> show i)) (Array.index deduped i)
                ) aIdxs
                Nothing -> Map.empty
              fnReuseContext = case mbUnboxedRet of
                Just urk ->
                  fnReuseContext0 { targetUnboxedRet = Just urk, knownAsciiStrVars = Map.union fnAsciiMap fnReuseContext0.knownAsciiStrVars }
                Nothing ->
                  if Map.isEmpty fnAsciiMap then fnReuseContext0
                  else fnReuseContext0 { knownAsciiStrVars = Map.union fnAsciiMap fnReuseContext0.knownAsciiStrVars }
              borrowedPCode = case mbStrBorrow, mbAdtBorrow of
                Just sIdxs, _ ->
                  String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
                    let p = sanitizeIdent pName
                        tyStr = if Set.member i sIdxs then (if isSelfRecursive then "&'__ps str" else "&str")
                                else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                    in (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr) paramPairs
                Nothing, Just ab ->
                  String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
                    let p = sanitizeIdent pName
                        tyStr = if i == ab.paramIdx
                                  then if ab.rcBorrow then "&'__pa " <> ab.adtRepr else "&'__pa " <> ab.innerAdt
                                  else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                    in (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr) paramPairs
                Nothing, Nothing -> pCode
              Tuple bodyCodeRaw topWrappedLoop = case mbDirectEff, nativeOverride, extracted of
                Just { info: effInfo }, _, _ ->
                  let wrapCallArgs = Array.mapWithIndex (\i _ -> "__eff_a_" <> show i <> ".clone()") argTypes
                      wrapperExpr =
                        "purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
                        "    drop(_u);\n    " <> effInfo.effName <> "(" <> String.joinWith ", " wrapCallArgs <> ")\n})))"
                  in Tuple wrapperExpr true
                Nothing, Just nativeMapBody, _ -> Tuple nativeMapBody false
                Nothing, Nothing, Just (Tuple _ body) ->
                  case if isSelfRecursive then tryCurriedEffectWorker modNameStr identName rawIdentName mergedArities globalClassFields bound deduped argTypes retType body else Nothing of
                    Just ew ->
                      let extraTypes = ew.extraTypes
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
                          workerLoop = Just { name: identName, params: workerParams, view: Nothing, tco: true, impl: Just { name: "__purust_eff_worker", paramTypes: workerTypes, result: Any }, captures: [], int32Vars: Set.empty }
                          emitEffLoopBody curReuse _ =
                            let raw = emitExpr renames valueEnums modNameStr allZeroArity curReuse workerLoop workerArities globalClassFields workerBound Set.empty true hoisted.body
                            in "loop {\n        break " <> raw <> ";\n    }"
                          workerParamSet = Set.fromFoldable (map sanitizeIdent workerParams)
                          wrappedEffLoop = wrapClosedLoopCellWithSelf (Just identName) valueEnums modNameStr hoistReuse workerArities globalClassFields workerBound workerParamSet hoisted.body emitEffLoopBody
                          workerBodyCode =
                            if Array.null hoisted.decls then wrappedEffLoop
                            else case hoisted.peelExit of
                              Just pe ->
                                let cRaw = emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext Nothing workerArities globalClassFields workerBound0 Set.empty false pe.exitCond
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
                            "    drop(_u);\n    __purust_eff_worker(" <> callArgs <> ")\n})))"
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
                    Nothing -> case (if isSelfRecursive && isNothing mbStrBorrow && isNothing mbAdtBorrow && isNothing mbUnboxedRet then tryEmitTopTrmcSpine emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext mergedArities globalClassFields bound identName deduped argTypes retType body else Nothing), (if isSelfRecursive && isNothing mbUnboxedRet then tryEmitCpsDefunc emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext mergedArities globalClassFields bound identName deduped argTypes retType body else Nothing) of
                      Just trmcCode, _ -> Tuple trmcCode true
                      Nothing, Just cpsCode -> Tuple cpsCode true
                      Nothing, Nothing ->
                        let ufnShadowed = boundNames body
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
                                analyzeInvariantIntArrayParam modNameStr identName effParamPairs effTopBody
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
                            topAsciiHoist =
                              if isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody then
                                hoistLoopAsciiStrs modNameStr topLoopReuse0 effBound (varyingLoopParams modNameStr identName effDeduped effTopBody) effTopBody
                              else { decls: "", reuse: topLoopReuse0 }
                            topLoopReuse = topAsciiHoist.reuse
                            topSrInitCode = topAsciiHoist.decls <> case topScalarRecMb of
                              Just sr -> sr.initCode
                              Nothing -> ""
                            renderTopBodyWith curReuse lCtx =
                              let raw = emitExpr renames valueEnums modNameStr allZeroArity curReuse lCtx effArities globalClassFields effBound Set.empty false effTopBody
                                  bTy = inferTypeExpr modNameStr effArities globalClassFields effBound effTopBody
                              in if continuesLoop modNameStr lCtx effTopBody || isJust mbUnboxedRet then raw
                                 else boxUnbox renames valueEnums globalClassFields modNameStr retType bTy raw
                            i64Code = renderTopBodyWith topLoopReuse effMbLoop
                            i32Names = if isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody then selectInt32LoopVars modNameStr identName effParamPairs [] effTopBody else []
                            wrapLoop normalCode = "loop {\n            break " <> normalCode <> ";\n        }"
                            wrapIntArrSlice emitCore = case topInvIntArrMb of
                              Just ia ->
                                let fastReuse32 = topLoopReuse { intArraySliceVars = Map.insert ia.param ia.sliceVar topLoopReuse.intArraySliceVars, int32SliceVars = Set.insert ia.param topLoopReuse.int32SliceVars }
                                    fastReuse64 = topLoopReuse { intArraySliceVars = Map.insert ia.param ia.sliceVar topLoopReuse.intArraySliceVars, int32SliceVars = Set.delete ia.param topLoopReuse.int32SliceVars }
                                in "if let std::option::Option::Some(" <> ia.sliceVar <> ") = (" <> ia.param <> ").int32_array_slice_now() {\n        " <> emitCore fastReuse32 <> "\n    } else if let std::option::Option::Some(" <> ia.sliceVar <> ") = (" <> ia.param <> ").int_array_slice_now() {\n        " <> emitCore fastReuse64 <> "\n    } else {\n        " <> emitCore topLoopReuse <> "\n    }"
                              Nothing ->
                                if isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody then
                                  wrapHoistedLoopArraySlices valueEnums modNameStr globalClassFields topLoopReuse effBound (varyingLoopParams modNameStr identName effDeduped effTopBody) effTopBody emitCore
                                else emitCore topLoopReuse
                            wrapInvPeel loopCore =
                              let inner = topInvRec.declsCode <> topSrInitCode <> loopCore
                              in case topInvRec.peelExit of
                                Just pe | not (Array.null topInvRec.decls) ->
                                  let cRaw = emitExpr renames valueEnums modNameStr allZeroArity ufnReuseContext Nothing mergedArities globalClassFields bound Set.empty false pe.exitCond
                                      cTy = inferTypeExpr modNameStr mergedArities globalClassFields bound pe.exitCond
                                      cCode = boxUnbox renames valueEnums globalClassFields modNameStr Boolean cTy cRaw
                                      eRaw = emitExpr renames valueEnums modNameStr allZeroArity ufnReuseContext Nothing mergedArities globalClassFields bound Set.empty false pe.exitArm
                                      eTy = inferTypeExpr modNameStr mergedArities globalClassFields bound pe.exitArm
                                      eCode = if isJust mbUnboxedRet then eRaw else boxUnbox renames valueEnums globalClassFields modNameStr retType eTy eRaw
                                  in "if " <> cCode <> " {\n        " <> eCode <> "\n    } else {\n        " <> inner <> "\n    }"
                                _ -> inner
                            hasTopWrapper = not (Array.null topInvRec.decls) || isJust topScalarRecMb || isJust topInvIntArrMb || topAsciiHoist.decls /= "" || (isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effTopBody && not (Array.null (collectHoistableLoopArrays valueEnums modNameStr globalClassFields topLoopReuse effBound (varyingLoopParams modNameStr identName effDeduped effTopBody) effTopBody)))
                        in if Array.null i32Names then
                             if hasTopWrapper then
                               Tuple (ufnDecls <> wrapInvPeel (wrapIntArrSlice (\curReuse -> wrapLoop (renderTopBodyWith curReuse effMbLoop)))) true
                             else if Array.null ufnEntries then Tuple i64Code false
                             else if isSelfRecursive then Tuple (ufnDecls <> "loop {\n            break " <> i64Code <> ";\n        }") true
                             else Tuple (ufnDecls <> i64Code) false
                           else
                             let i32Loop = Just { name: identName, params: effDeduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.fromFoldable i32Names }
                                 emitBoth curReuse = wrapInt32LoopBodies i32Names (wrapLoop (renderTopBodyWith curReuse i32Loop)) (wrapLoop (renderTopBodyWith curReuse effMbLoop))
                             in Tuple (ufnDecls <> wrapInvPeel (wrapIntArrSlice emitBoth)) true
                Nothing, Nothing, Nothing
                  | isSelfRecursive
                  , prefixArity <- leadingAbsArity expr
                  , prefixArity > 0
                  , remainingTypes <- Array.drop prefixArity argTypes
                  , not (Array.null remainingTypes)
                  , Array.length remainingTypes <= maxNativeFunctionArity
                  , Just (Tuple prefixParams body) <- extractAbsParams prefixArity expr ->
                      let
                        -- Preserve the public ABI. Within this wrapper, the
                        -- same name resolves to a worker returning the actual
                        -- function value. Recursive calls use its native arity.
                        workerParams = dedupArgs prefixParams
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
                          <> "    loop {\n        break " <> workerCode <> ";\n    }\n}\n"
                          <> "(" <> call <> ")(" <> String.joinWith ", " (Array.drop prefixArity passedArgs) <> ")\n}"
                      in case deduped, argTypes, retType of
                        [count, callback, seed], [Int, Func [Int] Int, Int], Int
                          | Set.member identName reuseContext.functionIterators ->
                            Tuple ("if " <> count <> " >= 0 { let mut _function_count = " <> count <>
                            "; let mut _function_result = " <> seed <> "; while _function_count > 0 { " <>
                            "_function_result = (" <> callback <> ").invoke(_function_result); _function_count -= 1; } " <>
                            "_function_result } else " <> fallback) true
                        _, _, _ -> Tuple fallback false
                -- Partial eta expansion: the binding body is a lambda with
                -- fewer parameters than the public arity (class accessors such
                -- as `\\dict -> dict.add`). Emit the body and apply the
                -- remaining public parameters directly instead of building and
                -- calling a closure, which allocated on every call.
                Nothing, Nothing, Nothing
                  | not isSelfRecursive
                  , prefixArity <- leadingAbsArity expr
                  , prefixArity > 0
                  , prefixArity < Array.length argTypes
                  , Just (Tuple prefixParams body) <- extractAbsParams prefixArity expr ->
                      let
                        prefixTypes = Array.take prefixArity argTypes
                        remainingTypes = Array.drop prefixArity argTypes
                        prefixNames = prefixParams
                        prefixBound = Map.fromFoldable (Array.filter (\(Tuple name _) -> name /= "_")
                          (Array.zip prefixNames prefixTypes))
                        aliases = Array.mapWithIndex (\i name -> if name == "_" then "" else "    let " <> name <> " = a" <> show i <> ";\n") prefixNames
                        pointFreeLetRec =
                          let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remainingTypes
                              sIdxSet = fromMaybe Set.empty mbStrBorrow
                              asciiIdxSet = Set.fromFoldable (fromMaybe [] mbFnAscii)
                              prefixBorrowed = Array.foldl (\s (Tuple i name) -> if name /= "_" && Set.member i sIdxSet then Set.insert (sanitizeIdent name) s else s) fnReuseContext.borrowedStrVars (Array.mapWithIndex Tuple prefixNames)
                              prefixAscii = Array.foldl (\mp (Tuple i name) -> if name /= "_" && Set.member i asciiIdxSet then Map.insert (sanitizeIdent name) ("__purust_ascii_" <> show i) mp else mp) fnReuseContext.knownAsciiStrVars (Array.mapWithIndex Tuple prefixNames)
                              lrAscii = Array.foldl (\mp i -> if Set.member (prefixArity + i) asciiIdxSet then Map.insert ("__purust_arg_" <> show i) ("__purust_ascii_" <> show (prefixArity + i)) mp else mp) prefixAscii (Array.range 0 (Array.length remainingTypes - 1))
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
                              in Just (foldMap identity moveArgs <> foldMap identity aliases <> finalBody)
                            Nothing -> Nothing
                      in case pointFreeLetRec of
                        Just directCode -> Tuple directCode false
                        Nothing ->
                          let
                            captures = Array.mapWithIndex (\i ty -> "    let __purust_arg_" <> show i <> ": " <>
                              codegenExprTypeWithValueEnums valueEnums modNameStr true ty <> " = a" <> show (prefixArity + i) <> ";\n") remainingTypes
                            bodyCode = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields prefixBound Set.empty false body
                            bodyBaseTy = if Array.length remainingTypes > 0 then Func remainingTypes retType else retType
                            bodyExpectedTy = shapeFunctionType modNameStr mergedArities globalClassFields prefixBound bodyBaseTy body
                            remainingArgs = Array.mapWithIndex (\i ty -> Tuple ty ("__purust_arg_" <> show i)) remainingTypes
                            Tuple actualRetTy callCode = buildCallBindingGroupAt renames valueEnums globalClassFields modNameStr remainingArgs bodyExpectedTy bodyCode 0
                          in Tuple (foldMap identity captures <> foldMap identity aliases <> boxUnbox renames valueEnums globalClassFields modNameStr retType actualRetTy callCode) false
                Nothing, Nothing, Nothing -> 
                   let zeroPrefixLetRec =
                         if isSelfRecursive then Nothing
                         else
                           let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) argTypes
                               sIdxSet = fromMaybe Set.empty mbStrBorrow
                               asciiIdxSet = Set.fromFoldable (fromMaybe [] mbFnAscii)
                               lrReuse = fnReuseContext
                                 { borrowedStrVars = Array.foldl (\s i -> if Set.member i sIdxSet then Set.insert ("__purust_arg_" <> show i) s else s) fnReuseContext.borrowedStrVars (Array.range 0 (Array.length argTypes - 1))
                                 , knownAsciiStrVars = Array.foldl (\mp i -> if Set.member i asciiIdxSet then Map.insert ("__purust_arg_" <> show i) ("__purust_ascii_" <> show i) mp else mp) fnReuseContext.knownAsciiStrVars (Array.range 0 (Array.length argTypes - 1))
                                 }
                           in case betaApplyTopLetRec modNameStr mergedArities globalClassFields Map.empty retType argNames argTypes expr of
                             Just appliedLetRec ->
                               let extBound = Map.fromFoldable (Array.zip argNames argTypes)
                                   moveArgs = Array.mapWithIndex (\i ty ->
                                     let isBS = Set.member i sIdxSet
                                         tyStr = if isBS then "&str" else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                                     in "    let mut __purust_arg_" <> show i <> ": " <> tyStr <> " = " <> sanitizeIdent (fromMaybe ("a" <> show i) (Array.index deduped i)) <> ";\n") argTypes
                                   bodyCode = emitExpr renames valueEnums modNameStr allZeroArity lrReuse Nothing mergedArities globalClassFields extBound Set.empty false appliedLetRec
                                   actualTy = inferTypeExpr modNameStr mergedArities globalClassFields extBound appliedLetRec
                                   finalBody = if isJust mbUnboxedRet then bodyCode else boxUnbox renames valueEnums globalClassFields modNameStr retType actualTy bodyCode
                               in Just (foldMap identity moveArgs <> finalBody)
                             Nothing -> Nothing
                   in case zeroPrefixLetRec of
                     Just directCode -> Tuple directCode false
                     Nothing -> case Map.lookup identName reuseContext.localEqAliases >>= \d -> Map.lookup d reuseContext.localEqWorkers, deduped of
                       Just eqW, [ p0, p1 ]
                         | Array.length argTypes == 2
                         , codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Array.index argTypes 0)) == "std::rc::Rc<" <> eqW.enumName <> ">"
                         , codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Array.index argTypes 1)) == "std::rc::Rc<" <> eqW.enumName <> ">" ->
                             let eqFn = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
                                 eqCall = eqFn <> "(" <> sanitizeIdent p0 <> ".as_ref(), " <> sanitizeIdent p1 <> ".as_ref())"
                             in Tuple (boxUnbox renames valueEnums globalClassFields modNameStr retType Boolean eqCall) false
                       _, _ ->
                         let
                           shapeTypeToAST :: ExprType -> NeutralExpr -> ExprType
                           -- Typed applications may retain a flattened public
                           -- signature while emitting a unary partial application.
                           -- Use the same representation inference as codegenExpr_.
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
                           shapeTypeToAST currentTy _ = currentTy
                           
                           -- Eta expansion needs the binding's parameter types,
                           -- including when only one Typed wrapper remains.
                           fnCode = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields bound Set.empty false expr
                           fnTy = shapeTypeToAST inferredType expr
                           -- Non-recursive bindings own their fresh synthetic eta
                           -- parameters and consume them once after evaluating the
                           -- closed callee, so moving avoids copying Strings/Rcs.
                           exprFvs = freeVariables expr
                           argsCodeAndType = Array.mapWithIndex (\i p -> let ty = fromMaybe Any (Array.index argTypes i) in Tuple ty
                             (sanitizeIdent p <> if not isSelfRecursive && not (Set.member (sanitizeIdent p) exprFvs) then "" else if ownsEtaArgs expr then "" else ".clone()")) deduped
                           
                           Tuple actualRetTy callCode = buildCallBindingGroupAt renames valueEnums globalClassFields modNameStr argsCodeAndType fnTy fnCode 0
                         in Tuple (boxUnbox renames valueEnums globalClassFields modNameStr retType actualRetTy callCode) false
            in
              let comp = case mbUnboxedRet, mbStrBorrow, mbAdtBorrow of
                    Just urk, Just sIdxs, _ ->
                      let sCallArgs = Array.mapWithIndex (\i pName ->
                            let p = sanitizeIdent pName
                            in if Set.member i sIdxs then p <> ".as_str()" else p) deduped
                          asciiIdxs = fromMaybe [] mbUnboxedAscii
                          asciiParamDecls = map (\i -> "__purust_ascii_" <> show i <> ": bool") asciiIdxs
                          asciiInitArgs = map (\i -> sanitizeIdent (fromMaybe "" (Array.index deduped i)) <> ".is_ascii()") asciiIdxs
                          uParams = if Array.null asciiParamDecls then borrowedPCode
                                    else borrowedPCode <> ", " <> String.joinWith ", " asciiParamDecls
                          uCallArgs = map sanitizeIdent deduped <> asciiInitArgs
                          lt = if isSelfRecursive then "<'__ps>" else ""
                          uRetCode = unboxedRetRustType valueEnums modNameStr urk
                      in Just
                           { suffix: "__unboxed"
                           , lifetime: lt
                           , borrowedParams: uParams
                           , workerRetCode: Just uRetCode
                           , sborrowMiddle: Just { lifetime: lt, params: borrowedPCode, body: boxUnboxedRet fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk (identName <> "__unboxed(" <> String.joinWith ", " uCallArgs <> ")") }
                           , wrapperCall: identName <> "__sborrow(" <> String.joinWith ", " sCallArgs <> ")"
                           , wrapperInline: true
                           }
                    Just urk, Nothing, _ ->
                      let uCallArgs = map sanitizeIdent deduped
                          uRetCode = unboxedRetRustType valueEnums modNameStr urk
                      in Just
                           { suffix: "__unboxed"
                           , lifetime: ""
                           , borrowedParams: pCode
                           , workerRetCode: Just uRetCode
                           , sborrowMiddle: Nothing
                           , wrapperCall: boxUnboxedRet fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk (identName <> "__unboxed(" <> String.joinWith ", " uCallArgs <> ")")
                           , wrapperInline: true
                           }
                    Nothing, Just sIdxs, _ ->
                      let callArgs = Array.mapWithIndex (\i pName ->
                            let p = sanitizeIdent pName
                            in if Set.member i sIdxs then p <> ".as_str()" else p) deduped
                          lt = if isSelfRecursive then "<'__ps>" else ""
                      in case mbSborrowAscii of
                        Just aIdxs | not (Array.null aIdxs) ->
                          let asciiParamDecls = map (\i -> "__purust_ascii_" <> show i <> ": bool") aIdxs
                              asciiInitArgs = map (\i -> sanitizeIdent (fromMaybe "" (Array.index deduped i)) <> ".is_ascii()") aIdxs
                              uParams = borrowedPCode <> ", " <> String.joinWith ", " asciiParamDecls
                              uCallArgs = map sanitizeIdent deduped <> asciiInitArgs
                          in Just
                               { suffix: "__sborrow_ascii"
                               , lifetime: lt
                               , borrowedParams: uParams
                               , workerRetCode: Nothing
                               , sborrowMiddle: Just { lifetime: lt, params: borrowedPCode, body: identName <> "__sborrow_ascii(" <> String.joinWith ", " uCallArgs <> ")" }
                               , wrapperCall: identName <> "__sborrow(" <> String.joinWith ", " callArgs <> ")"
                               , wrapperInline: true
                               }
                        _ ->
                          Just { suffix: "__sborrow", lifetime: lt, borrowedParams: borrowedPCode, workerRetCode: Nothing, sborrowMiddle: Nothing, wrapperCall: identName <> "__sborrow(" <> String.joinWith ", " callArgs <> ")", wrapperInline: true }
                    Nothing, Nothing, Just ab ->
                      let callArgs = Array.mapWithIndex (\i pName ->
                            let p = sanitizeIdent pName
                            in if i == ab.paramIdx then (if ab.rcBorrow then "&" <> p else p <> ".as_ref()") else p) deduped
                          borrowCall = identName <> "__aborrow(" <> String.joinWith ", " callArgs <> ")"
                          hybridOwned = case extracted of
                            Just (Tuple _ body) | ab.rcBorrow ->
                              let pSan = sanitizeIdent (fromMaybe "" (Array.index deduped ab.paramIdx))
                                  hasTail = isSelfRecursive && hasTailSelfCall modNameStr mbLoop body
                                  ownedLoop = if hasTail then mbLoop else Nothing
                                  ownedRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext ownedLoop mergedArities globalClassFields bound Set.empty false body
                                  ownedTy = inferTypeExpr modNameStr mergedArities globalClassFields bound body
                                  ownedRes = if continuesLoop modNameStr ownedLoop body then ownedRaw
                                             else boxUnbox renames valueEnums globalClassFields modNameStr retType ownedTy ownedRaw
                                  guardStmt = "if std::rc::Rc::strong_count(&" <> pSan <> ") > 1 {\n        return " <> borrowCall <> ";\n    }\n    "
                              in if hasTail
                                   then Just ("loop {\n    " <> guardStmt <> "break " <> ownedRes <> ";\n}")
                                   else Just (guardStmt <> ownedRes)
                            _ -> Nothing
                      in case hybridOwned of
                           Just ownedCode ->
                             Just { suffix: "__aborrow", lifetime: "<'__pa>", borrowedParams: borrowedPCode, workerRetCode: Nothing, sborrowMiddle: Nothing, wrapperCall: ownedCode, wrapperInline: false }
                           Nothing ->
                             Just { suffix: "__aborrow", lifetime: "<'__pa>", borrowedParams: borrowedPCode, workerRetCode: Nothing, sborrowMiddle: Nothing, wrapperCall: borrowCall, wrapperInline: true }
                    Nothing, Nothing, Nothing -> Nothing
                  hoComp = case comp, Map.lookup identName reuseContext.hoSpecFns of
                    Nothing, Just hoInfo ->
                      let tyStr t = codegenExprTypeWithValueEnums valueEnums modNameStr true t
                          genDecls = Array.mapMaybe (\i ->
                            map (\sig ->
                              "__F" <> show i <> ": Fn(" <> String.joinWith ", " (map tyStr sig.argTys) <> ") -> " <> tyStr sig.retTy <> " + Clone + 'static"
                            ) (Map.lookup i hoInfo.hoParams)
                          ) (Array.range 0 (Array.length argTypes - 1))
                          hoPCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
                            let p = sanitizeIdent pName
                                tS = if Map.member i hoInfo.hoParams then "__F" <> show i else tyStr ty
                            in (if p == "_" then "" else "mut ") <> p <> ": " <> tS) paramPairs
                          hoRetStr = tyStr retType
                          hoBodyMb =
                            if hoInfo.isCountedIter then
                              case deduped of
                                [ cnt, cb, sd ] ->
                                  Just ("if " <> cnt <> " >= 0 { let mut _function_result = " <> sd <> "; for _ in 0.." <> cnt <> " { _function_result = (" <> cb <> ")(_function_result); } _function_result } else { " <> identName <> "(" <> cnt <> ", purust_core::Func1::Shared(std::rc::Rc::new(" <> cb <> ")), " <> sd <> ") }")
                                _ -> Nothing
                            else case extracted of
                              Just (Tuple _ body) ->
                                let hoVarMap = Map.fromFoldable (Array.mapMaybe (\(Tuple i pNm) ->
                                      map (\sig -> Tuple (sanitizeIdent pNm) sig) (Map.lookup i hoInfo.hoParams)) (Array.mapWithIndex Tuple deduped))
                                    hoReuse = reuseContext { hoParamVars = hoVarMap }
                                    hoRaw = emitExpr renames valueEnums modNameStr allZeroArity hoReuse Nothing mergedArities globalClassFields bound Set.empty false body
                                    hoTy = inferTypeExpr modNameStr mergedArities globalClassFields bound body
                                in Just (boxUnbox renames valueEnums globalClassFields modNameStr retType hoTy hoRaw)
                              Nothing ->
                                let prefixArity = leadingAbsArity expr
                                in if prefixArity > 0 && prefixArity < Array.length argTypes then
                                     case extractAbsParams prefixArity expr of
                                       Just (Tuple prefixParams body) ->
                                         let prefixTypes = Array.take prefixArity argTypes
                                             remTypes = Array.drop prefixArity argTypes
                                             prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams prefixTypes))
                                             argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                                             allHoNames = Array.mapWithIndex (\i nm -> Tuple i (sanitizeIdent nm)) prefixParams <> Array.mapWithIndex (\i nm -> Tuple (prefixArity + i) nm) argNames
                                             hoVarMap = Map.fromFoldable (Array.mapMaybe (\(Tuple idx nm) -> map (\sig -> Tuple nm sig) (Map.lookup idx hoInfo.hoParams)) allHoNames)
                                             hoReuse = reuseContext { hoParamVars = hoVarMap }
                                         in case betaApplyTopLetRec modNameStr mergedArities globalClassFields prefixBound retType argNames remTypes body of
                                           Just applied ->
                                             let extBound = Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) prefixBound (Array.zip argNames remTypes)
                                                 moveArgs = Array.mapWithIndex (\i ty ->
                                                   let idx = prefixArity + i
                                                       tS = if Map.member idx hoInfo.hoParams then "__F" <> show idx else tyStr ty
                                                   in "    let mut __purust_arg_" <> show i <> ": " <> tS <> " = a" <> show idx <> ";\n") remTypes
                                                 aliases = Array.mapWithIndex (\i nm -> if nm == "_" then "" else "    let mut " <> nm <> " = a" <> show i <> ";\n") prefixParams
                                                 bCode = emitExpr renames valueEnums modNameStr allZeroArity hoReuse Nothing mergedArities globalClassFields extBound Set.empty false applied
                                                 bTy = inferTypeExpr modNameStr mergedArities globalClassFields extBound applied
                                             in Just (foldMap identity moveArgs <> foldMap identity aliases <> boxUnbox renames valueEnums globalClassFields modNameStr retType bTy bCode)
                                           Nothing -> Nothing
                                       Nothing -> Nothing
                                   else Nothing
                      in case hoBodyMb of
                        Just hb | not (Array.null genDecls) ->
                          "#[inline(always)]\nfn " <> identName <> "__ho<" <> String.joinWith ", " genDecls <> ">(" <> hoPCode <> ")" <> (if hoRetStr == "" then "" else " -> " <> hoRetStr) <> " {\n" <> hb <> "\n}\n\n"
                        _ -> ""
                    _, _ -> ""
                  roStrMapComp = case Map.lookup identName reuseContext.roStrMapFns, extracted of
                    Just ro, Just (Tuple _ roBody) | not isSelfRecursive && isNothing nativeOverride && isNothing mbDirectEff ->
                      let mapPrefix = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                          sIdxSet = fromMaybe Set.empty mbStrBorrow
                          roPName = sanitizeIdent (fromMaybe "_" (Array.index deduped ro.paramIdx))
                          roPCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
                            let p = sanitizeIdent pName
                                tyStr = if i == ro.paramIdx then "&" <> mapPrefix <> "__PurustRoStrHashMap<'_>"
                                        else if Set.member i sIdxSet then "&str"
                                        else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                            in (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr) paramPairs
                          roStrNames = Set.fromFoldable $ Array.mapMaybe (\i ->
                            if Set.member i sIdxSet then map sanitizeIdent (Array.index deduped i) else Nothing
                          ) (Array.range 0 (Array.length deduped - 1))
                          roCtx = reuseContext
                            { borrowedStrVars = Set.union reuseContext.borrowedStrVars roStrNames
                            , linearLoopMaps = Map.insert roPName { kind: LinearRoStrHashMap, varName: roPName } reuseContext.linearLoopMaps
                            }
                          roRaw = emitExpr renames valueEnums modNameStr allZeroArity roCtx Nothing mergedArities globalClassFields bound Set.empty false roBody
                          roTy = inferTypeExpr modNameStr mergedArities globalClassFields bound roBody
                          roBodyCode = boxUnbox renames valueEnums globalClassFields modNameStr retType roTy roRaw
                          roRetStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
                      in "fn " <> identName <> "__ro_strmap(" <> roPCode <> ")" <> (if roRetStr == "" then "" else " -> " <> roRetStr) <> " {\n" <> roBodyCode <> "\n}\n\n"
                    _, _ -> ""
                  effComp = case mbDirectEff of
                    Just { info: effInfo, effBody: rawEffBody } ->
                      let effBody = expandSmallDirectEffCalls modNameStr reuseContext.directEffFns rawEffBody
                          effMbLoop = if isSelfRecursive
                            then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
                            else Nothing
                          hasSelfTail = isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effBody
                          effInlineAttr = if not isSelfRecursive && exprSizeWithin 45 effBody then "#[inline]\n" else ""
                      in case Map.lookup identName reuseContext.stWorkerSpecs of
                        Just stSpec ->
                          let stParamMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) stSpec.stParams)
                              stPCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
                                let p = sanitizeIdent pName
                                in case Map.lookup i stParamMap of
                                  Just sp -> "mut __purust_starr_vec_" <> p <> ": " <> stArrParamRustType "'__st" sp.elemKind sp.readOnly
                                  Nothing -> (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                              ) paramPairs
                              stEntries = Array.mapMaybe (\sp ->
                                map (\pName ->
                                  let p = sanitizeIdent pName
                                  in Tuple p { vecVar: "__purust_starr_vec_" <> p, elemKind: sp.elemKind, readOnly: sp.readOnly }
                                ) (Array.index deduped sp.paramIdx)
                              ) stSpec.stParams
                              stReuse = stWorkerApplyTargetRet stSpec.retKind (fnReuseContext { intSTArrVars = Map.union (Map.fromFoldable stEntries) fnReuseContext.intSTArrVars })
                              stMbLoop = effMbLoop
                              stRetRust = stWorkerRetRustType valueEnums modNameStr stSpec.retKind
                              stBodyStr =
                                if hasSelfTail then
                                  let effVarying = varyingLoopParams modNameStr identName deduped effBody
                                      asciiHoist = hoistLoopAsciiStrs modNameStr stReuse bound effVarying effBody
                                      emitCore r =
                                        let fallbackLoop =
                                              let raw = emitExpr renames valueEnums modNameStr allZeroArity r stMbLoop mergedArities globalClassFields bound Set.empty true effBody
                                              in "loop {\n        break " <> raw <> ";\n    }"
                                        in emitSTCountedLoop emitExpr renames valueEnums modNameStr allZeroArity r stMbLoop mergedArities globalClassFields bound Set.empty identName deduped effVarying effBody fallbackLoop
                                  in asciiHoist.decls <> wrapHoistedLoopArraySlices valueEnums modNameStr globalClassFields asciiHoist.reuse bound effVarying effBody emitCore
                                else
                                  let nonTailLoop = map (\l -> l { tco = false }) stMbLoop
                                  in emitExpr renames valueEnums modNameStr allZeroArity stReuse nonTailLoop mergedArities globalClassFields bound Set.empty true effBody
                              fallbackBodyStr =
                                if hasSelfTail then
                                  let raw = emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext effMbLoop mergedArities globalClassFields bound Set.empty true effBody
                                  in "loop {\n        break " <> raw <> ";\n    }"
                                else
                                  let nonTailLoop = map (\l -> l { tco = false }) effMbLoop
                                  in emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext nonTailLoop mergedArities globalClassFields bound Set.empty true effBody
                              wrappedEffBody = wrapSTWorkerLockBlock fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr stSpec.workerName stSpec.retKind [] (map sanitizeIdent deduped) stSpec.stParams fallbackBodyStr
                          in effInlineAttr <> "pub fn " <> stSpec.workerName <> "<'__st>(" <> stPCode <> ") -> " <> stRetRust <> " {\n    " <> stBodyStr <> "\n}\n\n"
                             <> effInlineAttr <> "pub fn " <> effInfo.effName <> "(" <> pCode <> ") -> crate::UnknownType {\n    " <> wrappedEffBody <> "\n}\n\n"
                        Nothing ->
                          let effBodyStr =
                                if hasSelfTail then
                                  let emitLoopBody curReuse _ =
                                        let raw = emitExpr renames valueEnums modNameStr allZeroArity curReuse effMbLoop mergedArities globalClassFields bound Set.empty true effBody
                                        in "loop {\n        break " <> raw <> ";\n    }"
                                  in wrapClosedLoopCellWithSelfParams (Just { name: identName, params: map sanitizeIdent deduped }) valueEnums modNameStr fnReuseContext mergedArities globalClassFields bound (Set.fromFoldable (map sanitizeIdent deduped)) effBody emitLoopBody
                                else
                                  let nonTailLoop = map (\l -> l { tco = false }) effMbLoop
                                  in emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext nonTailLoop mergedArities globalClassFields bound Set.empty true effBody
                          in effInlineAttr <> "pub fn " <> effInfo.effName <> "(" <> pCode <> ") -> crate::UnknownType {\n    " <> effBodyStr <> "\n}\n\n"
                    Nothing -> ""
                  finalParamsCode = case mbDirectEff of
                    Just _ ->
                      String.joinWith ", " $ Array.mapWithIndex (\i ty ->
                        "mut __eff_a_" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) argTypes
                    Nothing -> pCode
              in { paramsCode: finalParamsCode, retCode: codegenExprTypeWithValueEnums valueEnums modNameStr true retType, bodyCode: bodyCodeRaw, isFunc: true, alreadyWrappedLoop: topWrappedLoop, borrowCompanion: comp, hoCompanion: hoComp <> roStrMapComp, effCompanion: effComp }
          else 
            let isAbs = case innerExpr of
                  NeutralExpr (Abs _ _) -> true
                  _ -> false
            in if isAbs then
              let
                params = case innerExpr of
                  NeutralExpr (Abs p _) -> p
                  _ -> unsafeCrashWith "impossible"
                paramsArr = map (\(Tuple mbId _) -> case mbId of
                  Just (Ident n) -> n
                  _ -> "_") (NonEmptyArray.toArray params)
                deduped = dedupArgs paramsArr
                mbLoop = if isSelfRecursive then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty } else Nothing
                argTys = extractAllArgTypes inferredType
                pCode = String.joinWith ", " $ Array.mapWithIndex (\i pName ->
                  let p = sanitizeIdent pName 
                      pt = fromMaybe Any (Array.index argTys i)
                      ptStr = codegenExprTypeWithValueEnums valueEnums modNameStr false pt
                  in (if p == "_" then "" else "mut ") <> p <> ": " <> ptStr) deduped
                retCode = codegenExprTypeWithValueEnums valueEnums modNameStr true (extractFinalRetType inferredType)
                bound = Map.empty
                body = case innerExpr of
                  NeutralExpr (Abs _ b) -> b
                  _ -> unsafeCrashWith "impossible"
                genResult = genAbs emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop mergedArities globalClassFields bound Set.empty deduped inferredType body
              in { paramsCode: pCode, retCode: retCode, bodyCode: genResult, isFunc: true, alreadyWrappedLoop: false, borrowCompanion: Nothing, hoCompanion: "", effCompanion: "" }
            else
              let
                eqCompanionAndBody = case Map.lookup identName reuseContext.localEqWorkers of
                  Just eqW ->
                    let eqBound = Map.fromFoldable [ Tuple eqW.param0 eqW.adtTy, Tuple eqW.param1 eqW.adtTy ]
                        eqReuse = reuseContext { borrowedAdtVars = Set.fromFoldable [ eqW.param0, eqW.param1 ] }
                        eqRaw = emitExpr renames valueEnums modNameStr allZeroArity eqReuse Nothing mergedArities globalClassFields eqBound Set.empty false eqW.body
                        eqTy = inferTypeExpr modNameStr mergedArities globalClassFields eqBound eqW.body
                        eqBodyFinal = boxUnbox renames valueEnums globalClassFields modNameStr Boolean eqTy eqRaw
                        eqEntryName = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
                        eqInline = if not (String.contains (Pattern (eqW.workerName <> "(")) eqBodyFinal) && not (String.contains (Pattern (eqW.workerName <> "__fast(")) eqBodyFinal) && exprSizeWithin 60 eqW.body then "#[inline]\n" else ""
                        fastWrapper =
                          if eqW.reflexive then
                            "#[inline(always)]\nfn " <> eqW.workerName <> "__fast(a: &" <> eqW.enumName <> ", b: &" <> eqW.enumName <> ") -> bool {\n    std::ptr::eq(a, b) || (std::mem::discriminant(a) == std::mem::discriminant(b) && " <> eqW.workerName <> "(a, b))\n}\n\n"
                          else ""
                        eqFnCode = eqInline <> "fn " <> eqW.workerName <> "(mut " <> eqW.param0 <> ": &" <> eqW.enumName <> ", mut " <> eqW.param1 <> ": &" <> eqW.enumName <> ") -> bool {\n    " <> eqBodyFinal <> "\n}\n\n" <> fastWrapper
                        eqPrefix = if modNameStr == "Data_Eq" then "crate::" else "Purs_Data_Eq::"
                        dictBody = "std::rc::Rc::new(" <> eqPrefix <> "Eq { eq: purust_core::Func2::Static(|mut _a0: crate::UnknownType, mut _a1: crate::UnknownType| -> bool { " <> eqEntryName <> "((_a0).unwrap_class::<" <> eqW.enumName <> ">(), (_a1).unwrap_class::<" <> eqW.enumName <> ">()) } as fn(crate::UnknownType, crate::UnknownType) -> bool) })"
                    in Just { comp: eqFnCode, body: dictBody }
                  Nothing -> Nothing
                bodyCodeFinalVal = case eqCompanionAndBody of
                  Just eqR -> eqR.body
                  Nothing -> case tryEmitAdaptedAbs emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields Map.empty Set.empty inferredType expr of
                    Just adapted -> adapted
                    Nothing ->
                      let bodyCodeRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields Map.empty Set.empty false expr
                          bodyType = inferTypeExpr modNameStr mergedArities globalClassFields Map.empty expr
                      in boxUnbox renames valueEnums globalClassFields modNameStr inferredType bodyType bodyCodeRaw
              in
                { paramsCode: ""
                , retCode: codegenExprTypeWithValueEnums valueEnums modNameStr true inferredType
                , bodyCode: bodyCodeFinalVal
                , isFunc: false
                , alreadyWrappedLoop: false
                , borrowCompanion: Nothing
                , hoCompanion: fromMaybe "" (map _.comp eqCompanionAndBody)
                , effCompanion: ""
                }
        
        bodyCodeWithLoop = if isSelfRecursive && isFunc && not alreadyWrappedLoop then
            "    loop {\n" <>
            "        break " <> bodyCode <> ";\n" <>
            "    }"
          else bodyCode
          
        isClassDictValue = case unwrapType inferredType of
          ADT _ fqn _ ->
            let dictMod = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                dictName = sanitizeIdent (fromMaybe "" (Array.last fqn))
            in Map.member (dictMod <> "_" <> dictName) globalClassFields
          _ -> false

        isPureLambdaDict = isClassDictValue && case stripCodegenWrappers expr of
          NeutralExpr (Lit (LitRecord props)) ->
            not (Array.null props) && Array.all (\(Prop _ v) -> case stripCodegenWrappers v of
              NeutralExpr (Abs _ _) -> true
              NeutralExpr (UncurriedAbs _ _) -> true
              _ -> false) props
          _ -> false

        bodyCodeFinal = if (not group.recursive || isPureLambdaDict) && not isFunc
            && (Set.member ident options.moduleValues || isClassDictValue)
            && not (Set.member identName reuseContext.privateWorkers) then
          ModuleValues.memoizedBody options.threaded identName retCode bodyCodeWithLoop
          else bodyCodeWithLoop
      in case isFunc, Map.lookup identName reuseContext.uncurriedFns of
        false, Just sig ->
          let
            fnCompanionName = identName <> "__purust_fn"
            n = Array.length sig.argTypes
            companionRetStr = codegenExprTypeWithValueEnums valueEnums modNameStr true sig.retType
            fallbackParams = Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) sig.argTypes
            fallbackBoxedArgs = Array.mapWithIndex (\i ty -> boxUnbox renames valueEnums globalClassFields modNameStr Any ty ("_a" <> show i)) sig.argTypes
            fallbackCompanion =
              "pub fn " <> fnCompanionName <> "(" <> String.joinWith ", " fallbackParams <> ") -> " <> companionRetStr <> " {\n" <>
              "    " <> boxUnbox renames valueEnums globalClassFields modNameStr sig.retType Any ("(" <> identName <> "()).unwrap_func" <> show n <> "()(" <> String.joinWith ", " fallbackBoxedArgs <> ")") <> "\n" <>
              "}\n\n"
          in case extractUncurriedAbs expr of
            Just (Tuple rawParams uBody)
              | Array.length rawParams == n ->
                  let
                    rawNames = map (\(Tuple mbId lvl) -> case mbId of
                      Just (Ident nm) -> sanitizeIdent nm
                      Nothing -> "lvl_" <> show (unwrap lvl)) rawParams
                    deduped = dedupArgs rawNames
                    paramPairs = Array.zip deduped sig.argTypes
                    companionParams = String.joinWith ", " $ map (\(Tuple pName ty) ->
                      (if pName == "_" then "" else "mut ") <> pName <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) paramPairs
                    uBound = Map.fromFoldable (Array.filter (\(Tuple k _) -> k /= "_") paramPairs)
                    uBodyFinal = case if reuseContext.hasStandardMap then MapIntrinsics.overrideMapUncurriedBinding rawIdentName deduped else Nothing of
                      Just nativeMapBody -> nativeMapBody
                      Nothing ->
                        let uBodyRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields uBound Set.empty false uBody
                            uBodyTy = inferTypeExpr modNameStr mergedArities globalClassFields uBound uBody
                        in boxUnbox renames valueEnums globalClassFields modNameStr sig.retType uBodyTy uBodyRaw
                    companionFn =
                      "pub fn " <> fnCompanionName <> "(" <> companionParams <> ") -> " <> companionRetStr <> " {\n" <>
                      "    // AST: " <> printAST expr <> "\n" <>
                      uBodyFinal <> "\n" <>
                      "}\n\n"
                    wrapperParams = Array.mapWithIndex (\i _ -> "mut _a" <> show i <> ": crate::UnknownType") sig.argTypes
                    wrapperArgs = Array.mapWithIndex (\i ty -> boxUnbox renames valueEnums globalClassFields modNameStr ty Any ("_a" <> show i)) sig.argTypes
                    wrapperFnTypes = Array.replicate n "crate::UnknownType"
                    wrapperCall = fnCompanionName <> "(" <> String.joinWith ", " wrapperArgs <> ")"
                    dynWrapperBody =
                      "purust_core::Value::Func" <> show n <> "(purust_core::Func" <> show n <> "::Static(|" <>
                      String.joinWith ", " wrapperParams <> "| -> crate::UnknownType {\n    " <>
                      boxUnbox renames valueEnums globalClassFields modNameStr Any sig.retType wrapperCall <>
                      "\n} as fn(" <> String.joinWith ", " wrapperFnTypes <> ") -> crate::UnknownType))"
                    typedArgStrs = map (codegenExprTypeWithValueEnums valueEnums modNameStr true) sig.argTypes
                    allAnySig = Array.all (_ == "crate::UnknownType") typedArgStrs && companionRetStr == "crate::UnknownType"
                    typedFuncTyStr = "purust_core::Func" <> show n <> "<" <> String.joinWith ", " (typedArgStrs <> [ companionRetStr ]) <> ">"
                    wrapperBody =
                      if allAnySig then dynWrapperBody
                      else
                        "purust_core::Value::mk_typed_func::<" <> typedFuncTyStr <> ">(" <> dynWrapperBody <>
                        ", purust_core::Func" <> show n <> "::Static(" <> fnCompanionName <> " as fn(" <> String.joinWith ", " typedArgStrs <> ") -> " <> companionRetStr <> "))"
                  in
                    companionFn <>
                    "pub fn " <> identName <> "() -> " <> retCode <> " {\n" <>
                    "    " <> wrapperBody <> "\n" <>
                    "}\n\n"
            _ ->
              "pub fn " <> identName <> "()" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
              "    // AST: " <> printAST expr <> "\n" <>
              bodyCodeFinal <> "\n" <>
              "}\n\n" <>
              fallbackCompanion
        _, _ ->
          let
            fnArgTypes = extractAllArgTypes inferredType
            isDictOrFuncTy ty = case unwrapType ty of
              Func _ _ -> true
              ADT _ fqn _ ->
                let dictMod = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                    dictName = sanitizeIdent (fromMaybe "" (Array.last fqn))
                in Map.member (dictMod <> "_" <> dictName) globalClassFields
              _ -> false
            isPureTcoSmall = isSelfRecursive && exprSizeWithin 50 expr
              && not (String.contains (Pattern (identName <> "(")) bodyCodeFinal)
              && not (String.contains (Pattern (identName <> "__aborrow(")) bodyCodeFinal)
            shouldInline = isFunc && rawIdentName /= "main"
              && (Set.member identName reuseContext.functionIterators
                  || isPureTcoSmall
                  || (case Map.lookup identName reuseContext.unboxedRetFns of
                        Just (UnboxedRecord _) -> exprSizeWithin 50 expr
                        _ -> false)
                  || (not isSelfRecursive && not group.recursive
                      && (exprSizeWithin 28 expr || (Array.any isDictOrFuncTy fnArgTypes && exprSizeWithin 120 expr))))
            inlineAttr = if shouldInline then "#[inline]\n" else ""
          in case borrowCompanion of
            Just bc ->
              let wRet = fromMaybe retCode bc.workerRetCode
                  sMiddle = case bc.sborrowMiddle of
                    Just sm ->
                      "#[inline]\n" <>
                      (if Set.member identName reuseContext.privateWorkers then "fn " else "pub fn ") <> identName <> "__sborrow" <> sm.lifetime <> "(" <> sm.params <> ")" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
                      "    " <> sm.body <> "\n" <>
                      "}\n\n"
                    Nothing -> ""
              in
              hoCompanion <>
              (if (bc.suffix == "__sborrow" || bc.suffix == "__sborrow_ascii") && not (Set.member identName reuseContext.privateWorkers) then inlineAttr <> "pub fn " else (if bc.suffix == "__unboxed" || bc.suffix == "__aborrow" || bc.suffix == "__sborrow_ascii" then inlineAttr else "") <> "fn ") <> identName <> bc.suffix <> bc.lifetime <> "(" <> bc.borrowedParams <> ")" <> (if wRet == "" then "" else " -> " <> wRet) <> " {\n" <>
              "    // AST: " <> printAST expr <> "\n" <>
              bodyCodeFinal <> "\n" <>
              "}\n\n" <>
              sMiddle <>
              (if bc.wrapperInline then "#[inline]\n" else "") <>
              (if isFunc && Set.member identName reuseContext.privateWorkers then "fn " else "pub fn ") <> identName <> "(" <> paramsCode <> ")" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
              "    " <> bc.wrapperCall <> "\n" <>
              "}\n\n"
            Nothing ->
              effCompanion <>
              hoCompanion <>
              inlineAttr <>
              (if isFunc && Set.member identName reuseContext.privateWorkers then "fn " else "pub fn ") <> identName <> "(" <> paramsCode <> ")" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
              "    // AST: " <> printAST expr <> "\n" <>
              bodyCodeFinal <> "\n" <>
              "}\n\n" <>
              -- Keep the executable entry alias while qualifying imported main values.
              (if rawIdentName == "main" then "pub use " <> identName <> " as main;\n\n" else "")
      ) group.bindings
    in { code: code, arities: mergedArities }
