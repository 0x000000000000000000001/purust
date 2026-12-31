-- | Top-level binding group emission (workers, unboxed/borrowed/HO companions, module values).
module Purust.CodeGen.Bindings
  ( PrivateCompanion
  , codegenBindingGroup
  , codegenBindingGroupSplit
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName, Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.CodeGen.Array.ConstSliceOpt (isPureConstInlineRecord)
import Purust.CodeGen.Array.FlatRecFns (emitFlatRecCompanion, extractFlatRecAbs)
import Purust.CodeGen.BindingCompanions (emitEffCompanion, emitRoStrMapCompanion, emitTcoRecValCompanion)
import Purust.CodeGen.Bindings.Companions (BorrowCompanionSpec, buildBorrowCompanion, buildEqCompanion, buildHoCompanion, emitUncurriedBinding)
import Purust.CodeGen.Bindings.FnBody (emitFunctionBody)
import Purust.CodeGen.Expr.AbsEmit (genAbs, tryEmitAdaptedAbs)
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, inferTypeExpr, tcoLoopHead)
import Purust.CodeGen.Ir.Simplify (tryBranchEtaLift)
import Purust.CodeGen.List.SpineFusion (emitSpineCompanions)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, isEffectNode, sanitizeIdent, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics as MapIntrinsics
import Purust.ModuleValues as ModuleValues
import Purust.Opt.UnboxedRecState (emitUnboxedRecStateCompanion)
import Purust.Opt.ScopedEnvMap (scopedEnvNewExpr, scopedEnvRustType)
import Purust.Opt.StringInto (emitStringIntoCompanion)
import Purust.Opt.StringIntoOpt (emitOptStringIntoCompanion, emitStringIntoWrapper)

type BindingOptions =
  { threaded :: Boolean
  , moduleValues :: Set Ident
  , moduleExports :: Set Ident
  , fieldRenames :: Map.Map String String
  , knownRecordShapes :: Set String
  , jsonSchemas :: Boolean
  , jsonLayouts :: Boolean
  , jsonArrays :: Boolean
  , uncurriedFns :: Set String
  , externalStrBorrowFns :: Map.Map String (Set.Set Int)
  }

type PrivateCompanion =
  { names :: Array String
  , code :: String
  }

type EmittedBinding =
  { paramsCode :: String
  , retCode :: String
  , bodyCode :: String
  , isFunc :: Boolean
  , alreadyWrappedLoop :: Boolean
  , borrowCompanion :: Maybe BorrowCompanionSpec
  , hoCompanion :: String
  , privateCompanions :: Array PrivateCompanion
  , effCompanion :: String
  }

codegenBindingGroup
  :: EmitExprFn
  -> BindingOptions
  -> ValueEnums
  -> ModuleName
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> BackendBindingGroup Ident NeutralExpr
  -> { code :: String, arities :: Map.Map String ExprType }
codegenBindingGroup emitExpr options valueEnums modName modNameStr allZeroArity reuseContext aritiesMap globalClassFields group =
  let res = codegenBindingGroupSplit emitExpr options valueEnums modName modNameStr allZeroArity reuseContext aritiesMap globalClassFields group
  in { code: foldMap _.code res.privateCompanions <> res.code, arities: res.arities }

codegenBindingGroupSplit
  :: EmitExprFn
  -> BindingOptions
  -> ValueEnums
  -> ModuleName
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> BackendBindingGroup Ident NeutralExpr
  -> { code :: String, privateCompanions :: Array PrivateCompanion, arities :: Map.Map String ExprType }
codegenBindingGroupSplit emitExpr options valueEnums _ modNameStr allZeroArity reuseContext aritiesMap globalClassFields group =
  if Array.null group.bindings then { code: "", privateCompanions: [], arities: aritiesMap }
  else
    let
      renames = options.fieldRenames
      isSelfRecursive = group.recursive && Array.length group.bindings == 1
      groupNameSet = Set.fromFoldable (map (\(Tuple (Ident i) _) -> modNameStr <> "_" <> sanitizeIdent i) group.bindings)
      mutRecNames =
        if not group.recursive || isSelfRecursive then Set.empty
        else
          let edges = Map.fromFoldable (map (\(Tuple (Ident i) e) ->
                let nm = modNameStr <> "_" <> sanitizeIdent i
                    collectCalls ex = case directCallName modNameStr ex of
                      Just c | c /= nm && Set.member c groupNameSet -> Set.singleton c
                      _ -> Array.foldl (\acc ch -> Set.union acc (collectCalls ch)) Set.empty (exprChildren ex)
                in Tuple nm (collectCalls e)
              ) group.bindings)
              canReach target visited frontier = case Array.uncons frontier of
                Nothing -> false
                Just { head, tail } ->
                  let nexts = fromMaybe Set.empty (Map.lookup head edges)
                  in if Set.member target nexts then true
                     else
                       let fresh = Array.filter (\n -> not (Set.member n visited)) (Array.fromFoldable nexts)
                       in canReach target (Set.union visited nexts) (tail <> fresh)
          in Set.fromFoldable (Array.filter (\nm -> canReach nm (Set.singleton nm) [ nm ]) (Array.fromFoldable groupNameSet))
      groupArities = Map.fromFoldable $ map (\(Tuple ident expr) ->
        let rawIdentName = case ident of Ident i -> sanitizeIdent i
            identName = modNameStr <> "_" <> rawIdentName
            inferredTy = inferTypeExpr modNameStr aritiesMap globalClassFields Map.empty expr
        in Tuple identName inferredTy
      ) group.bindings
      mergedArities = Map.union aritiesMap groupArities
      emitOne (Tuple ident expr) =
        let
          rawIdentName = case ident of Ident i -> sanitizeIdent i
          identName = modNameStr <> "_" <> rawIdentName
          inferredType = fromMaybe Any (Map.lookup identName mergedArities)
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
          allArgTypes = extractAllArgTypes inferredType
          emitted =
            if Array.length allArgTypes > 0 then
              emitFuncBinding emitExpr options.threaded group.recursive (Set.member identName mutRecNames) renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields isSelfRecursive rawIdentName identName inferredType expr innerExpr allArgTypes
            else
              emitValueOrRawAbsBinding emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields isSelfRecursive rawIdentName identName inferredType expr innerExpr
          bodyCodeWithLoop =
            if isSelfRecursive && emitted.isFunc && not emitted.alreadyWrappedLoop then
              "    " <> tcoLoopHead identName emitted.bodyCode <> "\n        break " <> emitted.bodyCode <> ";\n    }"
            else emitted.bodyCode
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
          isPureLazyInitExpr :: NeutralExpr -> Boolean
          isPureLazyInitExpr e = case stripCodegenWrappers e of
            NeutralExpr (Abs _ _) -> true
            NeutralExpr (UncurriedAbs _ _) -> true
            NeutralExpr (UncurriedEffectAbs _ _) -> true
            NeutralExpr (CtorDef _ _ _ _) -> true
            NeutralExpr (Lit (LitRecord props)) -> Array.all (\(Prop _ v) -> isPureLazyInitExpr v) props
            NeutralExpr (CtorSaturated _ _ _ _ fields) -> Array.all (\(Tuple _ v) -> isPureLazyInitExpr v) fields
            NeutralExpr (App fn args)
              | directCallName modNameStr fn == Just "Data_Lazy_defer" ->
                  Array.all isPureLazyInitExpr (NonEmptyArray.toArray args)
            NeutralExpr (Let _ _ v b) -> isPureLazyInitExpr v && isPureLazyInitExpr b
            _ -> false
          isNonTrivialCafRhs = case stripCodegenWrappers expr of
            NeutralExpr (Let _ _ _ _) -> true
            NeutralExpr (LetRec _ _ _) -> true
            NeutralExpr (App _ _) -> true
            NeutralExpr (UncurriedApp _ _) -> true
            NeutralExpr (Branch _ _) -> true
            _ -> false
          isConstInlineRecCaf = not reuseContext.devMode && not emitted.isFunc && not group.recursive && isPureConstInlineRecord reuseContext.typedRecordLayouts renames expr
          isMemoizedNormal =
            (not group.recursive || isPureLambdaDict || isPureLazyInitExpr expr) && not emitted.isFunc
              && not isConstInlineRecCaf
              && (Set.member ident options.moduleValues || isClassDictValue)
              && not (Set.member identName reuseContext.privateWorkers)
          isMemoizedUncurriedCaf =
            not emitted.isFunc
              && not (Set.member identName reuseContext.privateWorkers)
              && not (isEffectNode expr)
              && Set.isEmpty (freeVariables expr)
              && emitted.retCode /= ""
              && emitted.retCode /= "()"
              && (isMemoizedNormal || (not group.recursive && isNonTrivialCafRhs) || (group.recursive && isPureLazyInitExpr expr))
          bodyCodeFinal =
            if isMemoizedNormal then
              ModuleValues.memoizedBody options.threaded identName emitted.retCode bodyCodeWithLoop
            else bodyCodeWithLoop
          staticSliceComp = case Map.lookup identName reuseContext.constStaticSliceCafs of
            Just cs -> [ { names: [ identName <> "__static_slice" ], code: "#[inline]\nfn " <> identName <> "__static_slice() -> &'static [" <> cs.elemRustTy <> "] {\n    " <> cs.staticLit <> "\n}\n\n" } ]
            Nothing -> []
          allPrivateComps = emitted.privateCompanions <> staticSliceComp
          emittedRoot = emitted { privateCompanions = [] }
        in case emitted.isFunc, Map.lookup identName reuseContext.uncurriedFns of
          false, Just sig ->
            { code: emitUncurriedBinding { emitExpr, threaded: options.threaded, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, rawIdentName, identName, retCode: emitted.retCode, bodyCodeFinal, rawBodyCode: bodyCodeWithLoop, memoizeCaf: isMemoizedUncurriedCaf, expr, sig }
            , privateCompanions: allPrivateComps
            }
          _, _ ->
            { code: renderBindingRust group.recursive isSelfRecursive isConstInlineRecCaf reuseContext globalClassFields rawIdentName identName inferredType expr emittedRoot bodyCodeFinal
            , privateCompanions: allPrivateComps
            }
      emittedList = map emitOne group.bindings
      code = foldMap _.code emittedList
      privateCompanions = Array.concatMap _.privateCompanions emittedList
    in { code, privateCompanions, arities: mergedArities }

emitFuncBinding
  :: EmitExprFn -> Boolean -> Boolean -> Boolean -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext
  -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Boolean
  -> String -> String -> ExprType -> NeutralExpr -> NeutralExpr -> Array ExprType -> EmittedBinding
emitFuncBinding emitExpr threaded isGroupRecursive isMutRec renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields isSelfRecursive rawIdentName identName inferredType expr innerExpr argTypes =
  let
    retType = extractFinalRetType inferredType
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
      let p = sanitizeIdent pName
      in (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) paramPairs
    bound = Map.fromFoldable (map (\(Tuple k v) -> Tuple (if k == "_" then "_" else sanitizeIdent k) v) paramPairs)
    nativeOverride =
      if reuseContext.hasStandardMap then MapIntrinsics.overrideMapBinding rawIdentName deduped
      else if modNameStr == "Data_Map" && Map.member "Data_Map_Internal_Node" mergedArities then MapIntrinsics.overrideDataMapBinding rawIdentName deduped
      else if reuseContext.hasStandardListTypes then ListIntrinsics.overrideListTypesBinding rawIdentName deduped
      else if reuseContext.hasStandardListMod then ListIntrinsics.overrideListBinding rawIdentName deduped
      else if modNameStr == "Data_String_CodePoints" then
        case rawIdentName, deduped, argTypes of
          "fromCodePointArray", [ p0 ], [ t0 ]
            | codegenExprTypeWithValueEnums valueEnums modNameStr true t0 == "crate::UnknownType"
            , codegenExprTypeWithValueEnums valueEnums modNameStr true retType == "purust_core::PursString" ->
                Just ("purust_core::purust_from_code_point_array(&" <> sanitizeIdent p0 <> ")")
          "toCodePointArray", [ p0 ], [ t0 ]
            | codegenExprTypeWithValueEnums valueEnums modNameStr true t0 == "purust_core::PursString"
            , codegenExprTypeWithValueEnums valueEnums modNameStr true retType == "crate::UnknownType" ->
                Just ("purust_core::purust_to_code_point_array(&" <> sanitizeIdent p0 <> ")")
          _, _, _ -> Nothing
      else Nothing
    mbDirectEff = case nativeOverride, extracted of
      Nothing, Just (Tuple _ effBody) -> map (\info -> { info, effBody }) (Map.lookup identName reuseContext.directEffFns)
      _, _ -> Nothing
    mbStrBorrow = if isJust nativeOverride || isJust mbDirectEff || rawIdentName == "main" || Set.member identName reuseContext.privateWorkers
      then Nothing else Map.lookup identName reuseContext.strBorrowFns
    mbLocalPborrow = if isJust nativeOverride || isJust mbDirectEff || isJust mbStrBorrow || rawIdentName == "main" || Set.member identName reuseContext.privateWorkers
      then Nothing else Map.lookup identName reuseContext.localPborrowFns
    mbAdtBorrow = if isJust nativeOverride || isJust mbDirectEff || isJust mbStrBorrow || isJust mbLocalPborrow || rawIdentName == "main"
      then Nothing else Map.lookup identName reuseContext.adtBorrowFns
    mbUnboxedRet = if isJust nativeOverride || isJust mbDirectEff || maybe false (\ab -> ab.rcBorrow && codegenExprTypeWithValueEnums valueEnums modNameStr true retType == ab.adtRepr) mbAdtBorrow || rawIdentName == "main" || Set.member identName reuseContext.privateWorkers || Set.member identName reuseContext.functionIterators
      then Nothing else Map.lookup identName reuseContext.unboxedRetFns
    mbValBorrow = if isJust nativeOverride || isJust mbDirectEff || isJust mbStrBorrow || isJust mbLocalPborrow || isJust mbAdtBorrow || rawIdentName == "main" || Set.member identName reuseContext.privateWorkers || Set.member identName reuseContext.functionIterators
      then Nothing else Map.lookup identName reuseContext.valBorrowFns
    mbMultiBorrow = case mbLocalPborrow of
      Just s -> Just s
      Nothing -> mbValBorrow
    isPubPborrow = isJust mbLocalPborrow
    fnReuseContext0 = case mbStrBorrow, mbAdtBorrow, mbMultiBorrow of
      Just sIdxs, _, _ ->
        let sNames = Set.fromFoldable $ Array.mapMaybe (\i ->
              if Set.member i sIdxs then map sanitizeIdent (Array.index deduped i) else Nothing
            ) (Array.range 0 (Array.length deduped - 1))
        in reuseContext { borrowedStrVars = Set.union reuseContext.borrowedStrVars sNames }
      Nothing, Just ab, _ ->
        case Array.index deduped ab.paramIdx of
          Just pNm | pNm /= "_" ->
            if ab.rcBorrow
              then reuseContext { borrowedRcAdtVars = Set.insert (sanitizeIdent pNm) reuseContext.borrowedRcAdtVars }
              else reuseContext { borrowedAdtVars = Set.insert (sanitizeIdent pNm) reuseContext.borrowedAdtVars }
          _ -> reuseContext
      Nothing, Nothing, Just vIdxs ->
        Array.foldl (\ctx (Tuple i (Tuple pNm ty)) ->
          let pSan = sanitizeIdent pNm
              repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
          in if not (Set.member i vIdxs) || pSan == "_" then ctx
             else if repr == "crate::UnknownType" then ctx { borrowedRefValVars = Set.insert pSan ctx.borrowedRefValVars }
             else if repr == "purust_core::PursString" then ctx { borrowedPursStrVars = Set.insert pSan ctx.borrowedPursStrVars }
             else if String.indexOf (Pattern "std::rc::Rc<") repr == Just 0 && SCU.takeRight 1 repr == ">" then ctx { borrowedRcAdtVars = Set.insert pSan ctx.borrowedRcAdtVars }
             else if String.indexOf (Pattern "purust_core::Func") repr == Just 0 then ctx { borrowedFuncVars = Set.insert pSan ctx.borrowedFuncVars }
             else ctx
        ) reuseContext (Array.mapWithIndex Tuple paramPairs)
      Nothing, Nothing, Nothing -> reuseContext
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
      Just [ i0 ] ->
        maybe Map.empty (\pNm -> Map.singleton (sanitizeIdent pNm) ("__PURUST_ASCII_" <> show i0)) (Array.index deduped i0)
      Just aIdxs -> Map.fromFoldable $ Array.mapMaybe (\i ->
        map (\pNm -> Tuple (sanitizeIdent pNm) ("__purust_ascii_" <> show i)) (Array.index deduped i)
      ) aIdxs
      Nothing -> Map.empty
    fnReuseContext = case mbUnboxedRet of
      Just urk -> fnReuseContext0 { targetUnboxedRet = Just urk, knownAsciiStrVars = Map.union fnAsciiMap fnReuseContext0.knownAsciiStrVars }
      Nothing -> if Map.isEmpty fnAsciiMap then fnReuseContext0 else fnReuseContext0 { knownAsciiStrVars = Map.union fnAsciiMap fnReuseContext0.knownAsciiStrVars }
    borrowedPCode = case mbStrBorrow, mbAdtBorrow, mbMultiBorrow of
      Just sIdxs, _, _ ->
        String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
          let p = sanitizeIdent pName
              tyStr = if Set.member i sIdxs then (if isSelfRecursive then "&'__ps str" else "&str")
                      else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          in (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr) paramPairs
      Nothing, Just ab, _ ->
        String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
          let p = sanitizeIdent pName
              tyStr = if i == ab.paramIdx
                        then if ab.rcBorrow then "&'__pa " <> ab.adtRepr else "&'__pa " <> ab.innerAdt
                        else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          in (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr) paramPairs
      Nothing, Nothing, Just vIdxs ->
        String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
          let p = sanitizeIdent pName
              tyStr = codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          in if Set.member i vIdxs then p <> ": &" <> tyStr
             else (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr) paramPairs
      Nothing, Nothing, Nothing -> pCode
    mbScopedEnv =
      if isJust nativeOverride || isJust mbDirectEff || isJust mbUnboxedRet || isJust mbStrBorrow || isNothing extracted then Nothing
      else do
        seSpec <- Map.lookup identName reuseContext.scopedEnvFns
        envRaw <- Array.index deduped seSpec.envIdx
        let envParam = sanitizeIdent envRaw
        if envParam == "_" || not (maybe true (\ab -> not ab.rcBorrow && ab.paramIdx /= seSpec.envIdx) mbAdtBorrow) then Nothing
        else Just { seSpec, envParam }
    Tuple scopedComp (Tuple bodyCodeRaw topWrappedLoop) = case mbScopedEnv of
      Just { seSpec, envParam } ->
        let mapPrefix = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            seTyStr = scopedEnvRustType mapPrefix seSpec.keyKind seSpec.valKind
            scReuse = fnReuseContext { activeScopedEnv = Just { fnName: identName, envParam, envIdx: seSpec.envIdx, seVar: "__purust_se", keyKind: seSpec.keyKind, valKind: seSpec.valKind, isArena: false } }
            Tuple scRaw scWrapped = emitFunctionBody
              { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext: scReuse, mergedArities, globalClassFields, bound
              , rawIdentName, identName, inferredType, expr, isSelfRecursive, isGroupRecursive, threaded, mbLoop, deduped, argTypes, paramPairs, retType, extracted
              , nativeOverride, mbDirectEffName: Nothing, mbStrBorrow, mbAdtBorrow, mbValBorrow: mbMultiBorrow, mbUnboxedRet, mbFnAscii
              }
            scInner = if isSelfRecursive && not scWrapped then tcoLoopHead identName scRaw <> "\n        break " <> scRaw <> ";\n    }" else scRaw
            scLt = case mbAdtBorrow of
              Just _ -> "<'__se, '__pa>"
              Nothing -> "<'__se>"
            scValDecls = Array.catMaybes $ Array.mapWithIndex (\i (Tuple pName ty) ->
              if i == seSpec.envIdx then Nothing
              else
                let p = sanitizeIdent pName
                    tyStr = case mbAdtBorrow of
                      Just ab | i == ab.paramIdx -> "&'__pa " <> ab.innerAdt
                      _ -> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                in Just ((if p == "_" then "" else "mut ") <> p <> ": " <> tyStr)
            ) paramPairs
            scParams = String.joinWith ", " (Array.snoc scValDecls ("__purust_se: &mut " <> seTyStr))
            retCodeStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
            scFn = "fn " <> identName <> "__scoped" <> scLt <> "(" <> scParams <> ")" <> (if retCodeStr == "" then "" else " -> " <> retCodeStr) <> " {\n    let __purust_se_mark = __purust_se.mark();\n    let __purust_se_res = {\n" <> scInner <> "\n    };\n    __purust_se.truncate(__purust_se_mark);\n    __purust_se_res\n}\n\n"
            nonEnvPass = Array.catMaybes (Array.mapWithIndex (\i p -> if i == seSpec.envIdx then Nothing else Just (sanitizeIdent p)) deduped)
            wrapBody = "    let mut __purust_se_owner = " <> scopedEnvNewExpr mapPrefix seSpec.keyKind seSpec.valKind (envParam <> ".as_ref()") <> ";\n    " <> identName <> "__scoped(" <> String.joinWith ", " (Array.snoc nonEnvPass "&mut __purust_se_owner") <> ")"
        in Tuple scFn (Tuple wrapBody true)
      Nothing -> case Map.lookup identName reuseContext.cowStrTupleFns, mbUnboxedRet, mbStrBorrow of
        Just cs, Just (UnboxedTuple t0 t1), Just sIdxs | isNothing nativeOverride && isNothing mbDirectEff ->
          let cowReuse = fnReuseContext { targetCowStr = true }
              Tuple cowRaw cowWrapped = emitFunctionBody
                { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext: cowReuse, mergedArities, globalClassFields, bound
                , rawIdentName, identName, inferredType, expr, isSelfRecursive, isGroupRecursive, threaded, mbLoop, deduped, argTypes, paramPairs, retType, extracted
                , nativeOverride, mbDirectEffName: Nothing, mbStrBorrow, mbAdtBorrow, mbValBorrow: mbMultiBorrow, mbUnboxedRet, mbFnAscii
                }
              cowInner = if isSelfRecursive && not cowWrapped then tcoLoopHead identName cowRaw <> "\n        break " <> cowRaw <> ";\n    }" else cowRaw
              asciiIdxs = fromMaybe [] mbUnboxedAscii
              cowValDecls = Array.mapWithIndex (\i (Tuple pName ty) ->
                let p = sanitizeIdent pName
                    tyStr = if Set.member i sIdxs then "&'__ps str"
                            else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                in (if p == "_" then "" else "mut ") <> p <> ": " <> tyStr
              ) paramPairs
              asciiDecls = case asciiIdxs of
                [ _ ] -> []
                _ -> map (\i -> "__purust_ascii_" <> show i <> ": bool") asciiIdxs
              cowParams = String.joinWith ", " (cowValDecls <> asciiDecls)
              cowGenerics = case asciiIdxs of
                [ i0 ] -> "<'__ps, const __PURUST_ASCII_" <> show i0 <> ": bool>"
                _ -> "<'__ps>"
              cowTurbofish = case asciiIdxs of
                [ i0 ] -> "::<__PURUST_ASCII_" <> show i0 <> ">"
                _ -> ""
              r0 = if cs.strSlot == 0 then "std::borrow::Cow<'__ps, str>" else codegenExprTypeWithValueEnums valueEnums modNameStr true t0
              r1 = if cs.strSlot == 1 then "std::borrow::Cow<'__ps, str>" else codegenExprTypeWithValueEnums valueEnums modNameStr true t1
              cowFn = "#[inline]\nfn " <> identName <> "__unboxed_cow" <> cowGenerics <> "(" <> cowParams <> ") -> (" <> r0 <> ", " <> r1 <> ") {\n    " <> cowInner <> "\n}\n\n"
              callArgs = case asciiIdxs of
                [ _ ] -> map sanitizeIdent deduped
                _ -> map sanitizeIdent deduped <> map (\i -> "__purust_ascii_" <> show i) asciiIdxs
              cowToPurs v = "match " <> v <> " { std::borrow::Cow::Borrowed(__s) => purust_core::PursString::from_str_slice(__s), std::borrow::Cow::Owned(__s) => purust_core::PursString::from_std_string(__s) }"
              e0 = if cs.strSlot == 0 then cowToPurs "__cw_0" else "__cw_0"
              e1 = if cs.strSlot == 1 then cowToPurs "__cw_1" else "__cw_1"
              wrapBody = "    let (__cw_0, __cw_1) = " <> identName <> "__unboxed_cow" <> cowTurbofish <> "(" <> String.joinWith ", " callArgs <> ");\n    (" <> e0 <> ", " <> e1 <> ")"
          in Tuple cowFn (Tuple wrapBody true)
        _, _, _ ->
          Tuple "" (emitFunctionBody
            { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext, mergedArities, globalClassFields, bound
            , rawIdentName, identName, inferredType, expr, isSelfRecursive, isGroupRecursive, threaded, mbLoop, deduped, argTypes, paramPairs, retType, extracted
            , nativeOverride, mbDirectEffName: map (_.info.effName) mbDirectEff, mbStrBorrow, mbAdtBorrow, mbValBorrow: mbMultiBorrow, mbUnboxedRet, mbFnAscii
            })
    comp = buildBorrowCompanion
      { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext, mergedArities, globalClassFields, bound
      , identName, isSelfRecursive, threaded, mbLoop, deduped, argTypes, paramPairs, pCode, borrowedPCode, retType, extracted
      , mbUnboxedRet, mbStrBorrow, mbAdtBorrow, mbValBorrow: mbMultiBorrow, isPubPborrow, mbUnboxedAscii, mbSborrowAscii
      }
    hoComp = buildHoCompanion
      { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, bound
      , identName, isSelfRecursive, mbLoop, expr, deduped, argTypes, paramPairs, retType, extracted, hasBorrowComp: isJust comp
      }
    roStrMapComp = emitRoStrMapCompanion
      { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, bound, identName, isSelfRecursive
      , hasOverride: isJust nativeOverride, hasDirectEff: isJust mbDirectEff, mbStrBorrow, deduped, paramPairs, retType, extractedBody: map (\(Tuple _ b) -> b) extracted
      }
    spineComp = case extracted of
      Just (Tuple _ spBody) | isNothing nativeOverride && isNothing mbDirectEff ->
        emitSpineCompanions emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields bound identName deduped paramPairs retType spBody
      _ -> ""
    urecComp = case Map.lookup identName reuseContext.unboxedRecStateFns, extracted of
      Just urecSpec, Just (Tuple _ urecBody) | isNothing nativeOverride && isNothing mbDirectEff ->
        let c = emitUnboxedRecStateCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields identName isSelfRecursive paramPairs urecBody urecSpec
        in if c == "" then [] else [ { names: [ urecSpec.urecName ], code: c } ]
      _, _ -> []
    recValComp = case Map.lookup identName reuseContext.tcoRecValFns, extracted of
      Just rvInfo, Just (Tuple _ rvBody) | isNothing nativeOverride && isNothing mbDirectEff ->
        let c = emitTcoRecValCompanion { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext: fnReuseContext, mergedArities, globalClassFields, bound, identName, deduped, argTypes, paramPairs, retType, body: rvBody, rvInfo }
        in if c == "" then [] else [ { names: [ identName <> "__rec_val" ], code: c } ]
      _, _ -> []
    strIntoPubComp = case Map.lookup identName reuseContext.stringIntoFns of
      Just spec | spec.isPublic && isNothing nativeOverride && isNothing mbDirectEff && Array.length paramPairs == spec.arity ->
        case extracted of
          Just (Tuple _ siBody) ->
            emitStringIntoCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields bound identName isSelfRecursive paramPairs siBody
          Nothing ->
            emitStringIntoWrapper valueEnums modNameStr identName spec paramPairs
      _ -> ""
    strIntoComp = case extracted of
      Just (Tuple _ siBody) | isNothing nativeOverride && isNothing mbDirectEff ->
        let cPriv = if map _.isPublic (Map.lookup identName reuseContext.stringIntoFns) == Just true then ""
                    else emitStringIntoCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields bound identName isSelfRecursive paramPairs siBody
            cOpt = emitOptStringIntoCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields bound identName paramPairs siBody
        in (if cPriv == "" then [] else [ { names: [ identName <> "__into" ], code: cPriv } ])
            <> (if cOpt == "" then [] else [ { names: [ identName <> "__opt_into" ], code: cOpt } ])
      _ -> []
    flatRecComp = case Map.lookup identName reuseContext.flatRecFns of
      Just frSpec | isNothing nativeOverride && isNothing mbDirectEff ->
        let frExt = case extracted of
              Just res -> Just res
              Nothing -> extractFlatRecAbs modNameStr mergedArities globalClassFields isSelfRecursive argTypes retType expr
        in case frExt of
          Just (Tuple frRawParams frBody) ->
            let c = emitFlatRecCompanion { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, identName, deduped: dedupArgs frRawParams, argTypes, body: frBody, spec: frSpec }
            in if c == "" then [] else [ { names: [ identName <> "__flatrec" ], code: c } ]
          Nothing -> []
      _ -> []
    slComp = case Map.lookup identName reuseContext.sliceForwardFns, extracted, mbValBorrow of
      Just slParams, Just _, Just _ | isNothing nativeOverride && isNothing mbDirectEff ->
        let slReuse = Array.foldl (\r (Tuple k sp) ->
              case Array.index deduped sp.paramIdx of
                Just pRaw ->
                  let pSan = sanitizeIdent pRaw
                      sv = "__purust_sl_" <> show k
                  in if sp.isNum then r { numArraySliceVars = Map.insert pSan sv r.numArraySliceVars }
                     else r
                       { intArraySliceVars = Map.insert pSan sv r.intArraySliceVars
                       , polyIntSliceVars = Set.insert pSan r.polyIntSliceVars
                       , byteSliceVars = Set.delete pSan r.byteSliceVars
                       , int32SliceVars = Set.delete pSan r.int32SliceVars
                       }
                Nothing -> r
            ) fnReuseContext (Array.mapWithIndex Tuple slParams)
            Tuple slRaw slWrapped = emitFunctionBody
              { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext: slReuse, mergedArities, globalClassFields, bound
              , rawIdentName, identName, inferredType, expr, isSelfRecursive, isGroupRecursive, threaded, mbLoop, deduped, argTypes, paramPairs, retType, extracted
              , nativeOverride: Nothing, mbDirectEffName: Nothing, mbStrBorrow: Nothing, mbAdtBorrow: Nothing, mbValBorrow, mbUnboxedRet, mbFnAscii: Nothing
              }
            slBody = if isSelfRecursive && not slWrapped then "    " <> tcoLoopHead identName slRaw <> "\n        break " <> slRaw <> ";\n    }" else slRaw
            intGens = Array.catMaybes $ Array.mapWithIndex (\k sp ->
              if sp.isNum then Nothing else Just ("PurustSl" <> show k <> ": purust_core::PurustIntSlice")
            ) slParams
            slGenStr = if Array.null intGens then "" else "<" <> String.joinWith ", " intGens <> ">"
            slExtraParams = Array.mapWithIndex (\k sp ->
              "__purust_sl_" <> show k <> ": " <> (if sp.isNum then "&[f64]" else "PurustSl" <> show k)
            ) slParams
            slParamsCode = borrowedPCode <> ", " <> String.joinWith ", " slExtraParams
            slRetCode = case mbUnboxedRet of
              Just urk -> unboxedRetRustType valueEnums modNameStr urk
              Nothing -> codegenExprTypeWithValueEnums valueEnums modNameStr true retType
            slNonRec = not (String.contains (Pattern (identName <> "__sl(")) slBody) && not (String.contains (Pattern (identName <> "(")) slBody)
            slInline = if not isMutRec && slNonRec && String.length slBody <= 25000 then "#[inline]\n" else ""
            c = slInline <> "fn " <> identName <> "__sl" <> slGenStr <> "(" <> slParamsCode <> ")" <> (if slRetCode == "" then "" else " -> " <> slRetCode) <> " {\n" <> slBody <> "\n}\n\n"
        in [ { names: [ identName <> "__sl" ], code: c } ]
      _, _, _ -> []
    privCompList =
      (if hoComp == "" then [] else [ { names: [ identName <> "__ho" ], code: hoComp } ])
      <> (if roStrMapComp == "" then [] else [ { names: [ identName <> "__ro_strmap" ], code: roStrMapComp } ])
      <> (if spineComp == "" then [] else [ { names: [ identName <> "__into_spine", identName <> "__with_spine" ], code: spineComp } ])
      <> urecComp <> recValComp <> strIntoComp <> flatRecComp <> slComp
    effComp = emitEffCompanion
      { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext, mergedArities, globalClassFields, bound, identName, isSelfRecursive, deduped, paramPairs, pCode, mbDirectEff }
    finalParamsCode = case mbDirectEff of
      Just _ -> String.joinWith ", " $ Array.mapWithIndex (\i ty -> "mut __eff_a_" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) argTypes
      Nothing -> pCode
  in
    { paramsCode: finalParamsCode
    , retCode: codegenExprTypeWithValueEnums valueEnums modNameStr true retType
    , bodyCode: bodyCodeRaw
    , isFunc: true
    , alreadyWrappedLoop: topWrappedLoop
    , borrowCompanion: comp
    , hoCompanion: scopedComp <> strIntoPubComp
    , privateCompanions: privCompList
    , effCompanion: effComp
    }

emitValueOrRawAbsBinding
  :: EmitExprFn -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext
  -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Boolean
  -> String -> String -> ExprType -> NeutralExpr -> NeutralExpr -> EmittedBinding
emitValueOrRawAbsBinding emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields isSelfRecursive rawIdentName identName inferredType expr innerExpr =
  case innerExpr of
    NeutralExpr (Abs params body) ->
      let paramsArr = map (\(Tuple mbId _) -> case mbId of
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
          genResult = genAbs emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop mergedArities globalClassFields Map.empty Set.empty deduped inferredType body
      in { paramsCode: pCode, retCode, bodyCode: genResult, isFunc: true, alreadyWrappedLoop: false, borrowCompanion: Nothing, hoCompanion: "", privateCompanions: [], effCompanion: "" }
    _ ->
      let mapValOverride = if reuseContext.hasStandardMap then MapIntrinsics.overrideMapValueBinding globalClassFields rawIdentName else Nothing
          eqCompanionAndBody = case mapValOverride of
            Just _ -> Nothing
            Nothing -> buildEqCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields identName
          bodyCodeFinalVal = case mapValOverride of
            Just mv -> mv
            Nothing -> case eqCompanionAndBody of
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
        , privateCompanions: []
        , effCompanion: ""
        }

renderBindingRust
  :: Boolean -> Boolean -> Boolean -> ReuseContext -> Map.Map String (Array (Tuple String ExprType))
  -> String -> String -> ExprType -> NeutralExpr -> EmittedBinding -> String -> String
renderBindingRust isGroupRec isSelfRecursive isConstInlineRecCaf reuseContext globalClassFields rawIdentName identName inferredType expr { paramsCode, retCode, isFunc, borrowCompanion, hoCompanion, effCompanion } bodyCodeFinal =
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
      && not (String.contains (Pattern (identName <> "__pborrow(")) bodyCodeFinal)
      && not (String.contains (Pattern (identName <> "__vborrow(")) bodyCodeFinal)
    bodySmallForInline = String.length bodyCodeFinal <= 1000
    shouldInline = not reuseContext.devMode && rawIdentName /= "main"
      && (isConstInlineRecCaf || (isFunc && (Set.member identName reuseContext.functionIterators
          || isPureTcoSmall
          || (case Map.lookup identName reuseContext.unboxedRetFns of
                Just (UnboxedRecord _) -> exprSizeWithin 50 expr && bodySmallForInline
                Just UnboxedStrArray -> exprSizeWithin 60 expr && bodySmallForInline
                Just (UnboxedTuple _ _) -> exprSizeWithin 45 expr && bodySmallForInline
                Just (UnboxedEitherTuple _ _ _) -> exprSizeWithin 45 expr && bodySmallForInline
                Just (UnboxedEither _ _) -> exprSizeWithin 45 expr && bodySmallForInline
                Just (UnboxedMaybe _) -> exprSizeWithin 45 expr && bodySmallForInline
                Just (UnboxedAdt _) -> exprSizeWithin 45 expr && bodySmallForInline
                _ -> false)
          || (not isSelfRecursive && not isGroupRec
              && ((exprSizeWithin 28 expr && bodySmallForInline)
                  || (Map.member identName reuseContext.sborrowAsciiFns && exprSizeWithin 35 expr && bodySmallForInline)
                  || (Array.any isDictOrFuncTy fnArgTypes && exprSizeWithin 50 expr && bodySmallForInline))))))
    inlineAttr = if shouldInline then "#[inline]\n" else ""
  in case borrowCompanion of
    Just bc ->
      let wRet = fromMaybe retCode bc.workerRetCode
          sMiddle = case bc.sborrowMiddle of
            Just sm ->
              (if bodySmallForInline then "#[inline]\n" else "") <>
              (if sm.isPub && not (Set.member identName reuseContext.privateWorkers) then "pub fn " else "fn ") <> identName <> sm.suffix <> sm.lifetime <> "(" <> sm.params <> ")" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
              "    " <> sm.body <> "\n" <>
              "}\n\n"
            Nothing -> ""
          xPub = case bc.xunboxedPub of
            Just xp ->
              "#[inline]\npub fn " <> identName <> "__xunboxed(" <> xp.params <> ") -> " <> xp.ret <> " {\n" <>
              "    " <> xp.body <> "\n" <>
              "}\n\n"
            Nothing -> ""
      in
        hoCompanion <>
        (if (bc.suffix == "__sborrow" || bc.suffix == "__sborrow_ascii" || bc.suffix == "__pborrow") && not (Set.member identName reuseContext.privateWorkers) then inlineAttr <> "pub fn " else if bc.suffix == "__vborrow" && not (Set.member identName reuseContext.privateWorkers) then (if not isSelfRecursive && not isGroupRec && bodySmallForInline && exprSizeWithin 90 expr then "#[inline]\n" else "") <> "pub fn " else (if bc.suffix == "__unboxed" || bc.suffix == "__aborrow" || bc.suffix == "__sborrow_ascii" then inlineAttr else if bc.suffix == "__vborrow" && not isSelfRecursive && not isGroupRec && bodySmallForInline && exprSizeWithin 90 expr then "#[inline]\n" else "") <> "fn ") <> identName <> bc.suffix <> bc.lifetime <> "(" <> bc.borrowedParams <> ")" <> (if wRet == "" then "" else " -> " <> wRet) <> " {\n" <>
        bodyCodeFinal <> "\n" <>
        "}\n\n" <>
        sMiddle <>
        xPub <>
        (if bc.wrapperInline then "#[inline]\n" else "") <>
        (if isFunc && Set.member identName reuseContext.privateWorkers then "fn " else "pub fn ") <> identName <> "(" <> paramsCode <> ")" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
        "    " <> bc.wrapperCall <> "\n" <>
        "}\n\n"
    Nothing ->
      effCompanion <>
      hoCompanion <>
      inlineAttr <>
      (if isFunc && Set.member identName reuseContext.privateWorkers then "fn " else "pub fn ") <> identName <> "(" <> paramsCode <> ")" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
      bodyCodeFinal <> "\n" <>
      "}\n\n" <>
      -- Keep the executable entry alias while qualifying imported main values.
      (if rawIdentName == "main" then "pub use " <> identName <> " as main;\n\n" else "")
