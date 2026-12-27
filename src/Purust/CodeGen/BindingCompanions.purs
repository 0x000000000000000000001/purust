-- | Companion function emitters (`__ro_strmap`, `__eff`, ST workers, and `_iref`) for top-level bindings.
module Purust.CodeGen.BindingCompanions
  ( emitRoStrMapCompanion
  , emitEffCompanion
  , emitTcoRecValCompanion
  ) where

import Prelude
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Data.String as String
import Data.Array as Array
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Purust.CodeGen.Types (ArrayPushTarget(..), DirectEffFnInfo, LinearLoopMapKind(..), ReuseContext, EmitExprFn, STArrElemKind(..), UnboxedRetKind(..))
import Purust.Opt.LoopVecOpt (exprCallsCharAt)
import Purust.CodeGen.TypeRepr (stWorkerRetRustType, stWorkerApplyTargetRet, stArrParamRustType, codegenExprTypeWithValueEnums, boxUnbox, sanitizeIdent, unboxedRetRustType)
import Purust.CodeGen.Ir.Core (hasTailSelfCall, exprSizeWithin, inferTypeExpr, tcoLoopHead, unboxRet)
import Purust.CodeGen.Ir.Analysis (varyingLoopParams, expandSmallDirectEffCalls, selectInt32LoopVars, wrapInt32LoopBodies)
import Purust.CodeGen.Loop.TcoRecordParam (analyzeTcoScalarRecordParam)
import Purust.CodeGen.Ir.Simplify (hoistLoopAsciiStrs)
import Purust.CodeGen.Array.Analysis (wrapHoistedLoopArraySlices)
import Purust.CodeGen.Array.STByteSafe (closedCellUsesSTWorkerOn)
import Purust.CodeGen.Array.STWorkerHelpers (wrapSTWorkerLockBlockWithModes)
import Purust.CodeGen.Loop.Analysis (wrapClosedLoopCellWithSelfParams)
import Purust.CodeGen.Effect.Emit (emitSTCountedLoop)
import Purust.Opt.STStringBuilder (emitSTStringBuilderWorkerCompanion)

emitRoStrMapCompanion
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , modNameStr :: String
     , allZeroArity :: Set String
     , reuseContext :: ReuseContext
     , mergedArities :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , identName :: String
     , isSelfRecursive :: Boolean
     , hasOverride :: Boolean
     , hasDirectEff :: Boolean
     , mbStrBorrow :: Maybe (Set Int)
     , deduped :: Array String
     , paramPairs :: Array (Tuple String ExprType)
     , retType :: ExprType
     , extractedBody :: Maybe NeutralExpr
     }
  -> String
emitRoStrMapCompanion { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, bound, identName, isSelfRecursive, hasOverride, hasDirectEff, mbStrBorrow, deduped, paramPairs, retType, extractedBody } =
  case Map.lookup identName reuseContext.roStrMapFns, extractedBody of
    Just ro, Just roBody | not isSelfRecursive && not hasOverride && not hasDirectEff ->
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
          roAsciiPairs = Array.mapMaybe (\i ->
            if Set.member i sIdxSet then map (\p -> Tuple (sanitizeIdent p) ("__purust_ascii_" <> show i)) (Array.index deduped i) else Nothing
          ) (Array.range 0 (Array.length deduped - 1))
          roAsciiDecls = String.joinWith "" (map (\(Tuple p fl) -> "    let " <> fl <> ": bool = " <> p <> ".is_ascii();\n") roAsciiPairs)
          roAsciiMap = Map.fromFoldable roAsciiPairs
          roAsciiHoistPairs = Array.filter (\(Tuple p _) -> exprCallsCharAt modNameStr p roBody) roAsciiPairs
          roCtx = reuseContext
            { borrowedStrVars = Set.union reuseContext.borrowedStrVars roStrNames
            , knownAsciiStrVars = Map.union roAsciiMap reuseContext.knownAsciiStrVars
            , linearLoopMaps = Map.insert roPName { kind: LinearRoStrHashMap, varName: roPName } reuseContext.linearLoopMaps
            }
          roRaw = emitExpr renames valueEnums modNameStr allZeroArity roCtx Nothing mergedArities globalClassFields bound Set.empty false roBody
          roTy = inferTypeExpr modNameStr mergedArities globalClassFields bound roBody
          roBodyCode = boxUnbox renames valueEnums globalClassFields modNameStr retType roTy roRaw
          roRetStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
          foreachComp =
            if Set.member identName reuseContext.roStrMapForeachStrFns then
              let feCtx = roCtx { targetArrayPush = Just (YieldStr "__purust_cb") }
                  feBodyNorm = emitExpr renames valueEnums modNameStr allZeroArity feCtx Nothing mergedArities globalClassFields bound Set.empty false roBody
                  feParams = if roPCode == "" then "mut __purust_cb: __F" else roPCode <> ", mut __purust_cb: __F"
                  canOutlineSlow = not (Array.null roAsciiHoistPairs)
                    && Array.all (\(Tuple pName _) -> sanitizeIdent pName /= "_") paramPairs
              in if canOutlineSlow then
                   let fastCtx = feCtx { knownAsciiStrVars = Array.foldl (\m (Tuple p _) -> Map.insert p "true" m) feCtx.knownAsciiStrVars roAsciiHoistPairs }
                       feBodyFast = emitExpr renames valueEnums modNameStr allZeroArity fastCtx Nothing mergedArities globalClassFields bound Set.empty false roBody
                       cond = String.joinWith " && " (map (\(Tuple _ fl) -> fl) roAsciiHoistPairs)
                       slowAsciiParams = String.joinWith ", " (map (\(Tuple _ fl) -> fl <> ": bool") roAsciiPairs)
                       slowParams = if slowAsciiParams == "" then feParams else feParams <> ", " <> slowAsciiParams
                       paramCallArgs = map (\(Tuple pName _) -> sanitizeIdent pName) paramPairs
                       slowCallArgs = String.joinWith ", " (paramCallArgs <> [ "__purust_cb" ] <> map (\(Tuple _ fl) -> fl) roAsciiPairs)
                   in "#[cold]\n#[inline(never)]\nfn " <> identName <> "__ro_strmap_foreach_str_slow<__F: FnMut(u64, &str)>(" <> slowParams <> ") {\n" <> feBodyNorm <> "\n}\n\n"
                      <> "#[inline(always)]\nfn " <> identName <> "__ro_strmap_foreach_str<__F: FnMut(u64, &str)>(" <> feParams <> ") {\n" <> roAsciiDecls <> "    if " <> cond <> " {\n" <> feBodyFast <> "\n    } else {\n        " <> identName <> "__ro_strmap_foreach_str_slow(" <> slowCallArgs <> ");\n    }\n}\n\n"
                 else
                   "#[inline(always)]\nfn " <> identName <> "__ro_strmap_foreach_str<__F: FnMut(u64, &str)>(" <> feParams <> ") {\n" <> roAsciiDecls <> feBodyNorm <> "\n}\n\n"
            else ""
      in "fn " <> identName <> "__ro_strmap(" <> roPCode <> ")" <> (if roRetStr == "" then "" else " -> " <> roRetStr) <> " {\n" <> roAsciiDecls <> roBodyCode <> "\n}\n\n" <> foreachComp
    _, _ -> ""

emitEffCompanion
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , modNameStr :: String
     , allZeroArity :: Set String
     , reuseContext :: ReuseContext
     , fnReuseContext :: ReuseContext
     , mergedArities :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , identName :: String
     , isSelfRecursive :: Boolean
     , deduped :: Array String
     , paramPairs :: Array (Tuple String ExprType)
     , pCode :: String
     , mbDirectEff :: Maybe { info :: DirectEffFnInfo, effBody :: NeutralExpr }
     }
  -> String
emitEffCompanion { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext, mergedArities, globalClassFields, bound, identName, isSelfRecursive, deduped, paramPairs, pCode, mbDirectEff } =
  case mbDirectEff of
    Just { info: effInfo, effBody: rawEffBody } ->
      let effBody = expandSmallDirectEffCalls modNameStr reuseContext.directEffFns rawEffBody
          effMbLoop = if isSelfRecursive
            then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
            else Nothing
          hasSelfTail = isSelfRecursive && hasTailSelfCall modNameStr effMbLoop effBody
          effInlineAttr = if not isSelfRecursive && exprSizeWithin 45 effBody then "#[inline]\n" else ""
          hasRb = not (Set.isEmpty effInfo.borrowedRefParams)
          rbPCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
            let p = sanitizeIdent pName
            in if Set.member i effInfo.borrowedRefParams then p <> ": &'__rb crate::UnknownType"
               else (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          ) paramPairs
          rbParamNames = Set.fromFoldable $ Array.catMaybes (Array.mapWithIndex (\i p ->
            if Set.member i effInfo.borrowedRefParams then Just (sanitizeIdent p) else Nothing
          ) deduped)
          rbReuse = fnReuseContext { borrowedRefValVars = Set.union rbParamNames fnReuseContext.borrowedRefValVars }
          rbWrapParams = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple _ ty) ->
            "__rb_w_" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          ) paramPairs
          rbWrapCallArgs = String.joinWith ", " $ Array.mapWithIndex (\i _ ->
            if Set.member i effInfo.borrowedRefParams then "&__rb_w_" <> show i else "__rb_w_" <> show i
          ) paramPairs
          sbCompStr = emitSTStringBuilderWorkerCompanion emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext mergedArities globalClassFields bound identName deduped paramPairs rawEffBody
      in sbCompStr <> case Map.lookup identName reuseContext.stWorkerSpecs of
        Just stSpec ->
          let emitStVariant isPub wName stParamsEff =
                let stParamMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) stParamsEff)
                    arrStPfx = if modNameStr == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
                    stLtParts = [ "'__st" ]
                      <> (if isJust stSpec.borrowedAdtParam then [ "'__fa" ] else [])
                      <> (if not (Set.isEmpty stSpec.borrowedRefParams) then [ "'__rb" ] else [])
                    stLtDecl = "<" <> String.joinWith ", " stLtParts <> ">"
                    stPCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
                      let p = sanitizeIdent pName
                      in case Map.lookup i stParamMap of
                        Just sp ->
                          let stTy = if sp.elemKind == STArrByteGuard then arrStPfx <> "PurustSTByteGuard<'__st>" else stArrParamRustType "'__st" sp.elemKind sp.readOnly
                          in "mut __purust_starr_vec_" <> p <> ": " <> stTy
                        Nothing -> case stSpec.borrowedAdtParam of
                          Just ab | i == ab.paramIdx -> "mut " <> p <> ": &'__fa " <> ab.innerAdt
                          _ ->
                            if Set.member i stSpec.borrowedRefParams then p <> ": &'__rb crate::UnknownType"
                            else (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                    ) paramPairs
                    stEntries = Array.mapMaybe (\sp ->
                      map (\pName ->
                        let p = sanitizeIdent pName
                        in Tuple p { vecVar: "__purust_starr_vec_" <> p, elemKind: sp.elemKind, readOnly: sp.readOnly }
                      ) (Array.index deduped sp.paramIdx)
                    ) stParamsEff
                    stBorrowedRefParamNames = Set.fromFoldable $ Array.catMaybes (Array.mapWithIndex (\i p ->
                      if Set.member i stSpec.borrowedRefParams then Just (sanitizeIdent p) else Nothing
                    ) deduped)
                    stReuseBase = stWorkerApplyTargetRet stSpec.retKind (fnReuseContext
                      { intSTArrVars = Map.union (Map.fromFoldable stEntries) fnReuseContext.intSTArrVars
                      , hasLockedOuterSTArr = true
                      , borrowedRefValVars = Set.union stBorrowedRefParamNames fnReuseContext.borrowedRefValVars
                      })
                    stReuse = case stSpec.borrowedAdtParam of
                      Just ab ->
                        let pSan = sanitizeIdent (fromMaybe "" (Array.index deduped ab.paramIdx))
                        in stReuseBase
                          { borrowedAdtVars = Set.insert pSan stReuseBase.borrowedAdtVars
                          , localAdtBorrowLoops = Map.insert identName ab stReuseBase.localAdtBorrowLoops
                          }
                      Nothing -> stReuseBase
                    stMbLoop = effMbLoop
                    stRetRust = stWorkerRetRustType valueEnums modNameStr stSpec.retKind
                    stBodyStr =
                      if hasSelfTail then
                        let effVarying = varyingLoopParams modNameStr identName deduped effBody
                            asciiHoist = hoistLoopAsciiStrs modNameStr stReuse bound effVarying effBody
                            emitCore r =
                              let fallbackLoop =
                                    let raw = emitExpr renames valueEnums modNameStr allZeroArity r stMbLoop mergedArities globalClassFields bound Set.empty true effBody
                                    in tcoLoopHead identName raw <> "\n        break " <> raw <> ";\n    }"
                              in emitSTCountedLoop emitExpr renames valueEnums modNameStr allZeroArity r stMbLoop mergedArities globalClassFields bound Set.empty identName deduped effVarying effBody fallbackLoop
                        in asciiHoist.decls <> wrapHoistedLoopArraySlices valueEnums modNameStr globalClassFields asciiHoist.reuse bound effVarying effBody emitCore
                      else
                        let nonTailLoop = map (\l -> l { tco = false }) stMbLoop
                        in emitExpr renames valueEnums modNameStr allZeroArity stReuse nonTailLoop mergedArities globalClassFields bound Set.empty true effBody
                    stWorkerInline =
                      if effInlineAttr /= "" then effInlineAttr
                      else if exprSizeWithin 260 effBody && not (String.contains (Pattern (wName <> "(")) stBodyStr) then "#[inline]\n"
                      else ""
                in stWorkerInline <> (if isPub then "pub " else "") <> "fn " <> wName <> stLtDecl <> "(" <> stPCode <> ") -> " <> stRetRust <> " {\n    " <> stBodyStr <> "\n}\n\n"
              byteStParams = map (\sp -> if sp.elemKind == STArrInt then sp { elemKind = STArrByte } else sp) stSpec.stParams
              byteWorkerStr = if stSpec.hasByteWorker then emitStVariant true (stSpec.workerName <> "b") byteStParams else ""
              hasByteGuardWorker = not stSpec.hasByteWorker && not isSelfRecursive && exprSizeWithin 260 effBody && case stSpec.stParams of
                [ sp ] -> sp.elemKind == STArrInt && not sp.readOnly
                  && maybe false (\pNm -> not (closedCellUsesSTWorkerOn modNameStr fnReuseContext.stWorkerSpecs pNm [ effBody ])) (Array.index deduped sp.paramIdx)
                _ -> false
              guardStParams = map (\sp -> if sp.elemKind == STArrInt then sp { elemKind = STArrByteGuard } else sp) stSpec.stParams
              guardWorkerStr = if hasByteGuardWorker then emitStVariant false (stSpec.workerName <> "g") guardStParams else ""
              emitFallbackWith r =
                if hasSelfTail then
                  let raw = emitExpr renames valueEnums modNameStr allZeroArity r effMbLoop mergedArities globalClassFields bound Set.empty true effBody
                  in tcoLoopHead identName raw <> "\n        break " <> raw <> ";\n    }"
                else
                  let nonTailLoop = map (\l -> l { tco = false }) effMbLoop
                  in emitExpr renames valueEnums modNameStr allZeroArity r nonTailLoop mergedArities globalClassFields bound Set.empty true effBody
              stIdxSet = Set.fromFoldable (map _.paramIdx stSpec.stParams)
              wrapperParamArgs isRb = Array.mapWithIndex (\i p ->
                let ps = sanitizeIdent p
                in if Set.member i stIdxSet then ps
                   else case stSpec.borrowedAdtParam of
                     Just ab | i == ab.paramIdx -> ps <> ".as_ref()"
                     _ ->
                       if Set.member i stSpec.borrowedRefParams then
                         if isRb && Set.member i effInfo.borrowedRefParams then ps else "&" <> ps
                       else if isRb && Set.member i effInfo.borrowedRefParams then "(*" <> ps <> ").clone()"
                       else ps
              ) deduped
              effCompFns =
                if hasRb then
                  let wrappedRb = wrapSTWorkerLockBlockWithModes fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr stSpec.workerName stSpec.hasByteWorker hasByteGuardWorker stSpec.retKind [] (wrapperParamArgs true) stSpec.stParams (emitFallbackWith rbReuse)
                  in effInlineAttr <> "pub fn " <> effInfo.effName <> "_rb<'__rb>(" <> rbPCode <> ") -> crate::UnknownType {\n    " <> wrappedRb <> "\n}\n\n"
                     <> "#[inline]\npub fn " <> effInfo.effName <> "(" <> rbWrapParams <> ") -> crate::UnknownType {\n    " <> effInfo.effName <> "_rb(" <> rbWrapCallArgs <> ")\n}\n\n"
                else
                  let wrappedEffBody = wrapSTWorkerLockBlockWithModes fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr stSpec.workerName stSpec.hasByteWorker hasByteGuardWorker stSpec.retKind [] (wrapperParamArgs false) stSpec.stParams (emitFallbackWith fnReuseContext)
                  in effInlineAttr <> "pub fn " <> effInfo.effName <> "(" <> pCode <> ") -> crate::UnknownType {\n    " <> wrappedEffBody <> "\n}\n\n"
          in emitStVariant true stSpec.workerName stSpec.stParams <> byteWorkerStr <> guardWorkerStr <> effCompFns
        Nothing ->
          let emitEffBodyWith r =
                if hasSelfTail then
                  let emitLoopBody curReuse _ =
                        let raw = emitExpr renames valueEnums modNameStr allZeroArity curReuse effMbLoop mergedArities globalClassFields bound Set.empty true effBody
                        in tcoLoopHead identName raw <> "\n        break " <> raw <> ";\n    }"
                  in wrapClosedLoopCellWithSelfParams (Just { name: identName, params: map sanitizeIdent deduped }) valueEnums modNameStr r mergedArities globalClassFields bound (Set.fromFoldable (map sanitizeIdent deduped)) effBody emitLoopBody
                else
                  let nonTailLoop = map (\l -> l { tco = false }) effMbLoop
                  in emitExpr renames valueEnums modNameStr allZeroArity r nonTailLoop mergedArities globalClassFields bound Set.empty true effBody
              irefCompStr = case effInfo.intRefParam of
                Just irp | not isSelfRecursive ->
                  case Array.index deduped irp.paramIdx of
                    Just refRaw ->
                      let refSan = sanitizeIdent refRaw
                          irefPCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
                            let p = sanitizeIdent pName
                            in if i == irp.paramIdx then "__purust_iref_p: &mut i64"
                               else (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
                          ) paramPairs
                          irefReuse = fnReuseContext { intRefVars = Map.insert refSan { valVar: "__purust_iref_v", isST: irp.isST, trackWritten: Nothing } fnReuseContext.intRefVars }
                          irefBody = emitExpr renames valueEnums modNameStr allZeroArity irefReuse Nothing mergedArities globalClassFields bound Set.empty true effBody
                      in "#[inline(always)]\nfn " <> effInfo.effName <> "_iref(" <> irefPCode <> ") -> crate::UnknownType {\n    let mut __purust_iref_v: i64 = *__purust_iref_p;\n    let __purust_iref_res = {\n        " <> irefBody <> "\n    };\n    *__purust_iref_p = __purust_iref_v;\n    __purust_iref_res\n}\n\n"
                    Nothing -> ""
                _ -> ""
              effCompFns =
                if hasRb then
                  effInlineAttr <> "pub fn " <> effInfo.effName <> "_rb<'__rb>(" <> rbPCode <> ") -> crate::UnknownType {\n    " <> emitEffBodyWith rbReuse <> "\n}\n\n"
                    <> "#[inline]\npub fn " <> effInfo.effName <> "(" <> rbWrapParams <> ") -> crate::UnknownType {\n    " <> effInfo.effName <> "_rb(" <> rbWrapCallArgs <> ")\n}\n\n"
                else
                  effInlineAttr <> "pub fn " <> effInfo.effName <> "(" <> pCode <> ") -> crate::UnknownType {\n    " <> emitEffBodyWith fnReuseContext <> "\n}\n\n"
          in irefCompStr <> effCompFns
    Nothing -> ""

emitTcoRecValCompanion
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , modNameStr :: String
     , allZeroArity :: Set String
     , reuseContext :: ReuseContext
     , mergedArities :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , identName :: String
     , deduped :: Array String
     , argTypes :: Array ExprType
     , paramPairs :: Array (Tuple String ExprType)
     , retType :: ExprType
     , body :: NeutralExpr
     , rvInfo :: { structName :: Maybe String, recIdx :: Int, arity :: Int, deltaFields :: Maybe (Array (Tuple String ExprType)) }
     }
  -> String
emitTcoRecValCompanion { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, bound, identName, deduped, argTypes, paramPairs, retType, body, rvInfo } =
  let mbRetUk = case rvInfo.deltaFields, rvInfo.structName of
        Just dfs, _ -> Just (UnboxedScalarDelta dfs)
        Nothing, Just sn -> Just (UnboxedClosedRecord sn)
        Nothing, Nothing -> Nothing
  in case mbRetUk of
    Nothing -> ""
    Just retUk ->
      let retRustStr = unboxedRetRustType valueEnums modNameStr retUk
          rvPCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
            let p = sanitizeIdent pName
            in if i == rvInfo.recIdx then (if p == "_" then "_" else p) <> ": &crate::UnknownType"
               else (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) paramPairs
          rvBodyStr = case analyzeTcoScalarRecordParam reuseContext.typedRecordLayouts renames modNameStr reuseContext.knownRecordShapes mergedArities globalClassFields bound identName paramPairs body of
            Just sr | isJust rvInfo.deltaFields || sr.structName == rvInfo.structName ->
              let effDeduped = deduped <> sr.extraParams
                  effParamPairs = paramPairs <> sr.extraParamPairs
                  effBound = Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) bound (sr.readOnlyBound <> sr.extraParamPairs)
                  effArities = Map.insert identName (Func (argTypes <> map (\(Tuple _ ty) -> ty) sr.extraParamPairs) retType) mergedArities
                  effMbLoop = Just { name: identName, params: effDeduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
                  rvReuse = reuseContext
                    { borrowedRefValVars = Set.insert sr.param reuseContext.borrowedRefValVars
                    , targetUnboxedRet = Just retUk
                    , scalarizedRecExitVars = Map.insert sr.param { dirtyVar: sr.dirtyVar, structName: sr.structName, fields: sr.exitFields } reuseContext.scalarizedRecExitVars
                    }
                  i32Names = selectInt32LoopVars modNameStr identName effParamPairs [] sr.body
                  renderWith lCtx = let raw = emitExpr renames valueEnums modNameStr allZeroArity rvReuse lCtx effArities globalClassFields effBound Set.empty false sr.body in tcoLoopHead identName raw <> "\n        break " <> raw <> ";\n    }"
                  loopCode =
                    if Array.null i32Names then renderWith effMbLoop
                    else wrapInt32LoopBodies i32Names (renderWith (Just { name: identName, params: effDeduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.fromFoldable i32Names })) (renderWith effMbLoop)
              in sr.initCodeBorrowed <> loopCode
            _ ->
              let callArgs = Array.mapWithIndex (\i pName ->
                    let p = sanitizeIdent pName
                    in if i == rvInfo.recIdx then "(*" <> p <> ").clone()" else p) deduped
              in unboxRet renames valueEnums globalClassFields modNameStr retUk (identName <> "(" <> String.joinWith ", " callArgs <> ")")
      in "#[inline]\nfn " <> identName <> "__rec_val(" <> rvPCode <> ") -> " <> retRustStr <> " {\n    " <> rvBodyStr <> "\n}\n\n"
