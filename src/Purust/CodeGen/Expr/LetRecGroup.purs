-- | Direct mutual/group LetRec emission (zero-thunk local Rust fn groups).
module Purust.CodeGen.Expr.LetRecGroup
  ( tryEmitDirectGroupLetRec
  , tryEmitDirectLetFn
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Purust.Analysis.RecordLayouts (isStackEligibleRecord)
import Purust.CodeGen.Types (ExprCtx, LoopContext, STWorkerSpec, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (closedRecordStruct, stWorkerRetRustType, stWorkerApplyTargetRet, stArrParamRustType, codegenExprTypeWithValueEnums, boxUnbox, directCallName, exprChildren, exprMentionsVar, extractAllArgTypes, inlineLeadingJoins, localVarName, freeVariables, sanitizeIdent, stripCodegenWrappers, unboxedRetRustType)
import Purust.Opt.MapCowHelpers (isStandardMapReprIn)
import Purust.CodeGen.Ir.Core (alwaysDiverges, clearNestedFnLocals, dedupArgs, exprSizeWithin, hasTailSelfCall, inferTypeExpr, isSTType, shadowReuseVars, tcoLoopHead)
import Purust.CodeGen.Ir.TailJoin (matchTailUnitJoin)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, continuesLoop, evalEffectCode, paramIsInvariantInSelfCalls, selectInt32LoopVars, wrapInt32LoopBodies, varyingLoopParams, isEffectOrSTType, expandSmallDirectEffCalls)
import Purust.CodeGen.Loop.TcoRecordParam (analyzeTcoScalarRecordParam)
import Purust.CodeGen.Ir.Simplify (hoistLoopAsciiStrs, expandLocalFnCaptures, bodyMayThrowWith)
import Purust.CodeGen.Array.Analysis (wrapHoistedLoopArraySlices, isGuaranteedEffectBody, wrapSTWorkerLockBlock, analyzeSTWorkerGroup, executesInEffectBlockWith)
import Purust.CodeGen.Array.IntSliceCaps (allGroupEffCallsDirect, analyzeDirectGroupUnboxedRecRet, groupUsesSliceInClosure, onlyUsedAsIntArraySlice)
import Purust.CodeGen.Expr.LetRecRefine (selectBorrowedCaps)
import Purust.CodeGen.Loop.Analysis (extractLetRecAbs, analyzeClosedLoopCellWithSelf, wrapClosedLoopCellWithSelfParams)
import Purust.CodeGen.Effect.Emit (emitSTCountedLoop)
import Purust.Opt.LinearListFusion (matchRangeWorker)

tryEmitDirectGroupLetRec :: ExprCtx -> Array (Tuple Ident NeutralExpr) -> Maybe LoopContext -> NeutralExpr -> Maybe String
tryEmitDirectGroupLetRec ctx bindsArray newMbLoop body =
  tryEmitDirectGroupLetRecWith true true ctx bindsArray newMbLoop body

tryEmitDirectLetFn :: ExprCtx -> String -> NeutralExpr -> Maybe LoopContext -> NeutralExpr -> Maybe String
tryEmitDirectLetFn ctx name val newMbLoop body =
  if isJust ctx.reuseContext.targetArrayPush || sanitizeIdent name /= name || exprMentionsVar name val then Nothing
  else tryEmitDirectGroupLetRecWith false true ctx [ Tuple (Ident name) val ] newMbLoop body

tryEmitDirectGroupLetRecWith :: Boolean -> Boolean -> ExprCtx -> Array (Tuple Ident NeutralExpr) -> Maybe LoopContext -> NeutralExpr -> Maybe String
tryEmitDirectGroupLetRecWith allowEscaping allowEffect { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bindsArray newMbLoop body =
  if isJust reuseContext.activeArena then Nothing
  else let
      directGroupLetRec =
        let
          parsedItems = traverse (\(Tuple (Ident n) val) ->
            let nSan = sanitizeIdent n
                valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                mbLrInfo = case extractLetRecAbs valTy val of
                  Just lrInfo | Array.length lrInfo.argTypes > 0 -> Just lrInfo
                  _ | not allowEscaping -> case stripCodegenWrappers val of
                    NeutralExpr (UncurriedAbs [] uBody) ->
                      let bTy = inferTypeExpr currentMod aritiesMap globalClassFields bound uBody
                      in Just { params: [], argTypes: [], retType: bTy, body: uBody, isUncurried: true }
                    _ -> Nothing
                  _ -> Nothing
            in case mbLrInfo of
              Just lrInfo ->
                let dedupedParams = dedupArgs lrInfo.params
                    innerExpr = if allowEscaping || allowEffect then inlineLeadingJoins lrInfo.body else lrInfo.body
                    valFvs = freeVariables val
                in Just { nSan, val, valFvs, lrInfo, dedupedParams, innerExpr }
              Nothing -> Nothing
          ) bindsArray
        in case parsedItems of
          Nothing -> Nothing
          Just items ->
            let
              groupNames = map _.nSan items
              groupNamesSet = Set.fromFoldable groupNames
              existingEffArities =
                Map.union
                  (map (\info -> Array.length info.argTypes) reuseContext.directEffFns)
                  (Map.mapMaybe (\info -> if info.isEffect then Just (Array.length info.paramTypes) else Nothing) reuseContext.localDirectFns)
              initEffCands = Array.filter (\it -> isEffectOrSTType it.lrInfo.retType) items
              refineGroupEff depth cands =
                if depth > 6 || Array.null cands then cands
                else
                  let arMap = Map.union (Map.fromFoldable (map (\it -> Tuple it.nSan (Array.length it.lrInfo.argTypes)) cands)) existingEffArities
                      kept = Array.filter (\it -> isGuaranteedEffectBody currentMod arMap it.innerExpr) cands
                  in if Array.length kept == Array.length cands then kept else refineGroupEff (depth + 1) kept
              effItems = refineGroupEff 0 initEffCands
              effNamesSet = Set.fromFoldable (map _.nSan effItems)
              existingSTNames =
                Set.union
                  (Set.fromFoldable (Array.mapMaybe (\(Tuple k v) -> if v.isST then Just k else Nothing) (Map.toUnfoldable reuseContext.directEffFns)))
                  (Set.fromFoldable (Array.mapMaybe (\(Tuple k v) -> if v.isST then Just k else Nothing) (Map.toUnfoldable reuseContext.localDirectFns)))
              initSTNames = Set.fromFoldable (Array.mapMaybe (\it -> if Set.member it.nSan effNamesSet && isSTType it.lrInfo.retType then Just it.nSan else Nothing) items)
              refineGroupST depth stSet =
                if depth > 6 || Set.isEmpty stSet then stSet
                else
                  let allSafe = Set.union stSet existingSTNames
                      kept = Set.fromFoldable (Array.mapMaybe (\it ->
                        if Set.member it.nSan stSet && not (bodyMayThrowWith currentMod allSafe it.innerExpr)
                          then Just it.nSan
                          else Nothing) items)
                  in if kept == stSet then stSet else refineGroupST (depth + 1) kept
              stNamesSet = refineGroupST 0 initSTNames
              rawGroupFvs = Array.foldl (\acc it ->
                Set.union acc (Set.difference it.valFvs (Set.union groupNamesSet (Set.fromFoldable it.dedupedParams)))
              ) Set.empty items
              expandedCaps = expandLocalFnCaptures reuseContext.localDirectFns rawGroupFvs
              groupCaptures = Array.filter (\v -> not (Set.member v groupNamesSet) && not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable expandedCaps)
              groupCapturesSet = Set.fromFoldable groupCaptures
              effCallsDirectOk =
                Set.isEmpty effNamesSet
                  || (allGroupEffCallsDirect currentMod effNamesSet inEffectBlock body
                      && Array.all (\it -> allGroupEffCallsDirect currentMod effNamesSet (Set.member it.nSan effNamesSet) it.innerExpr) items)
              localDirectSliceCompatible isBoxed c =
                Array.all (\it ->
                  Array.all (\(Tuple lNm lInfo) ->
                    not (Set.member lNm it.valFvs) || not (Array.elem c lInfo.captures) || Set.member c (if isBoxed == 1 then lInfo.boxedSliceCaps else if isBoxed == 2 then lInfo.f32SliceCaps else if isBoxed == 3 then lInfo.numSliceCaps else lInfo.intSliceCaps)
                  ) (Map.toUnfoldable reuseContext.localDirectFns :: Array (Tuple String _))
                ) items
              rawSliceCands = Set.fromFoldable (Array.filter (\c ->
                Map.member c reuseContext.intArraySliceVars || Map.member c reuseContext.numArraySliceVars || Map.member c reuseContext.f32ArraySliceVars || Map.member c reuseContext.boxedArraySliceVars
              ) groupCaptures)
              baseBlockedCaptureVars = Set.unions
                [ reuseContext.borrowedAdtVars
                , reuseContext.stackStrVars
                , activeInt32Vars reuseContext mbLoop
                , Map.keys reuseContext.flatMapVars
                , Map.keys reuseContext.linearLoopMaps
                , Map.keys reuseContext.stackListParams
                , Map.keys reuseContext.twoListQueues
                , Map.keys reuseContext.intRefVars
                , Map.keys reuseContext.valRefVars
                , Map.keys reuseContext.intSTArrVars
                , Set.difference reuseContext.sliceOnlyIntVars rawSliceCands
                , Map.keys reuseContext.scalarizedRecExitVars
                , Map.keys reuseContext.directRecPtrVars
                , Map.keys reuseContext.unboxedVars
                , Map.keys reuseContext.hoParamVars
                ]
              groupMap = Map.fromFoldable (map (\it ->
                let isEff = Set.member it.nSan effNamesSet
                    arity = Array.length it.lrInfo.argTypes
                in Tuple it.nSan
                  { arity
                  , isEffect: isEff
                  , isUncurried: it.lrInfo.isUncurried
                  , canEscape: allowEscaping && not isEff && not it.lrInfo.isUncurried && arity > 0 && arity <= maxNativeFunctionArity
                  }
              ) items)
              nameOf' mbId l = case mbId of
                Just (Ident nm) -> sanitizeIdent nm
                Nothing -> "lvl_" <> show (unwrap l)
              combineEsc :: forall a. (a -> Maybe (Set.Set String)) -> Array a -> Maybe (Set.Set String)
              combineEsc f = Array.foldl (\acc x -> case acc, f x of
                Just s1, Just s2 -> Just (Set.union s1 s2)
                _, _ -> Nothing) (Just Set.empty)
              checkGroupUses shadowed node@(NeutralExpr syn') = case syn' of
                Typed _ inner -> checkGroupUses shadowed inner
                Syn.TypeApp inner _ -> checkGroupUses shadowed inner
                EffectDefer inner -> checkGroupUses shadowed inner
                Local mbId l ->
                  let nm = nameOf' mbId l
                  in if Set.member nm shadowed then Just Set.empty
                     else case Map.lookup nm groupMap of
                       Nothing -> Just Set.empty
                       Just g ->
                         if g.canEscape && Set.isEmpty (Set.intersection groupCapturesSet shadowed)
                           then Just (Set.singleton nm)
                           else Nothing
                App fn args ->
                  let argsArr = NonEmptyArray.toArray args
                  in case localVarName fn of
                    Just nm | not (Set.member nm shadowed), Just g <- Map.lookup nm groupMap ->
                      if not (Set.isEmpty (Set.intersection groupCapturesSet shadowed)) then Nothing
                      else if (not g.isUncurried || g.arity == 1) && Array.length argsArr == g.arity then
                        combineEsc (checkGroupUses shadowed) argsArr
                      else if g.canEscape then
                        map (Set.insert nm) (combineEsc (checkGroupUses shadowed) argsArr)
                      else Nothing
                    _ -> case checkGroupUses shadowed fn, combineEsc (checkGroupUses shadowed) argsArr of
                      Just s1, Just s2 -> Just (Set.union s1 s2)
                      _, _ -> Nothing
                UncurriedApp fn args ->
                  case localVarName fn of
                    Just nm | not (Set.member nm shadowed), Just g <- Map.lookup nm groupMap ->
                      if not (Set.isEmpty (Set.intersection groupCapturesSet shadowed)) then Nothing
                      else if (g.isUncurried || g.arity == 1 || allowEscaping) && Array.length args == g.arity then
                        combineEsc (checkGroupUses shadowed) args
                      else if g.canEscape then
                        map (Set.insert nm) (combineEsc (checkGroupUses shadowed) args)
                      else Nothing
                    _ -> case checkGroupUses shadowed fn, combineEsc (checkGroupUses shadowed) args of
                      Just s1, Just s2 -> Just (Set.union s1 s2)
                      _, _ -> Nothing
                Let mbId l v b ->
                  let nm = nameOf' mbId l
                  in case checkGroupUses shadowed v, checkGroupUses (Set.insert nm shadowed) b of
                    Just s1, Just s2 -> Just (Set.union s1 s2)
                    _, _ -> Nothing
                EffectBind mbId l v b ->
                  let nm = nameOf' mbId l
                  in case checkGroupUses shadowed v, checkGroupUses (Set.insert nm shadowed) b of
                    Just s1, Just s2 -> Just (Set.union s1 s2)
                    _, _ -> Nothing
                LetRec _ innerBinds innerBody ->
                  let ibArr = NonEmptyArray.toArray innerBinds
                      ibNames = Set.fromFoldable (map (\(Tuple (Ident bn) _) -> sanitizeIdent bn) ibArr)
                      sh' = Set.union shadowed ibNames
                      checkBind (Tuple _ bVal) =
                        let bTy = inferTypeExpr currentMod aritiesMap globalClassFields bound bVal
                        in case extractLetRecAbs bTy bVal of
                          Just bLr -> checkGroupUses (Set.union sh' (Set.fromFoldable (dedupArgs bLr.params))) bLr.body
                          Nothing -> checkGroupUses sh' bVal
                  in case combineEsc checkBind ibArr, checkGroupUses sh' innerBody of
                    Just s1, Just s2 -> Just (Set.union s1 s2)
                    _, _ -> Nothing
                Abs ps b ->
                  let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) (NonEmptyArray.toArray ps))
                  in checkGroupUses (Set.union shadowed pSet) b
                UncurriedAbs ps b ->
                  let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) ps)
                  in checkGroupUses (Set.union shadowed pSet) b
                UncurriedEffectAbs ps b ->
                  let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) ps)
                  in checkGroupUses (Set.union shadowed pSet) b
                _ -> combineEsc (checkGroupUses shadowed) (exprChildren node)
              itemsEscCheck =
                if not allowEscaping && Array.length items == 1 then Just Set.empty
                else combineEsc (\it -> checkGroupUses (Set.fromFoldable it.dedupedParams) it.innerExpr) items
              mbEscapingNames = case itemsEscCheck, checkGroupUses Set.empty body of
                Just s1, Just s2 -> Just (Set.union s1 s2)
                _, _ -> Nothing
              escapingNames = fromMaybe Set.empty mbEscapingNames
              hasEscaping = not (Set.isEmpty escapingNames)
              groupUsedInClosure =
                not (Set.isEmpty rawSliceCands)
                  && groupUsesSliceInClosure currentMod reuseContext.devMode (executesInEffectBlockWith reuseContext currentMod) aritiesMap globalClassFields allZeroArity (Map.keys reuseContext.localDirectFns) baseBlockedCaptureVars bound groupNamesSet rawSliceCands inEffectBlock (map (\it -> { nSan: it.nSan, isEff: Set.member it.nSan effNamesSet, innerExpr: it.innerExpr }) items) body
              intSliceCapSet =
                if not effCallsDirectOk || groupUsedInClosure || hasEscaping then Set.empty
                else Set.fromFoldable (Array.filter (\c ->
                  Map.member c reuseContext.intArraySliceVars
                    && localDirectSliceCompatible 0 c
                    && Array.all (\it ->
                         Array.elem c (map sanitizeIdent it.dedupedParams)
                           || onlyUsedAsIntArraySlice currentMod c it.innerExpr
                       ) items
                ) groupCaptures)
              numSliceCapSet =
                if not effCallsDirectOk || groupUsedInClosure || hasEscaping then Set.empty
                else Set.fromFoldable (Array.filter (\c ->
                  Map.member c reuseContext.numArraySliceVars
                    && not (Set.member c intSliceCapSet)
                    && localDirectSliceCompatible 3 c
                    && Array.all (\it ->
                         Array.elem c (map sanitizeIdent it.dedupedParams)
                           || onlyUsedAsIntArraySlice currentMod c it.innerExpr
                       ) items
                ) groupCaptures)
              f32SliceCapSet =
                if not effCallsDirectOk || groupUsedInClosure || hasEscaping then Set.empty
                else Set.fromFoldable (Array.filter (\c ->
                  Map.member c reuseContext.f32ArraySliceVars
                    && not (Set.member c intSliceCapSet)
                    && not (Set.member c numSliceCapSet)
                    && localDirectSliceCompatible 2 c
                    && Array.all (\it ->
                         Array.elem c (map sanitizeIdent it.dedupedParams)
                           || onlyUsedAsIntArraySlice currentMod c it.innerExpr
                       ) items
                ) groupCaptures)
              boxedSliceCapSet =
                if not effCallsDirectOk || groupUsedInClosure || hasEscaping then Set.empty
                else Set.fromFoldable (Array.filter (\c ->
                  Map.member c reuseContext.boxedArraySliceVars
                    && not (Set.member c intSliceCapSet)
                    && not (Set.member c numSliceCapSet)
                    && not (Set.member c f32SliceCapSet)
                    && localDirectSliceCompatible 1 c
                    && Array.all (\it ->
                         Array.elem c (map sanitizeIdent it.dedupedParams)
                           || onlyUsedAsIntArraySlice currentMod c it.innerExpr
                       ) items
                ) groupCaptures)
              allSliceCapSet = Set.unions [ intSliceCapSet, numSliceCapSet, f32SliceCapSet, boxedSliceCapSet ]
              blockedCaptureVars = Set.unions [ baseBlockedCaptureVars, Set.difference reuseContext.sliceOnlyIntVars allSliceCapSet, Set.difference (Map.keys reuseContext.numArraySliceVars) numSliceCapSet ]
              capturesOk = Array.all (\c -> not (Set.member c blockedCaptureVars)) groupCaptures
              allDirectOk = capturesOk
                && (allowEffect || Set.isEmpty effNamesSet)
                && (allowEscaping || not hasEscaping)
                && not (Array.any (\nm -> Map.member nm reuseContext.localDirectFns) groupNames)
                && isJust mbEscapingNames
            in if not allDirectOk then Nothing
               else
                 let
                   hasBorrowedStr = Array.any (\c -> Set.member c reuseContext.borrowedStrVars) groupCaptures
                   hasIntSliceCap = not (Set.isEmpty allSliceCapSet)
                   ltParts = (if hasBorrowedStr then [ "'__ps" ] else []) <> (if hasIntSliceCap then [ "'__sl" ] else [])
                   ltDecl = if Array.null ltParts then "" else "<" <> String.joinWith ", " ltParts <> ">"
                   strTyRef = if hasBorrowedStr then "&'__ps str" else "&str"
                   intSliceTyOf c = if Set.member c reuseContext.int32SliceVars then "&'__sl [i32]" else "&'__sl [i64]"
                   intSliceArgName c = "__purust_isl_" <> sanitizeIdent c
                   numSliceArgName c = "__purust_nsl_" <> sanitizeIdent c
                   f32SliceArgName c = "__purust_fsl_" <> sanitizeIdent c
                   boxedSliceArgName c = "__purust_bsl_" <> sanitizeIdent c
                   itemDirectRecParamsMap = Map.fromFoldable (map (\it ->
                     let isEff = Set.member it.nSan effNamesSet
                         isEsc = Set.member it.nSan escapingNames
                         isSelf = Set.member it.nSan it.valFvs
                         pPairs = Array.zip it.dedupedParams it.lrInfo.argTypes
                         recPs =
                           if isEff || isEsc || reuseContext.devMode then Map.empty
                           else Map.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple p ty) ->
                             let pSan = sanitizeIdent p
                             in if pSan == "_" || codegenExprTypeWithValueEnums valueEnums currentMod false ty /= "crate::UnknownType"
                                   || (isSelf && not (paramIsInvariantInSelfCalls currentMod it.nSan i pSan it.innerExpr))
                                then Nothing
                                else case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes ty of
                                  Just rec | rec.structName /= "Record_a" && isStackEligibleRecord reuseContext.typedRecordLayouts rec.structName (Array.fromFoldable rec.fieldSet) ->
                                    Just (Tuple i { structName: rec.structName, fieldSet: rec.fieldSet })
                                  _ -> Nothing
                           ) pPairs
                     in Tuple it.nSan recPs
                   ) items)
                   itemUnboxedMap = Map.fromFoldable (Array.mapMaybe (\it ->
                     if Set.member it.nSan effNamesSet || Set.member it.nSan escapingNames || reuseContext.devMode then Nothing
                     else
                       let isSelf = Set.member it.nSan it.valFvs
                           fromSmallRec =
                             if isSelf then analyzeDirectGroupUnboxedRecRet reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes it.nSan (Array.length it.lrInfo.argTypes) it.lrInfo.retType it.innerExpr
                             else Nothing
                           fromClosedRec =
                             if codegenExprTypeWithValueEnums valueEnums currentMod true it.lrInfo.retType /= "crate::UnknownType" then Nothing
                             else case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes it.lrInfo.retType of
                               Just retRec
                                 | retRec.structName /= "Record_a"
                                 , isStackEligibleRecord reuseContext.typedRecordLayouts retRec.structName (Array.fromFoldable retRec.fieldSet)
                                 , not (Map.isEmpty (fromMaybe Map.empty (Map.lookup it.nSan itemDirectRecParamsMap))) ->
                                     Just (UnboxedClosedRecord retRec.structName)
                               _ -> Nothing
                       in case fromSmallRec of
                         Just uk -> Just (Tuple it.nSan uk)
                         Nothing -> map (Tuple it.nSan) fromClosedRec
                   ) items)
                   itemBorrowInit = map (\it ->
                     let isEff = Set.member it.nSan effNamesSet
                         isEsc = Set.member it.nSan escapingNames
                         isSelf = Set.member it.nSan it.valFvs
                         isRecMember = isSelf || Array.length items >= 2
                         arity = Array.length it.lrInfo.argTypes
                         directRecs = fromMaybe Map.empty (Map.lookup it.nSan itemDirectRecParamsMap)
                         pPairs = Array.zip it.dedupedParams it.lrInfo.argTypes
                         dummyLoop =
                           if isSelf then
                             Just { name: it.nSan, params: it.dedupedParams, view: Nothing, tco: true, impl: Nothing, captures: groupCaptures, int32Vars: Set.empty }
                           else Nothing
                         hasSelfTailIt = isSelf && hasTailSelfCall currentMod dummyLoop it.innerExpr
                         hasNonTailSelfIt = isSelf && goNT false it.innerExpr
                           where
                           goNT inNonTail e = case stripCodegenWrappers e of
                             NeutralExpr (App fn as)
                               | localVarName fn == Just it.nSan && NonEmptyArray.length as == arity ->
                                   inNonTail || Array.any (goNT true) (NonEmptyArray.toArray as)
                             NeutralExpr (UncurriedApp fn as)
                               | localVarName fn == Just it.nSan && Array.length as == arity ->
                                   inNonTail || Array.any (goNT true) as
                             NeutralExpr (Branch pairs def) ->
                               Array.any (\(Pair c b) -> goNT true c || goNT inNonTail b) (NonEmptyArray.toArray pairs) || goNT inNonTail def
                             NeutralExpr (Let mbId lvl v b) ->
                               let lNm = case mbId of
                                     Just (Ident s) -> sanitizeIdent s
                                     Nothing -> "lvl_" <> show (unwrap lvl)
                               in goNT true v || goNT inNonTail b || maybe false (goNT inNonTail) (matchTailUnitJoin lNm v b)
                             NeutralExpr (LetRec _ _ b) -> goNT inNonTail b
                             NeutralExpr (PrimOp (Op2 OpBooleanAnd l r)) -> goNT true l || goNT inNonTail r
                             NeutralExpr (PrimOp (Op2 OpBooleanOr l r)) -> goNT true l || goNT inNonTail r
                             other -> Array.any (goNT true) (exprChildren other)
                     in if isEff || isEsc || reuseContext.devMode || not isRecMember then
                          { it, arity, hasSelfTailIt, hasNonTailSelfIt, refCands: [], rcCands: [] }
                        else
                          let refCands = Array.catMaybes $ Array.mapWithIndex (\i (Tuple p ty) ->
                                let pSan = sanitizeIdent p
                                in if pSan /= "_"
                                      && not (Map.member i directRecs)
                                      && codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
                                      && (not hasSelfTailIt || paramIsInvariantInSelfCalls currentMod it.nSan i pSan it.innerExpr)
                                   then Just { idx: i, pSan }
                                   else Nothing
                              ) pPairs
                              rcCands = Array.catMaybes $ Array.mapWithIndex (\i (Tuple p ty) ->
                                let pSan = sanitizeIdent p
                                    repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                                    inv = not hasSelfTailIt || paramIsInvariantInSelfCalls currentMod it.nSan i pSan it.innerExpr
                                    isStdMap = isStandardMapReprIn aritiesMap currentMod repr
                                in if pSan /= "_"
                                      && not (Map.member i directRecs)
                                      && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
                                      && SCU.takeRight 1 repr == ">"
                                      && (not isStdMap || inv)
                                   then Just { idx: i, pSan, repr, inv, isStdMap }
                                   else Nothing
                              ) pPairs
                          in { it, arity, hasSelfTailIt, hasNonTailSelfIt, refCands, rcCands }
                   ) items
                   fieldDeclaredRepr mbM cId fIdx =
                     let m = case mbM of
                           Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                           Nothing -> currentMod
                         fqn = m <> "_" <> sanitizeIdent (unwrap cId)
                     in case Map.lookup fqn aritiesMap >>= \cTy -> Array.index (extractAllArgTypes cTy) fIdx of
                       Just fTy -> codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                       Nothing -> ""
                   tailSelfRcSafeFor it arity activeMap pIdx targetRepr = goT it.innerExpr
                     where
                     isRcChainRoot a = case stripCodegenWrappers a of
                       NeutralExpr (Local _ _) -> maybe false (\nm -> Map.member nm activeMap) (localVarName a)
                       NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx)) ->
                         let fR = fieldDeclaredRepr mbM cId fIdx
                         in String.indexOf (Pattern "std::rc::Rc<") fR == Just 0 && SCU.takeRight 1 fR == ">" && isRcChainRoot base
                       _ -> false
                     isBorrowableTailRc a = case stripCodegenWrappers a of
                       NeutralExpr (Local _ _) -> maybe false (\nm -> Map.lookup nm activeMap == Just targetRepr) (localVarName a)
                       NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx)) ->
                         fieldDeclaredRepr mbM cId fIdx == targetRepr && isRcChainRoot base
                       _ -> false
                     goT e = case stripCodegenWrappers e of
                       NeutralExpr (App fn as)
                         | localVarName fn == Just it.nSan && NonEmptyArray.length as == arity ->
                             maybe false isBorrowableTailRc (Array.index (NonEmptyArray.toArray as) pIdx)
                       NeutralExpr (UncurriedApp fn as)
                         | localVarName fn == Just it.nSan && Array.length as == arity ->
                             maybe false isBorrowableTailRc (Array.index as pIdx)
                       NeutralExpr (Branch pairs def) ->
                         Array.all (\(Pair _ b) -> goT b) (NonEmptyArray.toArray pairs) && goT def
                       NeutralExpr (Let mbId lvl v b) ->
                         let lNm = nameOf' mbId lvl
                         in (Map.member lNm activeMap || goT b) && maybe true goT (matchTailUnitJoin lNm v b)
                       NeutralExpr (LetRec _ _ b) -> goT b
                       NeutralExpr (PrimOp (Op2 OpBooleanAnd _ r)) -> goT r
                       NeutralExpr (PrimOp (Op2 OpBooleanOr _ r)) -> goT r
                       _ -> true
                   isReadOnlyRefUse curRefByFn pName = goR
                     where
                     isReadOnlyArrCall fn args = case directCallName currentMod fn of
                       Just fqn ->
                         (fqn == "Data_Array_index" || fqn == "Data_Array_indexImpl" || fqn == "Data_Array_length" || fqn == "Data_Array_slice" || fqn == "Data_Array_unsafeIndexImpl" || fqn == "Data_Array_any" || fqn == "Data_Array_all" || fqn == "Data_Array_findIndex" || fqn == "Data_Array_elem")
                           && Array.all (\a -> localVarName a == Just pName || goR a) args
                       Nothing -> false
                     isBorrowCall fn args = case localVarName fn of
                       Just gNm | Just rSet <- Map.lookup gNm curRefByFn ->
                         Array.all (\(Tuple j a) -> (Set.member j rSet && localVarName a == Just pName) || goR a) (Array.mapWithIndex Tuple args)
                       _ -> case directCallName currentMod fn of
                         Just fqn | Just vSet <- Map.lookup fqn reuseContext.valBorrowFns ->
                           Array.all (\(Tuple j a) -> (Set.member j vSet && localVarName a == Just pName) || goR a) (Array.mapWithIndex Tuple args)
                         _ -> isReadOnlyArrCall fn args
                     goR e@(NeutralExpr syn') =
                       if not (Set.member pName (freeVariables e)) then true
                       else case syn' of
                         Typed _ inner -> goR inner
                         Syn.TypeApp inner _ -> goR inner
                         Accessor base (GetProp _) | localVarName base == Just pName -> true
                         PrimOp (Op1 OpArrayLength a) | localVarName a == Just pName -> true
                         PrimOp (Op2 OpArrayIndex a b) | localVarName a == Just pName -> goR b
                         App fn as ->
                           let aArr = NonEmptyArray.toArray as
                           in isBorrowCall fn aArr || (goR fn && Array.all goR aArr)
                         UncurriedApp fn as ->
                           isBorrowCall fn as || (goR fn && Array.all goR as)
                         Local _ _ -> localVarName e /= Just pName
                         Update base _ | localVarName base == Just pName -> false
                         Let mbId lvl v b ->
                           let lNm = nameOf' mbId lvl
                           in goR v && (lNm == pName || goR b)
                         Abs _ _ -> false
                         UncurriedAbs _ _ -> false
                         UncurriedEffectAbs _ _ -> false
                         LetRec _ _ _ -> false
                         _ -> Array.all goR (exprChildren e)
                   isReadOnlyRcUse curRcByFn pName = goC
                     where
                     isReadOnlyMapCall fn args = case directCallName currentMod fn of
                       Just fqn ->
                         (fqn == "Data_Map_Internal_lookup" || fqn == "Data_Map_Internal_member" || fqn == "Data_Map_Internal_size")
                           && Array.all (\a -> localVarName a == Just pName || goC a) args
                       Nothing -> false
                     isBorrowCall fn args = case localVarName fn of
                       Just gNm | Just rMap <- Map.lookup gNm curRcByFn ->
                         Array.all (\(Tuple j a) -> (Map.member j rMap && localVarName a == Just pName) || goC a) (Array.mapWithIndex Tuple args)
                       _ -> case directCallName currentMod fn of
                         Just fqn ->
                           let mbAllowed = case Map.lookup fqn reuseContext.ffiPborrowFns of
                                 Just s -> Just s
                                 Nothing -> map (\ab -> Set.singleton ab.paramIdx) (Map.lookup fqn reuseContext.adtBorrowFns)
                           in case mbAllowed of
                             Just aSet -> Array.all (\(Tuple j a) -> (Set.member j aSet && localVarName a == Just pName) || goC a) (Array.mapWithIndex Tuple args)
                             Nothing -> isReadOnlyMapCall fn args
                         Nothing -> false
                     goC e@(NeutralExpr syn') =
                       if not (Set.member pName (freeVariables e)) then true
                       else case syn' of
                         Typed _ inner -> goC inner
                         Syn.TypeApp inner _ -> goC inner
                         PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                         Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                         App fn as ->
                           let aArr = NonEmptyArray.toArray as
                           in isBorrowCall fn aArr || (goC fn && Array.all goC aArr)
                         UncurriedApp fn as ->
                           isBorrowCall fn as || (goC fn && Array.all goC as)
                         Local _ _ -> localVarName e /= Just pName
                         Let mbId lvl v b ->
                           let lNm = nameOf' mbId lvl
                           in goC v && (lNm == pName || goC b)
                         Abs _ _ -> false
                         UncurriedAbs _ _ -> false
                         UncurriedEffectAbs _ _ -> false
                         LetRec _ _ _ -> false
                         _ -> Array.all goC (exprChildren e)
                   refineGroupBorrows depth curItems =
                     let curRefByFn = Map.fromFoldable (map (\x -> Tuple x.it.nSan (Set.fromFoldable (map _.idx x.refCands))) curItems)
                         curRcByFn = Map.fromFoldable (map (\x -> Tuple x.it.nSan (Map.fromFoldable (map (\c -> Tuple c.idx c.repr) x.rcCands))) curItems)
                         nextItems = map (\x ->
                           let activeMap = Map.fromFoldable (map (\c -> Tuple c.pSan c.repr) x.rcCands)
                               refCands' = Array.filter (\c -> isReadOnlyRefUse curRefByFn c.pSan x.it.innerExpr) x.refCands
                               rcCands' = Array.filter (\c ->
                                 isReadOnlyRcUse curRcByFn c.pSan x.it.innerExpr
                                   && (c.inv
                                       || tailSelfRcSafeFor x.it x.arity activeMap c.idx c.repr
                                       || (x.hasNonTailSelfIt && not c.isStdMap && not (String.contains (Pattern "::List>") c.repr)))
                               ) x.rcCands
                           in x { refCands = refCands', rcCands = rcCands' }
                         ) curItems
                         changed = Array.any (\(Tuple a b) -> Array.length a.refCands /= Array.length b.refCands || Array.length a.rcCands /= Array.length b.rcCands) (Array.zip curItems nextItems)
                     in if depth <= 0 || not changed then nextItems
                        else refineGroupBorrows (depth - 1) nextItems
                   finalBorrowItems = refineGroupBorrows 6 itemBorrowInit
                   itemBorrowInfoMap = Map.fromFoldable (map (\x ->
                     let stableMap = Map.fromFoldable (map (\c -> Tuple c.pSan c.repr) x.rcCands)
                         classified = map (\c ->
                           if c.inv then { idx: c.idx, repr: c.repr, mode: "inv" }
                           else if tailSelfRcSafeFor x.it x.arity stableMap c.idx c.repr then { idx: c.idx, repr: c.repr, mode: "tco" }
                           else { idx: c.idx, repr: c.repr, mode: "tree" }
                         ) x.rcCands
                         needsDisableTco = Array.any (\c -> c.mode == "tree") classified
                         rcParams = Map.fromFoldable (map (\c -> Tuple c.idx c.repr) classified)
                         refParams = Set.fromFoldable (map _.idx x.refCands)
                         tcoVaryingRc =
                           if needsDisableTco then Set.empty
                           else Set.fromFoldable (Array.mapMaybe (\c -> if c.mode == "tco" then Just c.idx else Nothing) classified)
                     in Tuple x.it.nSan { rcParams, refParams, tcoVaryingRc, disableTco: needsDisableTco }
                   ) finalBorrowItems)
                   borrowedStrCapSet = Set.fromFoldable (Array.filter (\c -> Set.member c reuseContext.borrowedStrVars) groupCaptures)
                   grpBor = selectBorrowedCaps valueEnums currentMod reuseContext bound allSliceCapSet groupCaptures (map _.innerExpr items)
                   groupEntries = Map.fromFoldable (map (\it ->
                     let isEff = Set.member it.nSan effNamesSet
                         isST = Set.member it.nSan stNamesSet
                         bInfo = fromMaybe { rcParams: Map.empty, refParams: Set.empty, tcoVaryingRc: Set.empty, disableTco: false } (Map.lookup it.nSan itemBorrowInfoMap)
                     in Tuple it.nSan
                          { fnName: it.nSan <> "_impl", captures: groupCaptures, paramTypes: it.lrInfo.argTypes, retType: if isEff then Any else it.lrInfo.retType, isEffect: isEff, isST: isST
                          , intSliceCaps: intSliceCapSet, numSliceCaps: numSliceCapSet, f32SliceCaps: f32SliceCapSet, boxedSliceCaps: boxedSliceCapSet, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: grpBor.refCaps, borrowedRcCaps: grpBor.rcCaps, borrowedFuncCaps: grpBor.funcCaps
                          , directRecParams: if isEff then Map.empty else fromMaybe Map.empty (Map.lookup it.nSan itemDirectRecParamsMap)
                          , borrowedRcParams: if isEff then Map.empty else bInfo.rcParams
                          , borrowedRefParams: if isEff then Set.empty else bInfo.refParams
                          , unboxedRet: if isEff then Nothing else Map.lookup it.nSan itemUnboxedMap
                          }
                   ) items)
                   groupStItems = Array.mapMaybe (\it ->
                     if Set.member it.nSan effNamesSet then
                       Just
                         { name: it.nSan
                         , workerName: it.nSan <> "_impl__st"
                         , captures: groupCaptures
                         , params: map sanitizeIdent it.dedupedParams
                         , argTypes: it.lrInfo.argTypes
                         , outerBound: bound
                         , body: expandSmallDirectEffCalls currentMod reuseContext.directEffFns it.innerExpr
                         }
                     else Nothing
                   ) items
                   pureLocalCaps = Map.mapMaybe (\lf -> if lf.isEffect then Nothing else Just (Set.fromFoldable lf.captures)) reuseContext.localDirectFns
                   rawGroupStSpecs =
                     if Array.null groupStItems then Map.empty
                     else analyzeSTWorkerGroup valueEnums currentMod aritiesMap globalClassFields reuseContext.directEffFns reuseContext.stWorkerSpecs pureLocalCaps groupStItems
                   stItemBodyMap = Map.fromFoldable (map (\g -> Tuple g.name g.body) groupStItems)
                   capEscapesClosureOrLetRec c = goE
                     where
                     goE e@(NeutralExpr syn') = case syn' of
                       Abs _ _ -> Set.member c (freeVariables e)
                       UncurriedAbs _ _ -> Set.member c (freeVariables e)
                       UncurriedEffectAbs _ _ -> Set.member c (freeVariables e)
                       LetRec _ _ _ -> Set.member c (freeVariables e)
                       _ -> Array.any goE (exprChildren e)
                   groupStSpecs = Map.fromFoldable (map (\(Tuple nm spec) ->
                     let bExpr = fromMaybe (NeutralExpr PrimUndefined) (Map.lookup nm stItemBodyMap)
                         bCaps = Set.fromFoldable (Array.filter (\c ->
                           not (Set.member c reuseContext.borrowedStrVars)
                             && not (Set.member c allSliceCapSet)
                             && not (Map.member c reuseContext.intSTArrVars)
                             && not (Set.member c (activeInt32Vars reuseContext mbLoop))
                             && codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound)) == "crate::UnknownType"
                             && not (capEscapesClosureOrLetRec c bExpr)
                         ) groupCaptures)
                     in Tuple nm (spec { borrowedRefCaps = bCaps })
                   ) (Map.toUnfoldable rawGroupStSpecs :: Array (Tuple String STWorkerSpec)))
                   groupRangeEntries = Map.fromFoldable (Array.mapMaybe (\it ->
                     if Set.member it.nSan effNamesSet then Nothing
                     else map (Tuple it.nSan) (matchRangeWorker currentMod it.nSan it.val)
                   ) items)
                   groupBound = Array.foldl (\b it ->
                     if Set.member it.nSan effNamesSet || it.lrInfo.isUncurried
                       then b
                       else Map.insert it.nSan (Func it.lrInfo.argTypes it.lrInfo.retType) b
                   ) bound items
                   shadowedOuterReuse = shadowReuseVars groupNames reuseContext
                   existingTailCaps = Array.foldl Set.union Set.empty (Array.fromFoldable (Map.values shadowedOuterReuse.tailLocalFnCaps))
                   trueOuterAlive = Set.difference alive existingTailCaps
                   fnOnlyCaps = Set.difference groupCapturesSet trueOuterAlive
                   groupTailCaps =
                     if Set.isEmpty fnOnlyCaps then shadowedOuterReuse.tailLocalFnCaps
                     else Array.foldl (\m it -> Map.insert it.nSan fnOnlyCaps m) shadowedOuterReuse.tailLocalFnCaps items
                   groupReuse = shadowedOuterReuse
                     { localDirectFns = Map.union groupEntries shadowedOuterReuse.localDirectFns
                     , tailLocalFnCaps = groupTailCaps
                     , stWorkerSpecs = Map.union groupStSpecs shadowedOuterReuse.stWorkerSpecs
                     , localRangeFns = Map.union groupRangeEntries shadowedOuterReuse.localRangeFns
                     }
                   capturedArgs = map (\c ->
                     if Set.member c intSliceCapSet then intSliceArgName c <> ": " <> intSliceTyOf c
                     else if Set.member c numSliceCapSet then numSliceArgName c <> ": &'__sl [f64]"
                     else if Set.member c f32SliceCapSet then f32SliceArgName c <> ": &'__sl [f32]"
                     else if Set.member c boxedSliceCapSet then boxedSliceArgName c <> ": &'__sl [crate::UnknownType]"
                     else if Set.member c grpBor.refCaps || Set.member c grpBor.rcCaps || Set.member c grpBor.funcCaps then
                       sanitizeIdent c <> ": &" <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                     else
                       let tyStr = if Set.member c reuseContext.borrowedStrVars then strTyRef
                                   else codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                       in "mut " <> sanitizeIdent c <> ": " <> tyStr
                   ) groupCaptures
                   sliceCapMap = Map.fromFoldable (Array.mapMaybe (\c ->
                     if Set.member c intSliceCapSet then Just (Tuple c (intSliceArgName c)) else Nothing
                   ) groupCaptures)
                   numSliceCapMap = Map.fromFoldable (Array.mapMaybe (\c ->
                     if Set.member c numSliceCapSet then Just (Tuple c (numSliceArgName c)) else Nothing
                   ) groupCaptures)
                   f32SliceCapMap = Map.fromFoldable (Array.mapMaybe (\c ->
                     if Set.member c f32SliceCapSet then Just (Tuple c (f32SliceArgName c)) else Nothing
                   ) groupCaptures)
                   boxedSliceCapMap = Map.fromFoldable (Array.mapMaybe (\c ->
                     if Set.member c boxedSliceCapSet then Just (Tuple c (boxedSliceArgName c)) else Nothing
                   ) groupCaptures)
                   sliceCapI32 = Set.intersection intSliceCapSet reuseContext.int32SliceVars
                   loopBodyAlive = Set.fromFoldable groupCaptures
                   emitFn it =
                     let isEff = Set.member it.nSan effNamesSet
                         itemUnboxed = if isEff then Nothing else Map.lookup it.nSan itemUnboxedMap
                         itemDirectRecs = if isEff then Map.empty else fromMaybe Map.empty (Map.lookup it.nSan itemDirectRecParamsMap)
                         itemBInfo = if isEff then { rcParams: Map.empty, refParams: Set.empty, tcoVaryingRc: Set.empty, disableTco: false }
                                     else fromMaybe { rcParams: Map.empty, refParams: Set.empty, tcoVaryingRc: Set.empty, disableTco: false } (Map.lookup it.nSan itemBorrowInfoMap)
                         fnLtParts = ltParts <> (if Set.isEmpty itemBInfo.tcoVaryingRc then [] else [ "'__lr" ])
                         fnLtDecl = if Array.null fnLtParts then "" else "<" <> String.joinWith ", " fnLtParts <> ">"
                         fnName = it.nSan <> "_impl"
                         paramPairs = Array.zip it.dedupedParams it.lrInfo.argTypes
                         funcArgs = Array.mapWithIndex (\i (Tuple p ty) ->
                           let pSan = sanitizeIdent p
                           in case Map.lookup i itemDirectRecs of
                             Just rp -> pSan <> ": &purust_core::" <> rp.structName
                             Nothing -> case Map.lookup i itemBInfo.rcParams of
                               Just rcRepr ->
                                 if Set.member i itemBInfo.tcoVaryingRc then "mut " <> pSan <> ": &'__lr " <> rcRepr
                                 else if not (Set.isEmpty itemBInfo.tcoVaryingRc) then pSan <> ": &'__lr " <> rcRepr
                                 else pSan <> ": &" <> rcRepr
                               Nothing ->
                                 if Set.member i itemBInfo.refParams then pSan <> ": &crate::UnknownType"
                                 else
                                   let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                                   in (if pSan == "_" then "" else "mut ") <> pSan <> ": " <> tyStr
                         ) paramPairs
                         itemDirectRecPtrs = Map.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple p _) ->
                           let pSan = sanitizeIdent p
                           in map (\rp -> Tuple pSan { structName: rp.structName, fieldSet: rp.fieldSet, ptrVar: pSan, isMut: false, stSlot: Nothing }) (Map.lookup i itemDirectRecs)
                         ) paramPairs
                         itemBorrowedRcNames = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple p _) ->
                           if Map.member i itemBInfo.rcParams then Just (sanitizeIdent p) else Nothing
                         ) paramPairs
                         itemBorrowedRefNames = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple p _) ->
                           if Set.member i itemBInfo.refParams then Just (sanitizeIdent p) else Nothing
                         ) paramPairs
                         allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs)
                         retTyStr = case itemUnboxed of
                           Just uk -> unboxedRetRustType valueEnums currentMod uk
                           Nothing -> if isEff then "crate::UnknownType" else codegenExprTypeWithValueEnums valueEnums currentMod true it.lrInfo.retType
                         innerBound = Array.foldl (\b (Tuple p ty) -> if p == "_" then b else Map.insert (sanitizeIdent p) ty b) groupBound paramPairs
                         shadowedBoxCtx = shadowReuseVars groupNames boxCtx
                         fnReuseBase = shadowReuseVars it.dedupedParams ((clearNestedFnLocals shadowedBoxCtx)
                           { knownAsciiStrVars = Map.empty
                           , intArraySliceVars = sliceCapMap
                           , int32SliceVars = sliceCapI32
                           , numArraySliceVars = numSliceCapMap
                           , f32ArraySliceVars = f32SliceCapMap
                           , sliceOnlyIntVars = allSliceCapSet
                           , boxedArraySliceVars = boxedSliceCapMap
                           , targetUnboxedRet = itemUnboxed
                           , borrowedRefValVars = grpBor.refCaps
                           , borrowedRcAdtVars = grpBor.rcCaps
                           , borrowedFuncVars = grpBor.funcCaps
                           , localDirectFns = groupReuse.localDirectFns
                           , stWorkerSpecs = groupReuse.stWorkerSpecs
                           , localRangeFns = groupReuse.localRangeFns
                           })
                         fnReuse0 = fnReuseBase
                           { directRecPtrVars = itemDirectRecPtrs
                           , borrowedRcAdtVars = Set.union fnReuseBase.borrowedRcAdtVars itemBorrowedRcNames
                           , borrowedRefValVars = Set.union fnReuseBase.borrowedRefValVars itemBorrowedRefNames
                           }
                         isSelfRec = Set.member it.nSan it.valFvs
                         workerLoop =
                           if isSelfRec then
                             Just { name: it.nSan, params: it.dedupedParams, view: Nothing, tco: true, impl: Just { name: fnName, result: if isEff then Any else it.lrInfo.retType, paramTypes: it.lrInfo.argTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: grpBor.refCaps, borrowedRcCaps: grpBor.rcCaps, borrowedFuncCaps: grpBor.funcCaps }, captures: groupCaptures, int32Vars: Set.empty }
                           else Nothing
                         hasSelfTail = isSelfRec && not itemBInfo.disableTco && hasTailSelfCall currentMod workerLoop it.innerExpr
                     in case isEff, Map.lookup it.nSan groupStSpecs of
                       true, Just stSpec ->
                         let expandedEffInner = expandSmallDirectEffCalls currentMod reuseContext.directEffFns it.innerExpr
                             stParamMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) stSpec.stParams)
                             stLtParts = (if hasBorrowedStr then [ "'__ps" ] else [])
                               <> (if hasIntSliceCap then [ "'__sl" ] else [])
                               <> [ "'__st" ]
                               <> (if isJust stSpec.borrowedAdtParam then [ "'__fa" ] else [])
                               <> (if not (Set.isEmpty stSpec.borrowedRefParams) then [ "'__rb" ] else [])
                             stLtDecl = "<" <> String.joinWith ", " stLtParts <> ">"
                             stFuncArgs = Array.mapWithIndex (\i (Tuple p ty) ->
                               let pSan = sanitizeIdent p
                               in case Map.lookup i stParamMap of
                                 Just sp -> "mut __purust_starr_vec_" <> pSan <> ": " <> stArrParamRustType "'__st" sp.elemKind sp.readOnly
                                 Nothing -> case stSpec.borrowedAdtParam of
                                   Just ab | i == ab.paramIdx -> "mut " <> pSan <> ": &'__fa " <> ab.innerAdt
                                   _ ->
                                     if Set.member i stSpec.borrowedRefParams then pSan <> ": &'__rb crate::UnknownType"
                                     else
                                       let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                                       in (if pSan == "_" then "" else "mut ") <> pSan <> ": " <> tyStr
                             ) paramPairs
                             stCapturedArgs = map (\c ->
                               if Set.member c intSliceCapSet then intSliceArgName c <> ": " <> intSliceTyOf c
                               else if Set.member c numSliceCapSet then numSliceArgName c <> ": &'__sl [f64]"
                               else if Set.member c f32SliceCapSet then f32SliceArgName c <> ": &'__sl [f32]"
                               else if Set.member c boxedSliceCapSet then boxedSliceArgName c <> ": &'__sl [crate::UnknownType]"
                               else if Set.member c stSpec.borrowedRefCaps then
                                 sanitizeIdent c <> ": &'__st crate::UnknownType"
                               else
                                 let tyStr = if Set.member c reuseContext.borrowedStrVars then strTyRef
                                             else codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                                 in "mut " <> sanitizeIdent c <> ": " <> tyStr
                             ) groupCaptures
                             stAllArgsCode = String.joinWith ", " (stCapturedArgs <> stFuncArgs)
                             stEntries = Array.mapMaybe (\sp ->
                               map (\pName ->
                                 let p = sanitizeIdent pName
                                 in Tuple p { vecVar: "__purust_starr_vec_" <> p, elemKind: sp.elemKind, readOnly: sp.readOnly }
                               ) (Array.index it.dedupedParams sp.paramIdx)
                             ) stSpec.stParams
                             stBorrowedRefParamNames = Set.fromFoldable $ Array.catMaybes (Array.mapWithIndex (\i p ->
                               if Set.member i stSpec.borrowedRefParams then Just (sanitizeIdent p) else Nothing
                             ) it.dedupedParams)
                             stFnReuseBase = stWorkerApplyTargetRet stSpec.retKind (fnReuse0
                               { intSTArrVars = Map.union (Map.fromFoldable stEntries) fnReuse0.intSTArrVars
                               , borrowedRefValVars = Set.union stSpec.borrowedRefCaps stBorrowedRefParamNames
                               , borrowedRcAdtVars = Set.empty
                               , borrowedFuncVars = Set.empty
                               })
                             stFnReuse = case stSpec.borrowedAdtParam of
                               Just ab ->
                                 let pSan = sanitizeIdent (fromMaybe "" (Array.index it.dedupedParams ab.paramIdx))
                                 in stFnReuseBase
                                   { borrowedAdtVars = Set.insert pSan stFnReuseBase.borrowedAdtVars
                                   , localAdtBorrowLoops = Map.insert it.nSan ab stFnReuseBase.localAdtBorrowLoops
                                   }
                               Nothing -> stFnReuseBase
                             stWorkerLoop = map (\l -> l { impl = Just { name: stSpec.workerName, result: Any, paramTypes: it.lrInfo.argTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: stSpec.borrowedRefCaps, borrowedRcCaps: Set.empty, borrowedFuncCaps: Set.empty } }) workerLoop
                             stRetRust = stWorkerRetRustType valueEnums currentMod stSpec.retKind
                             stBodyCode =
                               if hasSelfTail then
                                 let stScalarRecMb = analyzeTcoScalarRecordParam stFnReuse.typedRecordLayouts renames currentMod stFnReuse.knownRecordShapes aritiesMap globalClassFields innerBound it.nSan paramPairs expandedEffInner
                                     stEffBody = case stScalarRecMb of
                                       Just sr -> sr.body
                                       Nothing -> expandedEffInner
                                     stEffParams = case stScalarRecMb of
                                       Just sr -> it.dedupedParams <> sr.extraParams
                                       Nothing -> it.dedupedParams
                                     stEffParamTypes = case stScalarRecMb of
                                       Just sr -> it.lrInfo.argTypes <> map (\(Tuple _ ty) -> ty) sr.extraParamPairs
                                       Nothing -> it.lrInfo.argTypes
                                     stEffBound = case stScalarRecMb of
                                       Just sr -> Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) innerBound (sr.readOnlyBound <> sr.extraParamPairs)
                                       Nothing -> innerBound
                                     stEffLoop = map (\l -> l { params = stEffParams, impl = Just { name: stSpec.workerName, result: Any, paramTypes: stEffParamTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: stSpec.borrowedRefCaps, borrowedRcCaps: Set.empty, borrowedFuncCaps: Set.empty } }) workerLoop
                                     stEffReuse0 = case stScalarRecMb of
                                       Just sr -> stFnReuse { scalarizedRecExitVars = Map.insert sr.param { dirtyVar: sr.dirtyVar, structName: sr.structName, fields: sr.exitFields } stFnReuse.scalarizedRecExitVars }
                                       Nothing -> stFnReuse
                                     stSrInit = case stScalarRecMb of
                                       Just sr -> sr.initCode
                                       Nothing -> ""
                                     effVarying = varyingLoopParams currentMod it.nSan stEffParams stEffBody
                                     asciiHoist = hoistLoopAsciiStrs currentMod stEffReuse0 stEffBound effVarying stEffBody
                                     emitCore r =
                                       let fallbackLoop =
                                             let raw = emitExpr renames valueEnums currentMod allZeroArity r stEffLoop aritiesMap globalClassFields stEffBound loopBodyAlive true stEffBody
                                             in tcoLoopHead it.nSan raw <> "\n            break " <> raw <> ";\n        }"
                                       in emitSTCountedLoop emitExpr renames valueEnums currentMod allZeroArity r stEffLoop aritiesMap globalClassFields stEffBound loopBodyAlive it.nSan stEffParams effVarying stEffBody fallbackLoop
                                 in stSrInit <> asciiHoist.decls <> wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields asciiHoist.reuse stEffBound effVarying stEffBody emitCore
                               else
                                 let nonTailLoop = map (\l -> l { tco = false }) stWorkerLoop
                                 in emitExpr renames valueEnums currentMod allZeroArity stFnReuse nonTailLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
                             fallbackBodyCode =
                               if hasSelfTail then
                                 let raw = emitExpr renames valueEnums currentMod allZeroArity fnReuse0 workerLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
                                 in tcoLoopHead it.nSan raw <> "\n            break " <> raw <> ";\n        }"
                               else
                                 let nonTailLoop = map (\l -> l { tco = false }) workerLoop
                                 in emitExpr renames valueEnums currentMod allZeroArity fnReuse0 nonTailLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
                             wrapperCapArgs = map (\c ->
                               let cs = sanitizeIdent c
                               in if Set.member c intSliceCapSet then intSliceArgName c
                                  else if Set.member c numSliceCapSet then numSliceArgName c
                                  else if Set.member c f32SliceCapSet then f32SliceArgName c
                                  else if Set.member c boxedSliceCapSet then boxedSliceArgName c
                                  else if Set.member c stSpec.borrowedRefCaps then
                                    if Set.member c grpBor.refCaps then cs else "&" <> cs
                                  else if Set.member c grpBor.refCaps || Set.member c grpBor.funcCaps then "(*" <> cs <> ").clone()"
                                  else if Set.member c grpBor.rcCaps then "std::rc::Rc::clone(" <> cs <> ")"
                                  else cs
                             ) groupCaptures
                             wrapperParamArgs = Array.mapWithIndex (\i p ->
                               let ps = sanitizeIdent p
                               in case stSpec.borrowedAdtParam of
                                 Just ab | i == ab.paramIdx -> ps <> ".as_ref()"
                                 _ -> if Set.member i stSpec.borrowedRefParams then "&" <> ps else ps
                             ) it.dedupedParams
                             wrapperBodyCode = wrapSTWorkerLockBlock reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod stSpec.workerName stSpec.retKind wrapperCapArgs wrapperParamArgs stSpec.stParams fallbackBodyCode
                             stWorkerInline = if exprSizeWithin 220 expandedEffInner && not (String.contains (Pattern (stSpec.workerName <> "(")) stBodyCode) then "#[inline]\n    " else ""
                         in stWorkerInline <> "fn " <> stSpec.workerName <> stLtDecl <> "(" <> stAllArgsCode <> ") -> " <> stRetRust <> " {\n        " <> stBodyCode <> "\n    }\n    "
                            <> "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> crate::UnknownType {\n        " <> wrapperBodyCode <> "\n    }"
                       _, _ ->
                         let fnBodyCode =
                               if isEff then
                                 let expandedEffInner = expandSmallDirectEffCalls currentMod reuseContext.directEffFns it.innerExpr
                                 in if hasSelfTail then
                                      let effVarying = varyingLoopParams currentMod it.nSan it.dedupedParams expandedEffInner
                                          asciiHoist = hoistLoopAsciiStrs currentMod fnReuse0 innerBound effVarying expandedEffInner
                                          paramSet = Set.fromFoldable (map sanitizeIdent it.dedupedParams)
                                          selfSpec = Just { name: it.nSan, params: map sanitizeIdent it.dedupedParams }
                                          hasCell = isJust (analyzeClosedLoopCellWithSelf selfSpec valueEnums currentMod asciiHoist.reuse aritiesMap globalClassFields innerBound paramSet expandedEffInner)
                                          emitEffBody curReuse isFast =
                                            let emitCore r =
                                                  let raw = emitExpr renames valueEnums currentMod allZeroArity r workerLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
                                                  in tcoLoopHead it.nSan raw <> "\n            break " <> raw <> ";\n        }"
                                            in if isFast || not hasCell then
                                                 wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields curReuse innerBound effVarying expandedEffInner emitCore
                                               else emitCore curReuse
                                      in asciiHoist.decls <> wrapClosedLoopCellWithSelfParams selfSpec valueEnums currentMod asciiHoist.reuse aritiesMap globalClassFields innerBound paramSet expandedEffInner emitEffBody
                                    else
                                      let nonTailLoop = map (\l -> l { tco = false }) workerLoop
                                      in emitExpr renames valueEnums currentMod allZeroArity fnReuse0 nonTailLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
                               else
                                 let pureVarying = varyingLoopParams currentMod it.nSan it.dedupedParams it.innerExpr
                                     asciiHoist =
                                       if hasSelfTail then
                                         hoistLoopAsciiStrs currentMod fnReuse0 innerBound pureVarying it.innerExpr
                                       else { decls: "", reuse: fnReuse0 }
                                     renderPureBodyWith curReuse lCtx =
                                       let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse lCtx aritiesMap globalClassFields innerBound loopBodyAlive false it.innerExpr
                                           bTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound it.innerExpr
                                       in if continuesLoop currentMod lCtx it.innerExpr || isJust itemUnboxed then raw
                                          else boxUnbox renames valueEnums globalClassFields currentMod it.lrInfo.retType bTy raw
                                 in if hasSelfTail then
                                      let capPairs = map (\c -> Tuple c (fromMaybe Any (Map.lookup c bound))) groupCaptures
                                          i32Names = selectInt32LoopVars currentMod it.nSan paramPairs capPairs it.innerExpr
                                          i32Set = Set.fromFoldable i32Names
                                          wrapSl = wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields asciiHoist.reuse innerBound pureVarying it.innerExpr
                                          b64 = asciiHoist.decls <> wrapSl (\r -> let raw = renderPureBodyWith r workerLoop in tcoLoopHead it.nSan raw <> "\n            break " <> raw <> ";\n        }")
                                          b32 = if Array.null i32Names then "" else asciiHoist.decls <> wrapSl (\r -> let raw = renderPureBodyWith r (map (\l -> l { int32Vars = i32Set }) workerLoop) in tcoLoopHead it.nSan raw <> "\n            break " <> raw <> ";\n        }")
                                      in wrapInt32LoopBodies i32Names b32 b64
                                    else
                                      let nonTailLoop = map (\l -> l { tco = false }) workerLoop
                                      in renderPureBodyWith asciiHoist.reuse nonTailLoop
                         in (if not isEff && Array.length items == 1 && not (Array.null it.lrInfo.argTypes) && exprSizeWithin (if allowEscaping then 90 else 25) it.innerExpr then "#[inline]\n    " else "") <> "fn " <> fnName <> fnLtDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> fnBodyCode <> "\n    }"
                   fnsCode = String.joinWith "\n    " (map emitFn items)
                   bodyAlive = Set.union alive groupCapturesSet
                   bodyCodeRaw =
                     if inEffectBlock && not (executesInEffectBlockWith groupReuse currentMod body) && not (continuesLoop currentMod newMbLoop body) && not (alwaysDiverges body) then
                       let raw = emitExpr renames valueEnums currentMod allZeroArity groupReuse newMbLoop aritiesMap globalClassFields groupBound bodyAlive false body
                       in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields groupBound body) raw)
                     else
                       emitExpr renames valueEnums currentMod allZeroArity groupReuse newMbLoop aritiesMap globalClassFields groupBound bodyAlive inEffectBlock body
                   outerBoundForBody = if allowEscaping then bound else Array.foldl (\b it -> Map.insert it.nSan (inferTypeExpr currentMod aritiesMap globalClassFields bound it.val) b) bound items
                   outerBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields outerBoundForBody body
                   innerBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields groupBound body
                   bodyCode =
                     if inEffectBlock || continuesLoop currentMod newMbLoop body || isJust reuseContext.targetUnboxedRet then bodyCodeRaw
                     else boxUnbox renames valueEnums globalClassFields currentMod outerBodyTy innerBodyTy bodyCodeRaw
                 in if Array.all (\it -> not (String.contains (Pattern (it.nSan <> "_impl")) bodyCode)) items then Just bodyCode
                    else Just ("{\n    " <> fnsCode <> "\n    " <> bodyCode <> "\n}")
  in directGroupLetRec
