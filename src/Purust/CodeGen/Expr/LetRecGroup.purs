-- | Mutual/group LetRec, inlined Map.mapValues LetRec, and general thunk LetRec emission.
module Purust.CodeGen.Expr.LetRecGroup
  ( tryEmitInlinedMapMapValues
  , emitGeneralLetRec
  , tryEmitDirectGroupLetRec
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (ExprCtx, LoopContext, STWorkerSpec, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (closedRecordStruct, stWorkerRetRustType, stWorkerApplyTargetRet, stArrParamRustType, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, boxUnboxedRet, exprChildren, stripCodegenWrappers, inlineLeadingJoins, localVarName, freeVariables, sanitizeIdent, unboxedRetRustType)
import Purust.CodeGen.Ir.Core (boxedTyForUnboxed, containsIdentifier, dedupArgs, directSelfCallsOnly, exprSizeWithin, hasTailSelfCall, inferTypeExpr, isSTType, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, continuesLoop, selectInt32LoopVars, wrapInt32LoopBodies, varyingLoopParams, isEffectOrSTType, expandSmallDirectEffCalls)
import Purust.CodeGen.Loop.TcoRecordParam (analyzeTcoScalarRecordParam)
import Purust.CodeGen.Ir.Simplify (hoistLoopAsciiStrs, expandLocalFnCaptures, bodyMayThrowWith)
import Purust.CodeGen.Array.Analysis (intViewCandidate, wrapHoistedLoopArraySlices, isGuaranteedEffectBody, wrapSTWorkerLockBlock, analyzeSTWorkerGroup, executesInEffectBlockWith)
import Purust.CodeGen.Array.IntSliceCaps (allGroupEffCallsDirect, analyzeDirectGroupUnboxedRecRet, groupUsesSliceInClosure, onlyUsedAsIntArraySlice)
import Purust.CodeGen.Map.Analysis (emitLinearLoopMapInit, analyzeLinearLoopMap)
import Purust.CodeGen.Map.RoAnalysis (analyzeRoDenseIntMaps)
import Purust.CodeGen.List.Analysis (analyzeStackListParam, analyzeTwoListQueueParam, emitStackListInit, emitStackListPop, emitTwoListQueueInit)
import Purust.CodeGen.Expr.LetRecRefine (isVarCapturedByClosure, selectBorrowedCaps)
import Purust.CodeGen.Loop.Analysis (extractLetRecAbs, analyzeClosedLoopCellWithSelf, wrapClosedLoopCellWithSelfParams)
import Purust.CodeGen.Effect.Emit (emitSTCountedLoop)
import Purust.Opt.MapCowHelpers (extractMapValPayloadTy, hasStandardMapIn, matchInlinedMapMapValuesLetRec)
import Purust.Opt.LinearListFusion (matchRangeWorker)

tryEmitInlinedMapMapValues :: ExprCtx -> Array (Tuple Ident NeutralExpr) -> NeutralExpr -> Maybe String
tryEmitInlinedMapMapValues { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } bindsArray body =
  let
      inlinedMapMapValues =
        if inEffectBlock || not (hasStandardMapIn aritiesMap) then Nothing
        else case matchInlinedMapMapValuesLetRec currentMod bindsArray body of
          Nothing -> Nothing
          Just mm ->
            let
              mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
              mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
              outerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
              extractRecPropTy e = case stripCodegenWrappers e of
                NeutralExpr (Accessor b (GetProp f)) -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound b) of
                  Record (Row fs _) -> map (\(Tuple _ t) -> t) (Array.find (\(Tuple k _) -> k == f) fs)
                  _ -> Nothing
                _ -> Nothing
              findTypedLocal targetVar = go
                where
                go e@(NeutralExpr syn) = case syn of
                  Typed ty inner
                    | localVarName inner == Just targetVar, unwrapType ty /= Any -> Just ty
                    | NeutralExpr (Update base _) <- stripCodegenWrappers inner
                    , localVarName base == Just targetVar
                    , isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes ty) -> Just ty
                  _ -> Array.findMap go (exprChildren e)
              returnsPlaceholder targetVar = go
                where
                go e = case stripCodegenWrappers e of
                  NeutralExpr (Local _ _) -> localVarName e == Just targetVar
                  NeutralExpr (Branch pairs def) ->
                    Array.any (\(Pair _ b) -> go b) (NonEmptyArray.toArray pairs) || go def
                  NeutralExpr (Let _ _ _ b) -> go b
                  _ -> false
              valPayloadTy = case extractMapValPayloadTy (inferTypeExpr currentMod aritiesMap globalClassFields bound mm.mapArg) of
                Just t | unwrapType t /= Any -> Just t
                _ -> case localVarName mm.mapArg >>= \nm -> Map.lookup nm reuseContext.knownValPayloadTys >>= extractMapValPayloadTy of
                  Just t | unwrapType t /= Any -> Just t
                  _ -> case extractRecPropTy mm.mapArg >>= extractMapValPayloadTy of
                    Just t | unwrapType t /= Any -> Just t
                    _ -> case findTypedLocal mm.valPlaceholder mm.valBody of
                      Just t -> Just t
                      Nothing ->
                        if returnsPlaceholder mm.valPlaceholder mm.valBody then
                          case extractMapValPayloadTy outerTy of
                            Just t | unwrapType t /= Any -> Just t
                            _ -> Nothing
                        else Nothing
              valClosedRecTy = valPayloadTy >>= \t ->
                if isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes t) then Just t else Nothing
              vBound = Map.insert mm.valPlaceholder (fromMaybe Any valClosedRecTy) bound
              vReuse = case valPayloadTy of
                Just pTy | isNothing valClosedRecTy ->
                  boxCtx { knownValPayloadTys = Map.insert mm.valPlaceholder pTy boxCtx.knownValPayloadTys }
                _ -> boxCtx
              closFvs = Set.delete mm.valPlaceholder (freeVariables mm.valBody)
              mapAlive = Set.union alive closFvs
              mapRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound mapAlive false mm.mapArg
              mapCode = boxUnbox renames valueEnums globalClassFields currentMod mapTy (inferTypeExpr currentMod aritiesMap globalClassFields bound mm.mapArg) mapRaw
              vAlive = Set.delete mm.valPlaceholder (Set.union alive closFvs)
              vRaw = emitExpr renames valueEnums currentMod allZeroArity vReuse Nothing aritiesMap globalClassFields vBound vAlive false mm.valBody
              vCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields vBound mm.valBody) vRaw
              callCode = mapPrefix <> "__purust_map_map_values(" <> mapCode <> ", |mut " <> mm.valPlaceholder <> ": crate::UnknownType| -> crate::UnknownType { " <> vCode <> " })"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod outerTy mapTy callCode)
  in inlinedMapMapValues

emitGeneralLetRec :: ExprCtx -> Array (Tuple Ident NeutralExpr) -> Maybe LoopContext -> NeutralExpr -> String
emitGeneralLetRec { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bindsArray newMbLoop body =
  let
          declCode = String.joinWith "\n    " (map (\(Tuple (Ident n) _) ->
              "let mut " <> sanitizeIdent n <> " = purust_core::Value::Thunk(perceus_ptr::PerceusPtr::new(crate::Thunk { ..Default::default() }));"
            ) bindsArray)
          
          evalCode = String.joinWith "\n    " (Array.mapWithIndex (\i (Tuple (Ident n) val) -> 
          let clonesCode = String.joinWith "\n        " (map (\(Tuple (Ident cn) _) -> 
                  "let mut " <> sanitizeIdent cn <> " = " <> sanitizeIdent cn <> ".clone();"
                ) bindsArray)
              subsequentVals = Array.drop (i + 1) bindsArray
              varsSubsequent = Array.foldl (\acc (Tuple _ v) -> Set.union acc (freeVariables v)) Set.empty subsequentVals
              bindsVarsForAlive = Array.foldl (\acc (Tuple (Ident bn) _) -> Set.insert (sanitizeIdent bn) acc) Set.empty bindsArray
              aliveForVal = Set.union alive (Set.union bindsVarsForAlive (Set.union (freeVariables body) varsSubsequent))
              
              valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              lrAbs = extractLetRecAbs valTy val
              isSelfRecursive = Set.member (sanitizeIdent n) (freeVariables val)
              isTCO = isSelfRecursive && isJust lrAbs
                
          in if isTCO then
               let lrInfo = case lrAbs of
                     Just info -> info
                     Nothing -> { params: [], argTypes: [], retType: Any, body: val, isUncurried: false }
                   allArgTypes = lrInfo.argTypes
                   retType = lrInfo.retType
                   paramsArr = lrInfo.params
                   dedupedParams = dedupArgs paramsArr
                   innerExprRaw = lrInfo.body
                   innerExpr = inlineLeadingJoins innerExprRaw
                     
                   -- Saturated recursive calls use the loop/direct worker.
                   -- A singleton worker can also rebuild its first-class self
                   -- reference from its ordinary captures at each entry. Both
                   -- avoid thunk -> closure -> thunk cycles retaining the env.
                   needsSelfValue = not (directSelfCallsOnly (sanitizeIdent n) (Array.length allArgTypes) innerExpr)
                   rebuildSelf = needsSelfValue && Array.length bindsArray == 1
                     && Array.length allArgTypes <= maxNativeFunctionArity
                   omittedCaptures = Set.fromFoldable (dedupedParams <>
                     if not needsSelfValue || rebuildSelf
                       then [sanitizeIdent n] else [])
                   capturedSet = expandLocalFnCaptures reuseContext.localDirectFns (Set.difference (freeVariables val) omittedCaptures)
                   capturedArr = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable capturedSet)
                   
                   -- A captured array read by index: the loop is also generated
                   -- over borrowed slices of that buffer (unboxed `&[i64]` when
                   -- all reads expect Int, plus boxed `&[Value]`).
                   viewCandidate = intViewCandidate valueEnums currentMod aritiesMap globalClassFields bound capturedArr innerExpr
                   int32ViewContext = viewCandidate >>= \vc -> if vc.emitIntView then Just { source: vc.source, arg: "__purust_view", boxed: false, int32: true, elemVar: Nothing } else Nothing
                   intViewContext = viewCandidate >>= \vc -> if vc.emitIntView then Just { source: vc.source, arg: "__purust_view", boxed: false, int32: false, elemVar: Nothing } else Nothing
                   boxedViewContext = map (\vc -> { source: vc.source, arg: "__purust_view", boxed: true, int32: false, elemVar: Nothing }) viewCandidate

                   -- Inner function definition
                   fnName = sanitizeIdent n <> "_impl"
                   genBor = selectBorrowedCaps valueEnums currentMod reuseContext bound (Set.fromFoldable (Array.fromFoldable (map _.source viewCandidate) <> map _.paramName roDenseMaps)) capturedArr [ innerExpr ]
                   isGenBor c = Set.member c genBor.refCaps || Set.member c genBor.rcCaps
                   isBorrowedUnboxedCap = case _ of
                     UnboxedMaybeRef -> true
                     UnboxedMaybeStrRef -> true
                     UnboxedMaybeAdtRef _ -> true
                     UnboxedScalarDelta _ -> true
                     _ -> false
                   capTyOf c = case Map.lookup c reuseContext.unboxedVars of
                     Just uk | not (isBorrowedUnboxedCap uk) -> unboxedRetRustType valueEnums currentMod uk
                     _ -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                   capturedArgs = map (\c -> let t = capTyOf c in if isGenBor c then sanitizeIdent c <> ": &" <> t else "mut " <> sanitizeIdent c <> ": " <> t) capturedArr
                   paramPairs = Array.zip dedupedParams allArgTypes
                   funcArgs = map (\(Tuple p ty) -> "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs
                   allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs)
                   mkGenLoop vw = Just { name: sanitizeIdent n, params: dedupedParams, view: vw, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes, borrowedStrCaps: Set.empty, borrowedRefCaps: genBor.refCaps, borrowedRcCaps: genBor.rcCaps }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                   workerLoop = mkGenLoop Nothing
                   view32Loop = mkGenLoop int32ViewContext
                   viewLoop = mkGenLoop intViewContext
                   bviewLoop = mkGenLoop boxedViewContext
                   innerBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound paramPairs
                   capPairs = map (\c -> Tuple c (fromMaybe Any (Map.lookup c bound))) capturedArr
                   linearMapParam =
                     if isJust viewCandidate then Nothing
                     else analyzeLinearLoopMap valueEnums currentMod reuseContext.localOrdKinds aritiesMap globalClassFields bound innerBound [] (sanitizeIdent n) paramPairs innerExpr
                   roDenseMaps =
                     if isJust viewCandidate || needsSelfValue then []
                     else
                       let roCapPairs = Array.filter (\(Tuple c _) -> let cs = sanitizeIdent c in not (Map.member cs reuseContext.linearLoopMaps) && not (Map.member cs reuseContext.flatMapVars)) capPairs
                       in analyzeRoDenseIntMaps valueEnums currentMod reuseContext.localOrdKinds reuseContext.roStrMapFns aritiesMap (sanitizeIdent n) roCapPairs innerExpr
                   stackListParam =
                     if isJust viewCandidate || Map.isEmpty reuseContext.localStackAdts then Nothing
                     else analyzeStackListParam valueEnums currentMod reuseContext.localStackAdts aritiesMap globalClassFields innerBound (sanitizeIdent n) paramPairs innerExpr
                   twoListQueueParam =
                     if isJust viewCandidate || isJust stackListParam || not (Map.member "Data_List_Types_Cons" aritiesMap) then Nothing
                     else analyzeTwoListQueueParam valueEnums currentMod reuseContext.localCtorHelpers aritiesMap globalClassFields innerBound (sanitizeIdent n) paramPairs innerExpr
                   useLazySelf = rebuildSelf && not (isVarCapturedByClosure (sanitizeIdent n) innerExpr)
                   mkSelfFn = "__purust_mk_self_" <> sanitizeIdent n
                   capRefArgs = String.joinWith ", " (map (\c -> if isGenBor c then sanitizeIdent c else "&" <> sanitizeIdent c) capturedArr)
                   capRefDecls = String.joinWith ", " (map (\c -> sanitizeIdent c <> ": &" <> capTyOf c) capturedArr)
                   genWorkerReuse =
                     let baseGenCtx = boxCtx { knownAsciiStrVars = Map.empty, unboxedVars = Map.filter (not <<< isBorrowedUnboxedCap) boxCtx.unboxedVars, borrowedStrVars = Set.empty, borrowedRefValVars = genBor.refCaps, borrowedRcAdtVars = genBor.rcCaps, linearLoopMaps = Map.empty, intArraySliceVars = Map.empty, int32SliceVars = Set.empty, boxedArraySliceVars = Map.empty, sliceOnlyIntVars = Set.empty, unwrappedUncurriedVars = Map.empty, lazySelfVars = if useLazySelf then Map.singleton (sanitizeIdent n) (mkSelfFn <> "(" <> capRefArgs <> ")") else Map.empty }
                         r1 = case linearMapParam of
                           Just lm -> baseGenCtx { linearLoopMaps = Map.insert lm.paramName { kind: lm.kind, varName: lm.varName } baseGenCtx.linearLoopMaps }
                           Nothing -> baseGenCtx
                         r2 = Array.foldl (\r rm -> r { linearLoopMaps = Map.insert rm.paramName { kind: rm.kind, varName: rm.varName } r.linearLoopMaps }) r1 roDenseMaps
                         r3 = case stackListParam of
                           Just sl -> r2 { stackListParams = Map.insert sl.paramName sl r2.stackListParams }
                           Nothing -> r2
                     in case twoListQueueParam of
                       Just ql -> r3 { twoListQueues = Map.insert ql.paramName ql r3.twoListQueues }
                       Nothing -> r3
                   linearMapInitCode =
                     fromMaybe "" (map (emitLinearLoopMapInit currentMod) linearMapParam)
                     <> String.joinWith "" (map (emitLinearLoopMapInit currentMod) roDenseMaps)
                     <> fromMaybe "" (map (emitStackListInit currentMod false) stackListParam)
                     <> fromMaybe "" (map (emitTwoListQueueInit renames reuseContext.knownRecordShapes currentMod) twoListQueueParam)
                   stackListPopCode = fromMaybe "" (map (emitStackListPop currentMod) stackListParam)
                   i32Names = if hasTailSelfCall currentMod workerLoop innerExpr then selectInt32LoopVars currentMod (sanitizeIdent n) paramPairs (if useLazySelf then [] else capPairs) innerExpr else []
                   i32Set = Set.fromFoldable i32Names
                   loopBodyAlive = Set.fromFoldable (capturedArr <> if rebuildSelf then [sanitizeIdent n] else [])
                   renderLoopBody loopCtx =
                     let raw = emitExpr renames valueEnums currentMod allZeroArity genWorkerReuse loopCtx aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
                         bTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr
                     in if continuesLoop currentMod loopCtx innerExpr then raw
                        else boxUnbox renames valueEnums globalClassFields currentMod retType bTy raw
                   boxedBody = renderLoopBody workerLoop
                   boxedBodyI32 = if Array.null i32Names then "" else renderLoopBody (map (\l -> l { int32Vars = i32Set }) workerLoop)
                   
                   retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true retType
                   boxedView32BodyMb = case int32ViewContext of
                     Just _ -> Just (Tuple (renderLoopBody view32Loop) (if Array.null i32Names then "" else renderLoopBody (map (\l -> l { int32Vars = i32Set }) view32Loop)))
                     Nothing -> Nothing
                   boxedViewBodyMb = case intViewContext of
                     Just _ -> Just (Tuple (renderLoopBody viewLoop) (if Array.null i32Names then "" else renderLoopBody (map (\l -> l { int32Vars = i32Set }) viewLoop)))
                     Nothing -> Nothing
                   boxedBViewBodyMb = case boxedViewContext of
                     Just _ -> Just (Tuple (renderLoopBody bviewLoop) (if Array.null i32Names then "" else renderLoopBody (map (\l -> l { int32Vars = i32Set }) bviewLoop)))
                     Nothing -> Nothing
                   allEmittedBodies = boxedBody <> boxedBodyI32 <> fromMaybe "" (map (\(Tuple a b) -> a <> b) boxedView32BodyMb) <> fromMaybe "" (map (\(Tuple a b) -> a <> b) boxedViewBodyMb) <> fromMaybe "" (map (\(Tuple a b) -> a <> b) boxedBViewBodyMb)
                   innerCapturedClones = String.joinWith "\n        " (map (\c -> "let mut " <> sanitizeIdent c <> " = " <> (if useLazySelf then "(*" <> sanitizeIdent c <> ").clone();" else sanitizeIdent c <> ".clone();")) capturedArr)
                   selfBindingCode = if useLazySelf then
                     if containsIdentifier mkSelfFn allEmittedBodies then "#[cold]\n        #[inline(never)]\n        fn " <> mkSelfFn <> "(" <> capRefDecls <> ") -> crate::UnknownType {\n            " <> innerCapturedClones <> "\n            " <> finalBridgeCode <> "\n        }\n        " else ""
                     else if rebuildSelf && containsIdentifier (sanitizeIdent n) allEmittedBodies then
                     "let mut " <> sanitizeIdent n <> " = {\n        " <> innerCapturedClones <> "\n        " <> finalBridgeCode <> "\n    };\n        "
                     else ""
                   wrapBridgeLoop bodyI32 bodyI64 =
                     wrapInt32LoopBodies i32Names
                       (if Array.null i32Names then "" else "loop {\n            " <> stackListPopCode <> "break " <> bodyI32 <> ";\n        }")
                       ("loop {\n            " <> stackListPopCode <> "break " <> bodyI64 <> ";\n        }")
                   fnCode = "fn " <> fnName <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> linearMapInitCode <> wrapBridgeLoop boxedBodyI32 boxedBody <> "\n    }"
                   viewFnCode =
                     (case boxedView32BodyMb of
                       Just (Tuple boxedViewBody boxedViewBodyI32) ->
                         "fn " <> fnName <> "_view32(__purust_view: &[i32], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> wrapBridgeLoop boxedViewBodyI32 boxedViewBody <> "\n    }\n        "
                       Nothing -> "")
                     <> (case boxedViewBodyMb of
                       Just (Tuple boxedViewBody boxedViewBodyI32) ->
                         "fn " <> fnName <> "_view(__purust_view: &[i64], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> wrapBridgeLoop boxedViewBodyI32 boxedViewBody <> "\n    }\n        "
                       Nothing -> "")
                     <> (case boxedBViewBodyMb of
                       Just (Tuple boxedBViewBody boxedBViewBodyI32) ->
                         "fn " <> fnName <> "_bview(__purust_view: &[purust_core::Value], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> wrapBridgeLoop boxedBViewBodyI32 boxedBViewBody <> "\n    }"
                       Nothing -> "")
                   
                   -- Bridge closure
                   arity = Array.length paramPairs
                   innerArgs = String.joinWith ", " (map (\c -> if isGenBor c then "&" <> sanitizeIdent c else sanitizeIdent c) capturedArr <> map sanitizeIdent dedupedParams)
                   innerCallGeneric = fnName <> "(" <> innerArgs <> ")"
                   innerCall = case viewCandidate of
                     Just vc | vc.emitIntView ->
                       "if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".int32_array_now() { " <> fnName <> "_view32(__purust_items.as_slice(), " <> innerArgs <> ") } else if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".int_array_now() { " <> fnName <> "_view(__purust_items.as_slice(), " <> innerArgs <> ") } else if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> innerArgs <> ") } else { " <> innerCallGeneric <> " }"
                     Just vc ->
                       "if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> innerArgs <> ") } else { " <> innerCallGeneric <> " }"
                     Nothing -> innerCallGeneric
                   bridgeCode = if arity > 0 && arity <= maxNativeFunctionArity then
                       let
                           argsDecl = String.joinWith ", " (map (\(Tuple p ty) -> "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs)
                           clones = String.joinWith "\n        " (map (\c -> "let mut " <> sanitizeIdent c <> " = " <> sanitizeIdent c <> ".clone();") capturedArr)
                       in if Array.length capturedArr == 0 then
                            "purust_core::Func" <> show arity <> "::Static(|" <> argsDecl <> "| -> " <> codegenExprTypeWithValueEnums valueEnums currentMod true retType <> " {\n        " <> innerCall <> "\n    } as fn(" <> String.joinWith ", " (map (\(Tuple _ ty) -> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs) <> ") -> " <> codegenExprTypeWithValueEnums valueEnums currentMod true retType <> ")"
                          else
                            "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsDecl <> "| -> " <> codegenExprTypeWithValueEnums valueEnums currentMod true retType <> " {\n        " <> clones <> "\n        " <> innerCall <> "\n    }))"
                     else if arity > maxNativeFunctionArity then
                       let
                           boxedInnerCall = boxUnbox renames valueEnums globalClassFields currentMod Any retType innerCall
                           wrapCurried idx bodyExpr =
                             case Array.index paramPairs idx of
                               Nothing -> bodyExpr
                               Just (Tuple p pTy) ->
                                 let outerVars = capturedArr <> map (\(Tuple q _) -> q) (Array.take idx paramPairs)
                                     outerClones = String.joinWith "\n        " (map (\v -> "let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();") outerVars)
                                     argName = "__lr_arg_" <> show idx
                                     unboxedBind = "let mut " <> sanitizeIdent p <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any argName <> ";"
                                 in if Array.null outerVars then
                                      "purust_core::Value::Func1(purust_core::Func1::Static(|mut " <> argName <> ": crate::UnknownType| -> crate::UnknownType {\n        " <> unboxedBind <> "\n        " <> bodyExpr <> "\n    } as fn(crate::UnknownType) -> crate::UnknownType))"
                                    else
                                      "purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut " <> argName <> ": crate::UnknownType| -> crate::UnknownType {\n        " <> outerClones <> "\n        " <> unboxedBind <> "\n        " <> bodyExpr <> "\n    })))"
                       in Array.foldr wrapCurried boxedInnerCall (Array.range 0 (arity - 1))
                     else "unimplemented!(\"LetRec arity == 0\")"
                     
                   finalBridgeCode = boxUnbox renames valueEnums globalClassFields currentMod Any valTy bridgeCode
                   capturedClones = String.joinWith "\n        " (map (\c ->
                     let cs = sanitizeIdent c
                     in if Set.member c reuseContext.borrowedStrVars then "let mut " <> cs <> " = purust_core::PursString::from_str_slice(" <> cs <> ");"
                        else if Set.member c reuseContext.borrowedRefValVars then "let mut " <> cs <> " = (*" <> cs <> ").clone();"
                        else if Set.member c reuseContext.borrowedRcAdtVars then "let mut " <> cs <> " = std::rc::Rc::clone(" <> cs <> ");"
                        else case Map.lookup c reuseContext.unboxedVars of
                          Just uk | isBorrowedUnboxedCap uk -> "let mut " <> cs <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod (fromMaybe Any (Map.lookup c bound)) (boxedTyForUnboxed uk) (boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod uk cs) <> ";"
                          _ -> "let mut " <> cs <> " = " <> cs <> ".clone();") capturedArr)
               in "let val_" <> sanitizeIdent n <> " = {\n        " <> clonesCode <> "\n        " <> capturedClones <> "\n        " <> fnCode <> "\n        " <> viewFnCode <> "\n        " <> finalBridgeCode <> "\n    };"
             else
               let valCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { hoistedCtorFields = Map.empty, intArraySliceVars = Map.empty, int32SliceVars = Set.empty, boxedArraySliceVars = Map.empty, sliceOnlyIntVars = Set.empty, adtArraySliceVars = Map.empty, countedLoopBounds = Nothing, localInt32Vars = Set.empty, smallMulIntVars = Set.empty, smallMulMaybeIntVars = Set.empty }) Nothing aritiesMap globalClassFields bound aliveForVal false val
                   boxedValCode = boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
               in "let val_" <> sanitizeIdent n <> " = {\n        " <> clonesCode <> "\n        " <> boxedValCode <> "\n    };"
            ) bindsArray)
            
          mutCode = String.joinWith "\n    " (map (\(Tuple (Ident n) _) -> 
              "if let purust_core::Value::Thunk(ref thunk) = " <> sanitizeIdent n <> " {\n" <>
              "    assert!(thunk.value.set(val_" <> sanitizeIdent n <> ").is_ok(), \"recursive value initialized twice\");\n" <>
              "} else { unreachable!() }"
            ) bindsArray)
          bodyCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock body
  in "{\n    " <> declCode <> "\n    " <> evalCode <> "\n    " <> mutCode <> "\n    " <> bodyCode <> "\n}"

tryEmitDirectGroupLetRec :: ExprCtx -> Array (Tuple Ident NeutralExpr) -> Maybe LoopContext -> NeutralExpr -> Maybe String
tryEmitDirectGroupLetRec { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bindsArray newMbLoop body =
  if isJust reuseContext.activeArena then Nothing
  else let
      directGroupLetRec =
        let
          parsedItems = traverse (\(Tuple (Ident n) val) ->
            let nSan = sanitizeIdent n
                valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
            in case extractLetRecAbs valTy val of
              Just lrInfo | Array.length lrInfo.argTypes > 0 ->
                let dedupedParams = dedupArgs lrInfo.params
                    innerExpr = inlineLeadingJoins lrInfo.body
                in Just { nSan, val, lrInfo, dedupedParams, innerExpr }
              _ -> Nothing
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
                Set.union acc (Set.difference (freeVariables it.val) (Set.union groupNamesSet (Set.fromFoldable it.dedupedParams)))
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
                  let fvs = freeVariables it.val
                  in Array.all (\(Tuple lNm lInfo) ->
                       not (Set.member lNm fvs) || not (Array.elem c lInfo.captures) || Set.member c (if isBoxed then lInfo.boxedSliceCaps else lInfo.intSliceCaps)
                     ) (Map.toUnfoldable reuseContext.localDirectFns :: Array (Tuple String _))
                ) items
              rawSliceCands = Set.fromFoldable (Array.filter (\c ->
                Map.member c reuseContext.intArraySliceVars || Map.member c reuseContext.boxedArraySliceVars
              ) groupCaptures)
              baseBlockedCaptureVars = Set.unions
                [ reuseContext.borrowedAdtVars
                , reuseContext.stackStrVars
                , reuseContext.borrowedRcAdtVars
                , reuseContext.borrowedRefValVars
                , activeInt32Vars reuseContext mbLoop
                , Map.keys reuseContext.flatMapVars
                , Map.keys reuseContext.linearLoopMaps
                , Map.keys reuseContext.stackListParams
                , Map.keys reuseContext.twoListQueues
                , Map.keys reuseContext.intRefVars
                , Map.keys reuseContext.valRefVars
                , Map.keys reuseContext.intSTArrVars
                , Set.difference reuseContext.sliceOnlyIntVars rawSliceCands
                , Map.keys reuseContext.numArraySliceVars
                , Map.keys reuseContext.scalarizedRecExitVars
                , Map.keys reuseContext.unboxedVars
                , Map.keys reuseContext.hoParamVars
                ]
              groupUsedInClosure =
                not (Set.isEmpty rawSliceCands)
                  && groupUsesSliceInClosure currentMod reuseContext.devMode (executesInEffectBlockWith reuseContext currentMod) aritiesMap globalClassFields allZeroArity (Map.keys reuseContext.localDirectFns) baseBlockedCaptureVars bound groupNamesSet rawSliceCands inEffectBlock (map (\it -> { nSan: it.nSan, isEff: Set.member it.nSan effNamesSet, innerExpr: it.innerExpr }) items) body
              intSliceCapSet =
                if not effCallsDirectOk || groupUsedInClosure then Set.empty
                else Set.fromFoldable (Array.filter (\c ->
                  Map.member c reuseContext.intArraySliceVars
                    && localDirectSliceCompatible false c
                    && Array.all (\it ->
                         Array.elem c (map sanitizeIdent it.dedupedParams)
                           || onlyUsedAsIntArraySlice currentMod c it.innerExpr
                       ) items
                ) groupCaptures)
              boxedSliceCapSet =
                if not effCallsDirectOk || groupUsedInClosure then Set.empty
                else Set.fromFoldable (Array.filter (\c ->
                  Map.member c reuseContext.boxedArraySliceVars
                    && not (Set.member c intSliceCapSet)
                    && localDirectSliceCompatible true c
                    && Array.all (\it ->
                         Array.elem c (map sanitizeIdent it.dedupedParams)
                           || onlyUsedAsIntArraySlice currentMod c it.innerExpr
                       ) items
                ) groupCaptures)
              allSliceCapSet = Set.union intSliceCapSet boxedSliceCapSet
              blockedCaptureVars = Set.union baseBlockedCaptureVars (Set.difference reuseContext.sliceOnlyIntVars allSliceCapSet)
              capturesOk = Array.all (\c -> not (Set.member c blockedCaptureVars)) groupCaptures
              groupMap = Map.fromFoldable (map (\it -> Tuple it.nSan { arity: Array.length it.lrInfo.argTypes, isEffect: Set.member it.nSan effNamesSet }) items)
              nameOf' mbId l = case mbId of
                Just (Ident nm) -> sanitizeIdent nm
                Nothing -> "lvl_" <> show (unwrap l)
              onlyDirectCallsIn shadowed node@(NeutralExpr syn') = case syn' of
                Typed _ inner -> onlyDirectCallsIn shadowed inner
                Syn.TypeApp inner _ -> onlyDirectCallsIn shadowed inner
                EffectDefer inner -> onlyDirectCallsIn shadowed inner
                Local mbId l ->
                  let nm = nameOf' mbId l
                  in not (Map.member nm groupMap) || Set.member nm shadowed
                App fn args ->
                  let argsArr = NonEmptyArray.toArray args
                  in case localVarName fn of
                    Just nm | not (Set.member nm shadowed), Just g <- Map.lookup nm groupMap ->
                      Array.length argsArr == g.arity
                        && Set.isEmpty (Set.intersection groupCapturesSet shadowed)
                        && Array.all (onlyDirectCallsIn shadowed) argsArr
                    _ -> onlyDirectCallsIn shadowed fn && Array.all (onlyDirectCallsIn shadowed) argsArr
                UncurriedApp fn args ->
                  case localVarName fn of
                    Just nm | not (Set.member nm shadowed), Just g <- Map.lookup nm groupMap ->
                      Array.length args == g.arity
                        && Set.isEmpty (Set.intersection groupCapturesSet shadowed)
                        && Array.all (onlyDirectCallsIn shadowed) args
                    _ -> onlyDirectCallsIn shadowed fn && Array.all (onlyDirectCallsIn shadowed) args
                Let mbId l v b ->
                  let nm = nameOf' mbId l
                  in onlyDirectCallsIn shadowed v && onlyDirectCallsIn (Set.insert nm shadowed) b
                EffectBind mbId l v b ->
                  let nm = nameOf' mbId l
                  in onlyDirectCallsIn shadowed v && onlyDirectCallsIn (Set.insert nm shadowed) b
                LetRec _ innerBinds innerBody ->
                  let ibArr = NonEmptyArray.toArray innerBinds
                      ibNames = Set.fromFoldable (map (\(Tuple (Ident bn) _) -> sanitizeIdent bn) ibArr)
                      sh' = Set.union shadowed ibNames
                      checkBind (Tuple _ bVal) =
                        let bTy = inferTypeExpr currentMod aritiesMap globalClassFields bound bVal
                        in case extractLetRecAbs bTy bVal of
                          Just bLr -> onlyDirectCallsIn (Set.union sh' (Set.fromFoldable (dedupArgs bLr.params))) bLr.body
                          Nothing -> onlyDirectCallsIn sh' bVal
                  in Array.all checkBind ibArr && onlyDirectCallsIn sh' innerBody
                Abs ps b ->
                  let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) (NonEmptyArray.toArray ps))
                  in onlyDirectCallsIn (Set.union shadowed pSet) b
                UncurriedAbs ps b ->
                  let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) ps)
                  in onlyDirectCallsIn (Set.union shadowed pSet) b
                UncurriedEffectAbs ps b ->
                  let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) ps)
                  in onlyDirectCallsIn (Set.union shadowed pSet) b
                _ -> Array.all (onlyDirectCallsIn shadowed) (exprChildren node)
              allDirectOk = capturesOk
                && not (Array.any (\nm -> Map.member nm reuseContext.localDirectFns) groupNames)
                && Array.all (\it -> onlyDirectCallsIn (Set.fromFoldable it.dedupedParams) it.innerExpr) items
                && onlyDirectCallsIn Set.empty body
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
                   boxedSliceArgName c = "__purust_bsl_" <> sanitizeIdent c
                   itemUnboxedMap = Map.fromFoldable (Array.mapMaybe (\it ->
                     if Set.member it.nSan effNamesSet || not (Set.member it.nSan (freeVariables it.val)) then Nothing
                     else map (Tuple it.nSan) (analyzeDirectGroupUnboxedRecRet reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes it.nSan (Array.length it.lrInfo.argTypes) it.lrInfo.retType it.innerExpr)
                   ) items)
                   borrowedStrCapSet = Set.fromFoldable (Array.filter (\c -> Set.member c reuseContext.borrowedStrVars) groupCaptures)
                   grpBor = if Array.any (\it -> Set.member it.nSan effNamesSet) items then { refCaps: Set.empty, rcCaps: Set.empty } else selectBorrowedCaps valueEnums currentMod reuseContext bound allSliceCapSet groupCaptures (map _.innerExpr items)
                   groupEntries = Map.fromFoldable (map (\it ->
                     let isEff = Set.member it.nSan effNamesSet
                         isST = Set.member it.nSan stNamesSet
                     in Tuple it.nSan
                          { fnName: it.nSan <> "_impl", captures: groupCaptures, paramTypes: it.lrInfo.argTypes, retType: if isEff then Any else it.lrInfo.retType, isEffect: isEff, isST: isST
                          , intSliceCaps: intSliceCapSet, boxedSliceCaps: boxedSliceCapSet, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: grpBor.refCaps, borrowedRcCaps: grpBor.rcCaps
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
                   groupReuse = reuseContext
                     { localDirectFns = Map.union groupEntries reuseContext.localDirectFns
                     , stWorkerSpecs = Map.union groupStSpecs reuseContext.stWorkerSpecs
                     , localRangeFns = Map.union groupRangeEntries reuseContext.localRangeFns
                     }
                   capturedArgs = map (\c ->
                     if Set.member c intSliceCapSet then intSliceArgName c <> ": " <> intSliceTyOf c
                     else if Set.member c boxedSliceCapSet then boxedSliceArgName c <> ": &'__sl [crate::UnknownType]"
                     else if Set.member c grpBor.refCaps || Set.member c grpBor.rcCaps then
                       sanitizeIdent c <> ": &" <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                     else
                       let tyStr = if Set.member c reuseContext.borrowedStrVars then strTyRef
                                   else codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                       in "mut " <> sanitizeIdent c <> ": " <> tyStr
                   ) groupCaptures
                   sliceCapMap = Map.fromFoldable (Array.mapMaybe (\c ->
                     if Set.member c intSliceCapSet then Just (Tuple c (intSliceArgName c)) else Nothing
                   ) groupCaptures)
                   boxedSliceCapMap = Map.fromFoldable (Array.mapMaybe (\c ->
                     if Set.member c boxedSliceCapSet then Just (Tuple c (boxedSliceArgName c)) else Nothing
                   ) groupCaptures)
                   sliceCapI32 = Set.intersection intSliceCapSet reuseContext.int32SliceVars
                   loopBodyAlive = Set.fromFoldable groupCaptures
                   emitFn it =
                     let isEff = Set.member it.nSan effNamesSet
                         itemUnboxed = if isEff then Nothing else Map.lookup it.nSan itemUnboxedMap
                         fnName = it.nSan <> "_impl"
                         paramPairs = Array.zip it.dedupedParams it.lrInfo.argTypes
                         funcArgs = map (\(Tuple p ty) ->
                           let pSan = sanitizeIdent p
                               tyStr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                           in (if pSan == "_" then "" else "mut ") <> pSan <> ": " <> tyStr
                         ) paramPairs
                         allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs)
                         retTyStr = case itemUnboxed of
                           Just uk -> unboxedRetRustType valueEnums currentMod uk
                           Nothing -> if isEff then "crate::UnknownType" else codegenExprTypeWithValueEnums valueEnums currentMod true it.lrInfo.retType
                         innerBound = Array.foldl (\b (Tuple p ty) -> if p == "_" then b else Map.insert (sanitizeIdent p) ty b) bound paramPairs
                         fnReuse0 = shadowReuseVars it.dedupedParams (boxCtx
                           { knownAsciiStrVars = Map.empty
                           , borrowedTupleVars = Map.empty
                           , intArraySliceVars = sliceCapMap
                           , int32SliceVars = sliceCapI32
                           , sliceOnlyIntVars = allSliceCapSet
                           , numArraySliceVars = Map.empty
                           , boxedArraySliceVars = boxedSliceCapMap
                           , adtArraySliceVars = Map.empty
                           , countedLoopBounds = Nothing
                           , localInt32Vars = Set.empty
                           , smallMulIntVars = Set.empty
                           , smallMulMaybeIntVars = Set.empty
                           , downcastAdtVars = Map.empty
                           , downcastMaybeAdtVars = Map.empty
                           , hoistedCtorFields = Map.empty
                           , provenIntCtorVars = Map.empty
                           , loopAlwaysOkCtor = Map.empty
                           , altFailJoin = Nothing
                           , inPlaceCompact = Nothing
                           , suffixCopySpec = Nothing
                           , targetUnboxedRet = itemUnboxed
                           , borrowedRefValVars = Set.union grpBor.refCaps boxCtx.borrowedRefValVars
                           , borrowedRcAdtVars = Set.union grpBor.rcCaps boxCtx.borrowedRcAdtVars
                           , localDirectFns = groupReuse.localDirectFns
                           , stWorkerSpecs = groupReuse.stWorkerSpecs
                           , unwrappedUncurriedVars = Map.empty
                           })
                         isSelfRec = Set.member it.nSan (freeVariables it.val)
                         workerLoop =
                           if isSelfRec then
                             Just { name: it.nSan, params: it.dedupedParams, view: Nothing, tco: true, impl: Just { name: fnName, result: if isEff then Any else it.lrInfo.retType, paramTypes: it.lrInfo.argTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: grpBor.refCaps, borrowedRcCaps: grpBor.rcCaps }, captures: groupCaptures, int32Vars: Set.empty }
                           else Nothing
                         hasSelfTail = isSelfRec && hasTailSelfCall currentMod workerLoop it.innerExpr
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
                               , borrowedRefValVars = Set.union (Set.union stSpec.borrowedRefCaps stBorrowedRefParamNames) fnReuse0.borrowedRefValVars
                               })
                             stFnReuse = case stSpec.borrowedAdtParam of
                               Just ab ->
                                 let pSan = sanitizeIdent (fromMaybe "" (Array.index it.dedupedParams ab.paramIdx))
                                 in stFnReuseBase
                                   { borrowedAdtVars = Set.insert pSan stFnReuseBase.borrowedAdtVars
                                   , localAdtBorrowLoops = Map.insert it.nSan ab stFnReuseBase.localAdtBorrowLoops
                                   }
                               Nothing -> stFnReuseBase
                             stWorkerLoop = map (\l -> l { impl = Just { name: stSpec.workerName, result: Any, paramTypes: it.lrInfo.argTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: Set.empty, borrowedRcCaps: Set.empty } }) workerLoop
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
                                     stEffLoop = map (\l -> l { params = stEffParams, impl = Just { name: stSpec.workerName, result: Any, paramTypes: stEffParamTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: Set.empty, borrowedRcCaps: Set.empty } }) workerLoop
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
                                             in "loop {\n            break " <> raw <> ";\n        }"
                                       in emitSTCountedLoop emitExpr renames valueEnums currentMod allZeroArity r stEffLoop aritiesMap globalClassFields stEffBound loopBodyAlive it.nSan stEffParams effVarying stEffBody fallbackLoop
                                 in stSrInit <> asciiHoist.decls <> wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields asciiHoist.reuse stEffBound effVarying stEffBody emitCore
                               else
                                 let nonTailLoop = map (\l -> l { tco = false }) stWorkerLoop
                                 in emitExpr renames valueEnums currentMod allZeroArity stFnReuse nonTailLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
                             fallbackBodyCode =
                               if hasSelfTail then
                                 let raw = emitExpr renames valueEnums currentMod allZeroArity fnReuse0 workerLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
                                 in "loop {\n            break " <> raw <> ";\n        }"
                               else
                                 let nonTailLoop = map (\l -> l { tco = false }) workerLoop
                                 in emitExpr renames valueEnums currentMod allZeroArity fnReuse0 nonTailLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
                             wrapperCapArgs = map (\c ->
                               let cs = sanitizeIdent c
                               in if Set.member c intSliceCapSet then intSliceArgName c
                                  else if Set.member c boxedSliceCapSet then boxedSliceArgName c
                                  else if Set.member c stSpec.borrowedRefCaps then "&" <> cs else cs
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
                                                  in "loop {\n            break " <> raw <> ";\n        }"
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
                                          b64 = asciiHoist.decls <> wrapSl (\r -> "loop {\n            break " <> renderPureBodyWith r workerLoop <> ";\n        }")
                                          b32 = if Array.null i32Names then "" else asciiHoist.decls <> wrapSl (\r -> "loop {\n            break " <> renderPureBodyWith r (map (\l -> l { int32Vars = i32Set }) workerLoop) <> ";\n        }")
                                      in wrapInt32LoopBodies i32Names b32 b64
                                    else
                                      let nonTailLoop = map (\l -> l { tco = false }) workerLoop
                                      in renderPureBodyWith asciiHoist.reuse nonTailLoop
                         in (if not isEff && Array.length items == 1 && exprSizeWithin 90 it.innerExpr then "#[inline]\n    " else "") <> "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> fnBodyCode <> "\n    }"
                   fnsCode = String.joinWith "\n    " (map emitFn items)
                   bodyAlive = Set.union alive groupCapturesSet
                   bodyCode = emitExpr renames valueEnums currentMod allZeroArity groupReuse newMbLoop aritiesMap globalClassFields bound bodyAlive inEffectBlock body
                 in if Array.all (\it -> not (String.contains (Pattern (it.nSan <> "_impl")) bodyCode)) items then Just bodyCode
                    else Just ("{\n    " <> fnsCode <> "\n    " <> bodyCode <> "\n}")
  in directGroupLetRec
