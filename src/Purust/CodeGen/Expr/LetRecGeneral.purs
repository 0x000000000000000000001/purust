-- | General thunk-based LetRec emission and inlined Map.mapValues LetRec emitter.
module Purust.CodeGen.Expr.LetRecGeneral
  ( tryEmitInlinedMapMapValues
  , emitGeneralLetRec
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (ExprCtx, LoopContext, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, boxUnboxedRet, exprChildren, stripCodegenWrappers, inlineLeadingJoins, localVarName, freeVariables, sanitizeIdent, unboxedRetRustType, unboxedVarRustIdent)
import Purust.CodeGen.Ir.Core (alwaysDiverges, boxedTyForUnboxed, clearNestedFnLocals, containsIdentifier, dedupArgs, directSelfCallsOnly, hasTailSelfCall, inferTypeExpr, tcoLoopHead)
import Purust.CodeGen.Ir.Analysis (continuesLoop, evalEffectCode, selectInt32LoopVars, wrapInt32LoopBodies)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, intViewCandidate)
import Purust.CodeGen.Map.Analysis (emitLinearLoopMapInit, analyzeLinearLoopMap)
import Purust.CodeGen.Map.RoAnalysis (analyzeRoDenseIntMaps)
import Purust.CodeGen.List.Analysis (analyzeStackListParam, analyzeTwoListQueueParam, emitStackListInit, emitStackListPop, emitTwoListQueueInit)
import Purust.CodeGen.Expr.LetRecRefine (isVarCapturedByClosure, selectBorrowedCaps)
import Purust.CodeGen.Loop.Analysis (extractLetRecAbs)
import Purust.Opt.MapCowHelpers (extractMapValPayloadTy, hasStandardMapIn, matchInlinedMapMapValuesLetRec)

tryEmitInlinedMapMapValues :: ExprCtx -> Array (Tuple Ident NeutralExpr) -> NeutralExpr -> Maybe String
tryEmitInlinedMapMapValues { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } bindsArray body =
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

emitGeneralLetRec :: ExprCtx -> Array (Tuple Ident NeutralExpr) -> Maybe LoopContext -> NeutralExpr -> String
emitGeneralLetRec { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bindsArray newMbLoop body =
  let
          skipSingleThunk = case bindsArray of
            [ Tuple (Ident n) val ] ->
              let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                  lrAbs = extractLetRecAbs valTy val
                  isSelfRecursive = Set.member (sanitizeIdent n) (freeVariables val)
              in case lrAbs of
                Just lrInfo | isSelfRecursive ->
                  let innerExpr = inlineLeadingJoins lrInfo.body
                      needsSelfValue = not (directSelfCallsOnly (sanitizeIdent n) (Array.length lrInfo.argTypes) innerExpr)
                      rebuildSelf = needsSelfValue && Array.length lrInfo.argTypes <= maxNativeFunctionArity
                  in not needsSelfValue || rebuildSelf
                _ -> false
            _ -> false

          declCode = if skipSingleThunk then "" else String.joinWith "\n    " (map (\(Tuple (Ident n) _) ->
              "let mut " <> sanitizeIdent n <> " = purust_core::Value::Thunk(perceus_ptr::PerceusPtr::new(crate::Thunk { ..Default::default() }));"
            ) bindsArray)
          
          evalCode = String.joinWith "\n    " (Array.mapWithIndex (\i (Tuple (Ident n) val) -> 
          let clonesCode = if skipSingleThunk then "" else String.joinWith "\n        " (map (\(Tuple (Ident cn) _) -> 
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
                   genBor = selectBorrowedCaps valueEnums currentMod reuseContext bound (Set.fromFoldable (map _.paramName roDenseMaps)) capturedArr [ innerExpr ]
                   isGenBor c = Set.member c genBor.refCaps || Set.member c genBor.rcCaps || Set.member c genBor.funcCaps
                   isBorrowedUnboxedCap = case _ of
                     UnboxedMaybeRef -> true
                     UnboxedMaybeStrRef -> true
                     UnboxedMaybeAdtRef _ -> true
                     UnboxedScalarDelta _ -> true
                     UnboxedRightTupleUnpacked _ _ _ -> true
                     _ -> false
                   capTyOf c = case Map.lookup c reuseContext.unboxedVars of
                     Just uk | not (isBorrowedUnboxedCap uk) -> unboxedRetRustType valueEnums currentMod uk
                     _ -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                   capturedArgs = map (\c -> let t = capTyOf c in if isGenBor c then sanitizeIdent c <> ": &" <> t else "mut " <> sanitizeIdent c <> ": " <> t) capturedArr
                   paramPairs = Array.zip dedupedParams allArgTypes
                   funcArgs = map (\(Tuple p ty) -> "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs
                   allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs)
                   mkGenLoop vw = Just { name: sanitizeIdent n, params: dedupedParams, view: vw, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes, borrowedStrCaps: Set.empty, borrowedRefCaps: genBor.refCaps, borrowedRcCaps: genBor.rcCaps, borrowedFuncCaps: genBor.funcCaps }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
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
                     let baseGenCtx = (clearNestedFnLocals boxCtx)
                           { knownAsciiStrVars = Map.empty
                           , unboxedVars = Map.filter (not <<< isBorrowedUnboxedCap) boxCtx.unboxedVars
                           , borrowedStrVars = Set.empty
                           , borrowedRefValVars = genBor.refCaps
                           , borrowedRcAdtVars = genBor.rcCaps
                           , borrowedFuncVars = genBor.funcCaps
                           , linearLoopMaps = Map.empty
                           , lazySelfVars = if useLazySelf then Map.singleton (sanitizeIdent n) (mkSelfFn <> "(" <> capRefArgs <> ")") else Map.empty
                           }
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
                     <> fromMaybe "" (map (emitTwoListQueueInit reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes currentMod) twoListQueueParam)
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
                   mkSelfCapturedClones = String.joinWith "\n        " (map (\c -> "let mut " <> sanitizeIdent c <> " = (*" <> sanitizeIdent c <> ").clone();") capturedArr)
                   directCapturedClones = String.joinWith "\n        " (map (\c -> let cs = sanitizeIdent c in "let mut " <> cs <> " = " <> (if isGenBor c then "(*" <> cs <> ").clone();" else cs <> ".clone();")) capturedArr)
                   directSelfBind =
                     if rebuildSelf && containsIdentifier (sanitizeIdent n) allEmittedBodies then
                       "let mut " <> sanitizeIdent n <> " = {\n        " <> directCapturedClones <> "\n        " <> finalBridgeCode <> "\n    };\n        "
                     else ""
                   selfBindingCode = if useLazySelf then
                     (if containsIdentifier mkSelfFn allEmittedBodies then "#[cold]\n        #[inline(never)]\n        fn " <> mkSelfFn <> "(" <> capRefDecls <> ") -> crate::UnknownType {\n            " <> mkSelfCapturedClones <> "\n            " <> finalBridgeCode <> "\n        }\n        " else "")
                     <> directSelfBind
                     else directSelfBind
                   wrapBridgeLoop bodyI32 bodyI64 =
                     wrapInt32LoopBodies i32Names
                       (if Array.null i32Names then "" else tcoLoopHead (sanitizeIdent n) bodyI32 <> "\n            " <> stackListPopCode <> "break " <> bodyI32 <> ";\n        }")
                       (tcoLoopHead (sanitizeIdent n) bodyI64 <> "\n            " <> stackListPopCode <> "break " <> bodyI64 <> ";\n        }")
                   fnCode = "fn " <> fnName <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> linearMapInitCode <> wrapBridgeLoop boxedBodyI32 boxedBody <> "\n    }"
                   viewFnCode =
                     (case boxedView32BodyMb of
                       Just (Tuple boxedViewBody boxedViewBodyI32) ->
                         "fn " <> fnName <> "_view8(__purust_view: &[u8], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> wrapBridgeLoop boxedViewBodyI32 boxedViewBody <> "\n    }\n        " <>
                         "fn " <> fnName <> "_view32(__purust_view: &[i32], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> wrapBridgeLoop boxedViewBodyI32 boxedViewBody <> "\n    }\n        "
                       Nothing -> "")
                     <> (case boxedViewBodyMb of
                       Just (Tuple boxedViewBody boxedViewBodyI32) ->
                         "fn " <> fnName <> "_view(__purust_view: &[i64], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> wrapBridgeLoop boxedViewBodyI32 boxedViewBody <> "\n    }\n        "
                       Nothing -> "")
                     <> (case boxedBViewBodyMb of
                       Just (Tuple boxedViewBody boxedViewBodyI32) ->
                         "fn " <> fnName <> "_bview(__purust_view: &[purust_core::Value], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> wrapBridgeLoop boxedViewBodyI32 boxedViewBody <> "\n    }"
                       Nothing -> "")
                   
                   -- Bridge closure
                   arity = Array.length paramPairs
                   innerArgs = String.joinWith ", " (map (\c -> if isGenBor c then "&" <> sanitizeIdent c else sanitizeIdent c) capturedArr <> map sanitizeIdent dedupedParams)
                   innerCallGeneric = fnName <> "(" <> innerArgs <> ")"
                   innerCall = case viewCandidate of
                     Just vc | vc.emitIntView ->
                       "if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".byte_array_now() { " <> fnName <> "_view8(__purust_items.as_slice(), " <> innerArgs <> ") } else if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".int32_array_now() { " <> fnName <> "_view32(__purust_items.as_slice(), " <> innerArgs <> ") } else if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".int_array_now() { " <> fnName <> "_view(__purust_items.as_slice(), " <> innerArgs <> ") } else if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> innerArgs <> ") } else { " <> innerCallGeneric <> " }"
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
                     in case Map.lookup c reuseContext.directRecPtrVars of
                       Just dr -> "let mut " <> cs <> " = purust_core::" <> dr.structName <> "::into_value((*(" <> dr.ptrVar <> ")).clone());"
                       Nothing ->
                         if Set.member c reuseContext.borrowedStrVars then "let mut " <> cs <> " = purust_core::PursString::from_str_slice(" <> cs <> ");"
                         else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars || Set.member c reuseContext.borrowedPursStrVars then "let mut " <> cs <> " = (*" <> cs <> ").clone();"
                         else if Set.member c reuseContext.borrowedRcAdtVars then "let mut " <> cs <> " = std::rc::Rc::clone(" <> cs <> ");"
                         else case Map.lookup c reuseContext.unboxedVars of
                           Just uk | isBorrowedUnboxedCap uk ->
                             let vIdent = unboxedVarRustIdent cs uk
                                 vArg = case uk of
                                   UnboxedRightTupleUnpacked _ _ _ -> vIdent <> ".clone()"
                                   _ -> vIdent
                             in "let mut " <> cs <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod (fromMaybe Any (Map.lookup c bound)) (boxedTyForUnboxed uk) (boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod uk vArg) <> ";"
                           _ -> "let mut " <> cs <> " = " <> cs <> ".clone();") capturedArr)
                   bindHead = if skipSingleThunk then "let mut " <> sanitizeIdent n else "let val_" <> sanitizeIdent n
               in bindHead <> " = {\n        " <> clonesCode <> "\n        " <> capturedClones <> "\n        " <> fnCode <> "\n        " <> viewFnCode <> "\n        " <> finalBridgeCode <> "\n    };"
             else
               let valCode = emitExpr renames valueEnums currentMod allZeroArity (clearNestedFnLocals boxCtx) Nothing aritiesMap globalClassFields bound aliveForVal false val
                   boxedValCode = boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
               in "let val_" <> sanitizeIdent n <> " = {\n        " <> clonesCode <> "\n        " <> boxedValCode <> "\n    };"
            ) bindsArray)
            
          mutCode = if skipSingleThunk then "" else String.joinWith "\n    " (map (\(Tuple (Ident n) _) -> 
              "if let purust_core::Value::Thunk(ref thunk) = " <> sanitizeIdent n <> " {\n" <>
              "    assert!(thunk.value.set(val_" <> sanitizeIdent n <> ").is_ok(), \"recursive value initialized twice\");\n" <>
              "} else { unreachable!() }"
            ) bindsArray)
          bodyCode =
            if inEffectBlock && not (executesInEffectBlockWith reuseContext currentMod body) && not (continuesLoop currentMod newMbLoop body) && not (alwaysDiverges body) then
              let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive false body
              in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound body) raw)
            else
              emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock body
  in "{\n    " <> declCode <> "\n    " <> evalCode <> "\n    " <> mutCode <> "\n    " <> bodyCode <> "\n}"
