-- | LetRec arm for expression emission (direct singleton/group loops and general recursive bindings).
module Purust.CodeGen.Expr.LetRec
  ( emitLetRecArm
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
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
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Either (Either(..))
import Purust.CodeGen.Types (FlatMapKind(..), STWorkerSpec, ExprCtx)
import Purust.CodeGen.TypeRepr (stWorkerRetRustType, stWorkerApplyTargetRet, stArrParamRustType, unwrapType, codegenExprTypeWithValueEnums, exprMentionsVar, boxUnbox, extractAllArgTypes, exprChildren, stripCodegenWrappers, inlineLeadingJoins, localVarName, freeVariables, sanitizeIdent, strVarIsBorrowSafe, unboxedRetRustType)
import Purust.CodeGen.IrCore (hasTailSelfCall, exprSizeWithin, isSTType, directSelfCallsOnly, containsIdentifier, inferTypeExpr, dedupArgs, boxedTyForUnboxed, unboxRet, refinedRetMatchesUnboxed, shadowReuseVars)
import Purust.CodeGen.IrAnalysis (continuesLoop, paramIsInvariantInSelfCalls, loopInt32Vars, selectInt32LoopVars, wrapInt32LoopBodies, varyingLoopParams, allNonRecLeavesHaveCtor, isEffectOrSTType, expandSmallDirectEffCalls, analyzeTcoScalarRecordParam)
import Purust.CodeGen.IrSimplify (hoistLoopAsciiStrs, expandLocalFnCaptures, bodyMayThrowWith, simplifyCtorLets, simplifySingleTagSelfLet)
import Purust.CodeGen.ArrayAnalysis (intViewCandidate, analyzeCyclicViewLoop, wrapHoistedLoopArraySlices, isGuaranteedEffectBody, wrapSTWorkerLockBlock, analyzeSTWorkerGroup)
import Purust.CodeGen.MapAnalysis (extractInOrderMapFoldLetRec, emitLinearLoopMapInit, analyzeLinearLoopMap, analyzeRoDenseIntMaps)
import Purust.CodeGen.ListAnalysis (emitStackListInit, emitStackListPop, analyzeStackListParam, emitTwoListQueueInit, analyzeTwoListQueueParam, analyzeTrmcListFilter)
import Purust.CodeGen.LoopAnalysis (extractLetRecAbs, analyzeClosedLoopCellWithSelf, wrapClosedLoopCellWithSelfParams, convertUnboxedRet)
import Purust.CodeGen.AbsEmit (emitInt32Expr)
import Purust.CodeGen.ListEmit (emitTrmcListFilter)
import Purust.CodeGen.EffectEmit (emitSTCountedLoop)

emitLetRecArm :: ExprCtx -> Level -> NonEmptyArray.NonEmptyArray (Tuple Ident NeutralExpr) -> NeutralExpr -> String
emitLetRecArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } lvl binds body =
    let
      bindsArray = NonEmptyArray.toArray binds
      nonRecSingletonLetRec = case bindsArray of
        [ Tuple (Ident n) val ] | not (Set.member (sanitizeIdent n) (freeVariables val)) ->
          let letExpr = NeutralExpr (Let (Just (Ident n)) lvl val body)
              rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock letExpr
          in if inEffectBlock || continuesLoop currentMod mbLoop body then Just rawCode
             else
               let outerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                   innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound letExpr
               in Just (boxUnbox renames valueEnums globalClassFields currentMod outerTy innerTy rawCode)
        _ -> Nothing
      emitGeneralLetRec _ =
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
                   capturedArgs = map (\c -> "mut " <> sanitizeIdent c <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))) capturedArr
                   paramPairs = Array.zip dedupedParams allArgTypes
                   funcArgs = map (\(Tuple p ty) -> "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs
                   allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs)
                   
                   workerLoop = Just { name: sanitizeIdent n, params: dedupedParams, view: Nothing, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                   view32Loop = Just { name: sanitizeIdent n, params: dedupedParams, view: int32ViewContext, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                   viewLoop = Just { name: sanitizeIdent n, params: dedupedParams, view: intViewContext, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                   bviewLoop = Just { name: sanitizeIdent n, params: dedupedParams, view: boxedViewContext, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                   innerBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound paramPairs
                   capPairs = map (\c -> Tuple c (fromMaybe Any (Map.lookup c bound))) capturedArr
                   linearMapParam =
                     if isJust viewCandidate then Nothing
                     else analyzeLinearLoopMap valueEnums currentMod reuseContext.localOrdKinds aritiesMap globalClassFields innerBound (sanitizeIdent n) paramPairs innerExpr
                   roDenseMaps =
                     if isJust viewCandidate then []
                     else
                       let roCapPairs = Array.filter (\(Tuple c _) -> let cs = sanitizeIdent c in not (Map.member cs reuseContext.linearLoopMaps) && not (Map.member cs reuseContext.flatMapVars)) capPairs
                       in analyzeRoDenseIntMaps valueEnums currentMod reuseContext.localOrdKinds reuseContext.roStrMapFns aritiesMap (sanitizeIdent n) roCapPairs innerExpr
                   stackListParam =
                     if isJust viewCandidate || Map.isEmpty reuseContext.localStackAdts then Nothing
                     else analyzeStackListParam valueEnums currentMod reuseContext.localStackAdts aritiesMap globalClassFields innerBound (sanitizeIdent n) paramPairs innerExpr
                   twoListQueueParam =
                     if isJust viewCandidate || isJust stackListParam || not (Map.member "Data_List_Types_Cons" aritiesMap) then Nothing
                     else analyzeTwoListQueueParam valueEnums currentMod reuseContext.localCtorHelpers aritiesMap globalClassFields innerBound (sanitizeIdent n) paramPairs innerExpr
                   genWorkerReuse =
                     let r1 = case linearMapParam of
                           Just lm -> boxCtx { linearLoopMaps = Map.insert lm.paramName { kind: lm.kind, varName: lm.varName } boxCtx.linearLoopMaps }
                           Nothing -> boxCtx
                         r2 = Array.foldl (\r rm -> r { linearLoopMaps = Map.insert rm.paramName { kind: rm.kind, varName: rm.varName } r.linearLoopMaps }) r1 roDenseMaps
                         r3 = case stackListParam of
                           Just sl -> r2 { stackListParams = Map.insert sl.paramName sl r2.stackListParams }
                           Nothing -> r2
                     in case twoListQueueParam of
                       Just ql -> r3 { twoListQueues = Map.insert ql.paramName ql r3.twoListQueues }
                       Nothing -> r3
                   linearMapInitCode =
                     (case linearMapParam of
                       Just lm -> emitLinearLoopMapInit currentMod lm
                       Nothing -> "")
                     <> String.joinWith "" (map (emitLinearLoopMapInit currentMod) roDenseMaps)
                     <> (case stackListParam of
                       Just sl -> emitStackListInit currentMod sl
                       Nothing -> "")
                     <> (case twoListQueueParam of
                       Just ql -> emitTwoListQueueInit renames reuseContext.knownRecordShapes currentMod ql
                       Nothing -> "")
                   stackListPopCode = case stackListParam of
                     Just sl -> emitStackListPop currentMod sl
                     Nothing -> ""
                   i32Names = if hasTailSelfCall currentMod workerLoop innerExpr then selectInt32LoopVars currentMod (sanitizeIdent n) paramPairs capPairs innerExpr else []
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
                   selfReferenced = containsIdentifier (sanitizeIdent n) (boxedBody <> fromMaybe "" (map (\(Tuple a _) -> a) boxedView32BodyMb) <> fromMaybe "" (map (\(Tuple a _) -> a) boxedViewBodyMb) <> fromMaybe "" (map (\(Tuple a _) -> a) boxedBViewBodyMb))
                   selfBindingCode = if rebuildSelf && selfReferenced then
                     "let mut " <> sanitizeIdent n <> " = {\n        " <> capturedClones <> "\n        " <> finalBridgeCode <> "\n    };\n        "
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
                   innerArgs = String.joinWith ", " (map sanitizeIdent capturedArr <> map sanitizeIdent dedupedParams)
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
                   capturedClones = String.joinWith "\n        " (map (\c -> "let mut " <> sanitizeIdent c <> " = " <> sanitizeIdent c <> ".clone();") capturedArr)
               in "let val_" <> sanitizeIdent n <> " = {\n        " <> clonesCode <> "\n        " <> capturedClones <> "\n        " <> fnCode <> "\n        " <> viewFnCode <> "\n        " <> finalBridgeCode <> "\n    };"
             else
               let valCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { hoistedCtorFields = Map.empty, adtArraySliceVars = Map.empty, countedLoopBounds = Nothing }) Nothing aritiesMap globalClassFields bound aliveForVal false val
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
        
      newMbLoop = case mbLoop of
        Just l | Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == l.name) bindsArray -> Nothing
        _ -> mbLoop
      directSingletonLetRec = case bindsArray of
        [ Tuple (Ident n) val ] ->
          let nSan = sanitizeIdent n
              valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              isSelfRecursive = Set.member nSan (freeVariables val)
          in case extractLetRecAbs valTy val of
            Just lrInfo | isSelfRecursive && Array.length lrInfo.argTypes > 0 ->
              let allArgTypes = lrInfo.argTypes
                  retType = lrInfo.retType
                  arity = Array.length allArgTypes
                  paramsArr = lrInfo.params
                  innerExprRaw = lrInfo.body
                  innerExpr0 = inlineLeadingJoins innerExprRaw
                  innerExpr = simplifySingleTagSelfLet nSan arity (simplifyCtorLets 8 innerExpr0)
                  needsSelfValue = not (directSelfCallsOnly nSan arity innerExpr)
                  extractSelfCallArgs e = case stripCodegenWrappers e of
                    NeutralExpr (App fn callArgs)
                      | localVarName fn == Just nSan
                      , NonEmptyArray.length callArgs == arity ->
                          Just (NonEmptyArray.toArray callArgs)
                    NeutralExpr (UncurriedApp fn callArgs)
                      | localVarName fn == Just nSan
                      , Array.length callArgs == arity ->
                          Just callArgs
                    _ -> Nothing
                  matchBodyCall = case extractSelfCallArgs body of
                    Just callArgs
                      | not (Set.member nSan (Array.foldl Set.union Set.empty (map freeVariables callArgs))) ->
                          Just (Left callArgs)
                    _ -> case stripCodegenWrappers body of
                      NeutralExpr (Let bMbId bLvl callExpr restBody)
                        | Just callArgs <- extractSelfCallArgs callExpr
                        , not (Set.member nSan (Array.foldl Set.union Set.empty (map freeVariables callArgs)))
                        , not (Set.member nSan (freeVariables restBody)) ->
                            Just (Right { bMbId, bLvl, callExpr, callArgs, restBody })
                      _ -> Nothing
                  emitWorkerAndBody =
                    let dedupedParams = dedupArgs paramsArr
                        omittedCaptures = Set.fromFoldable (Array.snoc dedupedParams nSan)
                        capturedSet = expandLocalFnCaptures reuseContext.localDirectFns (Set.difference (freeVariables val) omittedCaptures)
                        capturedArr = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable capturedSet)
                        -- Refine erased `Any` parameters and return types of private
                        -- non-escaping recursive workers when all entry calls and
                        -- every recursive self-call agree on a concrete scalar/ADT type.
                        entryCalls = case matchBodyCall of
                          Just (Left callArgs) -> [ callArgs ]
                          Just (Right info) -> [ info.callArgs ]
                          Nothing | directSelfCallsOnly nSan arity body -> collectSelfCalls body
                          Nothing | inEffectBlock
                                  , NeutralExpr (EffectPure pureInner) <- stripCodegenWrappers body
                                  , directSelfCallsOnly nSan arity pureInner -> collectSelfCalls pureInner
                          Nothing -> []
                        isRefinableConcrete ty =
                          let r = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                          in r /= "crate::UnknownType" && r /= "purust_core::Value" && case unwrapType ty of
                            Int -> true
                            Number -> true
                            Boolean -> true
                            Char -> true
                            String -> true
                            ADT _ _ _ -> true
                            _ -> false
                        collectSelfCalls e = case stripCodegenWrappers e of
                          NeutralExpr (App fn callArgs)
                            | localVarName fn == Just nSan
                            , NonEmptyArray.length callArgs == arity ->
                                let arr = NonEmptyArray.toArray callArgs
                                in Array.cons arr (Array.concatMap collectSelfCalls arr)
                          NeutralExpr (UncurriedApp fn callArgs)
                            | localVarName fn == Just nSan
                            , Array.length callArgs == arity ->
                                Array.cons callArgs (Array.concatMap collectSelfCalls callArgs)
                          _ -> Array.concatMap collectSelfCalls (exprChildren e)
                        selfCalls = collectSelfCalls innerExpr
                        collectReturnLeaves e = case stripCodegenWrappers e of
                          NeutralExpr (Branch branches def) ->
                            Array.concatMap (\(Pair _ b) -> collectReturnLeaves b) (NonEmptyArray.toArray branches) <> collectReturnLeaves def
                          NeutralExpr (Let _ _ _ b) -> collectReturnLeaves b
                          NeutralExpr (App fn callArgs)
                            | localVarName fn == Just nSan && NonEmptyArray.length callArgs == arity -> []
                          NeutralExpr (UncurriedApp fn callArgs)
                            | localVarName fn == Just nSan && Array.length callArgs == arity -> []
                          NeutralExpr (Fail _) -> []
                          other -> [ other ]
                        Tuple refinedArgTypes refinedRetType =
                          if Array.null entryCalls then Tuple allArgTypes retType
                          else
                            let stripAnyTyped (NeutralExpr (Typed ty inner))
                                  | codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType" = stripAnyTyped inner
                                stripAnyTyped (NeutralExpr (Syn.TypeApp inner _)) = stripAnyTyped inner
                                stripAnyTyped other = other
                                initCandidates = Array.mapWithIndex (\i pTy ->
                                  if codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType" then
                                    let entryTys = Array.mapMaybe (\callArgs ->
                                          map (\eArg -> inferTypeExpr currentMod aritiesMap globalClassFields bound (stripAnyTyped eArg)) (Array.index callArgs i)
                                        ) entryCalls
                                    in case Array.head entryTys of
                                      Just firstTy | Array.length entryTys == Array.length entryCalls && isRefinableConcrete firstTy ->
                                        let firstRepr = codegenExprTypeWithValueEnums valueEnums currentMod false firstTy
                                        in if Array.all (\t -> codegenExprTypeWithValueEnums valueEnums currentMod false t == firstRepr) entryTys
                                           then firstTy
                                           else pTy
                                      _ -> pTy
                                  else pTy
                                ) allArgTypes
                                inferRetFor cands =
                                  if codegenExprTypeWithValueEnums valueEnums currentMod true retType == "crate::UnknownType" then
                                    let rBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound (Array.zip dedupedParams cands)
                                        leaves = collectReturnLeaves innerExpr
                                        leafTys = map (\lf -> inferTypeExpr currentMod aritiesMap globalClassFields rBound (stripAnyTyped lf)) leaves
                                    in case Array.head leafTys of
                                      Just firstTy | isRefinableConcrete firstTy ->
                                        let firstRepr = codegenExprTypeWithValueEnums valueEnums currentMod true firstTy
                                        in if Array.all (\t -> codegenExprTypeWithValueEnums valueEnums currentMod true t == firstRepr) leafTys
                                           then firstTy
                                           else retType
                                      _ -> retType
                                  else retType
                                stabilize cands =
                                  let tRet = inferRetFor cands
                                      tBound0 = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound (Array.zip dedupedParams cands)
                                      tBound = Map.insert nSan (Func cands tRet) tBound0
                                  in Array.mapWithIndex (\i cand ->
                                    let orig = fromMaybe Any (Array.index allArgTypes i)
                                        pSan = sanitizeIdent (fromMaybe "" (Array.index dedupedParams i))
                                        candRepr = codegenExprTypeWithValueEnums valueEnums currentMod false cand
                                    in if codegenExprTypeWithValueEnums valueEnums currentMod false orig /= "crate::UnknownType" then orig
                                       else if candRepr == "crate::UnknownType" then orig
                                       else
                                         let okCall callArgs = case Array.index callArgs i of
                                               Just rArg ->
                                                 localVarName rArg == Just pSan
                                                   || codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields tBound (stripAnyTyped rArg)) == candRepr
                                               Nothing -> false
                                         in if Array.all okCall selfCalls then cand else orig
                                  ) cands
                                finalArgs = stabilize (stabilize initCandidates)
                                finalRet = inferRetFor finalArgs
                            in Tuple finalArgs finalRet
                        viewCandidate = intViewCandidate valueEnums currentMod aritiesMap globalClassFields bound capturedArr innerExpr
                        int32ViewContext = viewCandidate >>= \vc -> if vc.emitIntView then Just { source: vc.source, arg: "__purust_view", boxed: false, int32: true, elemVar: Nothing } else Nothing
                        intViewContext = viewCandidate >>= \vc -> if vc.emitIntView then Just { source: vc.source, arg: "__purust_view", boxed: false, int32: false, elemVar: Nothing } else Nothing
                        boxedViewContext = map (\vc -> { source: vc.source, arg: "__purust_view", boxed: true, int32: false, elemVar: Nothing }) viewCandidate
                        fnName = nSan <> "_impl"
                        paramPairs = Array.zip dedupedParams refinedArgTypes
                        workerStrBorrowParams = Set.fromFoldable $ Array.mapMaybe (\(Tuple i (Tuple p ty)) ->
                          let pSan = sanitizeIdent p
                          in if unwrapType ty == String && pSan /= "_"
                             && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns (Just { name: nSan, arity, safeIdx: i }) pSan innerExpr
                             then Just i
                             else Nothing
                        ) (Array.mapWithIndex Tuple paramPairs)
                        workerStrBorrowNames = Set.fromFoldable $ Array.mapMaybe (\(Tuple i (Tuple p _)) ->
                          if Set.member i workerStrBorrowParams then Just (sanitizeIdent p) else Nothing
                        ) (Array.mapWithIndex Tuple paramPairs)
                        flatMapFoldSpec =
                          if isJust viewCandidate || not (Set.isEmpty workerStrBorrowParams) || Array.null entryCalls then Nothing
                          else case extractInOrderMapFoldLetRec nSan dedupedParams innerExpr of
                            Just fmSpec ->
                              let allEntryFlat kind = Array.all (\cArgs -> case Array.index cArgs fmSpec.mapIdx >>= localVarName of
                                    Just nm -> Map.lookup nm reuseContext.flatMapVars == Just kind
                                    Nothing -> false) entryCalls
                              in if allEntryFlat FlatSortedMap then
                                   Just { accIdx: fmSpec.accIdx, mapIdx: fmSpec.mapIdx, accParam: fmSpec.accParam, stepExpr: fmSpec.stepExpr, flatKind: FlatSortedMap }
                                 else if allEntryFlat FlatStrHashMap then
                                   Just { accIdx: fmSpec.accIdx, mapIdx: fmSpec.mapIdx, accParam: fmSpec.accParam, stepExpr: fmSpec.stepExpr, flatKind: FlatStrHashMap }
                                 else if allEntryFlat FlatStrBorrowedHashMap then
                                   Just { accIdx: fmSpec.accIdx, mapIdx: fmSpec.mapIdx, accParam: fmSpec.accParam, stepExpr: fmSpec.stepExpr, flatKind: FlatStrBorrowedHashMap }
                                 else if allEntryFlat FlatStrIntBorrowedHashMap then
                                   Just { accIdx: fmSpec.accIdx, mapIdx: fmSpec.mapIdx, accParam: fmSpec.accParam, stepExpr: fmSpec.stepExpr, flatKind: FlatStrIntBorrowedHashMap }
                                 else if allEntryFlat FlatTupleHashMap then
                                   Just { accIdx: fmSpec.accIdx, mapIdx: fmSpec.mapIdx, accParam: fmSpec.accParam, stepExpr: fmSpec.stepExpr, flatKind: FlatTupleHashMap }
                                 else if allEntryFlat FlatTupleBorrowedIntHashMap then
                                   Just { accIdx: fmSpec.accIdx, mapIdx: fmSpec.mapIdx, accParam: fmSpec.accParam, stepExpr: fmSpec.stepExpr, flatKind: FlatTupleBorrowedIntHashMap }
                                 else Nothing
                            Nothing -> Nothing
                        innerBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound paramPairs
                        linearMapParam =
                          if isJust flatMapFoldSpec || isJust viewCandidate || not (Set.isEmpty workerStrBorrowParams) then Nothing
                          else analyzeLinearLoopMap valueEnums currentMod reuseContext.localOrdKinds aritiesMap globalClassFields innerBound nSan paramPairs innerExpr
                        roDenseMaps =
                          if isJust flatMapFoldSpec || isJust viewCandidate || not (Set.isEmpty workerStrBorrowParams) then []
                          else
                            let roCapPairs = Array.filter (\(Tuple c _) -> let cs = sanitizeIdent c in not (Map.member cs reuseContext.linearLoopMaps) && not (Map.member cs reuseContext.flatMapVars)) (map (\c -> Tuple c (fromMaybe Any (Map.lookup c bound))) capturedArr)
                            in analyzeRoDenseIntMaps valueEnums currentMod reuseContext.localOrdKinds reuseContext.roStrMapFns aritiesMap nSan roCapPairs innerExpr
                        stackListParam =
                          if isJust flatMapFoldSpec || isJust viewCandidate || not (Set.isEmpty workerStrBorrowParams) || Map.isEmpty reuseContext.localStackAdts then Nothing
                          else analyzeStackListParam valueEnums currentMod reuseContext.localStackAdts aritiesMap globalClassFields innerBound nSan paramPairs innerExpr
                        twoListQueueParam =
                          if isJust flatMapFoldSpec || isJust viewCandidate || isJust stackListParam || not (Set.isEmpty workerStrBorrowParams) || not (Map.member "Data_List_Types_Cons" aritiesMap) then Nothing
                          else analyzeTwoListQueueParam valueEnums currentMod reuseContext.localCtorHelpers aritiesMap globalClassFields innerBound nSan paramPairs innerExpr
                        linearMapInitCode =
                          (case linearMapParam of
                            Just lm -> emitLinearLoopMapInit currentMod lm
                            Nothing -> "")
                          <> String.joinWith "" (map (emitLinearLoopMapInit currentMod) roDenseMaps)
                          <> (case stackListParam of
                            Just sl -> emitStackListInit currentMod sl
                            Nothing -> "")
                          <> (case twoListQueueParam of
                            Just ql -> emitTwoListQueueInit renames reuseContext.knownRecordShapes currentMod ql
                            Nothing -> "")
                        stackListPopCode = case stackListParam of
                          Just sl -> emitStackListPop currentMod sl
                          Nothing -> ""
                        workerAdtBorrowParam =
                          if isJust flatMapFoldSpec || isJust linearMapParam || isJust stackListParam || isJust twoListQueueParam || isJust viewCandidate || not (Set.isEmpty workerStrBorrowParams) then Nothing
                          else
                            let isScalarRet ty = case unwrapType ty of
                                  Int -> true
                                  Number -> true
                                  Boolean -> true
                                  Char -> true
                                  String -> true
                                  _ -> false
                                retReprCheck = codegenExprTypeWithValueEnums valueEnums currentMod true refinedRetType
                                identOf' mbId lvl' = case mbId of
                                  Just (Ident nm') -> sanitizeIdent nm'
                                  Nothing -> "lvl_" <> show (unwrap lvl')
                                isBorrowedChildOfP targetRepr pName a =
                                  if localVarName a == Just pName then true
                                  else case stripCodegenWrappers a of
                                    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident bCn) _ fIdx))
                                      | localVarName base == Just pName ->
                                          let bMod = case mbMod of
                                                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                                Nothing -> currentMod
                                              bFqn = bMod <> "_" <> sanitizeIdent bCn
                                              declaredFieldTy = case Map.lookup bFqn aritiesMap of
                                                Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                                                Nothing -> Any
                                              fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false declaredFieldTy
                                          in fRepr == targetRepr || fRepr == "crate::UnknownType" || fRepr == "purust_core::Value"
                                    _ -> false
                                onlyBorrowedLocalAdt pName pIdx targetRepr = goB
                                  where
                                  goB e@(NeutralExpr syn') = case syn' of
                                    Typed _ inner -> goB inner
                                    Syn.TypeApp inner _ -> goB inner
                                    PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                                    Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                                    App fn as
                                      | localVarName fn == Just nSan && NonEmptyArray.length as == arity ->
                                          Array.all (\(Tuple idx a) -> if idx == pIdx then isBorrowedChildOfP targetRepr pName a else goB a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
                                    UncurriedApp fn as
                                      | localVarName fn == Just nSan && Array.length as == arity ->
                                          Array.all (\(Tuple idx a) -> if idx == pIdx then isBorrowedChildOfP targetRepr pName a else goB a) (Array.mapWithIndex Tuple as)
                                    Local mbId lvl' -> identOf' mbId lvl' /= pName && identOf' mbId lvl' /= nSan
                                    Let mbId lvl' v b -> goB v && (identOf' mbId lvl' == pName || identOf' mbId lvl' == nSan || goB b)
                                    Abs _ _ -> not (exprMentionsVar pName e) && not (exprMentionsVar nSan e)
                                    UncurriedAbs _ _ -> not (exprMentionsVar pName e) && not (exprMentionsVar nSan e)
                                    UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e) && not (exprMentionsVar nSan e)
                                    LetRec _ _ _ -> not (exprMentionsVar pName e) && not (exprMentionsVar nSan e)
                                    _ -> Array.all goB (exprChildren e)
                                constructsRepr' targetRepr = goC
                                  where
                                  goC e@(NeutralExpr syn') = case syn' of
                                    CtorSaturated (Qualified mbM _) _ (ProperName tNm) _ _ ->
                                      let m = case mbM of
                                            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                            Nothing -> currentMod
                                          r = "std::rc::Rc<" <> (if m == currentMod then "crate::" else "Purs_" <> m <> "::") <> sanitizeIdent tNm <> ">"
                                      in r == targetRepr || Array.any goC (exprChildren e)
                                    _ -> Array.any goC (exprChildren e)
                            in Array.findMap (\(Tuple i (Tuple p ty)) ->
                                 let pSan = sanitizeIdent p
                                     repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                                 in if pSan /= "_"
                                       && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
                                       && SCU.takeRight 1 repr == ">"
                                       && (isScalarRet refinedRetType || (retReprCheck /= repr && not (constructsRepr' repr innerExpr)))
                                       && onlyBorrowedLocalAdt pSan i repr innerExpr
                                    then Just { paramIdx: i, adtRepr: repr, innerAdt: SCU.dropRight 1 (SCU.drop 12 repr) }
                                    else Nothing
                               ) (Array.mapWithIndex Tuple paramPairs)
                        hasBorrowedStr = not (Set.isEmpty workerStrBorrowParams) || Array.any (\c -> Set.member c reuseContext.borrowedStrVars) capturedArr
                        hasBorrowedAdt = isJust workerAdtBorrowParam
                        ltDecl = case hasBorrowedStr, hasBorrowedAdt of
                          true, true -> "<'__ps, '__pa>"
                          true, false -> "<'__ps>"
                          false, true -> "<'__pa>"
                          false, false -> ""
                        strTyRef = if hasBorrowedStr then "&'__ps str" else "&str"
                        localUnboxedRet = case reuseContext.targetUnboxedRet of
                          Just uk
                            | isNothing flatMapFoldSpec
                            , isNothing viewCandidate
                            , isNothing workerAdtBorrowParam
                            , refinedRetMatchesUnboxed valueEnums currentMod aritiesMap refinedRetType uk -> Just uk
                          _ -> Nothing
                        workerAsciiParams =
                          if not (Map.member "Data_String_CodeUnits__charAt" aritiesMap || Map.member "Data_String_CodeUnits_slice" aritiesMap) || Set.isEmpty workerStrBorrowParams then []
                          else Array.filter (\i -> case Array.index dedupedParams i of
                            Just p -> paramIsInvariantInSelfCalls currentMod nSan i (sanitizeIdent p) innerExpr
                            Nothing -> false) (Array.sort (Array.fromFoldable workerStrBorrowParams))
                        capAsciiParams =
                          if isJust viewCandidate || isJust flatMapFoldSpec || isJust linearMapParam || isJust stackListParam || isJust twoListQueueParam then []
                          else Array.filter (\c -> Set.member c reuseContext.borrowedStrVars && Map.member c reuseContext.knownAsciiStrVars) capturedArr
                        workerReuseContext =
                          let workerAsciiMap = Map.fromFoldable $ Array.mapMaybe (\i ->
                                map (\p -> Tuple (sanitizeIdent p) ("__purust_ascii_" <> show i)) (Array.index dedupedParams i)
                              ) workerAsciiParams
                              capAsciiMap = Map.fromFoldable (map (\c -> Tuple c ("__purust_cap_ascii_" <> sanitizeIdent c)) capAsciiParams)
                              fnBaseCtx = boxCtx
                                { knownAsciiStrVars = capAsciiMap
                                , localCapAsciiLoops = if Array.null capAsciiParams then boxCtx.localCapAsciiLoops else Map.insert nSan capAsciiParams boxCtx.localCapAsciiLoops
                                , borrowedTupleVars = Map.empty
                                , borrowedFlagTupleVars = Map.empty
                                , intArraySliceVars = Map.empty
                                , int32SliceVars = Set.empty
                                , numArraySliceVars = Map.empty
                                , boxedArraySliceVars = Map.empty
                                , adtArraySliceVars = Map.empty
                                , countedLoopBounds = Nothing
                                , downcastAdtVars = Map.empty
                                , downcastMaybeAdtVars = Map.empty
                                , hoistedCtorFields = Map.empty
                                , provenIntCtorVars = Map.empty
                                , loopAlwaysOkCtor = Map.empty
                                , altFailJoin = Nothing
                                }
                              r1 = if Set.isEmpty workerStrBorrowParams then fnBaseCtx
                                   else fnBaseCtx
                                     { borrowedStrVars = Set.union fnBaseCtx.borrowedStrVars workerStrBorrowNames
                                     , localStrBorrowLoops = Map.insert nSan workerStrBorrowParams fnBaseCtx.localStrBorrowLoops
                                     , localStrAsciiLoops = if Array.null workerAsciiParams then fnBaseCtx.localStrAsciiLoops else Map.insert nSan workerAsciiParams fnBaseCtx.localStrAsciiLoops
                                     , knownAsciiStrVars = Map.union workerAsciiMap capAsciiMap
                                     }
                              r2 = case workerAdtBorrowParam of
                                Just ab ->
                                  let pSan = sanitizeIdent (fromMaybe "" (Array.index dedupedParams ab.paramIdx))
                                  in r1
                                    { borrowedAdtVars = Set.insert pSan r1.borrowedAdtVars
                                    , localAdtBorrowLoops = Map.insert nSan ab r1.localAdtBorrowLoops
                                    }
                                Nothing -> r1
                              r3 = case linearMapParam of
                                Just lm -> r2 { linearLoopMaps = Map.insert lm.paramName { kind: lm.kind, varName: lm.varName } r2.linearLoopMaps }
                                Nothing -> r2
                              r4 = Array.foldl (\r rm -> r { linearLoopMaps = Map.insert rm.paramName { kind: rm.kind, varName: rm.varName } r.linearLoopMaps }) r3 roDenseMaps
                              r5 = case stackListParam of
                                Just sl -> r4 { stackListParams = Map.insert sl.paramName sl r4.stackListParams }
                                Nothing -> r4
                              r6 = case twoListQueueParam of
                                Just ql -> r5 { twoListQueues = Map.insert ql.paramName ql r5.twoListQueues }
                                Nothing -> r5
                          in case localUnboxedRet of
                            Just uk -> r6 { targetUnboxedRet = Just uk, unboxedLocalRecs = Map.insert nSan uk r6.unboxedLocalRecs }
                            Nothing -> r6
                        bodyReuseContext =
                          let r0 = if Array.null capAsciiParams then reuseContext
                                   else reuseContext { localCapAsciiLoops = Map.insert nSan capAsciiParams reuseContext.localCapAsciiLoops }
                              r1 = if Set.isEmpty workerStrBorrowParams then r0
                                   else r0
                                     { localStrBorrowLoops = Map.insert nSan workerStrBorrowParams r0.localStrBorrowLoops
                                     , localStrAsciiLoops = if Array.null workerAsciiParams then r0.localStrAsciiLoops else Map.insert nSan workerAsciiParams r0.localStrAsciiLoops
                                     }
                              r2 = case workerAdtBorrowParam of
                                Just ab -> r1 { localAdtBorrowLoops = Map.insert nSan ab r1.localAdtBorrowLoops }
                                Nothing -> r1
                              r3 = case flatMapFoldSpec of
                                Just fmSpec -> r2 { flatMapFoldLoops = Map.insert nSan { mapIdx: fmSpec.mapIdx, flatKind: fmSpec.flatKind } r2.flatMapFoldLoops }
                                Nothing -> r2
                          in case localUnboxedRet of
                            Just uk -> r3 { unboxedLocalRecs = Map.insert nSan uk r3.unboxedLocalRecs }
                            Nothing -> r3
                        capturedArgs = map (\c ->
                          let tyStr = if Set.member c reuseContext.borrowedStrVars then strTyRef
                                      else codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                          in "mut " <> sanitizeIdent c <> ": " <> tyStr) capturedArr
                        funcArgs = Array.mapWithIndex (\i (Tuple p ty) ->
                          let tyStr = if Set.member i workerStrBorrowParams then strTyRef
                                      else case workerAdtBorrowParam of
                                        Just ab | i == ab.paramIdx -> "&'__pa " <> ab.innerAdt
                                        _ -> codegenExprTypeWithValueEnums valueEnums currentMod false ty
                          in "mut " <> sanitizeIdent p <> ": " <> tyStr) paramPairs
                        capAsciiDecls = map (\c -> "__purust_cap_ascii_" <> sanitizeIdent c <> ": bool") capAsciiParams
                        asciiWorkerArgs = map (\i -> "__purust_ascii_" <> show i <> ": bool") workerAsciiParams
                        allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs <> capAsciiDecls <> asciiWorkerArgs)
                        workerLoop = Just { name: nSan, params: dedupedParams, view: Nothing, tco: true, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                        view32Loop = Just { name: nSan, params: dedupedParams, view: int32ViewContext, tco: true, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                        viewLoop = Just { name: nSan, params: dedupedParams, view: intViewContext, tco: true, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                        bviewLoop = Just { name: nSan, params: dedupedParams, view: boxedViewContext, tco: true, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                        capPairs = map (\c -> Tuple c (fromMaybe Any (Map.lookup c bound))) capturedArr
                        trmcListFilterSpec =
                          if isJust flatMapFoldSpec || isJust linearMapParam || isJust stackListParam || isJust twoListQueueParam || isJust viewCandidate || isJust localUnboxedRet || not (Set.isEmpty workerStrBorrowParams) || isJust workerAdtBorrowParam then Nothing
                          else analyzeTrmcListFilter valueEnums currentMod aritiesMap nSan paramPairs capPairs refinedRetType innerExpr
                        i32Names = if isNothing trmcListFilterSpec && hasTailSelfCall currentMod workerLoop innerExpr then selectInt32LoopVars currentMod nSan paramPairs capPairs innerExpr else []
                        i32Set = Set.fromFoldable i32Names
                        loopBodyAlive = Set.fromFoldable capturedArr
                        loopVarying = varyingLoopParams currentMod nSan dedupedParams innerExpr
                        asciiHoist = hoistLoopAsciiStrs currentMod workerReuseContext innerBound loopVarying innerExpr
                        mbAlwaysOkCtor =
                          if isJust flatMapFoldSpec || isJust linearMapParam || isJust stackListParam || isJust twoListQueueParam || isJust viewCandidate || isJust trmcListFilterSpec then Nothing
                          else if allNonRecLeavesHaveCtor currentMod nSan (Array.length dedupedParams) "Right" innerExpr then Just "Right"
                          else if allNonRecLeavesHaveCtor currentMod nSan (Array.length dedupedParams) "Just" innerExpr then Just "Just"
                          else Nothing
                        workerReuseWithAscii = case mbAlwaysOkCtor of
                          Just okC -> asciiHoist.reuse { loopAlwaysOkCtor = Map.insert nSan okC asciiHoist.reuse.loopAlwaysOkCtor }
                          Nothing -> asciiHoist.reuse
                        renderLoopBodyWith curReuse loopCtx =
                          let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse loopCtx aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
                              bTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr
                          in if continuesLoop currentMod loopCtx innerExpr || isJust localUnboxedRet then raw
                             else boxUnbox renames valueEnums globalClassFields currentMod refinedRetType bTy raw
                        renderCyclicViewLoop lCtx fallbackI32 =
                          case viewCandidate, lCtx of
                            Just vc, Just l | not (Array.null i32Names) ->
                              case l.view, analyzeCyclicViewLoop currentMod nSan paramPairs capPairs i32Set vc.source innerExpr of
                                Just vw, Just cyc ->
                                  let cycView = vw { elemVar = Just { idxVar: cyc.idxVar, elVar: "__cyc_el" } }
                                      cycLoopCtx = Just (l { view = Just cycView, tco = false, int32Vars = i32Set })
                                      Tuple letDecls cycBound = Array.foldl (\(Tuple code curB) lt ->
                                        let lTy = inferTypeExpr currentMod aritiesMap globalClassFields curB lt.val
                                            lAlive = Set.union loopBodyAlive (Set.fromFoldable (map _.paramName cyc.accUpdates))
                                            lRaw = emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii cycLoopCtx aritiesMap globalClassFields curB lAlive false lt.val
                                        in Tuple (code <> "                    let mut " <> lt.name <> " = " <> lRaw <> ";\n") (Map.insert lt.name lTy curB)
                                      ) (Tuple "" innerBound) cyc.keptLets
                                      accTmps = Array.mapWithIndex (\i u ->
                                        let tmpNm = "__cyc_tmp_" <> show i
                                            subVars = Array.foldl (\s u2 -> Set.union s (freeVariables u2.argExpr)) loopBodyAlive (Array.drop (i + 1) cyc.accUpdates)
                                        in if Set.member u.paramName i32Set then
                                             "                    let " <> tmpNm <> ": i32 = " <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii cycLoopCtx aritiesMap globalClassFields cycBound subVars u.argExpr <> ";\n"
                                           else
                                             let raw = emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii cycLoopCtx aritiesMap globalClassFields cycBound subVars false u.argExpr
                                                 aTy = inferTypeExpr currentMod aritiesMap globalClassFields cycBound u.argExpr
                                             in "                    let " <> tmpNm <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod u.paramTy aTy raw <> ";\n"
                                      ) cyc.accUpdates
                                      accAssigns = Array.mapWithIndex (\i u ->
                                        "                    " <> u.paramName <> " = __cyc_tmp_" <> show i <> ";\n"
                                      ) cyc.accUpdates
                                      exitRaw = emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii (Just (l { tco = false, int32Vars = i32Set })) aritiesMap globalClassFields innerBound loopBodyAlive false cyc.exitExpr
                                      exitTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound cyc.exitExpr
                                      exitFinal = if isJust localUnboxedRet then exitRaw else boxUnbox renames valueEnums globalClassFields currentMod refinedRetType exitTy exitRaw
                                  in "if " <> cyc.remVar <> " >= 0_i32 && " <> cyc.idxVar <> " >= 0_i32 && " <> cyc.boundVar <> " > 0_i32 && " <> cyc.idxVar <> " < " <> cyc.boundVar <> " && (" <> cyc.boundVar <> " as usize) <= " <> vw.arg <> ".len() {\n" <>
                                     "                while " <> cyc.remVar <> " > 0_i32 {\n" <>
                                     "                    let __cyc_chunk: i32 = " <> cyc.remVar <> ".min(" <> cyc.boundVar <> " - " <> cyc.idxVar <> ");\n" <>
                                     "                    let __cyc_start: usize = " <> cyc.idxVar <> " as usize;\n" <>
                                     "                    let __cyc_end: usize = (" <> cyc.idxVar <> " + __cyc_chunk) as usize;\n" <>
                                     "                    for __cyc_el in &" <> vw.arg <> "[__cyc_start..__cyc_end] {\n" <>
                                     letDecls <> String.joinWith "" accTmps <> String.joinWith "" accAssigns <>
                                     "                    }\n" <>
                                     "                    " <> cyc.remVar <> " -= __cyc_chunk;\n" <>
                                     "                    " <> cyc.idxVar <> " += __cyc_chunk;\n" <>
                                     "                    if " <> cyc.idxVar <> " == " <> cyc.boundVar <> " { " <> cyc.idxVar <> " = 0_i32; }\n" <>
                                     "                }\n" <>
                                     "                " <> exitFinal <> "\n" <>
                                     "            } else {\n" <>
                                     "                " <> fallbackI32 <> "\n" <>
                                     "            }"
                                _, _ -> fallbackI32
                            _, _ -> fallbackI32
                        renderWrappedLoop lCtx =
                          let wrapSl = if isJust viewCandidate then (\f -> f workerReuseWithAscii)
                                       else wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields workerReuseWithAscii innerBound loopVarying innerExpr
                              loopHead = if isJust mbAlwaysOkCtor then "'__purust_tco_" <> nSan <> ": loop {\n            " else "loop {\n            "
                              b64 = asciiHoist.decls <> wrapSl (\r -> loopHead <> stackListPopCode <> "break " <> renderLoopBodyWith r lCtx <> ";\n        }")
                              b32Raw = if Array.null i32Names then "" else asciiHoist.decls <> wrapSl (\r -> loopHead <> stackListPopCode <> "break " <> renderLoopBodyWith r (map (\l -> l { int32Vars = i32Set }) lCtx) <> ";\n        }")
                              b32 = if Array.null i32Names then "" else renderCyclicViewLoop lCtx b32Raw
                          in Tuple b64 b32
                        Tuple boxedBody wrappedBodyI32 = renderWrappedLoop workerLoop
                        retTyStr = case localUnboxedRet of
                          Just uk -> unboxedRetRustType valueEnums currentMod uk
                          Nothing -> codegenExprTypeWithValueEnums valueEnums currentMod true refinedRetType
                        boxedView32BodyMb = case int32ViewContext of
                          Just _ -> Just (renderWrappedLoop view32Loop)
                          Nothing -> Nothing
                        boxedViewBodyMb = case intViewContext of
                          Just _ -> Just (renderWrappedLoop viewLoop)
                          Nothing -> Nothing
                        boxedBViewBodyMb = case boxedViewContext of
                          Just _ -> Just (renderWrappedLoop bviewLoop)
                          Nothing -> Nothing
                        dropViewSource = case viewCandidate of
                          Just vc ->
                            let srcSan = sanitizeIdent vc.source
                                usedInView32 = case boxedView32BodyMb of
                                  Just (Tuple a b) -> containsIdentifier srcSan a || containsIdentifier srcSan b
                                  Nothing -> false
                                usedInView = case boxedViewBodyMb of
                                  Just (Tuple a b) -> containsIdentifier srcSan a || containsIdentifier srcSan b
                                  Nothing -> false
                                usedInBView = case boxedBViewBodyMb of
                                  Just (Tuple a b) -> containsIdentifier srcSan a || containsIdentifier srcSan b
                                  Nothing -> false
                            in not usedInView32 && not usedInView && not usedInBView
                          Nothing -> false
                        viewCapturedArgs = case viewCandidate of
                          Just vc | dropViewSource ->
                            map (\c ->
                              let tyStr = if Set.member c reuseContext.borrowedStrVars then strTyRef
                                          else codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                              in "mut " <> sanitizeIdent c <> ": " <> tyStr)
                              (Array.filter (_ /= vc.source) capturedArr)
                          _ -> capturedArgs
                        viewAllArgsCode = String.joinWith ", " (viewCapturedArgs <> funcArgs)
                        fnCode = case flatMapFoldSpec of
                          Just fmSpec ->
                            let accTy = fromMaybe Any (Array.index refinedArgTypes fmSpec.accIdx)
                                mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                                fmFuncArgs = Array.mapWithIndex (\i (Tuple p ty) ->
                                  if i == fmSpec.mapIdx then
                                    case fmSpec.flatKind of
                                      FlatStrHashMap ->
                                        "__fm_hm: &std::collections::HashMap<" <> mapPfx <> "__PurustFlatStrKey, crate::UnknownType, purust_core::PurustFxBuildHasher>"
                                      FlatStrBorrowedHashMap ->
                                        "__fm_hm: &std::collections::HashMap<&str, crate::UnknownType, purust_core::PurustFxBuildHasher>"
                                      FlatStrIntBorrowedHashMap ->
                                        "__fm_hm: &std::collections::HashMap<&str, i64, purust_core::PurustFxBuildHasher>"
                                      FlatTupleHashMap ->
                                        "__fm_hm: &std::collections::HashMap<(i64, " <> mapPfx <> "__PurustFlatStrKey), crate::UnknownType, purust_core::PurustFxBuildHasher>"
                                      FlatTupleBorrowedIntHashMap ->
                                        "__fm_hm: &std::collections::HashMap<(i64, &str), i64, purust_core::PurustFxBuildHasher>"
                                      _ ->
                                        "__fm_slice: &[(crate::UnknownType, crate::UnknownType)]"
                                  else "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs
                                fmAllArgs = String.joinWith ", " (capturedArgs <> fmFuncArgs)
                                tuplePfx = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
                                rewriteTupleKeyProj e@(NeutralExpr syn') = case syn' of
                                  Typed ty inner -> NeutralExpr (Typed ty (rewriteTupleKeyProj inner))
                                  Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (rewriteTupleKeyProj inner) t)
                                  Accessor base (GetCtorField _ _ _ (Ident "Tuple") _ fIdx)
                                    | localVarName base == Just "__fm_k" ->
                                        if fIdx == 0 then NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident "__fm_k0")) (Level (-901)))))
                                        else if fIdx == 1 then NeutralExpr (Typed String (NeutralExpr (Local (Just (Ident "__fm_k1")) (Level (-902)))))
                                        else e
                                  Accessor base acc -> NeutralExpr (Accessor (rewriteTupleKeyProj base) acc)
                                  PrimOp (Op1 op1 a) -> NeutralExpr (PrimOp (Op1 op1 (rewriteTupleKeyProj a)))
                                  PrimOp (Op2 op2 a b) -> NeutralExpr (PrimOp (Op2 op2 (rewriteTupleKeyProj a) (rewriteTupleKeyProj b)))
                                  App fn args -> NeutralExpr (App (rewriteTupleKeyProj fn) (map rewriteTupleKeyProj args))
                                  UncurriedApp fn args -> NeutralExpr (UncurriedApp (rewriteTupleKeyProj fn) (map rewriteTupleKeyProj args))
                                  CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (rewriteTupleKeyProj v)) fs))
                                  Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map rewriteTupleKeyProj xs)))
                                  Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (rewriteTupleKeyProj v)) ps)))
                                  Branch ps d -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (rewriteTupleKeyProj c) (rewriteTupleKeyProj b)) ps) (rewriteTupleKeyProj d))
                                  Let lId lLvl lVal lBody ->
                                    let lNm = case lId of
                                          Just (Ident ln) -> sanitizeIdent ln
                                          Nothing -> "lvl_" <> show (unwrap lLvl)
                                    in if lNm == "__fm_k" || lNm == "__fm_k0" || lNm == "__fm_k1"
                                         then NeutralExpr (Let lId lLvl (rewriteTupleKeyProj lVal) lBody)
                                         else NeutralExpr (Let lId lLvl (rewriteTupleKeyProj lVal) (rewriteTupleKeyProj lBody))
                                  _ -> e
                                isFlatTupleKind = fmSpec.flatKind == FlatTupleHashMap || fmSpec.flatKind == FlatTupleBorrowedIntHashMap
                                isFlatIntValKind = fmSpec.flatKind == FlatStrIntBorrowedHashMap || fmSpec.flatKind == FlatTupleBorrowedIntHashMap
                                rewrittenTupleStep = if isFlatTupleKind then rewriteTupleKeyProj fmSpec.stepExpr else fmSpec.stepExpr
                                rewrittenTupleFvs = freeVariables rewrittenTupleStep
                                canScalarTupleK = isFlatTupleKind
                                  && Set.member "__fm_k" (freeVariables fmSpec.stepExpr)
                                  && not (Set.member "__fm_k" rewrittenTupleFvs)
                                  && (not (Set.member "__fm_k1" rewrittenTupleFvs) || strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_k1" rewrittenTupleStep)
                                effStepExpr = if canScalarTupleK then rewrittenTupleStep else fmSpec.stepExpr
                                stepFvs = freeVariables effStepExpr
                                usesK = Set.member "__fm_k" stepFvs
                                usesV = Set.member "__fm_v" stepFvs
                                kBorrowStr = usesK && not isFlatTupleKind && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_k" effStepExpr
                                vBorrowStr = usesV && not isFlatIntValKind && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_v" effStepExpr
                                fmBound0 = Map.insert fmSpec.accParam accTy bound
                                fmBound1 =
                                  if canScalarTupleK then
                                    Map.insert "__fm_k0" Int (Map.insert "__fm_k1" String fmBound0)
                                  else if usesK then Map.insert "__fm_k" (if kBorrowStr then String else Any) fmBound0
                                  else fmBound0
                                fmBound2 = if usesV then Map.insert "__fm_v" (if isFlatIntValKind then Int else if vBorrowStr then String else Any) fmBound1 else fmBound1
                                fmReuse0 = reuseContext
                                  { borrowedStrVars =
                                      let s0 = if kBorrowStr then Set.insert "__fm_k" reuseContext.borrowedStrVars else reuseContext.borrowedStrVars
                                          s1 = if canScalarTupleK then Set.insert "__fm_k1" s0 else s0
                                      in if vBorrowStr then Set.insert "__fm_v" s1 else s1
                                  }
                                fmStepAlive = Set.delete "__fm_k0" (Set.delete "__fm_k1" (Set.delete "__fm_k" (Set.delete "__fm_v" (Set.delete fmSpec.accParam (Set.union loopBodyAlive stepFvs)))))
                                stepRaw = emitExpr renames valueEnums currentMod allZeroArity fmReuse0 Nothing aritiesMap globalClassFields fmBound2 fmStepAlive false effStepExpr
                                stepTy = inferTypeExpr currentMod aritiesMap globalClassFields fmBound2 effStepExpr
                                stepFinal = boxUnbox renames valueEnums globalClassFields currentMod accTy stepTy stepRaw
                                kBind = if not usesK then ""
                                        else if fmSpec.flatKind == FlatStrHashMap || fmSpec.flatKind == FlatStrBorrowedHashMap || fmSpec.flatKind == FlatStrIntBorrowedHashMap then
                                          if kBorrowStr then "let mut __fm_k: &str = __fm_k_ref;\n            "
                                          else "let mut __fm_k: crate::UnknownType = purust_core::Value::String(__fm_k_ref.to_owned());\n            "
                                        else if isFlatTupleKind then
                                          "let mut __fm_k: crate::UnknownType = purust_core::Value::ClassShared(std::rc::Rc::new(" <> tuplePfx <> "::Tuple(crate::mk_int(__fm_k0), purust_core::Value::String(__fm_k1.to_owned()))));\n            "
                                        else if kBorrowStr then "let mut __fm_k: &str = __fm_k_ref.unwrap_string_ref();\n            "
                                        else "let mut __fm_k: crate::UnknownType = __fm_k_ref.clone();\n            "
                                vBind = if not usesV then ""
                                        else if isFlatIntValKind then "let mut __fm_v: i64 = __fm_v_ref;\n            "
                                        else if vBorrowStr then "let mut __fm_v: &str = __fm_v_ref.unwrap_string_ref();\n            "
                                        else "let mut __fm_v: crate::UnknownType = __fm_v_ref.clone();\n            "
                                retFinal = boxUnbox renames valueEnums globalClassFields currentMod refinedRetType accTy fmSpec.accParam
                                iterHeader = case fmSpec.flatKind of
                                  FlatStrHashMap -> "for (_, __fm_k_ref, __fm_v_ref) in " <> mapPfx <> "__purust_strhm_sorted_refs(__fm_hm).into_iter() {"
                                  FlatStrBorrowedHashMap -> "for (_, __fm_k_ref, __fm_v_ref) in " <> mapPfx <> "__purust_strref_hm_sorted_refs(__fm_hm).into_iter() {"
                                  FlatStrIntBorrowedHashMap -> "for (_, __fm_k_ref, __fm_v_ref) in " <> mapPfx <> "__purust_strref_i64hm_sorted_refs(__fm_hm).into_iter() {"
                                  FlatTupleHashMap -> "for (__fm_k0, _, __fm_k1, __fm_v_ref) in " <> mapPfx <> "__purust_tuplehm_sorted_refs(__fm_hm).into_iter() {"
                                  FlatTupleBorrowedIntHashMap -> "for (__fm_k0, _, __fm_k1, __fm_v_ref) in " <> mapPfx <> "__purust_tupleref_i64hm_sorted_refs(__fm_hm).into_iter() {"
                                  _ -> "for (__fm_k_ref, __fm_v_ref) in __fm_slice.iter() {"
                            in "fn " <> fnName <> "(" <> fmAllArgs <> ") -> " <> retTyStr <> " {\n        " <> iterHeader <> "\n            " <> kBind <> vBind <> fmSpec.accParam <> " = " <> stepFinal <> ";\n        }\n        " <> retFinal <> "\n    }"
                          Nothing -> case trmcListFilterSpec of
                            Just tfSpec ->
                              emitTrmcListFilter emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields innerBound capturedArr fnName ltDecl allArgsCode retTyStr tfSpec
                            Nothing -> "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> linearMapInitCode <> wrapInt32LoopBodies i32Names wrappedBodyI32 boxedBody <> "\n    }"
                        viewFnCode =
                          (case boxedView32BodyMb of
                            Just (Tuple boxedViewBody boxedViewBodyI32) -> "fn " <> fnName <> "_view32" <> ltDecl <> "(__purust_view: &[i32], " <> viewAllArgsCode <> ") -> " <> retTyStr <> " {\n        " <> wrapInt32LoopBodies i32Names boxedViewBodyI32 boxedViewBody <> "\n    }\n    "
                            Nothing -> "")
                          <> (case boxedViewBodyMb of
                            Just (Tuple boxedViewBody boxedViewBodyI32) -> "fn " <> fnName <> "_view" <> ltDecl <> "(__purust_view: &[i64], " <> viewAllArgsCode <> ") -> " <> retTyStr <> " {\n        " <> wrapInt32LoopBodies i32Names boxedViewBodyI32 boxedViewBody <> "\n    }\n    "
                            Nothing -> "")
                          <> (case boxedBViewBodyMb of
                            Just (Tuple boxedBViewBody boxedBViewBodyI32) -> "fn " <> fnName <> "_bview" <> ltDecl <> "(__purust_view: &[purust_core::Value], " <> viewAllArgsCode <> ") -> " <> retTyStr <> " {\n        " <> wrapInt32LoopBodies i32Names boxedBViewBodyI32 boxedBViewBody <> "\n    }"
                            Nothing -> "")
                        emitDirectCall callArgs aliveAfterCall =
                          let argsFree = map freeVariables callArgs
                              allArgsFvs = Array.foldl Set.union Set.empty argsFree
                              aliveForCaps = Set.union aliveAfterCall allArgsFvs
                              capDecls = Array.mapWithIndex (\i c ->
                                let cSan = sanitizeIdent c
                                    exprStr = if Set.member c reuseContext.borrowedStrVars then cSan
                                              else if Set.member c aliveForCaps then cSan <> ".clone()" else cSan
                                in "let __lr_cap_" <> show i <> " = " <> exprStr <> ";"
                              ) capturedArr
                              argDecls = Array.mapWithIndex (\i arg ->
                                let subVars = Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)
                                    aAlive = Set.union aliveAfterCall subVars
                                in if Set.member i workerStrBorrowParams then
                                     case stripCodegenWrappers arg of
                                       NeutralExpr (Lit (LitString s)) -> "let __lr_arg_" <> show i <> ": &str = " <> rustStrLiteral s <> ";"
                                       _ -> case localVarName arg of
                                         Just nm | Set.member nm reuseContext.borrowedStrVars -> "let __lr_arg_" <> show i <> ": &str = " <> nm <> ";"
                                         Just nm | map unwrapType (Map.lookup nm bound) == Just String -> "let __lr_arg_" <> show i <> ": &str = " <> nm <> ".as_str();"
                                         _ ->
                                           let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                                               aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                           in "let __lr_arg_own_" <> show i <> ": String = " <> boxUnbox renames valueEnums globalClassFields currentMod String aTy aRaw <> "; let __lr_arg_" <> show i <> ": &str = __lr_arg_own_" <> show i <> ".as_str();"
                                   else if map _.mapIdx flatMapFoldSpec == Just i then
                                     case flatMapFoldSpec, localVarName arg of
                                       Just fm, Just fmNm ->
                                         "let __lr_arg_" <> show i <> " = " <> (if fm.flatKind == FlatSortedMap then fmNm <> ".as_slice()" else "&" <> fmNm) <> ";"
                                       _, _ -> ""
                                   else case workerAdtBorrowParam of
                                     Just ab | i == ab.paramIdx ->
                                       case localVarName arg of
                                         Just nm | Set.member nm reuseContext.borrowedAdtVars -> "let __lr_arg_" <> show i <> ": &" <> ab.innerAdt <> " = " <> nm <> ";"
                                         Just nm | codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == ab.adtRepr ->
                                           "let __lr_arg_" <> show i <> ": &" <> ab.innerAdt <> " = " <> nm <> ".as_ref();"
                                         _ ->
                                           let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                                               aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                               pTy = fromMaybe Any (Array.index refinedArgTypes i)
                                           in "let __lr_arg_own_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy aTy aRaw <> "; let __lr_arg_" <> show i <> ": &" <> ab.innerAdt <> " = __lr_arg_own_" <> show i <> ".as_ref();"
                                     _ ->
                                       let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                                           aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                           pTy = fromMaybe Any (Array.index refinedArgTypes i)
                                       in "let __lr_arg_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy aTy aRaw <> ";"
                              ) callArgs
                              capRefs = Array.mapWithIndex (\i _ -> "__lr_cap_" <> show i) capturedArr
                              argRefs = Array.mapWithIndex (\i _ -> "__lr_arg_" <> show i) callArgs
                              capAsciiRefs = map (\c -> fromMaybe (c <> ".is_ascii()") (Map.lookup c reuseContext.knownAsciiStrVars)) capAsciiParams
                              asciiRefs = map (\i -> case Array.index callArgs i >>= localVarName >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                                Just av -> av
                                Nothing -> "__lr_arg_" <> show i <> ".is_ascii()") workerAsciiParams
                              allRefs = String.joinWith ", " (capRefs <> argRefs <> capAsciiRefs <> asciiRefs)
                              viewRefsFor srcIdx =
                                let vCapRefs = if dropViewSource
                                      then Array.mapMaybe (\(Tuple i r) -> if i == srcIdx then Nothing else Just r) (Array.mapWithIndex Tuple capRefs)
                                      else capRefs
                                in String.joinWith ", " (vCapRefs <> argRefs)
                              callSite = case viewCandidate of
                                Just vc ->
                                  case Array.findIndex (_ == vc.source) capturedArr of
                                    Just srcIdx | vc.emitIntView && dropViewSource ->
                                      "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int32_array_slice_now() { " <> fnName <> "_view32(__purust_items, " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int_array_slice_now() { " <> fnName <> "_view(__purust_items, " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_slice_now() { " <> fnName <> "_bview(__purust_items, " <> viewRefsFor srcIdx <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
                                    Just srcIdx | vc.emitIntView ->
                                      "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int32_array_now() { " <> fnName <> "_view32(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int_array_now() { " <> fnName <> "_view(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
                                    Just srcIdx | dropViewSource ->
                                      "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_slice_now() { " <> fnName <> "_bview(__purust_items, " <> viewRefsFor srcIdx <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
                                    Just srcIdx ->
                                      "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
                                    Nothing -> fnName <> "(" <> allRefs <> ")"
                                Nothing -> fnName <> "(" <> allRefs <> ")"
                          in "{\n        " <> String.joinWith "\n        " (capDecls <> argDecls) <> "\n        " <> callSite <> "\n    }"
                    in case matchBodyCall of
                      Just (Left callArgs) ->
                        let expectedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound body
                            rawDirect = emitDirectCall callArgs alive
                            directCall = case localUnboxedRet, reuseContext.targetUnboxedRet of
                              Just lk, Just tk -> convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod lk tk rawDirect
                              Nothing, Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) refinedRetType rawDirect)
                              _, Nothing -> boxUnbox renames valueEnums globalClassFields currentMod expectedTy refinedRetType rawDirect
                        in Just ("{\n    " <> fnCode <> "\n    " <> viewFnCode <> "\n    " <> directCall <> "\n}")
                      Just (Right { bMbId, bLvl, callExpr, callArgs, restBody }) ->
                        let bName = case bMbId of
                              Just (Ident bn) -> sanitizeIdent bn
                              Nothing -> "lvl_" <> show (unwrap bLvl)
                            restVars = freeVariables restBody
                            callTy = inferTypeExpr currentMod aritiesMap globalClassFields bound callExpr
                            rawDirect = emitDirectCall callArgs (Set.union alive restVars)
                            directCall = case localUnboxedRet of
                              Just _ -> rawDirect
                              Nothing -> boxUnbox renames valueEnums globalClassFields currentMod callTy refinedRetType rawDirect
                            deadStmt = if Set.member bName restVars then "" else "    drop(" <> bName <> ");\n"
                            restBound = Map.insert bName callTy bound
                            restMbLoop = case newMbLoop of
                              Just l | l.name == bName -> Nothing
                              _ -> newMbLoop
                            restReuse = case localUnboxedRet of
                              Just uk -> reuseContext { unboxedVars = Map.insert bName uk reuseContext.unboxedVars }
                              Nothing -> reuseContext { unboxedVars = Map.delete bName reuseContext.unboxedVars }
                            restCode = emitExpr renames valueEnums currentMod allZeroArity restReuse restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock restBody
                        in Just ("{\n    " <> fnCode <> "\n    " <> viewFnCode <> "\n    let mut " <> bName <> " = " <> directCall <> ";\n" <> deadStmt <> "    " <> restCode <> "\n}")
                      Nothing | directSelfCallsOnly nSan arity body ->
                        let bodyLoop = Just { name: nSan, params: dedupedParams, view: Nothing, tco: false, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                            bodyAlive = Set.union alive (Set.fromFoldable capturedArr)
                            bodyCode = emitExpr renames valueEnums currentMod allZeroArity bodyReuseContext bodyLoop aritiesMap globalClassFields bound bodyAlive inEffectBlock body
                        in Just ("{\n    " <> fnCode <> "\n    " <> bodyCode <> "\n}")
                      Nothing | inEffectBlock
                              , NeutralExpr (EffectPure pureInner) <- stripCodegenWrappers body
                              , directSelfCallsOnly nSan arity pureInner ->
                        let bodyLoop = Just { name: nSan, params: dedupedParams, view: Nothing, tco: false, impl: Just { name: fnName, result: refinedRetType, paramTypes: refinedArgTypes }, captures: map sanitizeIdent capturedArr, int32Vars: Set.empty }
                            bodyAlive = Set.union alive (Set.fromFoldable capturedArr)
                            pureCode = emitExpr renames valueEnums currentMod allZeroArity bodyReuseContext bodyLoop aritiesMap globalClassFields bound bodyAlive false pureInner
                            pureTy = inferTypeExpr currentMod aritiesMap globalClassFields bound pureInner
                            boxedPure = boxUnbox renames valueEnums globalClassFields currentMod Any pureTy pureCode
                        in Just ("{\n    " <> fnCode <> "\n    " <> boxedPure <> "\n}")
                      Nothing -> Nothing
              in if needsSelfValue then Nothing else emitWorkerAndBody
            _ -> Nothing
        _ -> Nothing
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
              blockedCaptureVars = Set.unions
                [ reuseContext.borrowedAdtVars
                , reuseContext.stackStrVars
                , reuseContext.borrowedRcAdtVars
                , reuseContext.borrowedRefValVars
                , loopInt32Vars mbLoop
                , Map.keys reuseContext.flatMapVars
                , Map.keys reuseContext.linearLoopMaps
                , Map.keys reuseContext.stackListParams
                , Map.keys reuseContext.twoListQueues
                , Map.keys reuseContext.intRefVars
                , Map.keys reuseContext.intSTArrVars
                , Map.keys reuseContext.intArraySliceVars
                , Map.keys reuseContext.numArraySliceVars
                , Map.keys reuseContext.scalarizedRecExitVars
                , Map.keys reuseContext.unboxedVars
                , Map.keys reuseContext.hoParamVars
                ]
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
                   ltDecl = if hasBorrowedStr then "<'__ps>" else ""
                   strTyRef = if hasBorrowedStr then "&'__ps str" else "&str"
                   groupEntries = Map.fromFoldable (map (\it ->
                     let isEff = Set.member it.nSan effNamesSet
                         isST = Set.member it.nSan stNamesSet
                     in Tuple it.nSan
                          { fnName: it.nSan <> "_impl"
                          , captures: groupCaptures
                          , paramTypes: it.lrInfo.argTypes
                          , retType: if isEff then Any else it.lrInfo.retType
                          , isEffect: isEff
                          , isST: isST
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
                   rawGroupStSpecs =
                     if Array.null groupStItems then Map.empty
                     else analyzeSTWorkerGroup valueEnums currentMod aritiesMap globalClassFields reuseContext.directEffFns reuseContext.stWorkerSpecs groupStItems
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
                             && not (Map.member c reuseContext.intSTArrVars)
                             && not (Set.member c (loopInt32Vars mbLoop))
                             && codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound)) == "crate::UnknownType"
                             && not (capEscapesClosureOrLetRec c bExpr)
                         ) groupCaptures)
                     in Tuple nm (spec { borrowedRefCaps = bCaps })
                   ) (Map.toUnfoldable rawGroupStSpecs :: Array (Tuple String STWorkerSpec)))
                   groupReuse = reuseContext
                     { localDirectFns = Map.union groupEntries reuseContext.localDirectFns
                     , stWorkerSpecs = Map.union groupStSpecs reuseContext.stWorkerSpecs
                     }
                   capturedArgs = map (\c ->
                     let tyStr = if Set.member c reuseContext.borrowedStrVars then strTyRef
                                 else codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
                     in "mut " <> sanitizeIdent c <> ": " <> tyStr
                   ) groupCaptures
                   loopBodyAlive = Set.fromFoldable groupCaptures
                   emitFn it =
                     let isEff = Set.member it.nSan effNamesSet
                         fnName = it.nSan <> "_impl"
                         paramPairs = Array.zip it.dedupedParams it.lrInfo.argTypes
                         funcArgs = map (\(Tuple p ty) ->
                           let pSan = sanitizeIdent p
                               tyStr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                           in (if pSan == "_" then "" else "mut ") <> pSan <> ": " <> tyStr
                         ) paramPairs
                         allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs)
                         retTyStr = if isEff then "crate::UnknownType" else codegenExprTypeWithValueEnums valueEnums currentMod true it.lrInfo.retType
                         innerBound = Array.foldl (\b (Tuple p ty) -> if p == "_" then b else Map.insert (sanitizeIdent p) ty b) bound paramPairs
                         fnReuse0 = shadowReuseVars it.dedupedParams (boxCtx
                           { knownAsciiStrVars = Map.empty
                           , borrowedTupleVars = Map.empty
                           , borrowedFlagTupleVars = Map.empty
                           , intArraySliceVars = Map.empty
                           , int32SliceVars = Set.empty
                           , numArraySliceVars = Map.empty
                           , boxedArraySliceVars = Map.empty
                           , adtArraySliceVars = Map.empty
                           , countedLoopBounds = Nothing
                           , downcastAdtVars = Map.empty
                           , downcastMaybeAdtVars = Map.empty
                           , hoistedCtorFields = Map.empty
                           , provenIntCtorVars = Map.empty
                           , loopAlwaysOkCtor = Map.empty
                           , altFailJoin = Nothing
                           , localDirectFns = groupReuse.localDirectFns
                           , stWorkerSpecs = groupReuse.stWorkerSpecs
                           })
                         isSelfRec = Set.member it.nSan (freeVariables it.val)
                         workerLoop =
                           if isSelfRec then
                             Just { name: it.nSan, params: it.dedupedParams, view: Nothing, tco: true, impl: Just { name: fnName, result: if isEff then Any else it.lrInfo.retType, paramTypes: it.lrInfo.argTypes }, captures: groupCaptures, int32Vars: Set.empty }
                           else Nothing
                         hasSelfTail = isSelfRec && hasTailSelfCall currentMod workerLoop it.innerExpr
                     in case isEff, Map.lookup it.nSan groupStSpecs of
                       true, Just stSpec ->
                         let expandedEffInner = expandSmallDirectEffCalls currentMod reuseContext.directEffFns it.innerExpr
                             stParamMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) stSpec.stParams)
                             stLtDecl = if hasBorrowedStr then "<'__ps, '__st>" else "<'__st>"
                             stFuncArgs = Array.mapWithIndex (\i (Tuple p ty) ->
                               let pSan = sanitizeIdent p
                               in case Map.lookup i stParamMap of
                                 Just sp -> "mut __purust_starr_vec_" <> pSan <> ": " <> stArrParamRustType "'__st" sp.elemKind sp.readOnly
                                 Nothing ->
                                   let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                                   in (if pSan == "_" then "" else "mut ") <> pSan <> ": " <> tyStr
                             ) paramPairs
                             stCapturedArgs = map (\c ->
                               if Set.member c stSpec.borrowedRefCaps then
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
                             stFnReuse = stWorkerApplyTargetRet stSpec.retKind (fnReuse0
                               { intSTArrVars = Map.union (Map.fromFoldable stEntries) fnReuse0.intSTArrVars
                               , borrowedRefValVars = Set.union stSpec.borrowedRefCaps fnReuse0.borrowedRefValVars
                               })
                             stWorkerLoop = map (\l -> l { impl = Just { name: stSpec.workerName, result: Any, paramTypes: it.lrInfo.argTypes } }) workerLoop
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
                                     stEffLoop = map (\l -> l { params = stEffParams, impl = Just { name: stSpec.workerName, result: Any, paramTypes: stEffParamTypes } }) workerLoop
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
                               in if Set.member c stSpec.borrowedRefCaps then "&" <> cs else cs
                             ) groupCaptures
                             wrapperBodyCode = wrapSTWorkerLockBlock reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod stSpec.workerName stSpec.retKind wrapperCapArgs (map sanitizeIdent it.dedupedParams) stSpec.stParams fallbackBodyCode
                             stWorkerInline = if exprSizeWithin 85 expandedEffInner && not (String.contains (Pattern (stSpec.workerName <> "(")) stBodyCode) then "#[inline]\n    " else ""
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
                                       in if continuesLoop currentMod lCtx it.innerExpr then raw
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
                         in "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> fnBodyCode <> "\n    }"
                   fnsCode = String.joinWith "\n    " (map emitFn items)
                   bodyAlive = Set.union alive groupCapturesSet
                   bodyCode = emitExpr renames valueEnums currentMod allZeroArity groupReuse newMbLoop aritiesMap globalClassFields bound bodyAlive inEffectBlock body
                 in Just ("{\n    " <> fnsCode <> "\n    " <> bodyCode <> "\n}")
    in case nonRecSingletonLetRec of
      Just plainLet -> plainLet
      Nothing -> case directSingletonLetRec of
        Just fastLetRec -> fastLetRec
        Nothing -> case directGroupLetRec of
          Just fastGroup -> fastGroup
          Nothing -> case reuseContext.targetUnboxedRet of
            Just uk ->
              let boxed = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
                  actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
              in unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) actualTy boxed)
            Nothing -> emitGeneralLetRec unit
