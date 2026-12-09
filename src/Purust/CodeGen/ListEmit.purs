-- | List intrinsics, producer-to-Vec deforestation, stack-list/two-list-queue updates, Endo/RevAcc folds, and TRMC filters.
module Purust.CodeGen.ListEmit
  ( emitListIntrinsicCall
  , emitProducerToVec
  , emitProducerToVecWith
  , emitDeforestedConsumer
  , emitListCallWithTransforms
  , emitStackListUpdate
  , emitTwoListQueueUpdate
  , tryEmitEndoListFold
  , emitTrmcListFilter
  , tryEmitRevAccListFold
  , tryEmitTopTrmcSpine
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.RecordLayouts (fieldKindBoxExpr, lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics (ListCall(..), ListEqKind(..), ListOrdKind(..), ListTransform(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics (KeyOrd(..), MapStream(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (FlatMapKind(..), StackListInfo, StackListUpdate(..), QueueElemKind(..), TwoListQueueInfo, TwoListQueueUpdate(..), ReuseContext, LoopContext, TrmcListFilterSpec, EmitExprFn)
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, extractAbsParams, exprChildren, boundNames, stripCodegenWrappers, directCallName, inlineLeadingJoins, inlineJoinThunk, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent)
import Purust.CodeGen.IrCore (unsafeInt32Vars, keyOrdValueCmpBody, inferTypeExpr, stackUpdateFreeVars, substLocalVar)
import Purust.CodeGen.IrAnalysis (uniqueRecordShapeForField, argLoopContext, matchUnboxedAdtCtorExpr)
import Purust.CodeGen.MapAnalysis (extractMapKeysOrValsExpr)
import Purust.CodeGen.ListAnalysis (matchStackListUpdate, queueAliasesFor, matchTwoListQueueUpdate)
import Purust.CodeGen.AbsEmit (emitInt32Expr)

emitListIntrinsicCall
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitListIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    hasListTypes = Map.member "Data_List_Types_Cons" aritiesMap
    hasListMod = hasListTypes && Map.member "Data_NonEmpty_NonEmpty" aritiesMap && Map.member "Data_List_length" aritiesMap
    tryDeforestConsumer = case directCallName currentMod fn >>= \nm -> Map.lookup nm reuseContext.tcoListConsumers of
      Nothing -> Nothing
      Just cons | Array.length argsArr == Array.length cons.accParams + 1 -> do
        listArg <- Array.index argsArr cons.listIndex
        matched <- ListIntrinsics.matchListProducerExpr currentMod reuseContext.tcoListProducers listArg
        let initAccs = Array.mapMaybe (\idx -> Array.index argsArr idx) cons.accIndices
        if Array.length initAccs /= Array.length cons.accParams
          || matched.producer.adtMod /= cons.adtMod
          || matched.producer.adtType /= cons.adtType
          || matched.producer.consCtor /= cons.consCtor
          || matched.nilCtor /= cons.nilCtor
        then Nothing
        else Just (emitDeforestedConsumer emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy cons initAccs matched)
      _ -> Nothing
  in case tryDeforestConsumer of
    Just code -> Just code
    Nothing -> case ListIntrinsics.matchListIntrinsicCall currentMod hasListTypes hasListMod fn argsArr of
      Nothing -> Nothing
      Just call ->
        case call of
          ListFoldl { foldFn, init, list } ->
            let peeled = ListIntrinsics.peelListTransforms currentMod reuseContext.localListMapAliases reuseContext.localListFilterAliases list
            in emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy peeled.transforms (ListFoldl { foldFn, init, list: peeled.source })
          _ -> emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy [] call

emitProducerToVec
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ListIntrinsics.MatchedListProducer
  -> { vecVar :: String, elemTy :: ExprType, setupCode :: String }
emitProducerToVec emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive matched =
  emitProducerToVecWith emitExpr (\_ -> Nothing) renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive matched

emitProducerToVecWith
  :: EmitExprFn -> (ExprType -> Maybe { outElemTy :: ExprType, emitPush :: String -> String })
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ListIntrinsics.MatchedListProducer
  -> { vecVar :: String, elemTy :: ExprType, setupCode :: String }
emitProducerToVecWith emitExpr mkStep renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive matched =
  let
    prod = matched.producer
    prodArgTys = case Map.lookup prod.fullName aritiesMap of
      Just ty -> extractAllArgTypes ty
      Nothing -> []
    stateTys = map (\idx -> fromMaybe Any (Array.index prodArgTys idx)) prod.stateIndices
    stateSan = map sanitizeIdent prod.stateParams
    statePairs = Array.zip stateSan stateTys
    prodBound = Map.fromFoldable statePairs
    isCopyScalarTy ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      _ -> false
    rawElemTy = inferTypeExpr currentMod aritiesMap globalClassFields prodBound prod.elemExpr
    elemTy = if isCopyScalarTy rawElemTy then unwrapType rawElemTy else Any
    mbStep = mkStep elemTy
    vecElemTy = fromMaybe elemTy (map _.outElemTy mbStep)
    elemRustTy = codegenExprTypeWithValueEnums valueEnums currentMod true vecElemTy
    pushStmt indent elemExpr = case mbStep of
      Just st -> indent <> st.emitPush elemExpr
      Nothing -> indent <> "__defor_vec.push(" <> elemExpr <> ");\n"
    emitCaller expectedTy argAlive ex =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false ex
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound ex
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
    seedsFree = Array.foldl (\acc e -> Set.union acc (freeVariables e)) Set.empty matched.seedElems
    initFrees = map freeVariables matched.initStates
    initDecls = Array.mapWithIndex (\i (Tuple initExpr sTy) ->
      let sub = Array.foldl Set.union Set.empty (Array.drop (i + 1) initFrees)
          aAlive = Set.unions [ alive, seedsFree, sub ]
      in "        let __dp_" <> show i <> " = " <> emitCaller sTy aAlive initExpr <> ";\n"
    ) (Array.zip matched.initStates stateTys)
    capReserveCode = case stateSan, stateTys, prod.nextStates of
      [ s0 ], [ sTy0 ], [ nxt0 ] | unwrapType sTy0 == Int ->
        let isDec1 = case stripCodegenWrappers nxt0 of
              NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
                localVarName a == Just s0 && case stripCodegenWrappers b of
                  NeutralExpr (Lit (LitInt 1)) -> true
                  _ -> false
              _ -> false
            stopsAtZero = prod.stopWhenTrue && case stripCodegenWrappers prod.cond of
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b)) ->
                (localVarName a == Just s0 && case stripCodegenWrappers b of
                  NeutralExpr (Lit (LitInt 0)) -> true
                  _ -> false) ||
                (localVarName b == Just s0 && case stripCodegenWrappers a of
                  NeutralExpr (Lit (LitInt 0)) -> true
                  _ -> false)
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b)) ->
                localVarName a == Just s0 && case stripCodegenWrappers b of
                  NeutralExpr (Lit (LitInt 0)) -> true
                  _ -> false
              NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b)) ->
                localVarName a == Just s0 && case stripCodegenWrappers b of
                  NeutralExpr (Lit (LitInt 1)) -> true
                  _ -> false
              _ -> false
            seedLen = Array.length matched.seedElems
        in if isDec1 && stopsAtZero then
             "        if __dp_0 > 0 && __dp_0 <= 1048576 { __defor_vec.reserve((__dp_0 as usize) + " <> show seedLen <> "); }\n"
           else ""
      _, _, _ -> ""
    seedFrees = map freeVariables matched.seedElems
    seedPushes = Array.mapWithIndex (\i sExpr ->
      let sub = Array.foldl Set.union Set.empty (Array.drop (i + 1) seedFrees)
          aAlive = Set.union alive sub
      in pushStmt "        " (emitCaller elemTy aAlive sExpr)
    ) matched.seedElems
    -- Emit producer loop body (with i32 narrowing when all state params are Int).
    renderProdLoop i32Set =
      let
        loopCtx = Just { name: prod.fullName, params: stateSan, view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32Set }
        nextFrees = map freeVariables prod.nextStates
        allNextFree = Array.foldl Set.union Set.empty nextFrees
        elemFree = freeVariables prod.elemExpr
        condRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext loopCtx aritiesMap globalClassFields prodBound (Set.union elemFree allNextFree) false prod.cond
        condTy = inferTypeExpr currentMod aritiesMap globalClassFields prodBound prod.cond
        condBool = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
        stopExpr = if prod.stopWhenTrue then condBool else "!(" <> condBool <> ")"
        elemRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext loopCtx aritiesMap globalClassFields prodBound allNextFree false prod.elemExpr
        elemCode = boxUnbox renames valueEnums globalClassFields currentMod elemTy rawElemTy elemRaw
        nextDecls = Array.mapWithIndex (\i (Tuple nm (Tuple nExpr sTy)) ->
          let sub = Array.foldl Set.union Set.empty (Array.drop (i + 1) nextFrees)
              isI32 = Set.member nm i32Set && unwrapType sTy == Int
          in if isI32 then
               "            let __dp_next_" <> show i <> ": i32 = " <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext loopCtx aritiesMap globalClassFields prodBound sub nExpr <> ";\n"
             else
               let nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext loopCtx aritiesMap globalClassFields prodBound sub false nExpr
                   nTy = inferTypeExpr currentMod aritiesMap globalClassFields prodBound nExpr
               in "            let __dp_next_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod sTy nTy nRaw <> ";\n"
        ) (Array.zip stateSan (Array.zip prod.nextStates stateTys))
        assigns = Array.mapWithIndex (\i nm -> "            " <> nm <> " = __dp_next_" <> show i <> ";\n") stateSan
      in "        loop {\n" <>
         "            if " <> stopExpr <> " { break; }\n" <>
         pushStmt "            " elemCode <>
         String.joinWith "" nextDecls <>
         String.joinWith "" assigns <>
         "        }\n"
    prodShadowed = Set.unions ([ boundNames prod.cond, boundNames prod.elemExpr ] <> map boundNames prod.nextStates)
    prodUnsafe = Set.unions ([ unsafeInt32Vars currentMod prod.fullName prod.cond, unsafeInt32Vars currentMod prod.fullName prod.elemExpr ] <> map (unsafeInt32Vars currentMod prod.fullName) prod.nextStates)
    prodI32Vars = Array.mapMaybe (\(Tuple nm ty) ->
      if nm /= "_" && unwrapType ty == Int && not (Set.member nm prodShadowed) && not (Set.member nm prodUnsafe)
      then Just nm else Nothing
    ) statePairs
    bindStates64 = String.joinWith "" (Array.mapWithIndex (\i nm -> "        let mut " <> nm <> " = __dp_" <> show i <> ";\n") stateSan)
    loopCode64 = bindStates64 <> renderProdLoop Set.empty
    loopCode = if Array.null prodI32Vars then loopCode64
      else
        let guardCond = String.joinWith " && " (Array.mapMaybe (\(Tuple i nm) ->
              if Array.elem nm prodI32Vars then Just ("((__dp_" <> show i <> " as i32) as i64) == __dp_" <> show i) else Nothing
            ) (Array.mapWithIndex Tuple stateSan))
            bindStates32 = String.joinWith "" (Array.mapWithIndex (\i nm ->
              if Array.elem nm prodI32Vars
              then "            let mut " <> nm <> ": i32 = __dp_" <> show i <> " as i32;\n"
              else "            let mut " <> nm <> " = __dp_" <> show i <> ";\n"
            ) stateSan)
        in "        if " <> guardCond <> " {\n" <> bindStates32 <> renderProdLoop (Set.fromFoldable prodI32Vars) <> "        } else {\n" <> loopCode64 <> "        }\n"
    innerBlock = String.joinWith "" initDecls <> capReserveCode <> String.joinWith "" seedPushes <> loopCode
    runBlock = case matched.skipCond of
      Nothing -> "    {\n" <> innerBlock <> "    }\n"
      Just { cond, skipWhenTrue } ->
        let skipFree = Set.unions ([ alive, seedsFree ] <> initFrees)
            skipRaw = emitCaller Boolean skipFree cond
            runCond = if skipWhenTrue then "!(" <> skipRaw <> ")" else skipRaw
        in "    if " <> runCond <> " {\n" <> innerBlock <> "    }\n"
  in
    { vecVar: "__defor_vec"
    , elemTy: vecElemTy
    , setupCode: "    let mut __defor_vec: std::vec::Vec<" <> elemRustTy <> "> = std::vec::Vec::new();\n" <> runBlock
    }

emitDeforestedConsumer
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> ListIntrinsics.TcoListConsumer
  -> Array NeutralExpr
  -> ListIntrinsics.MatchedListProducer
  -> String
emitDeforestedConsumer emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy cons initAccs matched =
  let
    consFnTy = fromMaybe Any (Map.lookup cons.fullName aritiesMap)
    consArgTys = extractAllArgTypes consFnTy
    consRetTy = extractFinalRetType consFnTy
    accTys = map (\idx -> fromMaybe Any (Array.index consArgTys idx)) cons.accIndices
    accSan = map sanitizeIdent cons.accParams
    accPairs = Array.zip accSan accTys
    emitCaller expectedTy argAlive ex =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false ex
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound ex
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
    skipCondArr = case matched.skipCond of
      Just s -> [ s.cond ]
      Nothing -> []
    prodFree = Set.unions (map freeVariables (matched.initStates <> matched.seedElems <> skipCondArr))
    initAccFrees = map freeVariables initAccs
    initAccDecls = Array.mapWithIndex (\i (Tuple accExpr aTy) ->
      let sub = Array.foldl Set.union Set.empty (Array.drop (i + 1) initAccFrees)
          aAlive = Set.unions [ alive, prodFree, sub ]
      in "    let __dc_" <> show i <> " = " <> emitCaller aTy aAlive accExpr <> ";\n"
    ) (Array.zip initAccs accTys)
    prodOut = emitProducerToVec emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive matched
    consBound = Map.insert cons.headVar prodOut.elemTy (Map.fromFoldable accPairs)
    consNilBound = Map.fromFoldable accPairs
    renderConsLoop i32Set =
      let
        loopCtx = Just { name: cons.fullName, params: accSan, view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32Set }
        nextFrees = map freeVariables cons.nextAccs
        nextDecls = Array.mapWithIndex (\i (Tuple nm (Tuple nExpr aTy)) ->
          let sub = Array.foldl Set.union Set.empty (Array.drop (i + 1) nextFrees)
              isI32 = Set.member nm i32Set && unwrapType aTy == Int
          in if isI32 then
               "            let __dc_next_" <> show i <> ": i32 = " <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext loopCtx aritiesMap globalClassFields consBound sub nExpr <> ";\n"
             else
               let nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext loopCtx aritiesMap globalClassFields consBound sub false nExpr
                   nTy = inferTypeExpr currentMod aritiesMap globalClassFields consBound nExpr
               in "            let __dc_next_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod aTy nTy nRaw <> ";\n"
        ) (Array.zip accSan (Array.zip cons.nextAccs accTys))
        assigns = Array.mapWithIndex (\i nm -> "            " <> nm <> " = __dc_next_" <> show i <> ";\n") accSan
        nilRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext loopCtx aritiesMap globalClassFields consNilBound Set.empty false cons.nilExpr
        nilTy = inferTypeExpr currentMod aritiesMap globalClassFields consNilBound cons.nilExpr
        nilCode = boxUnbox renames valueEnums globalClassFields currentMod consRetTy nilTy nilRaw
      in "        for " <> cons.headVar <> " in " <> prodOut.vecVar <> ".into_iter().rev() {\n" <>
         String.joinWith "" nextDecls <>
         String.joinWith "" assigns <>
         "        }\n        " <> nilCode <> "\n"
    consShadowed = Set.unions (Array.snoc (map boundNames cons.nextAccs) (boundNames cons.nilExpr))
    consUnsafe = Set.unions (Array.snoc (map (unsafeInt32Vars currentMod cons.fullName) cons.nextAccs) (unsafeInt32Vars currentMod cons.fullName cons.nilExpr))
    consI32Vars = Array.mapMaybe (\(Tuple nm ty) ->
      if nm /= "_" && unwrapType ty == Int && not (Set.member nm consShadowed) && not (Set.member nm consUnsafe)
      then Just nm else Nothing
    ) accPairs
    bindAccs64 = String.joinWith "" (Array.mapWithIndex (\i nm -> "        let mut " <> nm <> " = __dc_" <> show i <> ";\n") accSan)
    bodyCode = if Array.null consI32Vars then "    {\n" <> bindAccs64 <> renderConsLoop Set.empty <> "    }\n"
      else
        let guardCond = String.joinWith " && " (Array.mapMaybe (\(Tuple i nm) ->
              if Array.elem nm consI32Vars then Just ("((__dc_" <> show i <> " as i32) as i64) == __dc_" <> show i) else Nothing
            ) (Array.mapWithIndex Tuple accSan))
            bindAccs32 = String.joinWith "" (Array.mapWithIndex (\i nm ->
              if Array.elem nm consI32Vars
              then "            let mut " <> nm <> ": i32 = __dc_" <> show i <> " as i32;\n"
              else "            let mut " <> nm <> " = __dc_" <> show i <> ";\n"
            ) accSan)
        in "    if " <> guardCond <> " {\n" <> bindAccs32 <> renderConsLoop (Set.fromFoldable consI32Vars) <> "    } else {\n" <> bindAccs64 <> renderConsLoop Set.empty <> "    }\n"
    fullBlock = "{\n" <> String.joinWith "" initAccDecls <> prodOut.setupCode <> bodyCode <> "}"
  in boxUnbox renames valueEnums globalClassFields currentMod appTy consRetTy fullBlock

emitListCallWithTransforms
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> Array ListTransform
  -> ListCall
  -> Maybe String
emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy transforms call =
      let
        listTypesPrefix = if currentMod == "Data_List_Types" then "crate::" else "Purs_Data_List_Types::"
        listModPrefix = if currentMod == "Data_List" then "crate::" else "Purs_Data_List::"
        ordPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        listTy = ADT "List" [ "Data", "List", "Types", "List" ] []
        orderingTy = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
        listRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false listTy
        emitBoxed expectedTy argAlive expr =
          let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
        emitBorrowedList tag argAlive expr = case stripCodegenWrappers expr of
          NeutralExpr (Local (Just (Ident n)) _) ->
            let nSan = sanitizeIdent n
                localTy = fromMaybe Any (Map.lookup nSan bound)
            in if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == listRustRepr then
                 Tuple "" (nSan <> ".as_ref()")
               else
                 Tuple ("let __lk_" <> tag <> " = " <> emitBoxed listTy argAlive expr <> "; ") ("__lk_" <> tag <> ".as_ref()")
          _ -> Tuple ("let __lk_" <> tag <> " = " <> emitBoxed listTy argAlive expr <> "; ") ("__lk_" <> tag <> ".as_ref()")
        unboxBorrowedVal ty refExpr = case unwrapType ty of
          Int -> "(" <> refExpr <> ").unwrap_int()"
          Number -> "(" <> refExpr <> ").unwrap_number()"
          Boolean -> "(" <> refExpr <> ").unwrap_bool()"
          Char -> "(" <> refExpr <> ").unwrap_char()"
          _ -> boxUnbox renames valueEnums globalClassFields currentMod ty Any ("(" <> refExpr <> ").clone()")
        isCopyScalarTy ty = case unwrapType ty of
          Int -> true
          Number -> true
          Boolean -> true
          Char -> true
          _ -> false
        transformFreeVars = Array.foldl (\acc t -> case t of
          ListTransformMap f -> Set.union acc (freeVariables f)
          ListTransformFilter p -> Set.union acc (freeVariables p)) Set.empty transforms
        -- Emit inline filter/map stages operating directly on the streamed element.
        buildTransformPipelineWith :: String -> ExprType -> Boolean -> Set.Set String -> Maybe { code :: String, curVar :: String, curTy :: ExprType, curIsRef :: Boolean }
        buildTransformPipelineWith skipStmt initTy initIsRef stepAlive =
          Array.foldl (\mbSt (Tuple idx tr) -> do
            st <- mbSt
            case tr of
              ListTransformFilter pred -> case extractAbsParams 1 pred of
                Just (Tuple [ p0 ] pBody) ->
                  let pTy = fromMaybe Any (Array.head (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)))
                      pBound = if p0 /= "_" then Map.insert p0 pTy bound else bound
                      pOuterFree = Set.delete p0 (freeVariables pBody)
                      pAlive = Set.delete p0 (Set.union stepAlive pOuterFree)
                      valExpr = if st.curIsRef then unboxBorrowedVal pTy st.curVar
                                else boxUnbox renames valueEnums globalClassFields currentMod pTy st.curTy
                                  (if isCopyScalarTy st.curTy then st.curVar else st.curVar <> ".clone()")
                      bindP = if p0 /= "_" then "let mut " <> p0 <> " = " <> valExpr <> "; " else ""
                      pRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields pBound pAlive false pBody
                      pCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody) pRaw
                  in Just (st { code = st.code <> "        if !({ " <> bindP <> pCode <> " }) { " <> skipStmt <> " }\n" })
                _ -> Nothing
              ListTransformMap fn -> case extractAbsParams 1 fn of
                Just (Tuple [ p0 ] mBody) ->
                  let pTy = fromMaybe Any (Array.head (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fn)))
                      mBound = if p0 /= "_" then Map.insert p0 pTy bound else bound
                      mOuterFree = Set.delete p0 (freeVariables mBody)
                      mAlive = Set.delete p0 (Set.union stepAlive mOuterFree)
                      mOutRawTy = inferTypeExpr currentMod aritiesMap globalClassFields mBound mBody
                      mOutTy = if isCopyScalarTy mOutRawTy then unwrapType mOutRawTy else Any
                      mOutTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true mOutTy
                      valExpr = if st.curIsRef then unboxBorrowedVal pTy st.curVar
                                else boxUnbox renames valueEnums globalClassFields currentMod pTy st.curTy st.curVar
                      bindP = if p0 /= "_" then "let mut " <> p0 <> " = " <> valExpr <> "; " else ""
                      mRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields mBound mAlive false mBody
                      mCode = boxUnbox renames valueEnums globalClassFields currentMod mOutTy mOutRawTy mRaw
                      nextVar = "__lf_s" <> show idx
                  in Just { code: st.code <> "        let " <> nextVar <> ": " <> mOutTyStr <> " = { " <> bindP <> mCode <> " };\n", curVar: nextVar, curTy: mOutTy, curIsRef: false }
                _ -> Nothing
          ) (Just { code: "", curVar: "__lf_h", curTy: initTy, curIsRef: initIsRef }) (Array.mapWithIndex Tuple transforms)
        buildTransformPipelineFrom = buildTransformPipelineWith "continue;"
        buildTransformPipeline = buildTransformPipelineFrom Any true
        retList code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy listTy code)
      in case call of
        ListLength { list } ->
          let Tuple lBind lRef = emitBorrowedList "len" alive list
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("{ " <> lBind <> listModPrefix <> "__purust_list_length(" <> lRef <> ") }"))
        ListSortBy { cmpKind, cmp, list } ->
          let lCode = emitBoxed listTy alive list
          in case cmpKind of
            Just ListOrdInt ->
              retList (listModPrefix <> "__purust_list_sort_int(" <> lCode <> ")")
            Just ListOrdString ->
              retList (listModPrefix <> "__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref()), " <> lCode <> ")")
            Nothing ->
              let cmpCode = emitBoxed (Func [ Any, Any ] orderingTy) (Set.union alive (freeVariables list)) cmp
              in retList ("{ let __lc = " <> cmpCode <> "; " <> listModPrefix <> "__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| match __lc(__a.clone(), __b.clone()) { " <> ordPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> ordPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> ordPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }, " <> lCode <> ") }")
        ListSortGroupBy { cmpKind, cmp, eqKind, eq, list } ->
          case cmpKind, eqKind of
            Just ListOrdInt, Just ListEqInt ->
              let Tuple lBind lRef = emitBorrowedList "sg" alive list
              in retList ("{ " <> lBind <> listModPrefix <> "__purust_list_sort_group_int(" <> lRef <> ") }")
            _, _ ->
              let lCode = emitBoxed listTy alive list
                  Tuple cmpBind cmpExpr = case cmpKind of
                    Just ListOrdInt -> Tuple "" "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int())"
                    Just ListOrdString -> Tuple "" "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref())"
                    Nothing ->
                      let cmpCode = emitBoxed (Func [ Any, Any ] orderingTy) (Set.unions [ alive, freeVariables eq, freeVariables list ]) cmp
                      in Tuple ("let __lc = " <> cmpCode <> "; ") ("|__a: &crate::UnknownType, __b: &crate::UnknownType| match __lc(__a.clone(), __b.clone()) { " <> ordPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> ordPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> ordPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }")
                  Tuple eqBind eqExpr = case eqKind of
                    Just ListEqInt -> Tuple "" "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int() == __b.unwrap_int()"
                    Just ListEqString -> Tuple "" "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref() == __b.unwrap_string_ref()"
                    Nothing ->
                      let eqCode = emitBoxed (Func [ Any, Any ] Boolean) (Set.union alive (freeVariables list)) eq
                      in Tuple ("let __le = " <> eqCode <> "; ") "|__a: &crate::UnknownType, __b: &crate::UnknownType| __le(__a.clone(), __b.clone())"
              in retList ("{ " <> cmpBind <> eqBind <> listModPrefix <> "__purust_list_sort_group_by(" <> cmpExpr <> ", " <> eqExpr <> ", " <> lCode <> ") }")
        ListGroupBy { eqKind, eq, list } ->
          let Tuple lBind lRef = emitBorrowedList "grp" alive list
          in case eqKind of
            Just ListEqInt ->
              retList ("{ " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int() == __b.unwrap_int(), " <> lRef <> ") }")
            Just ListEqString ->
              retList ("{ " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref() == __b.unwrap_string_ref(), " <> lRef <> ") }")
            Nothing ->
              let eqCode = emitBoxed (Func [ Any, Any ] Boolean) (Set.union alive (freeVariables list)) eq
              in retList ("{ let __le = " <> eqCode <> "; " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __le(__a.clone(), __b.clone()), " <> lRef <> ") }")
        ListFoldl { foldFn, init, list } -> case extractAbsParams 2 foldFn of
          Just (Tuple [ accP, elP ] body) ->
            let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn
                argTys = extractAllArgTypes fTy
                accTy = fromMaybe Any (Array.index argTys 0)
                elTy = fromMaybe Any (Array.index argTys 1)
                accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables list ]) init
                b0 = if accP /= "_" then Map.insert accP accTy bound else bound
                loopBound = if elP /= "_" then Map.insert elP elTy b0 else b0
                outerFree = Set.delete elP (Set.delete accP (freeVariables body))
                loopAlive = Set.delete elP (Set.delete accP (Set.union alive outerFree))
                bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> unboxBorrowedVal elTy "__lf_h" <> "; " else ""
                stepRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields loopBound loopAlive false body
                stepTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
                stepCode = boxUnbox renames valueEnums globalClassFields currentMod accTy stepTy stepRaw
                -- Deforest `List.foldl f z (Data.Map.Internal.keys/values m)` (including
                -- `Data.Set`'s Foldable instance `foldl f x <<< toList`) into an iterative
                -- in-order walk over `&Map` (or flat `Vec<i64>` / `Vec<(Value, Value)>` for
                -- `FlatIntSet` / `FlatSortedMap` bindings), avoiding all intermediate `List::Cons` nodes.
            in case extractMapKeysOrValsExpr (Map.member "Data_Map_Internal_Node" aritiesMap) list of
              Just { mapExpr, fieldIdx } ->
                let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap && Map.member "Data_Ord_ordInt" aritiesMap
                    hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
                    flatIntSetVar e = case localVarName e of
                      Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatIntSet -> Just nm
                      _ -> Nothing
                    flatSortedMapVar e = case localVarName e of
                      Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatSortedMap -> Just nm
                      _ -> Nothing
                    accPat = if accP == "_" then "_lf_acc" else "mut " <> accP
                    bindElInt = if elP == "_" then "" else if unwrapType elTy == Int then "let mut " <> elP <> ": i64 = __k_i; " else "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__k_i)" <> "; "
                    intSetStepClosure = "|" <> accPat <> ": " <> accTyStr <> ", __k_i: i64| -> " <> accTyStr <> " { " <> bindElInt <> stepCode <> " }"
                    kvElRef = if fieldIdx == 2 then "__k" else "__v"
                    bindElKv = if elP == "_" then "" else "let mut " <> elP <> " = " <> unboxBorrowedVal elTy kvElRef <> "; "
                    kvStepClosure = "|" <> accPat <> ": " <> accTyStr <> ", __k: &crate::UnknownType, __v: &crate::UnknownType| -> " <> accTyStr <> " { " <> bindElKv <> stepCode <> " }"
                    tupleRustLf = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
                    emitOrdValCmp keyKind ordExpr cmpAlive = case keyKind of
                      Just OrdInt -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int())" }
                      Just OrdString -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref())" }
                      Just OrdNumber -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_number().total_cmp(&__b.unwrap_number())" }
                      Just k -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> keyOrdValueCmpBody tupleRustLf 0 k "__a" "__b" }
                      _ ->
                        let ordTy = ADT "Ord" [ "Data", "Ord", "Ord" ] []
                            ordCode = emitBoxed ordTy cmpAlive ordExpr
                        in { bind: "let __lf_ord = " <> ordCode <> "; let __lf_cmp = |__a: &crate::UnknownType, __b: &crate::UnknownType| match (__lf_ord.compare)(__a.clone(), __b.clone()).unwrap_ordering() { Purs_Data_Ordering::Ordering::LT => std::cmp::Ordering::Less, Purs_Data_Ordering::Ordering::GT => std::cmp::Ordering::Greater, Purs_Data_Ordering::Ordering::EQ => std::cmp::Ordering::Equal }; ", ref: "&__lf_cmp" }
                    emitFnValCmp keyKind cmpFnExpr cmpAlive = case keyKind of
                      Just OrdInt -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int())" }
                      Just OrdString -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref())" }
                      Just OrdNumber -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_number().total_cmp(&__b.unwrap_number())" }
                      Just k -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> keyOrdValueCmpBody tupleRustLf 0 k "__a" "__b" }
                      _ ->
                        let cmpCode = emitBoxed (Func [ Any, Any ] Any) cmpAlive cmpFnExpr
                        in { bind: "let __lf_cf = " <> cmpCode <> "; let __lf_cmp = |__a: &crate::UnknownType, __b: &crate::UnknownType| match (__lf_cf)(__a.clone(), __b.clone()).unwrap_ordering() { Purs_Data_Ordering::Ordering::LT => std::cmp::Ordering::Less, Purs_Data_Ordering::Ordering::GT => std::cmp::Ordering::Greater, Purs_Data_Ordering::Ordering::EQ => std::cmp::Ordering::Equal }; ", ref: "&__lf_cmp" }
                    srcAlive = Set.union alive (freeVariables foldFn)
                    stream = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt mapExpr
                    flatLoop = case stream of
                      StreamIntersection { ord, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                        case fieldIdx, keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                          2, Just OrdInt, Just lNm, Just rNm ->
                            Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_intersection(&" <> lNm <> ", &" <> rNm <> ", __lf_init, " <> intSetStepClosure <> ") }")
                          _, _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                            Just lNm, Just rNm ->
                              let cmp = emitOrdValCmp keyKind ord srcAlive
                              in Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_intersection_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __lf_init, " <> kvStepClosure <> ") }")
                            _, _ -> Nothing
                      StreamDifference { ord, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                        case fieldIdx, keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                          2, Just OrdInt, Just lNm, Just rNm ->
                            Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_difference(&" <> lNm <> ", &" <> rNm <> ", __lf_init, " <> intSetStepClosure <> ") }")
                          _, _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                            Just lNm, Just rNm ->
                              let cmp = emitOrdValCmp keyKind ord srcAlive
                              in Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_difference_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __lf_init, " <> kvStepClosure <> ") }")
                            _, _ -> Nothing
                      StreamUnsafeDifference { cmpFn, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                        case fieldIdx, keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                          2, Just OrdInt, Just lNm, Just rNm ->
                            Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_difference(&" <> lNm <> ", &" <> rNm <> ", __lf_init, " <> intSetStepClosure <> ") }")
                          _, _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                            Just lNm, Just rNm ->
                              let cmp = emitFnValCmp keyKind cmpFn srcAlive
                              in Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_difference_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __lf_init, " <> kvStepClosure <> ") }")
                            _, _ -> Nothing
                      StreamLeaf mExpr -> case fieldIdx, flatIntSetVar mExpr, flatSortedMapVar mExpr of
                        2, Just mNm, _ ->
                          Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mNm <> ".fold(__lf_init, " <> intSetStepClosure <> ") }")
                        _, _, Just mNm ->
                          Just ("{ let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> "; let mut __lf_step = " <> kvStepClosure <> "; for (__k, __v) in " <> mNm <> ".iter() { __lf_acc = __lf_step(__lf_acc, __k, __v); } __lf_acc }")
                        _, _, _ -> Nothing
                      _ -> Nothing
                    loopCode = case flatLoop of
                      Just fc -> fc
                      Nothing ->
                        let mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
                            mapCode = emitBoxed mapTy (Set.union alive (freeVariables foldFn)) mapExpr
                            patFields = if fieldIdx == 2 then "_, _, ref __lf_h, _, _, ref __lf_r" else "_, _, _, ref __lf_h, _, ref __lf_r"
                        in "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                           "    let __lf_map = " <> mapCode <> ";\n" <>
                           "    let mut __lf_stack: std::vec::Vec<&" <> mapPrefix <> "Map> = std::vec::Vec::with_capacity(32);\n" <>
                           "    let mut __lf_cur: &" <> mapPrefix <> "Map = __lf_map.as_ref();\n" <>
                           "    loop {\n" <>
                           "        while let " <> mapPrefix <> "Map::Node(_, _, _, _, ref __lf_l, _) = *__lf_cur {\n" <>
                           "            __lf_stack.push(__lf_cur);\n" <>
                           "            __lf_cur = __lf_l.as_ref();\n" <>
                           "        }\n" <>
                           "        let std::option::Option::Some(__lf_node) = __lf_stack.pop() else { break; };\n" <>
                           "        if let " <> mapPrefix <> "Map::Node(" <> patFields <> ") = *__lf_node {\n" <>
                           "            " <> bindAcc <> bindEl <> "__lf_acc = " <> stepCode <> ";\n" <>
                           "            __lf_cur = __lf_r.as_ref();\n" <>
                           "        }\n" <>
                           "    }\n" <>
                           "    __lf_acc\n}"
                in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
              Nothing ->
                -- Deforest `foldl f z (groupBy eq (sortBy cmp xs))` and `foldl f z (groupBy eq xs)`
                -- directly over contiguous runs in a Vec without allocating intermediate sorted or
                -- grouped `List::Cons` cells (and without `NonEmpty` cells when only head + tail length are read).
                let
                  endoFusedFold =
                    if not (Array.null transforms) then Nothing
                    else tryEmitEndoListFold emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy accTy elTy accP elP initCode stepCode list
                  revAccFusedFold =
                    if not (Array.null transforms) || isJust reuseContext.targetUnboxedRet then Nothing
                    else tryEmitRevAccListFold emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive appTy accTy elTy accP elP init body list
                  hasListMod' = Map.member "Data_NonEmpty_NonEmpty" aritiesMap && Map.member "Data_List_length" aritiesMap
                  matchedGroupSource = if not (Array.null transforms) || not hasListMod' then Nothing
                    else case stripCodegenWrappers list of
                      NeutralExpr (App lfn largs) -> case ListIntrinsics.matchListIntrinsicCall currentMod true true lfn (NonEmptyArray.toArray largs) of
                        Just (ListSortGroupBy sgb) -> Just { sorted: Just { cmpKind: sgb.cmpKind, cmp: sgb.cmp }, eqKind: sgb.eqKind, eq: sgb.eq, srcList: sgb.list }
                        Just (ListGroupBy gb) -> Just { sorted: Nothing, eqKind: gb.eqKind, eq: gb.eq, srcList: gb.list }
                        _ -> Nothing
                      _ -> Nothing
                  rewriteNonEmptyHeadLen :: String -> ExprType -> NeutralExpr -> Maybe NeutralExpr
                  rewriteNonEmptyHeadLen targetVar headValTy expr0 =
                    let
                      isNonEmptyField fi ex = case stripCodegenWrappers ex of
                        NeutralExpr (Accessor base (GetCtorField (Qualified (Just (ModuleName "Data.NonEmpty")) _) _ (ProperName "NonEmpty") (Ident "NonEmpty") _ idx)) ->
                          idx == fi && localVarName base == Just targetVar
                        _ -> false
                      rw e@(NeutralExpr syn) = case syn of
                        Typed ty inner ->
                          let inner' = rw inner
                          in if isNonEmptyField 0 inner then NeutralExpr (Typed ty (NeutralExpr (Typed headValTy (NeutralExpr (Local (Just (Ident "__lg_head")) (Level (-1)))))))
                             else NeutralExpr (Typed ty inner')
                        Syn.TypeApp inner ty -> NeutralExpr (Syn.TypeApp (rw inner) ty)
                        Accessor _ (GetCtorField _ _ _ _ _ _) | isNonEmptyField 0 e ->
                          NeutralExpr (Typed headValTy (NeutralExpr (Local (Just (Ident "__lg_head")) (Level (-1)))))
                        App fn' args' ->
                          let argsA = NonEmptyArray.toArray args'
                          in case directCallName currentMod fn', argsA of
                            Just "Data_List_length", [ arg0 ] | isNonEmptyField 1 arg0 ->
                              NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident "__lg_tlen")) (Level (-1)))))
                            _, _ -> NeutralExpr (App (rw fn') (map rw args'))
                        UncurriedApp fn' args' -> NeutralExpr (UncurriedApp (rw fn') (map rw args'))
                        PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (rw a)))
                        PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (rw a) (rw b)))
                        Branch brs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (rw c) (rw b)) brs) (rw def))
                        Let mbId lvl v b ->
                          let bName = fromMaybe "" (map (\(Ident n) -> sanitizeIdent n) mbId)
                          in if bName == targetVar then NeutralExpr (Let mbId lvl (rw v) b)
                             else NeutralExpr (Let mbId lvl (rw v) (rw b))
                        CtorSaturated q t p c fs -> NeutralExpr (CtorSaturated q t p c (map (\(Tuple k v) -> Tuple k (rw v)) fs))
                        Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map rw xs)))
                        Lit (LitRecord fs) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (rw v)) fs)))
                        Accessor base acc -> NeutralExpr (Accessor (rw base) acc)
                        _ -> e
                      rewritten = rw expr0
                    in if Set.member targetVar (freeVariables rewritten) then Nothing else Just rewritten
                in if isJust endoFusedFold then endoFusedFold else if isJust revAccFusedFold then revAccFusedFold else case matchedGroupSource of
                  Just { sorted: Just { cmpKind: Just ListOrdInt }, eqKind: Just ListEqInt, srcList } ->
                    let
                      Tuple srcBind srcRef = emitBorrowedList "sgf" (Set.union alive (freeVariables foldFn)) srcList
                      initCodeG = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables srcList ]) init
                      nonEmptyPrefix = if currentMod == "Data_NonEmpty" then "crate::" else "Purs_Data_NonEmpty::"
                      runStepCode = case if elP /= "_" then rewriteNonEmptyHeadLen elP Int body else Nothing of
                        Just rwBody ->
                          let rwBound = Map.insert "__lg_head" Int (Map.insert "__lg_tlen" Int b0)
                              rwRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields rwBound (Set.delete "__lg_head" (Set.delete "__lg_tlen" loopAlive)) false rwBody
                              rwTy = inferTypeExpr currentMod aritiesMap globalClassFields rwBound rwBody
                              rwStep = boxUnbox renames valueEnums globalClassFields currentMod accTy rwTy rwRaw
                          in "        let __lg_head: i64 = __lg_h;\n" <>
                             "        let __lg_tlen: i64 = (__lg_j - __lg_i - 1) as i64;\n" <>
                             "        " <> bindAcc <> "__lf_acc = " <> rwStep <> ";\n"
                        Nothing ->
                          let bindElG = if elP /= "_" then "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy (ADT "NonEmpty" [ "Data", "NonEmpty", "NonEmpty" ] []) "std::rc::Rc::new(__lg_ne)" <> "; " else ""
                          in "        let mut __lg_tail = " <> listTypesPrefix <> "__purust_list_nil();\n" <>
                             "        for __lg_k in (__lg_i + 1..__lg_j).rev() {\n" <>
                             "            __lg_tail = std::rc::Rc::new(" <> listTypesPrefix <> "List::Cons(purust_core::mk_int(__lg_items[__lg_k]), __lg_tail));\n" <>
                             "        }\n" <>
                             "        let __lg_ne = " <> nonEmptyPrefix <> "NonEmpty::NonEmpty(purust_core::mk_int(__lg_h), purust_core::Value::ClassShared(__lg_tail));\n" <>
                             "        " <> bindAcc <> bindElG <> "__lf_acc = " <> stepCode <> ";\n"
                      loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCodeG <> ";\n    " <> srcBind <>
                        "let mut __lg_items = " <> listModPrefix <> "__purust_list_drain_ints(" <> srcRef <> ");\n" <>
                        "    __lg_items.sort_unstable();\n" <>
                        "    let mut __lg_i = 0usize;\n" <>
                        "    let __lg_n = __lg_items.len();\n" <>
                        "    while __lg_i < __lg_n {\n" <>
                        "        let __lg_h = __lg_items[__lg_i];\n" <>
                        "        let mut __lg_j = __lg_i + 1;\n" <>
                        "        while __lg_j < __lg_n && __lg_items[__lg_j] == __lg_h { __lg_j += 1; }\n" <>
                        runStepCode <>
                        "        __lg_i = __lg_j;\n" <>
                        "    }\n    __lf_acc\n}"
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                  _ -> case ListIntrinsics.matchListProducerExpr currentMod reuseContext.tcoListProducers list of
                    Just matchedProd | matchedProd.producer.adtMod == "Data_List_Types" && matchedProd.producer.adtType == "List" && matchedProd.producer.consCtor == "Cons" && matchedProd.nilCtor == "Nil" ->
                      let prodOut = emitProducerToVec emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables foldFn, transformFreeVars ]) matchedProd
                      in case buildTransformPipelineFrom prodOut.elemTy false (Set.unions [ alive, outerFree, transformFreeVars ]) of
                        Nothing -> Nothing
                        Just pipe ->
                          let initCodeT = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, transformFreeVars, freeVariables list ]) init
                              bindElPipe = if elP /= "_" then
                                let elExpr = if pipe.curIsRef then unboxBorrowedVal elTy pipe.curVar
                                             else boxUnbox renames valueEnums globalClassFields currentMod elTy pipe.curTy pipe.curVar
                                in "let mut " <> elP <> " = " <> elExpr <> "; "
                              else ""
                              loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCodeT <> ";\n" <>
                                prodOut.setupCode <>
                                "    for __lf_h in " <> prodOut.vecVar <> ".into_iter().rev() {\n" <>
                                pipe.code <>
                                "        " <> bindAcc <> bindElPipe <> "__lf_acc = " <> stepCode <> ";\n" <>
                                "    }\n    __lf_acc\n}"
                          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                    _ ->
                      if Array.null transforms then
                        let Tuple lBind lRef = emitBorrowedList "fl" (Set.union alive (freeVariables foldFn)) list
                            canBorrowEl = elP /= "_"
                              && codegenExprTypeWithValueEnums valueEnums currentMod false elTy == "crate::UnknownType"
                              && not (Set.member elP (boundNames body))
                            loopReuseEl = if canBorrowEl
                              then reuseContext { borrowedRefValVars = Set.insert elP reuseContext.borrowedRefValVars }
                              else reuseContext
                            stepRawEl = if canBorrowEl
                              then emitExpr renames valueEnums currentMod allZeroArity loopReuseEl (argLoopContext mbLoop) aritiesMap globalClassFields loopBound loopAlive false body
                              else stepRaw
                            stepCodeEl = if canBorrowEl
                              then boxUnbox renames valueEnums globalClassFields currentMod accTy stepTy stepRawEl
                              else stepCode
                            bindElDirect = if canBorrowEl
                              then "let " <> elP <> ": &crate::UnknownType = __lf_h; "
                              else bindEl
                            loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                              "let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                              "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                              "        " <> bindAcc <> bindElDirect <> "__lf_acc = " <> stepCodeEl <> ";\n" <>
                              "        __lf_cur = __lf_t.as_ref();\n    }\n    __lf_acc\n}"
                        in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                      else case buildTransformPipeline (Set.unions [ alive, outerFree, transformFreeVars ]) of
                        Nothing -> Nothing
                        Just pipe ->
                          let initCodeT = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, transformFreeVars, freeVariables list ]) init
                              Tuple lBind lRef = emitBorrowedList "fl" (Set.unions [ alive, freeVariables foldFn, transformFreeVars ]) list
                              bindElPipe = if elP /= "_" then
                                let elExpr = if pipe.curIsRef then unboxBorrowedVal elTy pipe.curVar
                                             else boxUnbox renames valueEnums globalClassFields currentMod elTy pipe.curTy pipe.curVar
                                in "let mut " <> elP <> " = " <> elExpr <> "; "
                              else ""
                              loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCodeT <> ";\n    " <> lBind <>
                                "let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                                "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                                "        __lf_cur = __lf_t.as_ref();\n" <>
                                pipe.code <>
                                "        " <> bindAcc <> bindElPipe <> "__lf_acc = " <> stepCode <> ";\n" <>
                                "    }\n    __lf_acc\n}"
                          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
          _ -> Nothing
        ListFoldlZipReverseSelf { foldFn, init, zipFn, list } ->
          case extractAbsParams 2 foldFn, extractAbsParams 2 zipFn of
            Just (Tuple [ accP, elP ] fBody), Just (Tuple [ zaP, zbP ] zBody) ->
              let fArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn)
                  zTy = inferTypeExpr currentMod aritiesMap globalClassFields bound zipFn
                  zArgTys = extractAllArgTypes zTy
                  zRetTy = extractFinalRetType zTy
                  accTy = fromMaybe Any (Array.index fArgTys 0)
                  elTy = fromMaybe Any (Array.index fArgTys 1)
                  zaTy = fromMaybe Any (Array.index zArgTys 0)
                  zbTy = fromMaybe Any (Array.index zArgTys 1)
                  accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                  zRetTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true zRetTy
                  zb0 = if zaP /= "_" then Map.insert zaP zaTy bound else bound
                  zBound = if zbP /= "_" then Map.insert zbP zbTy zb0 else zb0
                  zOuterFree = Set.delete zbP (Set.delete zaP (freeVariables zBody))
                  fOuterFree = Set.delete elP (Set.delete accP (freeVariables fBody))
                  zAlive = Set.delete zbP (Set.delete zaP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  fAlive = Set.delete elP (Set.delete accP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  zRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields zBound zAlive false zBody
                  zActualTy = inferTypeExpr currentMod aritiesMap globalClassFields zBound zBody
                  zCode = boxUnbox renames valueEnums globalClassFields currentMod zRetTy zActualTy zRaw
                  fb0 = if accP /= "_" then Map.insert accP accTy bound else bound
                  fBound = if elP /= "_" then Map.insert elP elTy fb0 else fb0
                  bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                  bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy zRetTy "__lf_z" <> "; " else "drop(__lf_z); "
                  fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields fBound fAlive false fBody
                  fActualTy = inferTypeExpr currentMod aritiesMap globalClassFields fBound fBody
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod accTy fActualTy fRaw
              in case ListIntrinsics.matchListProducerExpr currentMod reuseContext.tcoListProducers list of
                Just matchedProd | matchedProd.producer.adtMod == "Data_List_Types" && matchedProd.producer.adtType == "List" && matchedProd.producer.consCtor == "Cons" && matchedProd.nilCtor == "Nil" ->
                  let prodStateSan = Set.fromFoldable (map sanitizeIdent matchedProd.producer.stateParams)
                      allTransformsDirect = Array.all (\tr -> case tr of
                        ListTransformFilter p -> isJust (extractAbsParams 1 p)
                        ListTransformMap f -> isJust (extractAbsParams 1 f)) transforms
                      canFuseIntoProd = allTransformsDirect && Set.isEmpty (Set.intersection prodStateSan transformFreeVars)
                      stepAlive = Set.unions [ alive, zOuterFree, fOuterFree, transformFreeVars ]
                      prodAlive = Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars ]
                  in if canFuseIntoProd then
                       let prodOut = emitProducerToVecWith emitExpr (\rawProdElTy ->
                             map (\pipe ->
                               let pushExpr = if pipe.curIsRef then "(" <> pipe.curVar <> ").clone()" else pipe.curVar
                               in { outElemTy: pipe.curTy
                                  , emitPush: \elemExpr ->
                                      "'__lf_step: { let __lf_h = " <> elemExpr <> ";\n" <>
                                      pipe.code <>
                                      "            __defor_vec.push(" <> pushExpr <> "); }\n"
                                  }
                             ) (buildTransformPipelineWith "break '__lf_step;" rawProdElTy false stepAlive)
                           ) renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound prodAlive matchedProd
                           initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars, freeVariables list ]) init
                           readVecElem ty idxExpr =
                             if isCopyScalarTy prodOut.elemTy then
                               boxUnbox renames valueEnums globalClassFields currentMod ty prodOut.elemTy (prodOut.vecVar <> "[" <> idxExpr <> "]")
                             else
                               unboxBorrowedVal ty ("(&" <> prodOut.vecVar <> "[" <> idxExpr <> "])")
                           -- Producer builds elements in reverse list order, so index (n - 1 - i) is forward order and i is reversed order.
                           bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> readVecElem zaTy "__lf_n - 1 - __lf_i" <> "; " else ""
                           bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> readVecElem zbTy "__lf_i" <> "; " else ""
                           loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                             prodOut.setupCode <>
                             "    let __lf_n = " <> prodOut.vecVar <> ".len();\n" <>
                             "    for __lf_i in 0..__lf_n {\n" <>
                             "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                             "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                             "    }\n    __lf_acc\n}"
                       in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                     else
                       let prodOut = emitProducerToVec emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound prodAlive matchedProd
                       in case buildTransformPipelineFrom prodOut.elemTy false stepAlive of
                         Nothing -> Nothing
                         Just pipe ->
                           let initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars, freeVariables list ]) init
                               vecElemTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true pipe.curTy
                               pushExpr = if pipe.curIsRef then "(" <> pipe.curVar <> ").clone()" else pipe.curVar
                               readVecElem ty idxExpr =
                                 if isCopyScalarTy pipe.curTy then
                                   boxUnbox renames valueEnums globalClassFields currentMod ty pipe.curTy ("__lf_vec[" <> idxExpr <> "]")
                                 else
                                   unboxBorrowedVal ty ("(&__lf_vec[" <> idxExpr <> "])")
                               bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> readVecElem zaTy "__lf_i" <> "; " else ""
                               bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> readVecElem zbTy "__lf_n - 1 - __lf_i" <> "; " else ""
                               loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                                 prodOut.setupCode <>
                                 "    let mut __lf_vec: Vec<" <> vecElemTyStr <> "> = Vec::with_capacity(" <> prodOut.vecVar <> ".len());\n" <>
                                 "    for __lf_h in " <> prodOut.vecVar <> ".into_iter().rev() {\n" <>
                                 pipe.code <>
                                 "        __lf_vec.push(" <> pushExpr <> ");\n" <>
                                 "    }\n" <>
                                 "    let __lf_n = __lf_vec.len();\n" <>
                                 "    for __lf_i in 0..__lf_n {\n" <>
                                 "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                                 "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                                 "    }\n    __lf_acc\n}"
                           in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                _ ->
                  if Array.null transforms then
                    let initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables list ]) init
                        Tuple lBind lRef = emitBorrowedList "flz" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn ]) list
                        bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> unboxBorrowedVal zaTy "__lf_a" <> "; " else ""
                        bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> unboxBorrowedVal zbTy "__lf_b" <> "; " else ""
                        loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                          "let mut __lf_vec: Vec<&crate::UnknownType> = Vec::new();\n" <>
                          "    let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                          "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur { __lf_vec.push(__lf_h); __lf_cur = __lf_t.as_ref(); }\n" <>
                          "    let __lf_n = __lf_vec.len();\n" <>
                          "    for __lf_i in 0..__lf_n {\n" <>
                          "        let __lf_a = __lf_vec[__lf_i];\n" <>
                          "        let __lf_b = __lf_vec[__lf_n - 1 - __lf_i];\n" <>
                          "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                          "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                          "    }\n    __lf_acc\n}"
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                  else case buildTransformPipeline (Set.unions [ alive, zOuterFree, fOuterFree, transformFreeVars ]) of
                    Nothing -> Nothing
                    Just pipe ->
                      let initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars, freeVariables list ]) init
                          Tuple lBind lRef = emitBorrowedList "flz" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars ]) list
                          vecElemTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true pipe.curTy
                          pushExpr = if pipe.curIsRef then "(" <> pipe.curVar <> ").clone()" else pipe.curVar
                          readVecElem ty idxExpr =
                            if isCopyScalarTy pipe.curTy then
                              boxUnbox renames valueEnums globalClassFields currentMod ty pipe.curTy ("__lf_vec[" <> idxExpr <> "]")
                            else
                              unboxBorrowedVal ty ("(&__lf_vec[" <> idxExpr <> "])")
                          bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> readVecElem zaTy "__lf_i" <> "; " else ""
                          bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> readVecElem zbTy "__lf_n - 1 - __lf_i" <> "; " else ""
                          loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                            "let mut __lf_vec: Vec<" <> vecElemTyStr <> "> = Vec::new();\n" <>
                            "    let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                            "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                            "        __lf_cur = __lf_t.as_ref();\n" <>
                            pipe.code <>
                            "        __lf_vec.push(" <> pushExpr <> ");\n" <>
                            "    }\n" <>
                            "    let __lf_n = __lf_vec.len();\n" <>
                            "    for __lf_i in 0..__lf_n {\n" <>
                            "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                            "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                            "    }\n    __lf_acc\n}"
                      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
            _, _ -> Nothing
        ListFoldlZip { foldFn, init, zipFn, left, right } ->
          case extractAbsParams 2 foldFn, extractAbsParams 2 zipFn of
            Just (Tuple [ accP, elP ] fBody), Just (Tuple [ zaP, zbP ] zBody) ->
              let fArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn)
                  zTy = inferTypeExpr currentMod aritiesMap globalClassFields bound zipFn
                  zArgTys = extractAllArgTypes zTy
                  zRetTy = extractFinalRetType zTy
                  accTy = fromMaybe Any (Array.index fArgTys 0)
                  elTy = fromMaybe Any (Array.index fArgTys 1)
                  zaTy = fromMaybe Any (Array.index zArgTys 0)
                  zbTy = fromMaybe Any (Array.index zArgTys 1)
                  accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                  zRetTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true zRetTy
                  initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables left, freeVariables right ]) init
                  Tuple lBind lRef = emitBorrowedList "flzl" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables right ]) left
                  Tuple rBind rRef = emitBorrowedList "flzr" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables left ]) right
                  zb0 = if zaP /= "_" then Map.insert zaP zaTy bound else bound
                  zBound = if zbP /= "_" then Map.insert zbP zbTy zb0 else zb0
                  zOuterFree = Set.delete zbP (Set.delete zaP (freeVariables zBody))
                  fOuterFree = Set.delete elP (Set.delete accP (freeVariables fBody))
                  zAlive = Set.delete zbP (Set.delete zaP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  fAlive = Set.delete elP (Set.delete accP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> unboxBorrowedVal zaTy "__lf_a" <> "; " else ""
                  bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> unboxBorrowedVal zbTy "__lf_b" <> "; " else ""
                  zRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields zBound zAlive false zBody
                  zActualTy = inferTypeExpr currentMod aritiesMap globalClassFields zBound zBody
                  zCode = boxUnbox renames valueEnums globalClassFields currentMod zRetTy zActualTy zRaw
                  fb0 = if accP /= "_" then Map.insert accP accTy bound else bound
                  fBound = if elP /= "_" then Map.insert elP elTy fb0 else fb0
                  bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                  bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy zRetTy "__lf_z" <> "; " else "drop(__lf_z); "
                  fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields fBound fAlive false fBody
                  fActualTy = inferTypeExpr currentMod aritiesMap globalClassFields fBound fBody
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod accTy fActualTy fRaw
                  loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <> rBind <>
                    "let mut __lf_cl: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                    "    let mut __lf_cr: &" <> listTypesPrefix <> "List = " <> rRef <> ";\n" <>
                    "    while let (" <> listTypesPrefix <> "List::Cons(ref __lf_a, ref __lf_ta), " <> listTypesPrefix <> "List::Cons(ref __lf_b, ref __lf_tb)) = (__lf_cl, __lf_cr) {\n" <>
                    "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                    "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                    "        __lf_cl = __lf_ta.as_ref();\n        __lf_cr = __lf_tb.as_ref();\n" <>
                    "    }\n    __lf_acc\n}"
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
            _, _ -> Nothing

emitStackListUpdate
  :: EmitExprFn -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> StackListInfo
  -> String
  -> NeutralExpr
  -> Maybe { prep :: String, apply :: String }
emitStackListUpdate emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive sl tag expr =
  let
    emitBorrowedRecProp refExpr prop =
      case uniqueRecordShapeForField renames reuseContext.knownRecordShapes prop of
        Just rec -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName prop of
          Just fk ->
            "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Owned(" <> fieldKindBoxExpr fk ("__rr." <> recordFieldIdent renames prop) <> "), __rb => __rb.__purust_borrow_" <> fieldBase renames prop <> "() }"
          Nothing ->
            "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames prop <> ".as_ref().unwrap()), __rb => __rb.__purust_borrow_" <> fieldBase renames prop <> "() }"
        Nothing ->
          "(" <> refExpr <> ").__purust_borrow_" <> fieldBase renames prop <> "()"
    emitPushVal curBound curAlive elemExpr = case sl.unboxedAdt of
      Nothing ->
        let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields curBound curAlive false elemExpr
            ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound elemExpr
            targetTy = if sl.spec.payloadIsValue then Any else sl.spec.payloadTy
            valCode = boxUnbox renames valueEnums globalClassFields currentMod targetTy ty raw
        in sl.ovVar <> ".push(" <> valCode <> "); "
      Just ua -> case matchUnboxedAdtCtorExpr currentMod ua elemExpr of
        Just { ctor, arg: Nothing } ->
          if ua.hasIntPayload then
            sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, purust_core::Value::Unit)); "
          else
            sl.ovVar <> ".push((" <> show ctor.tag <> "u8, purust_core::Value::Unit)); "
        Just { ctor, arg: Just aExpr } ->
          let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields curBound curAlive false aExpr
              ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound aExpr
          in if ua.hasIntPayload && ctor.isInt then
               let iCode = boxUnbox renames valueEnums globalClassFields currentMod Int ty raw
               in sl.ovVar <> ".push(" <> sl.elEnumName <> "::Int(" <> show ctor.tag <> "u8, " <> iCode <> ")); "
             else
               let boxed = boxUnbox renames valueEnums globalClassFields currentMod Any ty raw
               in if ua.hasIntPayload then
                    sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, " <> boxed <> ")); "
                  else
                    sl.ovVar <> ".push((" <> show ctor.tag <> "u8, " <> boxed <> ")); "
        Nothing -> ""
    emitUpd depth curAlive = case _ of
      StackTail -> ""
      StackSame ->
        if not sl.spec.payloadIsValue then
          if Set.member sl.paramName curAlive then
            "if let std::option::Option::Some(ref __ssv) = " <> sl.valVar <> " { " <> sl.ovVar <> ".push(__ssv.clone()); } "
          else
            "if let std::option::Option::Some(__ssv) = " <> sl.valVar <> ".take() { " <> sl.ovVar <> ".push(__ssv); } "
        else
          let valExpr = if Set.member sl.paramName curAlive then sl.valVar <> ".clone()" else sl.valVar
          in case sl.unboxedAdt of
            Just ua | ua.hasIntPayload ->
              let intCond = String.joinWith " || " (map (\c -> sl.tagVar <> " == " <> show c.tag <> "u8") (Array.filter _.isInt ua.ctors))
              in "if " <> sl.neVar <> " { if " <> intCond <> " { " <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Int(" <> sl.tagVar <> ", " <> sl.intValVar <> ")); } else { " <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> sl.tagVar <> ", " <> valExpr <> ")); } } "
            Just _ -> "if " <> sl.neVar <> " { " <> sl.ovVar <> ".push((" <> sl.tagVar <> ", " <> valExpr <> ")); } "
            Nothing -> "if " <> sl.neVar <> " { " <> sl.ovVar <> ".push(" <> valExpr <> "); } "
      StackCons h rest ->
        let restFvs = stackUpdateFreeVars rest
            hAlive = Set.union curAlive restFvs
            hVar = "__stk_h_" <> tag <> "_" <> show depth
            restCode = emitUpd (depth + 1) curAlive rest
        in case sl.unboxedAdt of
          Nothing ->
            let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound hAlive false h
                ty = inferTypeExpr currentMod aritiesMap globalClassFields bound h
                targetTy = if sl.spec.payloadIsValue then Any else sl.spec.payloadTy
                valCode = boxUnbox renames valueEnums globalClassFields currentMod targetTy ty raw
            in "let " <> hVar <> " = " <> valCode <> "; " <> restCode <> sl.ovVar <> ".push(" <> hVar <> "); "
          Just ua -> case matchUnboxedAdtCtorExpr currentMod ua h of
            Just { ctor, arg: Nothing } ->
              if ua.hasIntPayload then
                restCode <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, purust_core::Value::Unit)); "
              else
                restCode <> sl.ovVar <> ".push((" <> show ctor.tag <> "u8, purust_core::Value::Unit)); "
            Just { ctor, arg: Just aExpr } ->
              let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound hAlive false aExpr
                  ty = inferTypeExpr currentMod aritiesMap globalClassFields bound aExpr
              in if ua.hasIntPayload && ctor.isInt then
                   let iCode = boxUnbox renames valueEnums globalClassFields currentMod Int ty raw
                   in "let " <> hVar <> ": i64 = " <> iCode <> "; " <> restCode <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Int(" <> show ctor.tag <> "u8, " <> hVar <> ")); "
                 else
                   let boxed = boxUnbox renames valueEnums globalClassFields currentMod Any ty raw
                   in if ua.hasIntPayload then
                        "let " <> hVar <> " = " <> boxed <> "; " <> restCode <> sl.ovVar <> ".push(" <> sl.elEnumName <> "::Val(" <> show ctor.tag <> "u8, " <> hVar <> ")); "
                      else
                        "let " <> hVar <> " = " <> boxed <> "; " <> restCode <> sl.ovVar <> ".push((" <> show ctor.tag <> "u8, " <> hVar <> ")); "
            Nothing -> ""
      StackFoldrCons arr fnExpr elParam elemExpr initUpd ->
        let arrVar = "__stk_arr_" <> tag <> "_" <> show depth
            elemFvs = Set.delete elParam (freeVariables elemExpr)
            initFvs = stackUpdateFreeVars initUpd
            arrAlive = Set.unions [ curAlive, elemFvs, initFvs ]
            arrTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arr
            borrowedPropArr = case stripCodegenWrappers arr of
              NeutralExpr (Accessor arrBase (GetProp arrProp))
                | not (Array.elem arrProp [ "", "unwrap", "clone", "as_ref", "vals", "call" ]) ->
                    case localVarName arrBase of
                      Just baseNm
                        | not (Set.member baseNm reuseContext.borrowedAdtVars)
                        , not (Set.member baseNm reuseContext.borrowedRcAdtVars)
                        , not (Map.member baseNm reuseContext.unboxedVars)
                        , not (Map.member baseNm reuseContext.scalarizedRecExitVars)
                        , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arrBase) == "crate::UnknownType" ->
                            Just { baseNm, expr: emitBorrowedRecProp ("&" <> baseNm) arrProp }
                      _ -> case stripCodegenWrappers arrBase of
                        NeutralExpr (Accessor innerBase (GetCtorField (Qualified mbM _) _ (ProperName tNm) (Ident cNm) _ fIdx))
                          | Just bNm <- localVarName innerBase ->
                              let iMod = case mbM of
                                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                    Nothing -> currentMod
                              in case Map.lookup bNm reuseContext.borrowedFlagTupleVars of
                                Just ft | iMod == "Data_Tuple" && sanitizeIdent cNm == "Tuple" && fIdx == 1 ->
                                  Just { baseNm: bNm, expr: emitBorrowedRecProp ft.sndVar arrProp }
                                _ -> case Map.lookup bNm reuseContext.downcastAdtVars of
                                  Just d ->
                                    let iEnum = if iMod == currentMod then "crate::" <> sanitizeIdent tNm else "Purs_" <> iMod <> "::" <> sanitizeIdent tNm
                                        iFqn = iMod <> "_" <> sanitizeIdent cNm
                                        iFTy = case Map.lookup iFqn aritiesMap of
                                          Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                                          Nothing -> Any
                                        iFRepr = codegenExprTypeWithValueEnums valueEnums currentMod false iFTy
                                    in if d.innerAdt == iEnum && (iFRepr == "crate::UnknownType" || iFRepr == "purust_core::Value") then
                                         let mPats = String.joinWith ", " (map (\i -> if i == fIdx then "ref __rf" else "_") (Array.range 0 fIdx)) <> ", .."
                                         in Just { baseNm: bNm, expr: "{ match " <> d.refVar <> " { " <> iEnum <> "::" <> sanitizeIdent cNm <> "(" <> mPats <> ") => " <> emitBorrowedRecProp "__rf" arrProp <> ", _ => unreachable!() } }" }
                                       else Nothing
                                  Nothing -> Nothing
                        _ -> Nothing
              _ -> Nothing
            arrBindCode = case borrowedPropArr of
              Just bp -> "let " <> arrVar <> " = " <> bp.expr <> "; "
              Nothing ->
                let arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound arrAlive false arr
                    arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any arrTy arrRaw
                in "let " <> arrVar <> " = " <> arrCode <> "; "
            arrRefExpr = case borrowedPropArr of
              Just _ -> "&*" <> arrVar
              Nothing -> "&" <> arrVar
            fnTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fnExpr
            elTyFromFn = fromMaybe Any (Array.index (extractAllArgTypes fnTy) 0)
            elTy = if unwrapType elTyFromFn == Any then case unwrapType arrTy of
                ADT "Array" _ [ t ] -> t
                _ -> Any
              else elTyFromFn
            elBound = if elParam == "_" then bound else Map.insert elParam elTy bound
            loopAlive = Set.union curAlive elemFvs
            pushStmt = emitPushVal elBound loopAlive elemExpr
            initBaseAlive = case borrowedPropArr of
              Just bp | not (Set.member bp.baseNm reuseContext.borrowedRefValVars) ->
                Set.insert bp.baseNm (Set.union curAlive elemFvs)
              _ -> Set.union curAlive elemFvs
            initCode = emitUpd (depth + 1) initBaseAlive initUpd
            intBind = if elParam == "_" then "" else "let mut " <> elParam <> ": i64 = __fl_el; "
            boxedBind = if elParam == "_" then "" else "let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> "; "
            loopCode =
              if unwrapType elTy == Int then
                "match purust_core::IntItems::from(" <> arrRefExpr <> ") { "
                  <> "purust_core::IntItems::Ints32(__fl_ints) => { for &__fl_el32 in __fl_ints.iter().rev() { let __fl_el: i64 = __fl_el32 as i64; " <> intBind <> pushStmt <> "} } "
                  <> "purust_core::IntItems::Ints(__fl_ints) => { for &__fl_el in __fl_ints.iter().rev() { " <> intBind <> pushStmt <> "} } "
                  <> "_ => { let __fl_len = " <> arrVar <> ".array_len(); for __fl_i in (0..__fl_len).rev() { let __fl_el = " <> arrVar <> ".array_get(__fl_i); " <> boxedBind <> pushStmt <> "} } "
                  <> "} "
              else
                "let __fl_len = " <> arrVar <> ".array_len(); for __fl_i in (0..__fl_len).rev() { let __fl_el = " <> arrVar <> ".array_get(__fl_i); " <> boxedBind <> pushStmt <> "} "
            dropArrCode = if isJust borrowedPropArr then "drop(" <> arrVar <> "); " else ""
        in arrBindCode <> initCode <> loopCode <> dropArrCode
  in case matchStackListUpdate currentMod sl.spec sl.paramName expr of
    Nothing -> Nothing
    Just upd -> Just { prep: emitUpd 0 alive upd, apply: "" }

emitTwoListQueueUpdate
  :: EmitExprFn -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> TwoListQueueInfo
  -> String
  -> NeutralExpr
  -> Maybe { prep :: String, apply :: String }
emitTwoListQueueUpdate emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive ql tag expr =
  let aliases = queueAliasesFor ql reuseContext.twoListQueues
  in case matchTwoListQueueUpdate currentMod aliases ql.frontField ql.backField expr of
    Nothing -> Nothing
    Just QueueUpdSame -> Just { prep: "", apply: "" }
    Just (QueueUpdPush elemExpr) ->
      let elVar = "__vd_el_" <> tag
      in case ql.elemKind of
        QueueTupleIntInt ->
          let tupParts = case stripCodegenWrappers elemExpr of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Tuple") [ Tuple _ e0, Tuple _ e1 ]) -> Just (Tuple e0 e1)
                NeutralExpr (App fn args) | directCallName currentMod fn == Just "Data_Tuple_Tuple", [ e0, e1 ] <- NonEmptyArray.toArray args -> Just (Tuple e0 e1)
                NeutralExpr (UncurriedApp fn [ e0, e1 ]) | directCallName currentMod fn == Just "Data_Tuple_Tuple" -> Just (Tuple e0 e1)
                _ -> Nothing
          in case tupParts of
            Just (Tuple e0 e1) ->
              let e0Alive = Set.union alive (freeVariables e1)
                  e0Raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound e0Alive false e0
                  e0Code = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound e0) e0Raw
                  e1Raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false e1
                  e1Code = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound e1) e1Raw
              in Just
                { prep: "let " <> elVar <> ": (i64, i64) = (" <> e0Code <> ", " <> e1Code <> "); "
                , apply: ql.varName <> ".push_back(" <> elVar <> "); "
                }
            Nothing -> Nothing
        QueueInt ->
          let eRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false elemExpr
              eCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound elemExpr) eRaw
          in Just
            { prep: "let " <> elVar <> ": i64 = " <> eCode <> "; "
            , apply: ql.varName <> ".push_back(" <> elVar <> "); "
            }
        QueueValue ->
          let eRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false elemExpr
              eCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound elemExpr) eRaw
          in Just
            { prep: "let " <> elVar <> ": crate::UnknownType = " <> eCode <> "; "
            , apply: ql.varName <> ".push_back(" <> elVar <> "); "
            }

-- | Deforest `Data.List.foldl step init (builder args... Nil)` directly into a
-- | local recursive fold over the builder's input structure with zero `List`
-- | heap allocations and borrowed `&T` ADT recursion when available.
tryEmitEndoListFold
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> ExprType
  -> ExprType
  -> String
  -> String
  -> String
  -> String
  -> NeutralExpr
  -> Maybe String
tryEmitEndoListFold emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy accTy elTy accP elP initCode stepCode listExpr =
  let
    isNilExpr e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ _ (Ident "Nil") []) -> true
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.List.Types")) (Ident "Nil"))) -> true
      NeutralExpr (Var (Qualified Nothing (Ident "Nil"))) | currentMod == "Data_List_Types" -> true
      _ -> false
    matchBuilderCall = case stripCodegenWrappers listExpr of
      NeutralExpr (App fn args) | Just fnName <- directCallName currentMod fn ->
        case Map.lookup fnName reuseContext.endoListBuilders, Array.unsnoc (NonEmptyArray.toArray args) of
          Just b, Just { init: callArgs, last: nilArg }
            | Array.length callArgs == Array.length b.params && isNilExpr nilArg ->
                Just { fnName, b, callArgs }
          _, _ -> Nothing
      _ -> Nothing
    matchCons e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ]) ->
        Just { el, rest }
      NeutralExpr (App f as)
        | directCallName currentMod f == Just "Data_List_Types_Cons"
        , [ el, rest ] <- NonEmptyArray.toArray as ->
            Just { el, rest }
      _ -> Nothing
  in case matchBuilderCall of
    Nothing -> Nothing
    Just { fnName, b, callArgs } ->
      let
        arity = Array.length b.params + 1
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        elTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true elTy
        mbAb = case Map.lookup fnName reuseContext.adtBorrowFns of
          Just ab | not ab.rcBorrow && ab.paramIdx < Array.length b.params -> Just ab
          _ -> Nothing
        wReuse = case mbAb of
          Just ab -> case Array.index b.params ab.paramIdx of
            Just (Tuple pNm _) -> reuseContext { borrowedAdtVars = Set.insert pNm reuseContext.borrowedAdtVars }
            Nothing -> reuseContext
          Nothing -> reuseContext
        wBound = Array.foldl (\m (Tuple pNm pTy) -> Map.insert pNm pTy m) Map.empty b.params
        emitArgVal curReuse curBound curAlive idx argExpr =
          let expTy = fromMaybe Any (map (\(Tuple _ t) -> t) (Array.index b.params idx))
          in case mbAb of
            Just ab | ab.paramIdx == idx ->
              case stripCodegenWrappers argExpr of
                NeutralExpr (Local _ _) | Just vNm <- localVarName argExpr, Set.member vNm curReuse.borrowedAdtVars -> vNm
                NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx))
                  | Just bNm <- localVarName base, Set.member bNm curReuse.borrowedAdtVars ->
                      let bMod = case mbM of
                            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                            Nothing -> currentMod
                          bFqn = bMod <> "_" <> sanitizeIdent (unwrap cId)
                          declFTy = case Map.lookup bFqn aritiesMap of
                            Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                            Nothing -> Any
                          fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false declFTy
                          bCtor = sanitizeIdent (unwrap cId)
                          matchPats = String.joinWith ", " (map (\j -> if j == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                      in if fRepr == ab.adtRepr then
                           "{ match " <> bNm <> " { " <> ab.innerAdt <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.as_ref(), _ => unreachable!() } }"
                         else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                           "{ match " <> bNm <> " { " <> ab.innerAdt <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.unwrap_class::<" <> ab.innerAdt <> ">(), _ => unreachable!() } }"
                         else
                           let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                               act = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                           in "(" <> boxUnbox renames valueEnums globalClassFields currentMod expTy act raw <> ").as_ref()"
                _ ->
                  let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                      act = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                  in if unwrapType act == Any then "(" <> raw <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
                     else "(" <> boxUnbox renames valueEnums globalClassFields currentMod expTy act raw <> ").as_ref()"
            _ ->
              let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                  act = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
              in boxUnbox renames valueEnums globalClassFields currentMod expTy act raw
        emitBuilder curBound curAlive e = case stripCodegenWrappers e of
          NeutralExpr (Fail _) -> "unimplemented!()"
          NeutralExpr (Local _ _) | localVarName e == Just b.accParam -> "__ef_acc"
          _ -> case matchCons e of
            Just { el, rest } ->
              let elAlive = Set.union curAlive (freeVariables rest)
                  elRaw = emitExpr renames valueEnums currentMod allZeroArity wReuse Nothing aritiesMap globalClassFields curBound elAlive false el
                  elAct = inferTypeExpr currentMod aritiesMap globalClassFields curBound el
                  elCode = boxUnbox renames valueEnums globalClassFields currentMod elTy elAct elRaw
                  restCode = emitBuilder curBound curAlive rest
              in "{ __ef_acc = __ef_step(__ef_acc, " <> elCode <> "); " <> restCode <> " }"
            Nothing -> case stripCodegenWrappers e of
              NeutralExpr (App fn args)
                | directCallName currentMod fn == Just fnName && NonEmptyArray.length args == arity ->
                    case Array.unsnoc (NonEmptyArray.toArray args) of
                      Just { init: preArgs, last: restArg } ->
                        case stripCodegenWrappers restArg of
                          NeutralExpr (Branch rbs rdef)
                            | NonEmptyArray.length rbs <= 4
                            , localVarName rdef == Just b.accParam
                                || Array.any (\(Pair _ arm) -> localVarName arm == Just b.accParam) (NonEmptyArray.toArray rbs) ->
                                let mkBranchCall arm = NeutralExpr (App fn (NonEmptyArray.snoc' preArgs arm))
                                    distributed = NeutralExpr (Branch (map (\(Pair c a) -> Pair c (mkBranchCall a)) rbs) (mkBranchCall rdef))
                                in emitBuilder curBound curAlive distributed
                          _ ->
                            let restIsAcc = localVarName restArg == Just b.accParam
                                argFrees = map freeVariables preArgs
                                argCodes = Array.mapWithIndex (\i a ->
                                  let subF = Array.drop (i + 1) argFrees
                                      aAlive = Set.union curAlive (Set.union (freeVariables restArg) (Array.foldl Set.union Set.empty subF))
                                  in emitArgVal wReuse curBound aAlive i a
                                ) preArgs
                            in if restIsAcc then
                                 let tmps = String.joinWith "" (Array.mapWithIndex (\i ac -> "let __ef_next_" <> show i <> " = " <> ac <> "; ") argCodes)
                                     assigns = String.joinWith "" (Array.mapWithIndex (\i (Tuple pNm _) -> pNm <> " = __ef_next_" <> show i <> "; ") b.params)
                                 in "{ " <> tmps <> assigns <> "continue; }"
                               else
                                 let callExpr = "__purust_efold(__ef_step, " <> String.joinWith ", " argCodes <> ", __ef_acc)"
                                     restCode = emitBuilder curBound curAlive restArg
                                 in "{ __ef_acc = " <> callExpr <> "; " <> restCode <> " }"
                      Nothing -> "unimplemented!()"
              NeutralExpr (Branch bs def) ->
                let bsArr = NonEmptyArray.toArray bs
                    goBr idx = case Array.index bsArr idx of
                      Nothing -> emitBuilder curBound curAlive def
                      Just (Pair c arm) ->
                        let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) bsArr)))
                            cAlive = Set.union curAlive restFvs
                            cRaw = emitExpr renames valueEnums currentMod allZeroArity wReuse Nothing aritiesMap globalClassFields curBound cAlive false c
                            cTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound c
                            cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                        in "if " <> cCode <> " {\n        " <> emitBuilder curBound curAlive arm <> "\n    } else {\n        " <> goBr (idx + 1) <> "\n    }"
                in goBr 0
              NeutralExpr (Let mbId lvl v body') ->
                let nm = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                    vAlive = Set.union curAlive (Set.delete nm (freeVariables body'))
                    vRaw = emitExpr renames valueEnums currentMod allZeroArity wReuse Nothing aritiesMap globalClassFields curBound vAlive false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                in "{ let mut " <> nm <> " = " <> vRaw <> "; " <> emitBuilder (Map.insert nm vTy curBound) curAlive body' <> " }"
              _ -> "unimplemented!()"
        fnGenerics = case mbAb of
          Just _ -> "<'__pa, __EF: FnMut(" <> accTyStr <> ", " <> elTyStr <> ") -> " <> accTyStr <> ">"
          Nothing -> "<__EF: FnMut(" <> accTyStr <> ", " <> elTyStr <> ") -> " <> accTyStr <> ">"
        fnParams = String.joinWith ", " (Array.mapWithIndex (\i (Tuple pNm pTy) ->
          let tyStr = case mbAb of
                Just ab | ab.paramIdx == i -> "&'__pa " <> ab.innerAdt
                _ -> codegenExprTypeWithValueEnums valueEnums currentMod true pTy
          in "mut " <> pNm <> ": " <> tyStr
        ) b.params)
        fnBody = emitBuilder wBound Set.empty b.body
        outerArgFrees = map freeVariables callArgs
        outerArgs = Array.mapWithIndex (\i a ->
          let subF = Array.drop (i + 1) outerArgFrees
              aAlive = Set.union alive (Array.foldl Set.union Set.empty subF)
          in emitArgVal reuseContext bound aAlive i a
        ) callArgs
        stepAccBind = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __ef_a; " else "drop(__ef_a); "
        stepElBind = if elP /= "_" then "let mut " <> elP <> ": " <> elTyStr <> " = __ef_e; " else "drop(__ef_e); "
        fusedCode =
          "{\n" <>
          "    fn __purust_efold" <> fnGenerics <> "(__ef_step: &mut __EF, " <> fnParams <> ", mut __ef_acc: " <> accTyStr <> ") -> " <> accTyStr <> " {\n" <>
          "        loop {\n" <>
          "            break " <> fnBody <> ";\n" <>
          "        }\n" <>
          "    }\n" <>
          "    let mut __ef_step = |mut __ef_a: " <> accTyStr <> ", mut __ef_e: " <> elTyStr <> "| -> " <> accTyStr <> " { " <> stepAccBind <> stepElBind <> stepCode <> " };\n" <>
          "    __purust_efold(&mut __ef_step, " <> String.joinWith ", " outerArgs <> ", " <> initCode <> ")\n" <>
          "}"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy fusedCode)

emitTrmcListFilter
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Array String
  -> String
  -> String
  -> String
  -> String
  -> TrmcListFilterSpec
  -> String
emitTrmcListFilter emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields innerBound capturedArr fnName ltDecl allArgsCode retTyStr spec =
  let
    predBound = Array.foldl (\b c -> Map.insert c Int b) innerBound spec.hoistedIntCaps
    predReuse = boxCtx
      { borrowedAdtVars = Set.insert spec.paramName boxCtx.borrowedAdtVars
      , borrowedRcAdtVars = Set.delete spec.paramName boxCtx.borrowedRcAdtVars
      , linearLoopMaps = Map.delete spec.paramName boxCtx.linearLoopMaps
      , stackListParams = Map.delete spec.paramName boxCtx.stackListParams
      , unboxedVars = Map.delete spec.paramName boxCtx.unboxedVars
      }
    predAlive = Set.fromFoldable (map sanitizeIdent capturedArr)
    predRaw = emitExpr renames valueEnums currentMod allZeroArity predReuse Nothing aritiesMap globalClassFields predBound predAlive false spec.predExpr
    predTy = inferTypeExpr currentMod aritiesMap globalClassFields predBound spec.predExpr
    predBool0 = boxUnbox renames valueEnums globalClassFields currentMod Boolean predTy predRaw
    predBool = if spec.invertPred then "!(" <> predBool0 <> ")" else predBool0
    hoistDecls = String.joinWith "" (map (\c -> "        let " <> c <> ": i64 = (" <> c <> ").unwrap_int();\n") spec.hoistedIntCaps)
  in "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n" <>
     "        let mut __trmc_head = " <> spec.paramName <> ";\n" <>
     "        if matches!(__trmc_head.as_ref(), " <> spec.innerAdt <> "::" <> spec.nilRust <> ") {\n" <>
     "            return __trmc_head;\n" <>
     "        }\n" <>
     hoistDecls <>
     "        let mut __trmc_cur: &mut std::rc::Rc<" <> spec.innerAdt <> "> = &mut __trmc_head;\n" <>
     "        loop {\n" <>
     "            if matches!(__trmc_cur.as_ref(), " <> spec.innerAdt <> "::" <> spec.nilRust <> ") {\n" <>
     "                break;\n" <>
     "            }\n" <>
     "            let __trmc_keep_opt: std::option::Option<bool> = if let std::option::Option::Some(__trmc_m) = std::rc::Rc::get_mut(__trmc_cur) {\n" <>
     "                let " <> spec.paramName <> ": &" <> spec.innerAdt <> " = &*__trmc_m;\n" <>
     "                std::option::Option::Some(" <> predBool <> ")\n" <>
     "            } else {\n" <>
     "                std::option::Option::None\n" <>
     "            };\n" <>
     "            if let std::option::Option::Some(__trmc_keep) = __trmc_keep_opt {\n" <>
     "                if __trmc_keep {\n" <>
     "                    match std::rc::Rc::get_mut({ __trmc_cur }).unwrap() {\n" <>
     "                        " <> spec.innerAdt <> "::" <> spec.consRust <> "(_, __trmc_tl) => { __trmc_cur = __trmc_tl; }\n" <>
     "                        _ => unreachable!(),\n" <>
     "                    }\n" <>
     "                } else {\n" <>
     "                    let __trmc_next = match std::rc::Rc::get_mut(__trmc_cur).unwrap().__purust_take() {\n" <>
     "                        std::option::Option::Some(" <> spec.innerAdt <> "::" <> spec.consRust <> "(_, __trmc_tl)) => __trmc_tl,\n" <>
     "                        _ => unreachable!(),\n" <>
     "                    };\n" <>
     "                    *__trmc_cur = __trmc_next;\n" <>
     "                }\n" <>
     "            } else {\n" <>
     "                let mut __trmc_kept: std::vec::Vec<" <> spec.headRustTy <> "> = std::vec::Vec::new();\n" <>
     "                let mut __trmc_scan: &" <> spec.innerAdt <> " = __trmc_cur.as_ref();\n" <>
     "                while let " <> spec.innerAdt <> "::" <> spec.consRust <> "(ref __trmc_h, ref __trmc_tl) = *__trmc_scan {\n" <>
     "                    let __trmc_keep: bool = {\n" <>
     "                        let " <> spec.paramName <> ": &" <> spec.innerAdt <> " = __trmc_scan;\n" <>
     "                        " <> predBool <> "\n" <>
     "                    };\n" <>
     "                    if __trmc_keep {\n" <>
     "                        __trmc_kept.push(__trmc_h.clone());\n" <>
     "                    }\n" <>
     "                    __trmc_scan = __trmc_tl.as_ref();\n" <>
     "                }\n" <>
     "                let mut __trmc_res: std::rc::Rc<" <> spec.innerAdt <> "> = std::rc::Rc::new(" <> spec.innerAdt <> "::" <> spec.nilRust <> ");\n" <>
     "                for __trmc_el in __trmc_kept.into_iter().rev() {\n" <>
     "                    __trmc_res = std::rc::Rc::new(" <> spec.innerAdt <> "::" <> spec.consRust <> "(__trmc_el, __trmc_res));\n" <>
     "                }\n" <>
     "                *__trmc_cur = __trmc_res;\n" <>
     "                break;\n" <>
     "            }\n" <>
     "        }\n" <>
     "        __trmc_head\n" <>
     "    }"

tryEmitRevAccListFold
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> ExprType
  -> ExprType
  -> String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitRevAccListFold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy accTy elTy accP elP initExpr stepBody listExpr =
  case stripCodegenWrappers listExpr of
    NeutralExpr (App lFn lArgs) ->
      tryMatch lFn (NonEmptyArray.toArray lArgs)
    NeutralExpr (UncurriedApp lFn lArgs) ->
      tryMatch lFn lArgs
    _ -> Nothing
  where
  hasRaPrefix s = String.indexOf (Pattern "__ra_") s == Just 0
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  isListMod mbM = case mbM of
    Just (ModuleName "Data.List.Types") -> true
    Nothing -> currentMod == "Data_List_Types"
    _ -> false
  matchConsOf accParam e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ])
      | isListMod mbM && localVarName rest == Just accParam -> Just el
    NeutralExpr (App cFn cArgs)
      | directCallName currentMod cFn == Just "Data_List_Types_Cons"
      , [ el, rest ] <- NonEmptyArray.toArray cArgs
      , localVarName rest == Just accParam -> Just el
    _ -> Nothing
  isReverseOf accParam e = case stripCodegenWrappers e of
    NeutralExpr (App rFn rArgs)
      | directCallName currentMod rFn == Just "Data_List_reverse"
      , [ a ] <- NonEmptyArray.toArray rArgs
      , localVarName a == Just accParam -> true
    NeutralExpr (UncurriedApp rFn [ a ])
      | directCallName currentMod rFn == Just "Data_List_reverse"
      , localVarName a == Just accParam -> true
    _ -> false
  alphaRenameClosed env e@(NeutralExpr syn) = case syn of
    Local mbId lvl ->
      let nm = identOf mbId lvl
      in case Map.lookup nm env of
        Just newNm -> NeutralExpr (Local (Just (Ident newNm)) (Level (-985)))
        Nothing -> e
    Let mbId lvl v b ->
      let nm = identOf mbId lvl
          newNm = if nm == "_" then "_" else "__ra_" <> nm
      in NeutralExpr (Let (Just (Ident newNm)) lvl (alphaRenameClosed env v) (alphaRenameClosed (Map.insert nm newNm env) b))
    EffectBind mbId lvl v b ->
      let nm = identOf mbId lvl
          newNm = if nm == "_" then "_" else "__ra_" <> nm
      in NeutralExpr (EffectBind (Just (Ident newNm)) lvl (alphaRenameClosed env v) (alphaRenameClosed (Map.insert nm newNm env) b))
    Abs ps b ->
      let psArr = NonEmptyArray.toArray ps
          newPs = map (\(Tuple m l) ->
            let nm = identOf m l
            in Tuple (Just (Ident (if nm == "_" then "_" else "__ra_" <> nm))) l) psArr
          env' = Array.foldl (\acc (Tuple m l) ->
            let nm = identOf m l
            in if nm == "_" then acc else Map.insert nm ("__ra_" <> nm) acc) env psArr
      in case NonEmptyArray.fromArray newPs of
        Just nea -> NeutralExpr (Abs nea (alphaRenameClosed env' b))
        Nothing -> e
    UncurriedAbs ps b ->
      let newPs = map (\(Tuple m l) ->
            let nm = identOf m l
            in Tuple (Just (Ident (if nm == "_" then "_" else "__ra_" <> nm))) l) ps
          env' = Array.foldl (\acc (Tuple m l) ->
            let nm = identOf m l
            in if nm == "_" then acc else Map.insert nm ("__ra_" <> nm) acc) env ps
      in NeutralExpr (UncurriedAbs newPs (alphaRenameClosed env' b))
    UncurriedEffectAbs ps b ->
      let newPs = map (\(Tuple m l) ->
            let nm = identOf m l
            in Tuple (Just (Ident (if nm == "_" then "_" else "__ra_" <> nm))) l) ps
          env' = Array.foldl (\acc (Tuple m l) ->
            let nm = identOf m l
            in if nm == "_" then acc else Map.insert nm ("__ra_" <> nm) acc) env ps
      in NeutralExpr (UncurriedEffectAbs newPs (alphaRenameClosed env' b))
    LetRec l bs b ->
      let bsArr = NonEmptyArray.toArray bs
          env' = Array.foldl (\acc (Tuple (Ident n) _) -> Map.insert (sanitizeIdent n) ("__ra_" <> sanitizeIdent n) acc) env bsArr
          newBs = map (\(Tuple (Ident n) v) -> Tuple (Ident ("__ra_" <> sanitizeIdent n)) (alphaRenameClosed env' v)) bs
      in NeutralExpr (LetRec l newBs (alphaRenameClosed env' b))
    _ -> NeutralExpr (map (alphaRenameClosed env) syn)
  tryMatch lFn callArgs = case directCallName currentMod lFn of
    Nothing -> Nothing
    Just fnNm -> case Map.lookup fnNm reuseContext.revAccListBuilders of
      Nothing -> Nothing
      Just b | Array.length callArgs /= Array.length b.outerParams -> Nothing
      Just b ->
        let stepNames = Set.union (freeVariables stepBody) (boundNames stepBody)
            callerNames = Set.union stepNames (Set.union (Map.keys bound) (Set.union alive (freeVariables initExpr)))
        in if Array.any hasRaPrefix (Array.fromFoldable callerNames) then Nothing
           else
             let
               outerNames = Array.mapWithIndex (\i _ -> "__ra_o_" <> show i) b.outerParams
               lrParamNames = Array.mapWithIndex (\i _ -> "__ra_p_" <> show i) b.lrParams
               lrNameNew = "__ra_lr"
               accParamNew = fromMaybe "__ra_p_0" (Array.index lrParamNames b.accIdx)
               outerEnv = Map.fromFoldable (Array.zipWith (\(Tuple p _) nw -> Tuple p nw) b.outerParams outerNames)
               entryEnv = Map.insert b.lrName lrNameNew outerEnv
               bodyEnv = Array.foldl (\acc (Tuple (Tuple p _) nw) -> Map.insert p nw acc) entryEnv (Array.zip b.lrParams lrParamNames)
               renamedEntryArgs = map (alphaRenameClosed entryEnv) b.entryArgs
               renamedLrBody = alphaRenameClosed bodyEnv b.lrBody
               lrArity = Array.length b.lrParams
               accRefExpr = NeutralExpr (Typed accTy (NeutralExpr (Local (Just (Ident accParamNew)) (Level (-980)))))
               stepForElem elemExpr =
                 let bodyWithAcc =
                       if accP == "_" then stepBody
                       else if not (Set.member accP (boundNames stepBody)) && not (Set.member accParamNew (boundNames stepBody)) then
                         substLocalVar accP accRefExpr stepBody
                       else
                         NeutralExpr (Let (Just (Ident accP)) (Level (-981)) accRefExpr stepBody)
                     typedElem = case unwrapType elTy of
                       Any -> elemExpr
                       _ -> NeutralExpr (Typed elTy elemExpr)
                 in NeutralExpr (Typed accTy (NeutralExpr (Let (Just (Ident elP)) (Level (-982)) typedElem bodyWithAcc)))
               rewriteTail e@(NeutralExpr syn) = case syn of
                 Typed _ inner -> rewriteTail inner
                 Syn.TypeApp inner _ -> rewriteTail inner
                 Fail _ -> e
                 Branch bs def ->
                   NeutralExpr (Branch (map (\(Pair c arm) -> Pair c (rewriteTail arm)) bs) (rewriteTail def))
                 Let mbId lvl v cont ->
                   let nm = identOf mbId lvl
                   in case inlineJoinThunk nm v cont of
                     Just inlined -> rewriteTail inlined
                     Nothing -> NeutralExpr (Let mbId lvl v (rewriteTail cont))
                 App fn args
                   | localVarName fn == Just lrNameNew && NonEmptyArray.length args == lrArity ->
                       let newArgs = Array.mapWithIndex (\i a ->
                             if i == b.accIdx then case matchConsOf accParamNew a of
                               Just el -> stepForElem el
                               Nothing -> accRefExpr
                             else a) (NonEmptyArray.toArray args)
                       in case NonEmptyArray.fromArray newArgs of
                         Just nea -> NeutralExpr (App lrRef nea)
                         Nothing -> e
                 UncurriedApp fn args
                   | localVarName fn == Just lrNameNew && Array.length args == lrArity ->
                       let newArgs = Array.mapWithIndex (\i a ->
                             if i == b.accIdx then case matchConsOf accParamNew a of
                               Just el -> stepForElem el
                               Nothing -> accRefExpr
                             else a) args
                       in NeutralExpr (UncurriedApp lrRef newArgs)
                 _ ->
                   if isReverseOf accParamNew e then accRefExpr else e
               rewrittenBody = rewriteTail renamedLrBody
               newLrArgTypes = Array.mapWithIndex (\i (Tuple _ t) -> if i == b.accIdx then accTy else t) b.lrParams
               newLrFnTy = Func newLrArgTypes accTy
               lrParamBinders = Array.mapWithIndex (\i nm -> Tuple (Just (Ident nm)) (Level (-970 - i))) lrParamNames
               newLrAbsMb =
                 if b.lrIsUncurried then
                   Just (NeutralExpr (Typed newLrFnTy (NeutralExpr (UncurriedAbs lrParamBinders (NeutralExpr (Typed accTy rewrittenBody))))))
                 else
                   map (\nea -> NeutralExpr (Typed newLrFnTy (NeutralExpr (Abs nea (NeutralExpr (Typed accTy rewrittenBody))))))
                     (NonEmptyArray.fromArray lrParamBinders)
               initVarExpr = NeutralExpr (Typed accTy (NeutralExpr (Local (Just (Ident "__ra_init")) (Level (-983)))))
               newEntryArgs = Array.mapWithIndex (\i a -> if i == b.accIdx then initVarExpr else a) renamedEntryArgs
               lrRef = NeutralExpr (Typed newLrFnTy (NeutralExpr (Local (Just (Ident lrNameNew)) (Level (-984)))))
               entryCallMb =
                 if b.lrIsUncurried then Just (NeutralExpr (Typed accTy (NeutralExpr (UncurriedApp lrRef newEntryArgs))))
                 else map (\nea -> NeutralExpr (Typed accTy (NeutralExpr (App lrRef nea)))) (NonEmptyArray.fromArray newEntryArgs)
             in case newLrAbsMb, entryCallMb of
               Just newLrAbs, Just entryCall ->
                 let lrExpr = NeutralExpr (LetRec (Level (-986)) (NonEmptyArray.singleton (Tuple (Ident lrNameNew) newLrAbs)) entryCall)
                     withOuters = Array.foldr (\(Tuple i (Tuple (Tuple _ oTy) argE)) acc ->
                       let oNm = fromMaybe ("__ra_o_" <> show i) (Array.index outerNames i)
                       in NeutralExpr (Let (Just (Ident oNm)) (Level (-960 - i)) (NeutralExpr (Typed oTy argE)) acc)
                     ) lrExpr (Array.mapWithIndex Tuple (Array.zip b.outerParams callArgs))
                     fullExpr = NeutralExpr (Let (Just (Ident "__ra_init")) (Level (-983)) (NeutralExpr (Typed accTy initExpr)) withOuters)
                     rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false fullExpr
                 in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy rawCode)
               _, _ -> Nothing

tryEmitTopTrmcSpine
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> Array String
  -> Array ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe String
tryEmitTopTrmcSpine emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound identName deduped argTypes retType body = do
  p0Raw <- Array.index deduped 0
  p0Ty <- Array.index argTypes 0
  let p0 = sanitizeIdent p0Raw
      p0Repr = codegenExprTypeWithValueEnums valueEnums currentMod false p0Ty
      retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true retType
  guard (p0 /= "_" && String.indexOf (Pattern "std::rc::Rc<") p0Repr == Just 0 && SCU.takeRight 1 p0Repr == ">" && retRepr == p0Repr)
  guard (not (Set.member p0 (boundNames body)))
  let innerAdt = SCU.dropRight 1 (SCU.drop 12 p0Repr)
      modOf mbM = case mbM of
        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
        Nothing -> currentMod
      matchTagOnP0 e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) a))
          | localVarName a == Just p0 -> Just { modName: modOf mbM, ctorName: sanitizeIdent cn }
        _ -> Nothing
      isFailExpr e = case stripCodegenWrappers e of
        NeutralExpr (Fail _) -> true
        _ -> false
      mentionsSelf e@(NeutralExpr syn) = case syn of
        Var _ -> directCallName currentMod e == Just identName
        _ -> Array.any mentionsSelf (exprChildren e)
      isFieldAcc tagMod tagCn idx e = case stripCodegenWrappers e of
        NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ fIdx)) ->
          localVarName base == Just p0 && modOf mbM == tagMod && sanitizeIdent cn == tagCn && fIdx == idx
        _ -> false
      isSelfRecCallOn tagMod tagCn idx e =
        let checkCall f as =
              directCallName currentMod f == Just identName
                && Array.length as == Array.length deduped
                && case Array.index as 0 of
                     Just a0 -> isFieldAcc tagMod tagCn idx a0
                     Nothing -> false
                && Array.all (\j -> case Array.index as j, Array.index deduped j of
                     Just aj, Just pj -> localVarName aj == Just (sanitizeIdent pj)
                     _, _ -> false) (Array.range 1 (Array.length deduped - 1))
        in case stripCodegenWrappers e of
          NeutralExpr (App f as) -> checkCall f (NonEmptyArray.toArray as)
          NeutralExpr (UncurriedApp f as) -> checkCall f as
          _ -> false
      tryBranchPair tag recArm baseArm = do
        guard (not (mentionsSelf baseArm))
        case stripCodegenWrappers recArm of
          NeutralExpr (CtorSaturated (Qualified mbC _) _ _ (Ident cn) fields)
            | modOf mbC == tag.modName && sanitizeIdent cn == tag.ctorName && Array.length fields >= 2 -> do
                let nFields = Array.length fields
                    recIdxs = Array.filter (\i -> case Array.index fields i of
                      Just (Tuple _ fe) -> isSelfRecCallOn tag.modName tag.ctorName i fe
                      Nothing -> false) (Array.range 0 (nFields - 1))
                case recIdxs of
                  [ recIdx ] -> do
                    let otherOk = Array.all (\i -> i == recIdx || case Array.index fields i of
                          Just (Tuple _ fe) -> isFieldAcc tag.modName tag.ctorName i fe
                          Nothing -> false) (Array.range 0 (nFields - 1))
                    guard otherOk
                    ctorTy <- Map.lookup (tag.modName <> "_" <> tag.ctorName) aritiesMap
                    let ctorArgTys = extractAllArgTypes ctorTy
                    guard (Array.length ctorArgTys == nFields)
                    guard (codegenExprTypeWithValueEnums valueEnums currentMod false (extractFinalRetType ctorTy) == p0Repr)
                    recFieldTy <- Array.index ctorArgTys recIdx
                    guard (codegenExprTypeWithValueEnums valueEnums currentMod false recFieldTy == p0Repr)
                    let sibIdxs = Array.filter (_ /= recIdx) (Array.range 0 (nFields - 1))
                        sibTys = Array.mapMaybe (\i -> map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Array.index ctorArgTys i)) sibIdxs
                    guard (Array.length sibTys == Array.length sibIdxs)
                    pure { tag, recIdx, nFields, sibIdxs, sibTys, baseArm }
                  _ -> Nothing
          _ -> Nothing
  spec <- case stripCodegenWrappers (inlineLeadingJoins body) of
    NeutralExpr (Branch bs def) -> case NonEmptyArray.toArray bs of
      [ Pair c1 a1 ] -> do
        t1 <- matchTagOnP0 c1
        tryBranchPair t1 a1 def
      [ Pair c1 a1, Pair c2 a2 ] | isFailExpr def ->
        case matchTagOnP0 c1 >>= \t1 -> tryBranchPair t1 a1 a2 of
          Just r -> Just r
          Nothing -> matchTagOnP0 c2 >>= \t2 -> tryBranchPair t2 a2 a1
      _ -> Nothing
    _ -> Nothing
  let baseUsesP0 = Set.member p0 (freeVariables spec.baseArm)
  mbDummy <- if baseUsesP0 then map Just (Map.lookup innerAdt reuseContext.localTakeDummies) else Just Nothing
  let baseRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound Set.empty false spec.baseArm
      baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound spec.baseArm
      baseCode = boxUnbox renames valueEnums globalClassFields currentMod retType baseTy baseRaw
      ctorPath = innerAdt <> "::" <> spec.tag.ctorName
      mutPatArgs = String.joinWith ", " (map (\i -> if i == spec.recIdx then "__trmc_next" else "_") (Array.range 0 (spec.nFields - 1)))
      refPatArgs = String.joinWith ", " (map (\i -> if i == spec.recIdx then "ref __trmc_next" else "ref __trmc_f_" <> show i) (Array.range 0 (spec.nFields - 1)))
      rebuildArgs = String.joinWith ", " (map (\i -> if i == spec.recIdx then "__trmc_res" else "__trmc_f_" <> show i) (Array.range 0 (spec.nFields - 1)))
      frameTy = case spec.sibTys of
        [ t0 ] -> t0
        ts -> "(" <> String.joinWith ", " ts <> ")"
      framePush = case spec.sibIdxs of
        [ i0 ] -> "__trmc_f_" <> show i0 <> ".clone()"
        is -> "(" <> String.joinWith ", " (map (\i -> "__trmc_f_" <> show i <> ".clone()") is) <> ")"
      framePat = case spec.sibIdxs of
        [ i0 ] -> "__trmc_f_" <> show i0
        is -> "(" <> String.joinWith ", " (map (\i -> "__trmc_f_" <> show i) is) <> ")"
      dummyDecl = case mbDummy of
        Just d -> "    std::thread_local! { static __TRMC_DUMMY: std::rc::Rc<" <> innerAdt <> "> = std::rc::Rc::new(" <> d <> "); }\n"
        Nothing -> ""
      leafUnique = case mbDummy of
        Just _ -> "            let mut " <> p0 <> " = std::mem::replace(__trmc_cur, __TRMC_DUMMY.with(std::rc::Rc::clone));\n            *__trmc_cur = " <> baseCode <> ";\n"
        Nothing -> "            *__trmc_cur = " <> baseCode <> ";\n"
      leafShared = if baseUsesP0
        then "            let mut __trmc_res = { let mut " <> p0 <> " = std::rc::Rc::clone(__trmc_scan); " <> baseCode <> " };\n"
        else "            let mut __trmc_res = " <> baseCode <> ";\n"
  pure $
    "    if !matches!((" <> p0 <> ").as_ref(), " <> ctorPath <> "(..)) {\n" <>
    "        return " <> baseCode <> ";\n" <>
    "    }\n" <>
    dummyDecl <>
    "    let mut __trmc_head = " <> p0 <> ";\n" <>
    "    let mut __trmc_cur: &mut std::rc::Rc<" <> innerAdt <> "> = &mut __trmc_head;\n" <>
    "    loop {\n" <>
    "        if !matches!(__trmc_cur.as_ref(), " <> ctorPath <> "(..)) {\n" <>
    leafUnique <>
    "            break;\n" <>
    "        }\n" <>
    "        if std::rc::Rc::strong_count(__trmc_cur) == 1 {\n" <>
    "            match std::rc::Rc::get_mut({ __trmc_cur }).unwrap() {\n" <>
    "                " <> ctorPath <> "(" <> mutPatArgs <> ") => { __trmc_cur = __trmc_next; }\n" <>
    "                _ => unreachable!(),\n" <>
    "            }\n" <>
    "        } else {\n" <>
    "            let mut __trmc_frames: std::vec::Vec<" <> frameTy <> "> = std::vec::Vec::new();\n" <>
    "            let mut __trmc_scan: &std::rc::Rc<" <> innerAdt <> "> = __trmc_cur;\n" <>
    "            while let " <> ctorPath <> "(" <> refPatArgs <> ") = *__trmc_scan.as_ref() {\n" <>
    "                __trmc_frames.push(" <> framePush <> ");\n" <>
    "                __trmc_scan = __trmc_next;\n" <>
    "            }\n" <>
    leafShared <>
    "            for " <> framePat <> " in __trmc_frames.into_iter().rev() {\n" <>
    "                __trmc_res = std::rc::Rc::new(" <> ctorPath <> "(" <> rebuildArgs <> "));\n" <>
    "            }\n" <>
    "            *__trmc_cur = __trmc_res;\n" <>
    "            break;\n" <>
    "        }\n" <>
    "    }\n" <>
    "    __trmc_head"
