-- | List producer-to-Vec and deforested consumer loop emission.
module Purust.CodeGen.List.EmitProducer
  ( emitProducerToVec
  , emitProducerToVecWith
  , emitDeforestedConsumer
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics as ListIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import Data.String as String
import Data.Array as Array
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, unsafeInt32Vars)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)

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
