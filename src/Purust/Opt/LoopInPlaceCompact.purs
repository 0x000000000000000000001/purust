-- | Perceus in-place Array compaction and bulk suffix-copy detection for `snocVec` index loops.
module Purust.Opt.LoopInPlaceCompact
  ( analyzeInPlaceCompact
  , matchSuffixCopyArm
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch, matchFusedOptCall)
import Purust.CodeGen.TypeRepr (localIdentOf, codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), InPlaceCompactSpec)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.LoopVecOpt (matchArraySnoc)


isIdxPlusOne :: String -> NeutralExpr -> Boolean
isIdxPlusOne idxNm e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
    (localVarName a == Just idxNm && isLitOne b) || (localVarName b == Just idxNm && isLitOne a)
  _ -> false
  where
  isLitOne x = case stripCodegenWrappers x of
    NeutralExpr (Lit (LitInt 1)) -> true
    _ -> false

isArrLenExpr :: String -> String -> NeutralExpr -> Boolean
isArrLenExpr currentMod arrNm e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op1 OpArrayLength a)) -> localVarName a == Just arrNm
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_length"
    , [ a ] <- NonEmptyArray.toArray args -> localVarName a == Just arrNm
  NeutralExpr (UncurriedApp fn [ a ])
    | directCallName currentMod fn == Just "Data_Array_length" -> localVarName a == Just arrNm
  _ -> false

-- | Analyze a singleton `LetRec` worker with a `snocVec` accumulator to determine
-- | whether it scans a captured `Array` monotonically from index `0` by `+1` and
-- | can compact into the input `Vec<UnknownType>` in place when uniquely owned (`rc == 1`).
analyzeInPlaceCompact
  :: ValueEnums
  -> String
  -> String
  -> Array String
  -> Array (Tuple String ExprType)
  -> Map.Map String ExprType
  -> Array (Array NeutralExpr)
  -> Map.Map String { paramIdx :: Int, vecVar :: String }
  -> NeutralExpr
  -> Maybe InPlaceCompactSpec
analyzeInPlaceCompact valueEnums currentMod fnName capturedArr paramPairs bound entryCalls snocVecParamsMap innerExpr = do
  guard (not (Array.null entryCalls))
  Tuple svParam svInfo <- case (Map.toUnfoldable snocVecParamsMap :: Array (Tuple String { paramIdx :: Int, vecVar :: String })) of
    [ single ] -> Just single
    _ -> Nothing
  let arity = Array.length paramPairs
      collectSelfCalls e = case stripCodegenWrappers e of
        NeutralExpr (App fn argsNe)
          | localVarName fn == Just fnName, NonEmptyArray.length argsNe == arity ->
              let args = NonEmptyArray.toArray argsNe
              in Array.cons args (Array.concatMap collectSelfCalls args)
        NeutralExpr (UncurriedApp fn args)
          | localVarName fn == Just fnName, Array.length args == arity ->
              Array.cons args (Array.concatMap collectSelfCalls args)
        _ -> Array.concatMap collectSelfCalls (exprChildren e)
      selfCalls = collectSelfCalls innerExpr
  guard (not (Array.null selfCalls))
  -- Find a monotonic +1 index parameter initialized to 0 in every entry call.
  Tuple idxIdx idxParam <- Array.findMap (\(Tuple i (Tuple pRaw ty)) ->
    let pSan = sanitizeIdent pRaw
        allInitZero = Array.all (\cArgs -> case Array.index cArgs i of
          Just a -> case stripCodegenWrappers a of
            NeutralExpr (Lit (LitInt 0)) -> true
            _ -> false
          Nothing -> false) entryCalls
        allStepOne = Array.all (\sArgs -> case Array.index sArgs i of
          Just a -> isIdxPlusOne pSan a
          Nothing -> false) selfCalls
    in if pSan /= "_" && unwrapType ty == Int && allInitZero && allStepOne
       then Just (Tuple i pSan)
       else Nothing) (Array.mapWithIndex Tuple paramPairs)
  -- Find a captured `UnknownType` array variable whose ONLY occurrences in `innerExpr`
  -- are `Array.index arrVar idxParam` (fused `OptArrayIndex`).
  let arrOnlyIndexedAtIdx arrNm = go true
        where
        go allowIdx e@(NeutralExpr syn) = case matchFusedOptCall currentMod e of
          Just (OptArrayIndex aExpr iExpr) | localVarName aExpr == Just arrNm ->
            allowIdx && localVarName iExpr == Just idxParam
          _ -> case syn of
            Typed _ inner -> go allowIdx inner
            Syn.TypeApp inner _ -> go allowIdx inner
            Local mbId lvl -> localIdentOf mbId lvl /= arrNm
            Let mbId lvl v b ->
              let ln = localIdentOf mbId lvl
              in go true v && (ln == arrNm || (ln /= idxParam && go allowIdx b))
            Abs _ _ -> not (Set.member arrNm (freeVariables e))
            UncurriedAbs _ _ -> not (Set.member arrNm (freeVariables e))
            UncurriedEffectAbs _ _ -> not (Set.member arrNm (freeVariables e))
            LetRec _ _ _ -> not (Set.member arrNm (freeVariables e))
            _ -> Array.all (go allowIdx) (exprChildren e)
      hasIndexOf arrNm e = case matchFusedOptCall currentMod e of
        Just (OptArrayIndex aExpr iExpr) | localVarName aExpr == Just arrNm && localVarName iExpr == Just idxParam -> true
        _ -> Array.any (hasIndexOf arrNm) (exprChildren e)
  arrVar <- Array.find (\c ->
    let cSan = sanitizeIdent c
        cTy = fromMaybe Any (Map.lookup c bound)
        cRepr = codegenExprTypeWithValueEnums valueEnums currentMod false cTy
    in cRepr == "crate::UnknownType" && hasIndexOf cSan innerExpr && arrOnlyIndexedAtIdx cSan innerExpr
  ) capturedArr
  -- Check whether the outer loop exits cleanly when `idxParam >= lenParam` (with `lenParam == arrVar.len()`).
  let arrSan = sanitizeIdent arrVar
      lenParamMb = Array.findMap (\(Tuple i (Tuple pRaw ty)) ->
        let pSan = sanitizeIdent pRaw
            allInitLen = Array.all (\cArgs -> case Array.index cArgs i of
              Just a -> isArrLenExpr currentMod arrSan a
              Nothing -> false) entryCalls
            allInv = Array.all (\sArgs -> case Array.index sArgs i of
              Just a -> localVarName a == Just pSan
              Nothing -> false) selfCalls
        in if pSan /= "_" && unwrapType ty == Int && allInitLen && allInv then Just pSan else Nothing
      ) (Array.mapWithIndex Tuple paramPairs)
      extractFullExit e = case stripCodegenWrappers e of
        NeutralExpr (Branch bs elseArm)
          | [ Pair cond exitArm ] <- NonEmptyArray.toArray bs
          , Just lenP <- lenParamMb
          , isIdxGteLen idxParam lenP cond
          , not (Set.member idxParam (freeVariables exitArm)) ->
              case stripCodegenWrappers elseArm of
                NeutralExpr (Let mbL lLvl lVal lBody)
                  | Just (OptArrayIndex aE iE) <- matchFusedOptCall currentMod lVal
                  , localVarName aE == Just arrSan
                  , localVarName iE == Just idxParam
                  , isJust (extractFusedPeekBranch (localIdentOf mbL lLvl) ("__purust_opt_" <> localIdentOf mbL lLvl) lBody) ->
                      Just exitArm
                _ -> Nothing
        NeutralExpr (Let mbL lLvl lVal lBody)
          | Just (OptArrayIndex aE iE) <- matchFusedOptCall currentMod lVal
          , localVarName aE == Just arrSan
          , localVarName iE == Just idxParam
          , Just br <- extractFusedPeekBranch (localIdentOf mbL lLvl) ("__purust_opt_" <> localIdentOf mbL lLvl) lBody
          , not (Set.member idxParam (freeVariables br.nothingArm)) ->
              Just br.nothingArm
        _ -> Nothing
  pure
    { arrVar: arrSan
    , svParam
    , svIdx: svInfo.paramIdx
    , idxParam
    , idxIdx
    , vecVar: "__ip_vec"
    , rcVar: "__ip_rc"
    , writeVar: "__ip_w"
    , exitExpr: extractFullExit innerExpr
    }
  where
  isIdxGteLen idxNm lenNm e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b)) ->
      localVarName a == Just idxNm && localVarName b == Just lenNm
    NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b)) ->
      localVarName a == Just lenNm && localVarName b == Just idxNm
    _ -> false

-- | Evaluate a simple integer/boolean guard condition under constant substitutions
-- | to prove that the guard remains statically true on all subsequent iterations.
guardStaysTrue :: Map.Map String (Literal NeutralExpr) -> NeutralExpr -> Boolean
guardStaysTrue env e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitBoolean true)) -> true
  NeutralExpr (Local _ _) -> case localVarName e >>= \nm -> Map.lookup nm env of
    Just (LitBoolean true) -> true
    _ -> false
  NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b)) ->
    case evalInt a, evalInt b of
      Just x, Just y -> case op of
        OpEq -> x == y
        OpNotEq -> x /= y
        OpLt -> x < y
        OpLte -> x <= y
        OpGt -> x > y
        OpGte -> x >= y
      _, _ -> false
  _ -> false
  where
  evalInt x = case stripCodegenWrappers x of
    NeutralExpr (Lit (LitInt k)) -> Just k
    NeutralExpr (Local _ _) -> case localVarName x >>= \nm -> Map.lookup nm env of
      Just (LitInt k) -> Just k
      _ -> Nothing
    _ -> Nothing

-- | Match a leading branch arm `if gCond then self(i+1, ..., snoc sv el) else restArm`
-- | where `gCond` stays invariant (or provably true under constant param updates) so
-- | the entire remaining suffix `arr[i..len]` can be copied/compacted in bulk.
matchSuffixCopyArm
  :: String
  -> String
  -> Array String
  -> InPlaceCompactSpec
  -> String
  -> NeutralExpr
  -> Maybe
       { gCond :: NeutralExpr
       , restArm :: NeutralExpr
       , constUpdates :: Array (Tuple String (Literal NeutralExpr))
       , exitExpr :: NeutralExpr
       }
matchSuffixCopyArm currentMod loopName loopParams spec elVar justArm = do
  exitExpr <- spec.exitExpr
  case stripCodegenWrappers justArm of
    NeutralExpr (Branch bs elseArm) -> do
      let bsArr = NonEmptyArray.toArray bs
      Pair gCond thenArm <- Array.head bsArr
      let restBs = Array.drop 1 bsArr
          restArm = case NonEmptyArray.fromArray restBs of
            Just ne -> NeutralExpr (Branch ne elseArm)
            Nothing -> elseArm
          gFvs = freeVariables gCond
      guard (not (Set.member spec.idxParam gFvs))
      guard (not (Set.member elVar gFvs))
      guard (not (Set.member spec.svParam gFvs))
      guard (not (Set.member spec.arrVar gFvs))
      callArgs <- case stripCodegenWrappers thenArm of
        NeutralExpr (App fn argsNe)
          | localVarName fn == Just loopName, NonEmptyArray.length argsNe == Array.length loopParams ->
              Just (NonEmptyArray.toArray argsNe)
        NeutralExpr (UncurriedApp fn args)
          | localVarName fn == Just loopName, Array.length args == Array.length loopParams ->
              Just args
        _ -> Nothing
      idxArg <- Array.index callArgs spec.idxIdx
      guard (isIdxPlusOne spec.idxParam idxArg)
      svArg <- Array.index callArgs spec.svIdx
      snocEl <- matchArraySnoc currentMod spec.svParam svArg
      guard (localVarName snocEl == Just elVar)
      -- Verify all other parameters are unchanged or assigned a constant literal
      -- that preserves `gCond == true`.
      let checkOther (Tuple j arg) =
            if j == spec.idxIdx || j == spec.svIdx then Just Nothing
            else do
              pRaw <- Array.index loopParams j
              let pSan = sanitizeIdent pRaw
              guard (not (Set.member elVar (freeVariables arg)))
              if localVarName arg == Just pSan then Just Nothing
              else case stripCodegenWrappers arg of
                NeutralExpr (Lit lit@(LitInt _)) -> Just (Just (Tuple pSan lit))
                NeutralExpr (Lit lit@(LitBoolean _)) -> Just (Just (Tuple pSan lit))
                _ -> Nothing
      updatesMb <- traverse checkOther (Array.mapWithIndex Tuple callArgs)
      let constUpdates = Array.catMaybes updatesMb
          changedInCond = Array.filter (\(Tuple p _) -> Set.member p gFvs) constUpdates
      guard (Array.null changedInCond || guardStaysTrue (Map.fromFoldable constUpdates) gCond)
      pure { gCond, restArm, constUpdates, exitExpr }
    _ -> Nothing
