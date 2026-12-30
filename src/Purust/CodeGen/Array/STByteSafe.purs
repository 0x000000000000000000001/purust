-- | Static byte-range (`0..=255`) proof for `STArray Int` writes, STWorker
-- | byte-companion eligibility, and `ClosedCell` `PurustSTBuf::Bytes` helpers.
module Purust.CodeGen.Array.STByteSafe
  ( isExprByteSafe
  , areWritesByteSafe
  , isSTWorkerByteSafe
  , resolveGroupByteWorkers
  , closedCellUsesSTWorkerOn
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch, extractFusedPeekLet, stripEffectLambda)
import Purust.CodeGen.Ir.Core (extractPartialPeekCall, extractPeekImplCall)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, freeVariables, localIdentOf, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (InlineEffectLoop(..), STArrElemKind(..), STWorkerParam, STWorkerSpec)

isLitByte :: NeutralExpr -> Boolean
isLitByte e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitInt n)) -> n >= 0 && n <= 255
  _ -> false

-- | Statically verify an `Int` expression is guaranteed in `0..=255`.
isExprByteSafe :: String -> Set String -> Set String -> NeutralExpr -> Boolean
isExprByteSafe currentMod byteArrs = go
  where
  go bv e = case stripCodegenWrappers e of
    NeutralExpr (Lit (LitInt n)) -> n >= 0 && n <= 255
    NeutralExpr (Local mbId lvl) -> Set.member (localIdentOf mbId lvl) bv
    NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) ->
      isLitByte a || isLitByte b || (go bv a && go bv b)
    NeutralExpr (PrimOp (Op2 OpIntBitOr a b)) ->
      go bv a && go bv b
    NeutralExpr (PrimOp (Op2 OpIntBitXor a b)) ->
      go bv a && go bv b
    NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight a b)) -> case stripCodegenWrappers b of
      NeutralExpr (Lit (LitInt k)) -> (k >= 24 && k < 32) || (k >= 0 && k < 32 && go bv a)
      _ -> go bv a
    NeutralExpr (PrimOp (Op2 OpIntBitShiftRight a b)) -> case stripCodegenWrappers b of
      NeutralExpr (Lit (LitInt k)) -> k >= 0 && k < 32 && go bv a
      _ -> false
    NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
      Just "Data_Int_Bits_and", [ a, b ] -> isLitByte a || isLitByte b || (go bv a && go bv b)
      Just "Data_Int_Bits_or", [ a, b ] -> go bv a && go bv b
      Just "Data_Int_Bits_xor", [ a, b ] -> go bv a && go bv b
      Just "Data_Int_Bits_zshr", [ a, b ] -> case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt k)) -> (k >= 24 && k < 32) || (k >= 0 && k < 32 && go bv a)
        _ -> go bv a
      _, _ -> false
    NeutralExpr (UncurriedApp fn args) -> case directCallName currentMod fn, args of
      Just "Data_Int_Bits_and", [ a, b ] -> isLitByte a || isLitByte b || (go bv a && go bv b)
      Just "Data_Int_Bits_or", [ a, b ] -> go bv a && go bv b
      Just "Data_Int_Bits_xor", [ a, b ] -> go bv a && go bv b
      Just "Data_Int_Bits_zshr", [ a, b ] -> case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt k)) -> (k >= 24 && k < 32) || (k >= 0 && k < 32 && go bv a)
        _ -> go bv a
      _, _ -> false
    NeutralExpr (Branch pairs def) ->
      Array.all (\(Pair _ arm) -> go bv arm) (NonEmptyArray.toArray pairs) && go bv def
    NeutralExpr (Let mbId lvl v b) ->
      let nm = localIdentOf mbId lvl
          bv' = if go bv v then Set.insert nm bv else Set.delete nm bv
      in go bv' b
    other -> case extractPartialPeekCall currentMod other of
      Just pk | Just aNm <- localVarName pk.arr -> Set.member aNm byteArrs
      _ -> false

isLitNonNeg :: NeutralExpr -> Boolean
isLitNonNeg e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitInt n)) -> n >= 0
  _ -> false

-- | Statically verify an `Int` expression is guaranteed non-negative (`>= 0`).
isExprNonNeg :: String -> Set String -> Set String -> Set String -> NeutralExpr -> Boolean
isExprNonNeg currentMod byteArrs bv nnv = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (Lit (LitInt n)) -> n >= 0
    NeutralExpr (Local mbId lvl) ->
      let nm = localIdentOf mbId lvl
      in Set.member nm nnv || Set.member nm bv
    NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)) ->
      isLitNonNeg a || isLitNonNeg b || (go a && go b)
    NeutralExpr (PrimOp (Op2 OpIntBitOr a b)) -> go a && go b
    NeutralExpr (PrimOp (Op2 OpIntBitXor a b)) -> go a && go b
    NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight a b)) -> case stripCodegenWrappers b of
      NeutralExpr (Lit (LitInt k)) -> (k >= 1 && k < 32) || (k == 0 && go a)
      _ -> go a
    NeutralExpr (PrimOp (Op2 OpIntBitShiftRight a b)) -> case stripCodegenWrappers b of
      NeutralExpr (Lit (LitInt k)) -> k >= 0 && k < 32 && go a
      _ -> false
    NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
      Just "Data_Int_Bits_and", [ a, b ] -> isLitNonNeg a || isLitNonNeg b || (go a && go b)
      Just "Data_Int_Bits_zshr", [ a, b ] -> case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt k)) -> (k >= 1 && k < 32) || (k == 0 && go a)
        _ -> go a
      _, _ -> false
    NeutralExpr (UncurriedApp fn args) -> case directCallName currentMod fn, args of
      Just "Data_Int_Bits_and", [ a, b ] -> isLitNonNeg a || isLitNonNeg b || (go a && go b)
      Just "Data_Int_Bits_zshr", [ a, b ] -> case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt k)) -> (k >= 1 && k < 32) || (k == 0 && go a)
        _ -> go a
      _, _ -> false
    other -> case extractPartialPeekCall currentMod other of
      Just pk | Just aNm <- localVarName pk.arr -> Set.member aNm byteArrs
      _ -> false

refineByteVarsForCond :: Boolean -> Set String -> NeutralExpr -> Set String -> Set String
refineByteVarsForCond initNeg nnv = go initNeg
  where
  flipOrd = case _ of
    OpLt -> OpGt
    OpLte -> OpGte
    OpGt -> OpLt
    OpGte -> OpLte
    OpEq -> OpEq
    OpNotEq -> OpNotEq
  negOrd = case _ of
    OpLt -> OpGte
    OpLte -> OpGt
    OpGt -> OpLte
    OpGte -> OpLt
    OpEq -> OpNotEq
    OpNotEq -> OpEq
  applyOrd op nm k bv =
    if not (Set.member nm nnv) then bv
    else case op of
      OpLt | k >= 0 && k <= 256 -> Set.insert nm bv
      OpLte | k >= 0 && k <= 255 -> Set.insert nm bv
      OpEq | k >= 0 && k <= 255 -> Set.insert nm bv
      _ -> bv
  go isNeg e bv = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 OpBooleanAnd a b)) | not isNeg -> go false b (go false a bv)
    NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b)) ->
      let effOp = if isNeg then negOrd op else op
      in case localVarName a, stripCodegenWrappers b of
        Just nm, NeutralExpr (Lit (LitInt k)) -> applyOrd effOp nm k bv
        _, _ -> case stripCodegenWrappers a, localVarName b of
          NeutralExpr (Lit (LitInt k)), Just nm -> applyOrd (flipOrd effOp) nm k bv
          _, _ -> bv
    _ -> bv

-- | Verify every write to any array in `byteArrs` within `root` is statically
-- | guaranteed in `0..=255` (or delegated to a byte-safe `STWorker`).
areWritesByteSafe
  :: String
  -> Map String STWorkerSpec
  -> Set String
  -> Set String
  -> NeutralExpr
  -> Boolean
areWritesByteSafe currentMod stWorkers selfGroup initByteArrs root =
  if Set.isEmpty initByteArrs then true else go initByteArrs Set.empty Set.empty root
  where
  mentionsAny bArrs e = not (Set.isEmpty (Set.intersection bArrs (freeVariables e)))
  isSafeReadOp nm =
    nm == "Data_Array_ST_peek" || nm == "Data_Array_ST_peekImpl"
      || nm == "Data_Array_ST_Partial_peek" || nm == "Data_Array_ST_Partial_peekImpl"
      || nm == "Data_Array_ST_length" || nm == "Data_Array_ST_lengthImpl"
      || nm == "Data_Array_ST_freeze" || nm == "Data_Array_ST_freezeImpl"
      || nm == "Data_Array_ST_unsafeFreeze" || nm == "Data_Array_ST_unsafeFreezeImpl"
      || nm == "Data_Array_ST_pop" || nm == "Data_Array_ST_popImpl"

  checkWrite bArrs bv valE arrE = case localVarName arrE of
    Just aNm | Set.member aNm bArrs -> not (mentionsAny bArrs valE) && isExprByteSafe currentMod bArrs bv valE
    _ -> not (mentionsAny bArrs arrE) && not (mentionsAny bArrs valE)

  checkCall bArrs bv nnv fn argsArr =
    case directCallName currentMod fn of
      Just "Data_Array_ST_poke" | [ _, valE, arrE ] <- argsArr -> checkWrite bArrs bv valE arrE
      Just "Data_Array_ST_pokeImpl" | [ _, valE, arrE ] <- argsArr -> checkWrite bArrs bv valE arrE
      Just "Data_Array_ST_Partial_poke" | [ _, _, valE, arrE ] <- argsArr -> checkWrite bArrs bv valE arrE
      Just "Data_Array_ST_Partial_poke" | [ _, valE, arrE ] <- argsArr -> checkWrite bArrs bv valE arrE
      Just "Data_Array_ST_Partial_pokeImpl" | [ _, valE, arrE ] <- argsArr -> checkWrite bArrs bv valE arrE
      Just "Data_Array_ST_push" | [ valE, arrE ] <- argsArr -> checkWrite bArrs bv valE arrE
      Just "Data_Array_ST_pushImpl" | [ valE, arrE ] <- argsArr -> checkWrite bArrs bv valE arrE
      Just nm | isSafeReadOp nm -> true
      _ -> case inlineEffectLoopCall currentMod fn argsArr of
        Just (InlineForLoop false lo hi lpBody) ->
          not (mentionsAny bArrs lo) && not (mentionsAny bArrs hi) && case stripCodegenWrappers lpBody of
            NeutralExpr (Abs ps inner) ->
              let psSet = Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps))
                  bArrs' = Set.difference bArrs psSet
              in Set.isEmpty bArrs' || go bArrs' (Set.difference bv psSet) (Set.difference nnv psSet) (stripEffectLambda inner)
            _ -> false
        Just (InlineWhileLoop false cond lpBody) ->
          go bArrs bv nnv (stripEffectLambda cond) && go bArrs bv nnv (stripEffectLambda lpBody)
        Just (InlineUntilLoop false cond) ->
          go bArrs bv nnv (stripEffectLambda cond)
        Just (InlineForeachLoop false arrE lpBody) ->
          not (mentionsAny bArrs arrE) && case stripCodegenWrappers lpBody of
            NeutralExpr (Abs ps inner) ->
              let psSet = Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps))
                  bArrs' = Set.difference bArrs psSet
              in Set.isEmpty bArrs' || go bArrs' (Set.difference bv psSet) (Set.difference nnv psSet) (stripEffectLambda inner)
            _ -> false
        _ ->
          let calleeNm = case localVarName fn of
                Just nm -> Just nm
                Nothing -> directCallName currentMod fn
          in case calleeNm of
            Just cNm | Set.member cNm selfGroup ->
              Array.all (\a -> not (mentionsAny bArrs a) || isJustLocalByte bArrs a) argsArr
            Just cNm | Just spec <- Map.lookup cNm stWorkers, Array.length argsArr == spec.arity ->
              let stMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) spec.stParams)
                  anyByteArg = Array.any (mentionsAny bArrs) argsArr
              in not anyByteArg || (spec.hasByteWorker &&
                Array.all identity (Array.mapWithIndex (\i a ->
                  case Map.lookup i stMap of
                    Just sp | sp.elemKind == STArrInt -> isJustLocalByte bArrs a
                    _ -> not (mentionsAny bArrs a)
                ) argsArr))
            _ -> not (mentionsAny bArrs fn) && not (Array.any (mentionsAny bArrs) argsArr)
    where
    isJustLocalByte ba a = case localVarName a of
      Just nm -> Set.member nm ba
      Nothing -> false

  go bArrs bv nnv expr =
    if Set.isEmpty bArrs || not (mentionsAny bArrs expr) then true
    else case stripCodegenWrappers expr of
      NeutralExpr (Local mbId lvl) -> not (Set.member (localIdentOf mbId lvl) bArrs)
      NeutralExpr (EffectDefer inner) -> go bArrs bv nnv inner
      NeutralExpr (UncurriedEffectAbs ps inner) ->
        let psSet = Set.fromFoldable (map (\(Tuple m l) -> localIdentOf m l) ps)
            bArrs' = Set.difference bArrs psSet
        in Set.isEmpty bArrs' || go bArrs' (Set.difference bv psSet) (Set.difference nnv psSet) inner
      NeutralExpr (Let mbId lvl v b) ->
        let nm = localIdentOf mbId lvl
        in case localVarName v of
          Just aNm | Set.member aNm bArrs ->
            go (Set.insert nm bArrs) (Set.delete nm bv) (Set.delete nm nnv) b
          _ ->
            let isB = isExprByteSafe currentMod bArrs bv v
                isNn = isB || isExprNonNeg currentMod bArrs bv nnv v
                bv' = if isB then Set.insert nm bv else Set.delete nm bv
                nnv' = if isNn then Set.insert nm nnv else Set.delete nm nnv
            in go bArrs bv nnv v && go (Set.delete nm bArrs) bv' nnv' b
      NeutralExpr (EffectBind mbId lvl v b) ->
        let nm = localIdentOf mbId lvl
            rv = stripEffectLambda v
            vOk = go bArrs bv nnv rv
            bArrs' = Set.delete nm bArrs
        in if not vOk then false
           else if Set.isEmpty bArrs' then true
           else case extractPartialPeekCall currentMod rv of
             Just pk | Just aNm <- localVarName pk.arr, Set.member aNm bArrs ->
               go bArrs' (Set.insert nm bv) (Set.insert nm nnv) b
             _ -> case extractPeekImplCall currentMod rv of
               Just pk | Just aNm <- localVarName pk.arr, Set.member aNm bArrs ->
                 let fVar = "__purust_bs_" <> nm
                 in case extractFusedPeekBranch nm fVar b of
                   Just br -> go bArrs' (Set.insert fVar bv) (Set.insert fVar nnv) br.justArm && go bArrs' bv nnv br.nothingArm
                   Nothing -> case extractFusedPeekLet nm fVar b of
                     Just pl ->
                       let isB = isExprByteSafe currentMod bArrs (Set.insert fVar bv) pl.justVal
                                   && isExprByteSafe currentMod bArrs bv pl.nothingVal
                           bv' = if isB then Set.insert pl.letName bv else Set.delete pl.letName bv
                           nnv' = if isB then Set.insert pl.letName nnv else Set.delete pl.letName nnv
                       in go (Set.delete pl.letName bArrs') bv' nnv' pl.rest
                     Nothing -> go bArrs' (Set.delete nm bv) (Set.delete nm nnv) b
               _ -> go bArrs' (Set.delete nm bv) (Set.delete nm nnv) b
      NeutralExpr (Branch pairs def) ->
        let pairsArr = NonEmptyArray.toArray pairs
            pairsOk = Array.all (\(Pair c a) -> go bArrs bv nnv c && go bArrs (refineByteVarsForCond false nnv c bv) nnv a) pairsArr
            defBv = case pairsArr of
              [ Pair c0 _ ] -> refineByteVarsForCond true nnv c0 bv
              _ -> bv
        in pairsOk && go bArrs defBv nnv def
      NeutralExpr (App fn args) ->
        checkCall bArrs bv nnv fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) ->
        checkCall bArrs bv nnv fn args
      NeutralExpr (UncurriedEffectApp fn args) ->
        checkCall bArrs bv nnv fn args
      NeutralExpr (EffectPure inner) -> not (mentionsAny bArrs inner)
      NeutralExpr (Abs _ _) -> false
      NeutralExpr (UncurriedAbs _ _) -> false
      NeutralExpr (LetRec _ _ _) -> false
      other -> Array.all (go bArrs bv nnv) (exprChildren other)

-- | True iff an `STWorker` has at least one `STArrInt` parameter, no `STArrAdt`
-- | parameter, and every writable `STArrInt` parameter has provably `0..=255`
-- | writes (read-only `STArrInt` parameters are trivially byte-safe).
isSTWorkerByteSafe
  :: String
  -> Map String STWorkerSpec
  -> Set String
  -> Array String
  -> Array STWorkerParam
  -> NeutralExpr
  -> Boolean
isSTWorkerByteSafe currentMod existingSpecs selfGroup params stParams body =
  let intParams = Array.filter (\sp -> sp.elemKind == STArrInt) stParams
      hasAdt = Array.any (\sp -> case sp.elemKind of
        STArrAdt _ _ _ -> true
        _ -> false) stParams
      intArrNames = Set.fromFoldable $ Array.mapMaybe (\sp -> Array.index params sp.paramIdx) intParams
  in Array.length intParams == 1
       && not hasAdt
       && areWritesByteSafe currentMod existingSpecs selfGroup intArrNames body

-- | Greatest fixpoint over a worker group so a byte-worker (`__stb`) is only
-- | emitted when every intra-group callee it passes its byte array to also has
-- | a byte-worker companion.
resolveGroupByteWorkers
  :: forall r
   . String
  -> Map String STWorkerSpec
  -> Array { name :: String, captures :: Array String, params :: Array String, stParams :: Array STWorkerParam, body :: NeutralExpr | r }
  -> Map String STWorkerSpec
  -> Map String STWorkerSpec
resolveGroupByteWorkers currentMod existingSpecs items prelimSpecs =
  let
    initByteSafe = Set.fromFoldable $ Array.mapMaybe (\b ->
      if Array.null b.captures then Just b.name else Nothing
    ) items
    fixByteSafe depth bs =
      if depth <= 0 || Set.isEmpty bs then bs
      else
        let specsWithBs = Map.union (mapWithIndex (\k sp -> sp { hasByteWorker = Set.member k bs }) prelimSpecs) existingSpecs
            next = Array.foldl (\acc b ->
              if not (Set.member b.name acc) then acc
              else if isSTWorkerByteSafe currentMod specsWithBs Set.empty b.params b.stParams b.body
                then acc
                else Set.delete b.name acc
            ) bs items
        in if Set.size next == Set.size bs then bs else fixByteSafe (depth - 1) next
    finalByteSafe = fixByteSafe (Array.length items + 2) initByteSafe
  in mapWithIndex (\k sp -> sp { hasByteWorker = Set.member k finalByteSafe }) prelimSpecs

-- | True iff any expression in `roots` calls an `STWorker` passing `arrNm` as
-- | an ST parameter (used by `ClosedCell` before enabling `STArrByteGuard`).
closedCellUsesSTWorkerOn :: String -> Map String STWorkerSpec -> String -> Array NeutralExpr -> Boolean
closedCellUsesSTWorkerOn currentMod stWorkers arrNm = Array.any go
  where
  checkCall fn argsArr =
    let calleeNm = case localVarName fn of
          Just nm -> Just nm
          Nothing -> directCallName currentMod fn
        hit = case calleeNm >>= flip Map.lookup stWorkers of
          Just spec | Array.length argsArr == spec.arity ->
            Array.any (\sp -> (Array.index argsArr sp.paramIdx >>= localVarName) == Just arrNm) spec.stParams
          _ -> false
    in hit || go fn || Array.any go argsArr
  go e@(NeutralExpr syn) =
    if not (Set.member arrNm (freeVariables e)) then false
    else case syn of
      App fn args -> checkCall fn (NonEmptyArray.toArray args)
      UncurriedApp fn args -> checkCall fn args
      UncurriedEffectApp fn args -> checkCall fn args
      _ -> Array.any go (exprChildren e)
