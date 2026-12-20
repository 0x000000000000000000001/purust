-- | Phase 9.6A: General 64x64 register-tiled (4x4 outputs/thread, 16x16 workgroup)
-- | `var<workgroup>` shared-memory WGSL MatMul detector and emitter for `map f (range 0 (m*n - 1))`.
-- | Matches any pure row-major integer matrix multiplication `C[r,c] = sum_{k=0..K-1} A[r*K+k] * B[k*N+c]`
-- | (or transposed `B[c*K+k]`), square or rectangular, with exact OOB `0i` semantics.
module Purust.CodeGen.Array.AutoGpuTile
  ( tryEmitTiledMatMulRange
  , tryExpandReadOnlyArrHelper
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Level, Pair(..))
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpu (rustRawWgsl)
import Purust.CodeGen.Array.IntSliceCaps (onlyUsedAsIntArraySlice)
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, extractAllArgTypes, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.TypeRepr.AlphaSubst (betaReduceWithCaptureAvoid)
import Purust.CodeGen.Types (EmitExprFn, FusedOptCall(..), LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purwgsl.Kernel as Kernel

type MatMulMatch =
  { arrA :: NeutralExpr
  , arrB :: NeutralExpr
  , kExpr :: NeutralExpr
  , nExpr :: NeutralExpr
  , transposeB :: Boolean
  }

isLitInt :: Int -> NeutralExpr -> Boolean
isLitInt target e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitInt n)) -> n == target
  _ -> false

isZeroVal :: String -> Boolean -> NeutralExpr -> Boolean
isZeroVal currentMod isF32 e
  | not isF32 = isLitInt 0 e
  | otherwise = case stripCodegenWrappers e of
      NeutralExpr (App fn args)
        | nm <- directCallName currentMod fn ->
            case nm, NonEmptyArray.toArray args of
              Just "Data_Float32_fromNumber", [ a ] -> case stripCodegenWrappers a of
                NeutralExpr (Lit (LitNumber x)) -> x == 0.0
                _ -> false
              Just "Data_Float32_fromInt", [ a ] -> isLitInt 0 a
              _, _ -> false
      NeutralExpr (Lit (LitNumber x)) -> x == 0.0
      _ -> directCallName currentMod e == Just "Data_Float32_zero"

sameSimpleExpr :: NeutralExpr -> NeutralExpr -> Boolean
sameSimpleExpr a b = case stripCodegenWrappers a, stripCodegenWrappers b of
  NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
  NeutralExpr (Local _ _), NeutralExpr (Local _ _) -> localVarName a == localVarName b
  NeutralExpr (Var q1), NeutralExpr (Var q2) -> q1 == q2
  _, _ -> false

-- | Substitute a 1-arg or multi-arg module helper call (e.g. `matMulCell a b k n idx`)
-- | when all arguments are simple locals/literals/vars so structural matching works
-- | identically whether MatMul is written inline or via a helper function.
inlineHelperCall :: String -> ReuseContext -> NeutralExpr -> NeutralExpr
inlineHelperCall currentMod ctx expr = case stripCodegenWrappers expr of
  NeutralExpr (App fn args) ->
    fromMaybe expr (tryInline fn (NonEmptyArray.toArray args))
  NeutralExpr (UncurriedApp fn args) ->
    fromMaybe expr (tryInline fn args)
  _ -> expr
  where
  tryInline fn args = do
    fnNm <- directCallName currentMod fn
    bm <- ctx.gpuCtx
    shortNm <-
      Array.findMap (\bg ->
        if bg.recursive then Nothing
        else Array.findMap (\(Tuple (Ident n) bExpr) ->
          if currentMod <> "_" <> sanitizeIdent n == fnNm then Just bExpr else Nothing
        ) bg.bindings
      ) bm.bindings
    let
      peel ps e = case stripCodegenWrappers e of
        NeutralExpr (Abs bs body) -> peel (ps <> NonEmptyArray.toArray bs) body
        NeutralExpr (UncurriedAbs bs body) -> peel (ps <> bs) body
        _ -> { ps, body: e }
      { ps, body } = peel [] shortNm
      argTys = case shortNm of
        NeutralExpr (Typed t _) -> extractAllArgTypes t
        _ -> []
    if Array.length ps /= Array.length args then Nothing
    else betaReduceWithCaptureAvoid "mm" ps argTys body args

-- | Expand a 1-hop pure non-recursive local module helper call inside `map` / `map (range)`
-- | when at least one argument is a captured `Array Int` / `Array Float32` / `Array Number`
-- | and every such passed array is used strictly as a read-only slice inside the helper.
tryExpandReadOnlyArrHelper :: String -> ReuseContext -> Map String ExprType -> NeutralExpr -> Maybe NeutralExpr
tryExpandReadOnlyArrHelper currentMod ctx bound expr = do
  bm <- ctx.gpuCtx
  { fn, args } <- case stripCodegenWrappers expr of
    NeutralExpr (App f as) -> Just { fn: f, args: NonEmptyArray.toArray as }
    NeutralExpr (UncurriedApp f as) -> Just { fn: f, args: as }
    _ -> Nothing
  let
    passedArrVars = Array.mapMaybe (\a ->
      localVarName a >>= \nm -> case map unwrapType (Map.lookup nm bound) of
        Just (Array elTy)
          | et <- unwrapType elTy
          , et == Int || et == Number || isFloat32Type et -> Just nm
        _ -> Nothing
    ) args
  if Array.null passedArrVars then Nothing
  else do
    fnNm <- directCallName currentMod fn
    rhs <- Array.findMap (\bg ->
      if bg.recursive then Nothing
      else Array.findMap (\(Tuple (Ident n) bExpr) ->
        if currentMod <> "_" <> sanitizeIdent n == fnNm then Just bExpr else Nothing
      ) bg.bindings
    ) bm.bindings
    let
      peel ps e = case stripCodegenWrappers e of
        NeutralExpr (Abs bs body) -> peel (ps <> NonEmptyArray.toArray bs) body
        NeutralExpr (UncurriedAbs bs body) -> peel (ps <> bs) body
        _ -> { ps, body: e }
      { ps, body } = peel [] rhs
      argTys = case rhs of
        NeutralExpr (Typed t _) -> extractAllArgTypes t
        _ -> []
    if Array.length ps /= Array.length args then Nothing
    else do
      expanded <- betaReduceWithCaptureAvoid "hr" ps argTys body args
      if Array.all (\arrNm -> onlyUsedAsIntArraySlice currentMod arrNm expanded) passedArrVars then
        Just expanded
      else Nothing

-- | Peel `Let` bindings, collecting an environment of local definitions (`nm -> expr`).
peelLets :: Map String NeutralExpr -> NeutralExpr -> { env :: Map String NeutralExpr, core :: NeutralExpr }
peelLets env expr = case stripCodegenWrappers expr of
  NeutralExpr (Let mbId lvl val inner) ->
    let nm = localIdentOf mbId lvl
    in peelLets (if nm == "_" then env else Map.insert nm val env) inner
  _ -> { env, core: expr }

resolveEnv :: Map String NeutralExpr -> NeutralExpr -> NeutralExpr
resolveEnv env e = case localVarName e >>= \nm -> Map.lookup nm env of
  Just v -> v
  Nothing -> e

-- | Extract `fromMaybe 0 (Array.index arr idxExpr)` -> `Just { arr, idxExpr }`,
-- | including PBO's 2-arm `Branch [Nothing -> 0, Just -> field0] Fail` form.
matchZeroIndexedRead :: String -> Boolean -> Map String NeutralExpr -> NeutralExpr -> Maybe { arr :: NeutralExpr, idxExpr :: NeutralExpr }
matchZeroIndexedRead currentMod isF32 env expr0 =
  let
    { env: env', core } = peelLets env (resolveEnv env expr0)
    isZ e = isZeroVal currentMod isF32 (resolveEnv env' e)
    matchFromMaybe dflt optExpr =
      if not (isZ dflt) then Nothing
      else case matchFusedOptCall currentMod (resolveEnv env' optExpr) of
        Just (OptArrayIndex arr idxExpr) -> Just { arr: resolveEnv env' arr, idxExpr }
        _ -> Nothing
    matchMaybeBranch optNm bs def =
      let
        arms = NonEmptyArray.toArray bs
        allResults = map (\(Pair _ rhs) -> rhs) arms <> [ def ]
        hasZero = Array.any isZ allResults
        justFieldTarget = Array.findMap (extractJustFieldBase optNm) allResults
      in case hasZero, justFieldTarget of
        true, Just baseNm ->
          case Map.lookup baseNm env' >>= matchFusedOptCall currentMod of
            Just (OptArrayIndex arr idxExpr) -> Just { arr: resolveEnv env' arr, idxExpr }
            _ -> Nothing
        _, _ -> Nothing
    extractJustFieldBase optNm arm = case stripCodegenWrappers arm of
      NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ 0)) ->
        localVarName base >>= \nm -> if maybe true (_ == nm) optNm then Just nm else Nothing
      NeutralExpr (Let _ _ val body) -> case stripCodegenWrappers val of
        NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ 0)) | isJust (localVarName body) ->
          localVarName base >>= \nm -> if maybe true (_ == nm) optNm then Just nm else Nothing
        _ -> Nothing
      _ -> Nothing
  in case stripCodegenWrappers core of
    NeutralExpr (App fn args)
      | directCallName currentMod fn == Just "Data_Maybe_fromMaybe"
      , [ dflt, opt ] <- NonEmptyArray.toArray args -> matchFromMaybe dflt opt
    NeutralExpr (Branch bs def) -> matchMaybeBranch Nothing bs def
    _ -> Nothing

-- | Match `a * b` for either `Int` or `Float32`.
matchScalarMul :: String -> Boolean -> Map String NeutralExpr -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
matchScalarMul currentMod isF32 env expr0
  | not isF32 = matchIntMul currentMod env expr0
  | otherwise = case stripCodegenWrappers (resolveEnv env expr0) of
      NeutralExpr (App fn args)
        | nm <- directCallName currentMod fn
        , nm == Just "Data_Float32_mul"
        , [ a, b ] <- NonEmptyArray.toArray args -> Just (Tuple a b)
      NeutralExpr (UncurriedApp fn [ a, b ])
        | directCallName currentMod fn == Just "Data_Float32_mul" -> Just (Tuple a b)
      _ -> Nothing

-- | Match `a + b` for either `Int` or `Float32`.
matchScalarAdd :: String -> Boolean -> Map String NeutralExpr -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
matchScalarAdd currentMod isF32 env expr0
  | not isF32 = matchIntAdd currentMod env expr0
  | otherwise = case stripCodegenWrappers (resolveEnv env expr0) of
      NeutralExpr (App fn args)
        | nm <- directCallName currentMod fn
        , nm == Just "Data_Float32_add"
        , [ a, b ] <- NonEmptyArray.toArray args -> Just (Tuple a b)
      NeutralExpr (UncurriedApp fn [ a, b ])
        | directCallName currentMod fn == Just "Data_Float32_add" -> Just (Tuple a b)
      _ -> Nothing

-- | Match `a * b` (either `OpIntNum OpMultiply` or `Data_Semiring_intMul` or `Purwgsl_Random_imul`).
matchIntMul :: String -> Map String NeutralExpr -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
matchIntMul currentMod env expr0 = case stripCodegenWrappers (resolveEnv env expr0) of
  NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) -> Just (Tuple a b)
  NeutralExpr (App fn args)
    | nm <- directCallName currentMod fn
    , nm == Just "Data_Semiring_intMul" || nm == Just "Purwgsl_Random_imul" || nm == Just "Data_Int_Bits_imul"
    , [ a, b ] <- NonEmptyArray.toArray args -> Just (Tuple a b)
  _ -> Nothing

-- | Match `a + b` (either `OpIntNum OpAdd` or `Data_Semiring_intAdd`).
matchIntAdd :: String -> Map String NeutralExpr -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
matchIntAdd currentMod env expr0 = case stripCodegenWrappers (resolveEnv env expr0) of
  NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) -> Just (Tuple a b)
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Semiring_intAdd"
    , [ a, b ] <- NonEmptyArray.toArray args -> Just (Tuple a b)
  _ -> Nothing

-- | Match `idx / n` -> `Just nExpr` (supports `intDiv`, `OpDivide`, and power-of-2 `zshr idx s`).
matchRowDiv :: String -> Map String NeutralExpr -> String -> NeutralExpr -> Maybe NeutralExpr
matchRowDiv currentMod env idxParam expr0 = case stripCodegenWrappers (resolveEnv env expr0) of
  NeutralExpr (PrimOp (Op2 (OpIntNum OpDivide) a b)) | localVarName a == Just idxParam -> Just b
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_EuclideanRing_intDiv"
    , [ a, b ] <- NonEmptyArray.toArray args
    , localVarName a == Just idxParam -> Just b
  NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight a (NeutralExpr (Lit (LitInt sh)))))
    | localVarName a == Just idxParam && sh >= 1 && sh <= 16 ->
        Just (NeutralExpr (Typed Int (NeutralExpr (Lit (LitInt (pow2 sh))))))
  NeutralExpr (PrimOp (Op2 OpIntBitShiftRight a (NeutralExpr (Lit (LitInt sh)))))
    | localVarName a == Just idxParam && sh >= 1 && sh <= 16 ->
        Just (NeutralExpr (Typed Int (NeutralExpr (Lit (LitInt (pow2 sh))))))
  _ -> Nothing

-- | Match `idx mod n` -> `Just nExpr` (supports `OpMod`, `intMod`, and power-of-2 `and idx (2^s - 1)`).
matchColMod :: String -> Map String NeutralExpr -> String -> NeutralExpr -> Maybe NeutralExpr
matchColMod currentMod env idxParam expr0 = case stripCodegenWrappers (resolveEnv env expr0) of
  NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b)) | localVarName a == Just idxParam -> Just b
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_EuclideanRing_intMod"
    , [ a, b ] <- NonEmptyArray.toArray args
    , localVarName a == Just idxParam -> Just b
  NeutralExpr (PrimOp (Op2 OpIntBitAnd a b))
    | localVarName a == Just idxParam -> case stripCodegenWrappers b of
        NeutralExpr (Lit (LitInt mask)) | mask > 0 && isPow2Minus1 mask ->
          Just (NeutralExpr (Typed Int (NeutralExpr (Lit (LitInt (mask + 1))))))
        _ -> Nothing
  _ -> Nothing

pow2 :: Int -> Int
pow2 n = if n <= 0 then 1 else 2 * pow2 (n - 1)

isPow2Minus1 :: Int -> Boolean
isPow2Minus1 m = go 1
  where
  go p
    | p - 1 == m = true
    | p - 1 > m || p > 65536 = false
    | otherwise = go (p * 2)

-- | Match `(base * stride) + off` (in either operand order of `+` and `*`).
matchLinear2D :: String -> Map String NeutralExpr -> NeutralExpr -> Maybe { base :: NeutralExpr, stride :: NeutralExpr, off :: NeutralExpr }
matchLinear2D currentMod env expr0 = do
  Tuple lhs rhs <- matchIntAdd currentMod env expr0
  case matchIntMul currentMod env lhs of
    Just (Tuple m0 m1) -> Just { base: m0, stride: m1, off: rhs }
    Nothing -> case matchIntMul currentMod env rhs of
      Just (Tuple m0 m1) -> Just { base: m0, stride: m1, off: lhs }
      Nothing -> Nothing

peelAbs :: NeutralExpr -> { ps :: Array (Tuple (Maybe Ident) Level), body :: NeutralExpr }
peelAbs = go []
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (Abs bss b) -> go (acc <> NonEmptyArray.toArray bss) b
    NeutralExpr (UncurriedAbs bss b) -> go (acc <> bss) b
    _ -> { ps: acc, body: e }

peelApp :: NeutralExpr -> Maybe { fn :: NeutralExpr, args :: Array NeutralExpr }
peelApp expr = case stripCodegenWrappers expr of
  NeutralExpr (App f as) ->
    case peelApp f of
      Just r -> Just { fn: r.fn, args: r.args <> NonEmptyArray.toArray as }
      Nothing -> Just { fn: f, args: NonEmptyArray.toArray as }
  NeutralExpr (UncurriedApp f as) -> Just { fn: f, args: as }
  _ -> Nothing

-- | Match an inner dot-product `LetRec` loop:
-- | `let rec go k acc = if k >= kDim then acc else go (k + 1) (acc + rdA * rdB) in go 0 0`
-- | (also handles curried `Abs`/`App`, swapped `(acc, k)` parameter order, and `k < kDim` polarity).
matchMatMulBody :: String -> ReuseContext -> Boolean -> String -> NeutralExpr -> Maybe MatMulMatch
matchMatMulBody currentMod ctx isF32 idxParam rawBody = do
  let
    expanded = inlineHelperCall currentMod ctx rawBody
    { env, core } = peelLets Map.empty expanded
  { recName, ps, recBody, initArgs } <- case stripCodegenWrappers core of
    NeutralExpr (LetRec lvl bs callExpr)
      | [ Tuple (Ident rNm) fnExpr ] <- NonEmptyArray.toArray bs -> do
          let recLocalName = localIdentOf (Just (Ident rNm)) lvl
              { ps, body } = peelAbs fnExpr
          call <- peelApp callExpr
          if localVarName call.fn == Just recLocalName
             && Array.length ps == 2
             && Array.length call.args == 2 then
            Just { recName: recLocalName, ps, recBody: body, initArgs: call.args }
          else Nothing
    _ -> Nothing
  Tuple p0Id p0Lvl <- Array.index ps 0
  Tuple p1Id p1Lvl <- Array.index ps 1
  let p0 = localIdentOf p0Id p0Lvl
      p1 = localIdentOf p1Id p1Lvl
  { kParam, accParam, kExpr, stepCallArgs, stepEnv } <- case stripCodegenWrappers recBody of
    NeutralExpr (Branch bs def)
      | [ Pair cond arm0 ] <- NonEmptyArray.toArray bs ->
          matchLoopBranch p0 p1 recName cond arm0 def
    _ -> Nothing
  let kIdx = if kParam == p0 then 0 else 1
      accIdx = 1 - kIdx
  kInit <- Array.index initArgs kIdx
  accInit <- Array.index initArgs accIdx
  if not (isLitInt 0 (resolveEnv env kInit) && isZeroVal currentMod isF32 (resolveEnv env accInit)) then Nothing
  else do
    kNext <- Array.index stepCallArgs kIdx
    accNextRaw <- Array.index stepCallArgs accIdx
    let accPeeled = peelLets stepEnv accNextRaw
        stepEnv2 = accPeeled.env
        accNext = accPeeled.core
    Tuple ka kb <- matchIntAdd currentMod stepEnv2 kNext
    if not ((localVarName ka == Just kParam && isLitInt 1 kb) || (localVarName kb == Just kParam && isLitInt 1 ka)) then Nothing
    else do
      Tuple aa ab <- matchScalarAdd currentMod isF32 stepEnv2 accNext
      prodExpr <-
        if localVarName aa == Just accParam then Just ab
        else if localVarName ab == Just accParam then Just aa
        else Nothing
      Tuple fac0 fac1 <- matchScalarMul currentMod isF32 stepEnv2 prodExpr
      rd0 <- matchZeroIndexedRead currentMod isF32 stepEnv2 fac0
      rd1 <- matchZeroIndexedRead currentMod isF32 stepEnv2 fac1
      let fullEnv = Map.union stepEnv2 env
      case tryBindAB fullEnv kParam kExpr rd0 rd1 of
        Just m -> Just m
        Nothing -> tryBindAB fullEnv kParam kExpr rd1 rd0
  where
  matchLoopBranch p0 p1 recName cond arm0 def =
    let
      asRecCall e =
        let { env: sEnv, core: sCore } = peelLets Map.empty e
        in do
          call <- peelApp sCore
          if localVarName call.fn == Just recName then Just { args: call.args, env: sEnv }
          else Nothing
      matchStopCond c = case stripCodegenWrappers c of
        NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b)) -> map (\kP -> { kParam: kP, kExpr: b, stopOnTrue: true }) (localVarName a)
        NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b)) -> map (\kP -> { kParam: kP, kExpr: b, stopOnTrue: true }) (localVarName a)
        NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b)) -> map (\kP -> { kParam: kP, kExpr: b, stopOnTrue: false }) (localVarName a)
        NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b)) -> map (\kP -> { kParam: kP, kExpr: a, stopOnTrue: false }) (localVarName b)
        _ -> Nothing
    in do
      sc <- matchStopCond cond
      if sc.kParam /= p0 && sc.kParam /= p1 then Nothing
      else
        let accP = if sc.kParam == p0 then p1 else p0
            doneArm = if sc.stopOnTrue then arm0 else def
            stepArm = if sc.stopOnTrue then def else arm0
        in if localVarName doneArm /= Just accP then Nothing
           else do
             rc <- asRecCall stepArm
             Just { kParam: sc.kParam, accParam: accP, kExpr: sc.kExpr, stepCallArgs: rc.args, stepEnv: rc.env }

  tryBindAB fullEnv kParam kExpr rdA rdB = do
    linA <- matchLinear2D currentMod fullEnv rdA.idxExpr
    -- A must be `row * kExpr + kParam`
    if localVarName linA.off /= Just kParam then Nothing
    else do
      rowExpr <-
        if sameSimpleExpr linA.stride kExpr then Just linA.base
        else if sameSimpleExpr linA.base kExpr then Just linA.stride
        else Nothing
      nFromRow <- matchRowDiv currentMod fullEnv idxParam rowExpr
      linB <- matchLinear2D currentMod fullEnv rdB.idxExpr
      -- Normal B: `kParam * nExpr + col`, Transposed B^T: `col * kExpr + kParam`
      let
        normalB =
          let
            kStrideMb =
              if localVarName linB.base == Just kParam then Just linB.stride
              else if localVarName linB.stride == Just kParam then Just linB.base
              else Nothing
          in do
            bStride <- kStrideMb
            nFromCol <- matchColMod currentMod fullEnv idxParam linB.off
            if sameSimpleExpr nFromRow nFromCol && sameSimpleExpr nFromRow bStride then
              Just { arrA: rdA.arr, arrB: rdB.arr, kExpr, nExpr: nFromRow, transposeB: false }
            else Nothing
        transposedB =
          if localVarName linB.off /= Just kParam then Nothing
          else do
            colExpr <-
              if sameSimpleExpr linB.stride kExpr then Just linB.base
              else if sameSimpleExpr linB.base kExpr then Just linB.stride
              else Nothing
            nFromCol <- matchColMod currentMod fullEnv idxParam colExpr
            if sameSimpleExpr nFromRow nFromCol then
              Just { arrA: rdA.arr, arrB: rdB.arr, kExpr, nExpr: nFromRow, transposeB: true }
            else Nothing
      case normalB of
        Just m -> Just m
        Nothing -> transposedB

-- | Try to emit a 64x64 `var<workgroup>` register-tiled MatMul fast path wrapping
-- | `fallbackArm` inside `tryEmitMapRange` (`lo == 0`, `bidir`, `Int` output, `not withIndex`).
tryEmitTiledMatMulRange
  :: { emitExpr :: EmitExprFn
     , renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set String
     , baseCtx :: ReuseContext
     , argLoop :: Maybe LoopContext
     , aritiesMap :: Map String ExprType
     , globalClassFields :: Map String (Array (Tuple String ExprType))
     , bound :: Map String ExprType
     , alive :: Set String
     , lo :: NeutralExpr
     , bidir :: Boolean
     , withIndex :: Boolean
     , elParam :: String
     , outBodyTy :: ExprType
     , body :: NeutralExpr
     , fallbackArm :: String
     }
  -> Maybe String
tryEmitTiledMatMulRange c
  | not c.baseCtx.autoPar || isNothing c.baseCtx.gpuCtx = Nothing
  | isJust c.baseCtx.activeArena || isJust c.baseCtx.activeScopedEnv = Nothing
  | not c.bidir || c.withIndex || (unwrapType c.outBodyTy /= Int && not (isFloat32Type c.outBodyTy)) || not (isLitInt 0 c.lo) = Nothing
  | otherwise = do
      let isF32 = isFloat32Type c.outBodyTy
      mm <- matchMatMulBody c.currentMod c.baseCtx isF32 c.elParam c.body
      -- Verify all captured expressions only reference variables live in outer `bound`
      let
        isOuterBound e = Array.all (\v -> Map.member v c.bound) (Array.fromFoldable (freeVariables e))
      if not (isOuterBound mm.arrA && isOuterBound mm.arrB && isOuterBound mm.kExpr && isOuterBound mm.nExpr) then Nothing
      else do
        let
          art =
            if isF32 then Kernel.tryCompileTiledMatMulF32Kernel { transposeB: mm.transposeB }
            else Kernel.tryCompileTiledMatMulKernel { transposeB: mm.transposeB }
          kernelId = (if isF32 then "gpu_mm64f32_" else "gpu_mm64_") <> String.take 16 (Bin.sha256Utf8 art.wgsl)
          runtimeFn = if isF32 then "purust_gpu::try_tiled_matmul_f32_resident" else "purust_gpu::try_tiled_matmul_i32_resident"
          boxOuter targetTy e =
            let raw = c.emitExpr c.renames c.valueEnums c.currentMod c.allZeroArity c.baseCtx c.argLoop c.aritiesMap c.globalClassFields c.bound (Set.union c.alive (freeVariables c.body)) false e
            in boxUnbox c.renames c.valueEnums c.globalClassFields c.currentMod targetTy (inferTypeExpr c.currentMod c.aritiesMap c.globalClassFields c.bound e) raw
          kCode = boxOuter Int mm.kExpr
          nCode = boxOuter Int mm.nExpr
          aCode = boxOuter Any mm.arrA
          bCode = boxOuter Any mm.arrB
        Just $
          "let __tm_k: i64 = " <> kCode <> ";\n"
            <> "    let __tm_n: i64 = " <> nCode <> ";\n"
            <> "    let __tm_m: i64 = if __tm_n > 0 && (__mr_len % (__tm_n as u64)) == 0 { (__mr_len / (__tm_n as u64)) as i64 } else { 0 };\n"
            <> "    let __tm_macs: u128 = if __tm_m > 0 && __tm_k > 0 && __tm_n > 0 { (__tm_m as u128) * (__tm_k as u128) * (__tm_n as u128) } else { 0 };\n"
            <> "    let __tm_res: std::option::Option<crate::UnknownType> = if __tm_macs >= (16777216u128 * (purust_gpu::effective_gpu_min_len(16384usize, true) as u128) / 16384u128) {\n"
            <> "        const __GPU_MM_WGSL: &str = " <> rustRawWgsl art.wgsl <> ";\n"
            <> "        let __tm_a = " <> aCode <> ";\n"
            <> "        let __tm_b = " <> bCode <> ";\n"
            <> "        " <> runtimeFn <> "(" <> show kernelId <> ", __GPU_MM_WGSL, __tm_m, __tm_k, __tm_n, &__tm_a, &__tm_b)\n"
            <> "    } else { std::option::Option::None };\n"
            <> "    if let std::option::Option::Some(__tm_v) = __tm_res { __tm_v } else {\n"
            <> "        " <> c.fallbackArm <> "\n"
            <> "    }"
