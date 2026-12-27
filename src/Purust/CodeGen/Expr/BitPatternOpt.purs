-- | General 32-bit bitwise/algebraic pattern fusion: split-16 multiply folding,
-- | BCE-proven 4-byte little-endian loads, and BCE-proven 8-byte mismatch scans.
module Purust.CodeGen.Expr.BitPatternOpt
  ( tryEmitSplit16MulAdd
  , tryEmitBceU32LeLoad
  , tryEmitBceMismatch8Branch
  , tryEmitBceAll8GeCmp
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Int.Bits ((.&.))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, matchFusedOptCall)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Loop.SliceBceAnalysis (emitBceUsizeIndex, resolveBceIndex)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (ExprCtx, FusedOptCall(..), SliceBceContext)

litIntOf :: NeutralExpr -> Maybe Int
litIntOf e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitInt n)) -> Just n
  _ -> Nothing

matchBitAndLit :: Int -> NeutralExpr -> Maybe NeutralExpr
matchBitAndLit mask e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 OpIntBitAnd x y))
    | litIntOf y == Just mask -> Just x
    | litIntOf x == Just mask -> Just y
  _ -> Nothing

matchMulLit :: NeutralExpr -> Maybe { expr :: NeutralExpr, k :: Int }
matchMulLit e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) x y))
    | Just k <- litIntOf y -> Just { expr: x, k }
    | Just k <- litIntOf x -> Just { expr: y, k }
  _ -> Nothing

matchLoPart :: NeutralExpr -> Maybe { var :: String, k :: Int }
matchLoPart e = do
  m <- matchMulLit e
  x <- matchBitAndLit 65535 m.expr
  v <- localVarName x
  pure { var: v, k: m.k }

matchHiPart :: NeutralExpr -> Maybe { var :: String, kLo :: Int }
matchHiPart e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 OpIntBitShiftLeft inner sh))
    | litIntOf sh == Just 16 -> do
        m <- matchMulLit inner
        case stripCodegenWrappers m.expr of
          NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight x sh2))
            | litIntOf sh2 == Just 16 -> do
                v <- localVarName x
                pure { var: v, kLo: m.k }
          _ -> Nothing
  _ -> Nothing

-- | Exact 32-bit two's-complement identity:
-- |   `((x & 65535) * K) + (((x >>> 16) * (K & 65535)) << 16) == x * K (mod 2^32)`
-- | Also matches the accumulated form `(acc + ((x & 65535) * K)) + hi` in any
-- | commutative operand order.
tryEmitSplit16MulAdd
  :: ExprCtx
  -> Set String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitSplit16MulAdd { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } int32s a b =
  let
    kLit k = if k == bottom then "i32::MIN" else "(" <> show k <> ") as i32"
    varI32 v = if Set.member v int32s then v else "((" <> v <> ") as i32)"
    matchPair lhs rhs = case matchLoPart lhs, matchHiPart rhs of
      Just lo, Just hi | lo.var == hi.var && (lo.k .&. 65535) == (hi.kLo .&. 65535) ->
        Just ("((" <> varI32 lo.var <> ").wrapping_mul(" <> kLit lo.k <> ") as i64)")
      _, _ -> case stripCodegenWrappers lhs, matchHiPart rhs of
        NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) x y)), Just hi ->
          let matchAcc accE loE = case matchLoPart loE of
                Just lo | lo.var == hi.var && (lo.k .&. 65535) == (hi.kLo .&. 65535) ->
                  let accAlive = Set.insert lo.var alive
                      accRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound accAlive false accE
                      accTy = inferTypeExpr currentMod aritiesMap globalClassFields bound accE
                      accI64 = boxUnbox renames valueEnums globalClassFields currentMod Int accTy accRaw
                  in Just ("(((" <> accI64 <> ") as i32).wrapping_add((" <> varI32 lo.var <> ").wrapping_mul(" <> kLit lo.k <> ")) as i64)")
                _ -> Nothing
          in case matchAcc x y of
            Just r -> Just r
            Nothing -> matchAcc y x
        _, _ -> Nothing
  in case matchPair a b of
    Just r -> Just r
    Nothing -> matchPair b a

matchSliceRead :: String -> NeutralExpr -> Maybe { arrNm :: String, idxE :: NeutralExpr }
matchSliceRead currentMod e = case matchFusedOptCall currentMod e of
  Just (OptArrayIndex arrE idxE) -> map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
  _ -> case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 OpArrayIndex arrE idxE)) ->
      map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
    NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
      Just "Data_Array_unsafeIndexImpl", [ arrE, idxE ] -> map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
      Just "Data_Array_unsafeIndex", [ _, arrE, idxE ] -> map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
      _, _ -> Nothing
    NeutralExpr (UncurriedApp fn args) -> case directCallName currentMod fn, args of
      Just "Data_Array_unsafeIndexImpl", [ arrE, idxE ] -> map (\arrNm -> { arrNm, idxE }) (localVarName arrE)
      _, _ -> Nothing
    _ -> Nothing

unwrapOptionalByteMask :: NeutralExpr -> { masked :: Boolean, inner :: NeutralExpr }
unwrapOptionalByteMask e = case matchBitAndLit 255 e of
  Just inner -> { masked: true, inner }
  Nothing -> { masked: false, inner: e }

-- | Fuse a 4-way bitwise OR of BCE-proven consecutive slice reads shifted by
-- | 0, 8, 16, 24 bits into a single 32-bit little-endian load.
tryEmitBceU32LeLoad
  :: ExprCtx
  -> Set String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitBceU32LeLoad { currentMod, reuseContext } int32s a b = do
  bce <- reuseContext.sliceBce
  let flattenOr e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op2 OpIntBitOr x y)) -> flattenOr x <> flattenOr y
        _ -> [ e ]
      terms = flattenOr a <> flattenOr b
  guard (Array.length terms == 4)
  let parseTerm e =
        let Tuple sh inner0 = case stripCodegenWrappers e of
              NeutralExpr (PrimOp (Op2 OpIntBitShiftLeft inner shE))
                | Just s <- litIntOf shE, s == 8 || s == 16 || s == 24 -> Tuple s inner
              _ -> Tuple 0 e
            um = unwrapOptionalByteMask inner0
        in do
          rd <- matchSliceRead currentMod um.inner
          bi <- resolveBceIndex bce rd.idxE
          uIdx <- emitBceUsizeIndex int32s bce rd.arrNm rd.idxE
          guard (uIdx /= "__BCE_STATIC__")
          pure { sh, masked: um.masked, arrNm: rd.arrNm, bi, uIdx }
  parsed <- traverse parseTerm terms
  let findSh s = Array.find (\t -> t.sh == s) parsed
  t0 <- findSh 0
  t1 <- findSh 8
  t2 <- findSh 16
  t3 <- findSh 24
  let arrNm = t0.arrNm
  sv <- Map.lookup arrNm reuseContext.intArraySliceVars
  let isByte = Set.member arrNm reuseContext.byteSliceVars
      isPoly = Set.member arrNm reuseContext.polyIntSliceVars
  guard (isByte || isPoly)
  guard (t1.arrNm == arrNm && t2.arrNm == arrNm && t3.arrNm == arrNm)
  guard (t1.masked == t0.masked && t2.masked == t0.masked && t3.masked == t0.masked)
  let sameBase x = x.bi.iv == t0.bi.iv && x.bi.scale == t0.bi.scale && x.bi.base == t0.bi.base
  guard (sameBase t1 && sameBase t2 && sameBase t3)
  guard (t1.bi.off == t0.bi.off + 1 && t2.bi.off == t0.bi.off + 2 && t3.bi.off == t0.bi.off + 3)
  if isByte then
    pure ("(u32::from_le_bytes(unsafe { *(" <> sv <> ".as_ptr().add(" <> t0.uIdx <> ") as *const [u8; 4]) }) as i32 as i64)")
  else
    let meth = if t0.masked then "get_unchecked_u32_le_masked" else "get_unchecked_u32_le"
    in pure ("(unsafe { " <> sv <> "." <> meth <> "(" <> t0.uIdx <> ") } as i32 as i64)")

-- | Fuse an 8-deep unrolled mismatch-scan `if` chain on a BCE-proven slice
-- | (`if s[i+k] != s[j+k] { i + k } else ...` for k = 0..7) into a single
-- | 8-byte XOR + `trailing_zeros() >> 3` scan (on `&[u8]`) or `PurustIntSlice`
-- | helper (on polymorphic slices).
tryEmitBceMismatch8Branch
  :: ExprCtx
  -> NonEmptyArray.NonEmptyArray (Pair NeutralExpr)
  -> NeutralExpr
  -> Maybe String
tryEmitBceMismatch8Branch { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } branches def = do
  guard (not inEffectBlock && not reuseContext.devMode)
  bce <- reuseContext.sliceBce
  let int32s = activeInt32Vars reuseContext mbLoop
      matchCmp cond = case stripCodegenWrappers cond of
        NeutralExpr (PrimOp (Op1 OpBooleanNot inner)) -> case stripCodegenWrappers inner of
          NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) l r)) -> Just { isNe: true, l, r }
          _ -> Nothing
        NeutralExpr (PrimOp (Op2 (OpIntOrd OpNotEq) l r)) -> Just { isNe: true, l, r }
        NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) l r)) -> Just { isNe: false, l, r }
        _ -> Nothing
      matchRetOffset bceCtx e = case localVarName e of
        Just v -> Just { var: v, off: 0 }
        Nothing -> case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) x y))
            | Just v <- localVarName x, Just k <- litIntOf y -> Just { var: v, off: k }
            | Just k <- litIntOf x, Just v <- localVarName y -> Just { var: v, off: k }
          _ -> do
            bi <- resolveBceIndex bceCtx e
            guard (bi.scale == 1 && bi.base == Nothing)
            pure { var: bi.iv, off: bi.off }
      extractStep :: SliceBceContext -> NonEmptyArray.NonEmptyArray (Pair NeutralExpr) -> NeutralExpr -> Maybe { arrNm :: String, masked :: Boolean, biA :: { iv :: String, scale :: Int, base :: Maybe _, off :: Int }, biB :: { iv :: String, scale :: Int, base :: Maybe _, off :: Int }, uA :: String, uB :: String, ret :: { var :: String, off :: Int }, nextArm :: NeutralExpr }
      extractStep bceCtx brs fb = do
        Pair c tArm <- case NonEmptyArray.toArray brs of
          [ p ] -> Just p
          _ -> Nothing
        cmp <- matchCmp c
        let umL = unwrapOptionalByteMask cmp.l
            umR = unwrapOptionalByteMask cmp.r
        guard (umL.masked == umR.masked)
        rdL <- matchSliceRead currentMod umL.inner
        rdR <- matchSliceRead currentMod umR.inner
        guard (rdL.arrNm == rdR.arrNm)
        biL <- resolveBceIndex bceCtx rdL.idxE
        biR <- resolveBceIndex bceCtx rdR.idxE
        uL <- emitBceUsizeIndex int32s bceCtx rdL.arrNm rdL.idxE
        uR <- emitBceUsizeIndex int32s bceCtx rdR.arrNm rdR.idxE
        guard (uL /= "__BCE_STATIC__" && uR /= "__BCE_STATIC__")
        let Tuple mmArm nextArm = if cmp.isNe then Tuple tArm fb else Tuple fb tArm
        ret <- matchRetOffset bceCtx mmArm
        pure { arrNm: rdL.arrNm, masked: umL.masked, biA: biL, biB: biR, uA: uL, uB: uR, ret, nextArm }
  s0 <- extractStep bce branches def
  sv <- Map.lookup s0.arrNm reuseContext.intArraySliceVars
  let isByte = Set.member s0.arrNm reuseContext.byteSliceVars
      isPoly = Set.member s0.arrNm reuseContext.polyIntSliceVars
  guard (isByte || isPoly)
  let walk k curExpr =
        if k == 8 then Just curExpr
        else case stripCodegenWrappers curExpr of
          NeutralExpr (Branch bs fb) -> do
            st <- extractStep bce bs fb
            guard (st.arrNm == s0.arrNm && st.masked == s0.masked)
            guard (st.ret.var == s0.ret.var && st.ret.off == s0.ret.off + k)
            let sameOrder =
                  st.biA.iv == s0.biA.iv && st.biA.scale == s0.biA.scale && st.biA.base == s0.biA.base && st.biA.off == s0.biA.off + k
                    && st.biB.iv == s0.biB.iv && st.biB.scale == s0.biB.scale && st.biB.base == s0.biB.base && st.biB.off == s0.biB.off + k
                swapOrder =
                  st.biA.iv == s0.biB.iv && st.biA.scale == s0.biB.scale && st.biA.base == s0.biB.base && st.biA.off == s0.biB.off + k
                    && st.biB.iv == s0.biA.iv && st.biB.scale == s0.biA.scale && st.biB.base == s0.biA.base && st.biB.off == s0.biA.off + k
            guard (sameOrder || swapOrder)
            walk (k + 1) st.nextArm
          _ -> Nothing
  finalArm <- walk 1 s0.nextArm
  let retVar = s0.ret.var
      retBaseI64 =
        let v64 = if Set.member retVar int32s then "(" <> retVar <> " as i64)" else retVar
        in if s0.ret.off == 0 then v64
           else if s0.ret.off > 0 then "(" <> v64 <> " + " <> show s0.ret.off <> "_i64)"
           else "(" <> v64 <> " - " <> show (-s0.ret.off) <> "_i64)"
      mmValExpr =
        if Set.member retVar bce.nonOverflowVars && s0.ret.off >= 0 && bce.maxSafeStep >= 8 then
          "(" <> retBaseI64 <> " + (__purust_mm as i64))"
        else
          "(((" <> retBaseI64 <> ") as i32).wrapping_add(__purust_mm as i32) as i64)"
      mmExpr =
        if isByte then
          "{ let __mm_d = u64::from_le_bytes(unsafe { *(" <> sv <> ".as_ptr().add(" <> s0.uA <> ") as *const [u8; 8]) }) ^ u64::from_le_bytes(unsafe { *(" <> sv <> ".as_ptr().add(" <> s0.uB <> ") as *const [u8; 8]) }); if __mm_d == 0 { std::option::Option::None } else { std::option::Option::Some((__mm_d.trailing_zeros() >> 3) as usize) } }"
        else
          let meth = if s0.masked then "mismatch8_bytes_unchecked" else "mismatch8_unchecked"
          in "unsafe { " <> sv <> "." <> meth <> "(" <> s0.uA <> ", " <> s0.uB <> ") }"
      finalCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false finalArm
  pure ("match " <> mmExpr <> " { std::option::Option::Some(__purust_mm) => " <> mmValExpr <> ", std::option::Option::None => " <> finalCode <> " }")

-- | Fuse an 8-way bitwise-OR threshold check `((e0 - K) | ... | (e7 - K)) >= 0`
-- | (or `< 0`) for `1 <= K <= 128` over 8 consecutive BCE-proven slice elements
-- | (inline or let-bound) into `all8_ge_unchecked` (single 8-byte SWAR load on `&[u8]`).
tryEmitBceAll8GeCmp
  :: ExprCtx
  -> Set String
  -> BackendOperatorOrd
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitBceAll8GeCmp { currentMod, reuseContext } int32s ordOp a b = do
  bce <- reuseContext.sliceBce
  negated <- case ordOp, litIntOf b of
    OpGte, Just 0 -> Just false
    OpLt, Just 0 -> Just true
    _, _ -> Nothing
  let flattenOr e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op2 OpIntBitOr l r)) -> flattenOr l <> flattenOr r
        other -> [ other ]
      terms = flattenOr a
  guard (Array.length terms == 8)
  let parseTerm t = case stripCodegenWrappers t of
        NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) elemE kE)) -> do
          k <- litIntOf kE
          guard (k >= 1 && k <= 128)
          rd <- case matchSliceRead currentMod elemE of
            Just r -> Just r
            Nothing -> localVarName elemE >>= flip Map.lookup bce.readAliases
          bi <- resolveBceIndex bce rd.idxE
          pure { arrNm: rd.arrNm, idxE: rd.idxE, bi, k }
        _ -> Nothing
  parsed <- traverse parseTerm terms
  let sorted = Array.sortBy (\x y -> compare x.bi.off y.bi.off) parsed
  t0 <- Array.head sorted
  t7 <- Array.last sorted
  guard (Array.all (\t -> t.arrNm == t0.arrNm && t.k == t0.k && t.bi.iv == t0.bi.iv && t.bi.scale == t0.bi.scale && t.bi.base == t0.bi.base) sorted)
  guard (Array.all (\(Tuple j t) -> t.bi.off == t0.bi.off + j) (Array.mapWithIndex Tuple sorted))
  u0 <- emitBceUsizeIndex int32s bce t0.arrNm t0.idxE
  u7 <- emitBceUsizeIndex int32s bce t0.arrNm t7.idxE
  guard (u0 /= "__BCE_STATIC__" && u7 /= "__BCE_STATIC__")
  sv <- Map.lookup t0.arrNm reuseContext.intArraySliceVars
  let kLit = show t0.k <> "_i32"
      checkExpr =
        if Set.member t0.arrNm reuseContext.polyIntSliceVars then
          "unsafe { " <> sv <> ".all8_ge_unchecked(" <> u0 <> ", " <> kLit <> ") }"
        else if Set.member t0.arrNm reuseContext.byteSliceVars then
          "{ let __sw_w = u64::from_le_bytes(unsafe { *(" <> sv <> ".as_ptr().add(" <> u0 <> ") as *const [u8; 8]) }); ((__sw_w.wrapping_sub(0x0101_0101_0101_0101u64.wrapping_mul(" <> show t0.k <> "_u64)) & !__sw_w) & 0x8080_8080_8080_8080u64) == 0 }"
        else
          "unsafe { purust_core::PurustIntSlice::all8_ge_unchecked(" <> sv <> ", " <> u0 <> ", " <> kLit <> ") }"
  pure (if negated then "!(" <> checkExpr <> ")" else checkExpr)
