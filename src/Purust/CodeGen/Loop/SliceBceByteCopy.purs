-- | `ST.for` byte bulk-copy (`copy_from_slice` / `copy_within` / word chunk copy)
-- | and constant-byte fill (`fill`) recognizers for `STArrByte` and `STArrByteGuard`.
module Purust.CodeGen.Loop.SliceBceByteCopy
  ( tryWrapForByteCopy
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendSyntax(..))
import Purust.CodeGen.Ir.Core (extractPartialPeekCall, extractPartialPokeCall)
import Purust.CodeGen.Loop.SliceBceAnalysis (invBaseRustExpr, invBaseVars, matchSliceReadForBce, resolveBceIndexWith)
import Purust.CodeGen.TypeRepr (directCallName, localIdentOf, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ReuseContext, STArrElemKind(..), SliceBceInvBase(..))

-- | Recognize a contiguous `ST.for 0 n \i -> ...` byte copy or constant fill
-- | (unrolled by stride S in {1, 2, 4, 8}) into a writable `STArrByte` or
-- | `STArrByteGuard`, emitting bounds-guarded `copy_from_slice`, `copy_within`,
-- | fixed-width `copy_nonoverlapping` chunk loop, or `.fill(...)` with cold fallback.
tryWrapForByteCopy
  :: String
  -> ReuseContext
  -> Map String ExprType
  -> String
  -> NeutralExpr
  -> String
  -> Maybe String
tryWrapForByteCopy currentMod r loopBound idxName innerReal fallbackLoop = do
  guard (not r.devMode && idxName /= "_" && not (Map.isEmpty r.intSTArrVars))
  let invVars = Set.fromFoldable $ Array.mapMaybe (\(Tuple nm ty) ->
        if nm /= "_" && nm /= idxName && unwrapType ty == Int
           && not (Map.member nm r.intSTArrVars)
           && not (Map.member nm r.intRefVars) && not (Map.member nm r.valRefVars)
          then Just nm else Nothing
      ) (Map.toUnfoldable loopBound :: Array (Tuple String ExprType))
      isByteSrc arrNm =
        (Set.member arrNm r.byteSliceVars && Map.member arrNm r.intArraySliceVars)
          || case Map.lookup arrNm r.intSTArrVars of
               Just stI -> stI.elemKind == STArrByte
               Nothing -> false
      srcSliceVar arrNm = case Map.lookup arrNm r.intArraySliceVars of
        Just sv | Set.member arrNm r.byteSliceVars -> Just sv
        _ -> case Map.lookup arrNm r.intSTArrVars of
          Just stI | stI.elemKind == STArrByte -> Just stI.vecVar
          _ -> Nothing
      stripMask255 e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op2 OpIntBitAnd x y)) -> case stripCodegenWrappers x, stripCodegenWrappers y of
          _, NeutralExpr (Lit (LitInt 255)) -> x
          NeutralExpr (Lit (LitInt 255)), _ -> y
          _, _ -> e
        other -> other
      matchByteRead aliases rdAliases e =
        let e' = stripMask255 e
        in case localVarName e' >>= flip Map.lookup rdAliases of
          Just rInfo -> Just rInfo
          Nothing -> case matchSliceReadForBce currentMod e' of
            Just rd | isByteSrc rd.arrNm ->
              resolveBceIndexWith (Set.singleton idxName) invVars aliases rd.idxE <#> \bi -> { arrNm: rd.arrNm, bi }
            _ -> Nothing
      matchFillVal e =
        let e' = stripMask255 e
        in case stripCodegenWrappers e' of
          NeutralExpr (Lit (LitInt n)) | n >= 0 && n <= 255 -> Just { expr: show n <> "_i64", byteSafe: true }
          _ -> case localVarName e' of
            Just nm | Set.member nm invVars -> Just { expr: nm, byteSafe: false }
            _ -> Nothing
      extractPoke e = case extractPartialPokeCall currentMod e of
        Just pk -> Just pk
        Nothing -> case stripCodegenWrappers e of
          NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
            Just "Data_Array_ST_poke", [ iE, vE, aE ] -> Just { idx: iE, val: vE, arr: aE }
            _, _ -> Nothing
          NeutralExpr (UncurriedEffectApp fn [ iE, vE, aE ])
            | directCallName currentMod fn == Just "Data_Array_ST_pokeImpl" -> Just { idx: iE, val: vE, arr: aE }
          _ -> Nothing
      isUnitLeaf e = case stripCodegenWrappers e of
        NeutralExpr (EffectPure _) -> true
        NeutralExpr (Var _) -> directCallName currentMod e == Just "Data_Unit_unit"
        _ -> false
      baseExprAndGuard mbB = case mbB of
        Nothing -> Just { expr: "0_i64", guards: [] }
        Just (BceInvNeg _) -> Nothing
        Just b ->
          let vs = Array.fromFoldable (invBaseVars b)
              maxEach = case b of
                BceInvSum _ _ -> "1073741500_i64"
                _ -> "2147483000_i64"
              vGuards = Array.concatMap (\v -> [ v <> " >= 0_i64", v <> " <= " <> maxEach ]) vs
              resExpr = invBaseRustExpr identity b
              resGuards = case b of
                BceInvDiff _ _ -> vGuards <> [ "(" <> resExpr <> ") >= 0_i64" ]
                _ -> vGuards
          in Just { expr: resExpr, guards: resGuards }
      wrapDstGuard dstSt bodyFn = case dstSt.elemKind of
        STArrByteGuard ->
          "if let std::option::Option::Some(__cp_dst) = " <> dstSt.vecVar <> ".as_bytes_mut_slice() {\n" <>
          "        " <> bodyFn "__cp_dst" <> "\n" <>
          "    } else {\n" <>
          "        purust_core::cold_hint();\n" <>
          "        " <> fallbackLoop <> "\n" <>
          "    }"
        _ -> bodyFn dstSt.vecVar
      tryCopy _ = do
        let collect aliases rdAliases acc e = case stripCodegenWrappers e of
              NeutralExpr (EffectDefer inner) -> collect aliases rdAliases acc inner
              NeutralExpr (UncurriedEffectAbs [] inner) -> collect aliases rdAliases acc inner
              NeutralExpr (Let mbId lvl val rest) ->
                let nm = localIdentOf mbId lvl
                in if nm == idxName then Nothing
                   else
                     let aliases' = case resolveBceIndexWith (Set.singleton idxName) invVars aliases val of
                           Just bi | bi.iv == idxName -> Map.insert nm bi aliases
                           _ -> Map.delete nm aliases
                         rdAliases' = case matchByteRead aliases rdAliases val of
                           Just ri -> Map.insert nm ri rdAliases
                           Nothing -> Map.delete nm rdAliases
                     in collect aliases' rdAliases' acc rest
              NeutralExpr (EffectBind mbId lvl val rest) ->
                let nm = localIdentOf mbId lvl
                    rv = case stripCodegenWrappers val of
                      NeutralExpr (EffectDefer inner) -> inner
                      NeutralExpr (UncurriedEffectAbs [] inner) -> inner
                      other -> other
                in if nm == idxName then Nothing
                   else case extractPoke rv of
                     Just pk -> do
                       dstNm <- localVarName pk.arr
                       dstBi <- resolveBceIndexWith (Set.singleton idxName) invVars aliases pk.idx
                       srcRd <- matchByteRead aliases rdAliases pk.val
                       collect (Map.delete nm aliases) (Map.delete nm rdAliases) (Array.snoc acc { dstNm, dstBi, srcNm: srcRd.arrNm, srcBi: srcRd.bi }) rest
                     Nothing -> case extractPartialPeekCall currentMod rv of
                       Just pk | Just arrNm <- localVarName pk.arr, isByteSrc arrNm -> do
                         bi <- resolveBceIndexWith (Set.singleton idxName) invVars aliases pk.idx
                         collect (Map.delete nm aliases) (Map.insert nm { arrNm, bi } rdAliases) acc rest
                       _ -> Nothing
              other ->
                if isUnitLeaf other then Just acc
                else case extractPoke other of
                  Just pk -> do
                    dstNm <- localVarName pk.arr
                    dstBi <- resolveBceIndexWith (Set.singleton idxName) invVars aliases pk.idx
                    srcRd <- matchByteRead aliases rdAliases pk.val
                    pure (Array.snoc acc { dstNm, dstBi, srcNm: srcRd.arrNm, srcBi: srcRd.bi })
                  Nothing -> Nothing
        pokes <- collect Map.empty Map.empty [] innerReal
        let stride = Array.length pokes
        guard (stride == 1 || stride == 2 || stride == 4 || stride == 8)
        let sorted = Array.sortBy (\a b -> compare a.dstBi.off b.dstBi.off) pokes
        p0 <- Array.head sorted
        guard (p0.dstBi.iv == idxName && p0.srcBi.iv == idxName)
        guard (p0.dstBi.scale == stride && p0.srcBi.scale == stride)
        guard (p0.dstBi.off == 0 && p0.srcBi.off == 0)
        guard (Array.all (\(Tuple j p) ->
          p.dstNm == p0.dstNm && p.srcNm == p0.srcNm
            && p.dstBi.iv == idxName && p.srcBi.iv == idxName
            && p.dstBi.scale == stride && p.srcBi.scale == stride
            && p.dstBi.base == p0.dstBi.base && p.srcBi.base == p0.srcBi.base
            && p.dstBi.off == j && p.srcBi.off == j
        ) (Array.mapWithIndex Tuple sorted))
        dstSt <- Map.lookup p0.dstNm r.intSTArrVars
        guard (not dstSt.readOnly && (dstSt.elemKind == STArrByte || dstSt.elemKind == STArrByteGuard))
        let isSameArr = p0.dstNm == p0.srcNm
        guard (not isSameArr || dstSt.elemKind == STArrByte)
        srcSv <- srcSliceVar p0.srcNm
        guard (isSameArr || srcSv /= dstSt.vecVar)
        srcB <- baseExprAndGuard p0.srcBi.base
        dstB <- baseExprAndGuard p0.dstBi.base
        let maxHi = 2147483000 / stride
            strideMul = if stride == 1 then "__purust_for_hi" else "(__purust_for_hi * " <> show stride <> "_i64)"
            emitCopyWith dstSl =
              let condParts =
                    [ "__purust_for_lo == 0_i64"
                    , "__purust_for_hi >= 0_i64"
                    , "__purust_for_hi <= " <> show maxHi <> "_i64"
                    ] <> srcB.guards <> dstB.guards <>
                    [ "((__cp_s_i + " <> strideMul <> ") as usize) <= " <> srcSv <> ".len()"
                    , "((__cp_d_i + " <> strideMul <> ") as usize) <= " <> dstSl <> ".len()"
                    ]
                  innerCopy =
                    if not isSameArr then
                      if stride >= 4 then
                        "            if __cp_n >= 64_usize {\n" <>
                        "                " <> dstSl <> "[__cp_d..(__cp_d + __cp_n)].copy_from_slice(&" <> srcSv <> "[__cp_s..(__cp_s + __cp_n)]);\n" <>
                        "            } else {\n" <>
                        "                let __cp_sp = " <> srcSv <> ".as_ptr();\n" <>
                        "                let __cp_dp = " <> dstSl <> ".as_mut_ptr();\n" <>
                        "                let mut __cp_k: usize = 0;\n" <>
                        "                while __cp_k < __cp_n {\n" <>
                        "                    unsafe { std::ptr::copy_nonoverlapping(__cp_sp.add(__cp_s + __cp_k), __cp_dp.add(__cp_d + __cp_k), " <> show stride <> "_usize); }\n" <>
                        "                    __cp_k += " <> show stride <> "_usize;\n" <>
                        "                }\n" <>
                        "            }\n" <>
                        "            crate::Value::Unit\n"
                      else
                        "            " <> dstSl <> "[__cp_d..(__cp_d + __cp_n)].copy_from_slice(&" <> srcSv <> "[__cp_s..(__cp_s + __cp_n)]);\n            crate::Value::Unit\n"
                    else
                      let smallOrOverlapArm =
                            if stride >= 4 then
                              "            } else if __cp_s + __cp_n <= __cp_d || __cp_d + __cp_n <= __cp_s || __cp_d >= __cp_s + " <> show stride <> "_usize {\n" <>
                              "                let __cp_p = " <> dstSl <> ".as_mut_ptr();\n" <>
                              "                let mut __cp_k: usize = 0;\n" <>
                              "                while __cp_k < __cp_n {\n" <>
                              "                    unsafe { std::ptr::copy_nonoverlapping(__cp_p.add(__cp_s + __cp_k), __cp_p.add(__cp_d + __cp_k), " <> show stride <> "_usize); }\n" <>
                              "                    __cp_k += " <> show stride <> "_usize;\n" <>
                              "                }\n" <>
                              "                crate::Value::Unit\n"
                            else
                              "            } else if __cp_s + __cp_n <= __cp_d || __cp_d + __cp_n <= __cp_s {\n" <>
                              "                let __cp_p = " <> dstSl <> ".as_mut_ptr();\n" <>
                              "                let mut __cp_k: usize = 0;\n" <>
                              "                while __cp_k < __cp_n {\n" <>
                              "                    unsafe { *__cp_p.add(__cp_d + __cp_k) = *__cp_p.add(__cp_s + __cp_k); }\n" <>
                              "                    __cp_k += 1_usize;\n" <>
                              "                }\n" <>
                              "                crate::Value::Unit\n"
                      in "            if __cp_n >= 64_usize && (__cp_s + __cp_n <= __cp_d || __cp_d + __cp_n <= __cp_s) {\n" <>
                         "                " <> dstSl <> ".copy_within(__cp_s..(__cp_s + __cp_n), __cp_d);\n" <>
                         "                crate::Value::Unit\n" <>
                         smallOrOverlapArm <>
                         "            } else {\n" <>
                         "                purust_core::cold_hint();\n" <>
                         "                " <> fallbackLoop <> "\n" <>
                         "            }\n"
              in "{\n" <>
                 "        let __cp_s_i: i64 = " <> srcB.expr <> ";\n" <>
                 "        let __cp_d_i: i64 = " <> dstB.expr <> ";\n" <>
                 "        if " <> String.joinWith " && " condParts <> " {\n" <>
                 "            let __cp_n: usize = (" <> strideMul <> ") as usize;\n" <>
                 "            let __cp_s: usize = __cp_s_i as usize;\n" <>
                 "            let __cp_d: usize = __cp_d_i as usize;\n" <>
                 innerCopy <>
                 "        } else {\n" <>
                 "            purust_core::cold_hint();\n" <>
                 "            " <> fallbackLoop <> "\n" <>
                 "        }\n" <>
                 "    }"
        pure (wrapDstGuard dstSt emitCopyWith)
      tryFill _ = do
        let collectF aliases acc e = case stripCodegenWrappers e of
              NeutralExpr (EffectDefer inner) -> collectF aliases acc inner
              NeutralExpr (UncurriedEffectAbs [] inner) -> collectF aliases acc inner
              NeutralExpr (Let mbId lvl val rest) ->
                let nm = localIdentOf mbId lvl
                in if nm == idxName then Nothing
                   else
                     let aliases' = case resolveBceIndexWith (Set.singleton idxName) invVars aliases val of
                           Just bi | bi.iv == idxName -> Map.insert nm bi aliases
                           _ -> Map.delete nm aliases
                     in collectF aliases' acc rest
              NeutralExpr (EffectBind mbId lvl val rest) ->
                let nm = localIdentOf mbId lvl
                    rv = case stripCodegenWrappers val of
                      NeutralExpr (EffectDefer inner) -> inner
                      NeutralExpr (UncurriedEffectAbs [] inner) -> inner
                      other -> other
                in if nm == idxName then Nothing
                   else case extractPoke rv of
                     Just pk -> do
                       dstNm <- localVarName pk.arr
                       dstBi <- resolveBceIndexWith (Set.singleton idxName) invVars aliases pk.idx
                       fv <- matchFillVal pk.val
                       collectF (Map.delete nm aliases) (Array.snoc acc { dstNm, dstBi, fv }) rest
                     Nothing -> Nothing
              other ->
                if isUnitLeaf other then Just acc
                else case extractPoke other of
                  Just pk -> do
                    dstNm <- localVarName pk.arr
                    dstBi <- resolveBceIndexWith (Set.singleton idxName) invVars aliases pk.idx
                    fv <- matchFillVal pk.val
                    pure (Array.snoc acc { dstNm, dstBi, fv })
                  Nothing -> Nothing
        pokes <- collectF Map.empty [] innerReal
        let stride = Array.length pokes
        guard (stride == 1 || stride == 2 || stride == 4 || stride == 8)
        let sorted = Array.sortBy (\a b -> compare a.dstBi.off b.dstBi.off) pokes
        p0 <- Array.head sorted
        guard (p0.dstBi.iv == idxName && p0.dstBi.scale == stride && p0.dstBi.off == 0)
        guard (Array.all (\(Tuple j p) ->
          p.dstNm == p0.dstNm && p.fv == p0.fv
            && p.dstBi.iv == idxName && p.dstBi.scale == stride
            && p.dstBi.base == p0.dstBi.base && p.dstBi.off == j
        ) (Array.mapWithIndex Tuple sorted))
        dstSt <- Map.lookup p0.dstNm r.intSTArrVars
        guard (not dstSt.readOnly && (dstSt.elemKind == STArrByte || (dstSt.elemKind == STArrByteGuard && p0.fv.byteSafe)))
        dstB <- baseExprAndGuard p0.dstBi.base
        let maxHi = 2147483000 / stride
            strideMul = if stride == 1 then "__purust_for_hi" else "(__purust_for_hi * " <> show stride <> "_i64)"
            emitFillWith dstSl =
              let condParts =
                    [ "__purust_for_lo == 0_i64"
                    , "__purust_for_hi >= 0_i64"
                    , "__purust_for_hi <= " <> show maxHi <> "_i64"
                    ] <> dstB.guards <>
                    [ "((__cp_d_i + " <> strideMul <> ") as usize) <= " <> dstSl <> ".len()" ]
              in "{\n" <>
                 "        let __cp_d_i: i64 = " <> dstB.expr <> ";\n" <>
                 "        if " <> String.joinWith " && " condParts <> " {\n" <>
                 "            let __cp_n: usize = (" <> strideMul <> ") as usize;\n" <>
                 "            let __cp_d: usize = __cp_d_i as usize;\n" <>
                 "            let __cp_b: u8 = (" <> p0.fv.expr <> ") as u8;\n" <>
                 "            if __cp_n >= 32_usize {\n" <>
                 "                " <> dstSl <> "[__cp_d..(__cp_d + __cp_n)].fill(__cp_b);\n" <>
                 "            } else {\n" <>
                 "                let __cp_p = " <> dstSl <> ".as_mut_ptr();\n" <>
                 "                let mut __cp_k: usize = 0;\n" <>
                 "                while __cp_k < __cp_n {\n" <>
                 "                    unsafe { *__cp_p.add(__cp_d + __cp_k) = __cp_b; }\n" <>
                 "                    __cp_k += 1_usize;\n" <>
                 "                }\n" <>
                 "            }\n" <>
                 "            crate::Value::Unit\n" <>
                 "        } else {\n" <>
                 "            purust_core::cold_hint();\n" <>
                 "            " <> fallbackLoop <> "\n" <>
                 "        }\n" <>
                 "    }"
        pure (wrapDstGuard dstSt emitFillWith)
  case tryCopy unit of
    Just code -> Just code
    Nothing -> tryFill unit
