-- | Specialized FoldArray emitter fusing virtual array producers (range, map, filter, mapMaybe, zipWith) into direct loops.
module Purust.CodeGen.Array.EmitFoldVirtual
  ( tryEmitFoldVirtualProd
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Int.Bits ((.&.))
import Purust.CodeGen.Types (ArrayIntrinsic(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boundNames, boxUnbox, directCallName, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (bodyTooLargeOrNestedForInt32, bodyUsesInt32Ops, inferTypeExpr, isNativeInt32Expr, unsafeInt32Vars)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Array.EmitFoldTypes (FoldCtx)

tryEmitFoldVirtualProd :: FoldCtx -> Maybe String
tryEmitFoldVirtualProd fc =
  let
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, aritiesMap, globalClassFields, bound, alive, isRight, fExpr, arr, boxToWithAlive, accTy, elTy, accTyStr, initCode, body, accParam, elParam, borrowStrEl, borrowAdtTy, borrowScalarSliceMethod, borrowRecordEl, cleanedReuse, stepReuseContext, loopBound, loopAlive, bindAcc, mkStepBody, boxedBindEl, intBindEl, numBindEl } = fc
  in
    if isRight || borrowStrEl || isJust borrowAdtTy || borrowRecordEl || isJust borrowScalarSliceMethod then Nothing
    else
      let matchRangeProd e = case stripCodegenWrappers e of
            NeutralExpr (UncurriedApp pFn pArgs)
              | directCallName currentMod pFn == Just "Data_Array_rangeImpl", [ lo, hi ] <- pArgs ->
                  Just { lo, hi, bidir: true }
            NeutralExpr (App pFn pArgs)
              | directCallName currentMod pFn == Just "Data_Array_range", [ lo, hi ] <- NonEmptyArray.toArray pArgs ->
                  Just { lo, hi, bidir: true }
            NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
              Just (EnumFromToIntArray lo hi) -> Just { lo, hi, bidir: false }
              _ -> Nothing
            NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
              Just (EnumFromToIntArray lo hi) -> Just { lo, hi, bidir: false }
              _ -> Nothing
            _ -> Nothing
          matchFilterProd e = case stripCodegenWrappers e of
            NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
              Just (FilterArray fp) -> Just fp
              _ -> Nothing
            NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
              Just (FilterArray fp) -> Just fp
              _ -> Nothing
            _ -> Nothing
          matchMapProd e = case stripCodegenWrappers e of
            NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
              Just (MapArray mp) -> Just mp
              _ -> Nothing
            NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
              Just (MapArray mp) -> Just mp
              _ -> Nothing
            _ -> Nothing
          emitRangeLoop { lo, hi, bidir } mbPred =
            if unwrapType elTy /= Int && unwrapType elTy /= Any then Nothing
            else
              let predAliveBase = Set.union alive (freeVariables fExpr)
                  extraPredFvs = fromMaybe Set.empty (map (\p -> Set.delete p.param (freeVariables p.body)) mbPred)
                  loCode = boxToWithAlive Int bound (Set.unions [ predAliveBase, extraPredFvs, freeVariables hi ]) lo
                  hiCode = boxToWithAlive Int bound (Set.union predAliveBase extraPredFvs) hi
                  elBind64 = if elParam /= "_" then
                    if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __rf_i;\n"
                    else "            let mut " <> elParam <> " = crate::mk_int(__rf_i);\n"
                    else ""
                  predCond64 = case mbPred of
                    Nothing -> ""
                    Just p ->
                      let pBound = if p.param /= "_" then Map.insert p.param p.ty bound else bound
                          pAlive = Set.delete p.param (Set.union predAliveBase extraPredFvs)
                          pBind = if p.param /= "_" then
                            if unwrapType p.ty == Int then "let mut " <> p.param <> ": i64 = __rf_i; "
                            else "let mut " <> p.param <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p.ty Any "crate::mk_int(__rf_i)" <> "; "
                            else ""
                          pRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse Nothing aritiesMap globalClassFields pBound pAlive false p.body
                          pTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound p.body
                      in "{ " <> pBind <> boxUnbox renames valueEnums globalClassFields currentMod Boolean pTy pRaw <> " }"
                  step64 =
                    if predCond64 == "" then
                      bindAcc <> elBind64 <> "            __fl_acc = " <> (mkStepBody unit) <> ";\n"
                    else
                      "            if " <> predCond64 <> " {\n" <> bindAcc <> elBind64 <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }\n"
                  loop64 =
                    "    if __rf_lo <= __rf_hi {\n" <>
                    "        for __rf_i in __rf_lo..=__rf_hi {\n" <> step64 <> "        }\n" <>
                    (if bidir then
                      "    } else {\n        for __rf_i in (__rf_hi..=__rf_lo).rev() {\n" <> step64 <> "        }\n    }\n"
                    else "    }\n")
                  canI32 =
                    unwrapType accTy == Int && unwrapType elTy == Int && accParam /= "_"
                      && not (bodyTooLargeOrNestedForInt32 body) && bodyUsesInt32Ops currentMod body
                      && let shadowed = boundNames body
                             unsafe = unsafeInt32Vars currentMod "" body
                             safeVar v = v /= "_" && not (Set.member v shadowed) && not (Set.member v unsafe)
                             s0 = Set.singleton accParam
                             s1 = if safeVar elParam then Set.insert elParam s0 else s0
                         in safeVar accParam && isNativeInt32Expr s1 body
                            && case mbPred of
                                 Nothing -> true
                                 Just p ->
                                   (unwrapType p.ty == Int || unwrapType p.ty == Any) && not (bodyTooLargeOrNestedForInt32 p.body)
                                     && let pSh = boundNames p.body
                                            pUn = unsafeInt32Vars currentMod "" p.body
                                        in p.param == "_" || (not (Set.member p.param pSh) && not (Set.member p.param pUn))
                  loopBody =
                    if not canI32 then loop64
                    else
                      let shadowed = boundNames body
                          unsafe = unsafeInt32Vars currentMod "" body
                          elIsI32 = elParam /= "_" && not (Set.member elParam shadowed) && not (Set.member elParam unsafe)
                          i32Vars = if elIsI32 then Set.fromFoldable [ accParam, elParam ] else Set.singleton accParam
                          i32Ctx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32Vars }
                          stepI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity stepReuseContext i32Ctx aritiesMap globalClassFields loopBound loopAlive body
                          bindAccI32 = "            let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
                          bindElI32 = if elParam /= "_" then
                            if elIsI32 then "            let mut " <> elParam <> ": i32 = __rf_i;\n"
                            else "            let mut " <> elParam <> ": i64 = __rf_i as i64;\n"
                            else ""
                          predCondI32 = case mbPred of
                            Nothing -> ""
                            Just p ->
                              let pSh = boundNames p.body
                                  pUn = unsafeInt32Vars currentMod "" p.body
                                  pIsI32 = p.param /= "_" && not (Set.member p.param pSh) && not (Set.member p.param pUn)
                                  pVars = if pIsI32 then Set.singleton p.param else Set.empty
                                  pCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: pVars }
                                  pBound = if p.param /= "_" then Map.insert p.param Int bound else bound
                                  pAlive = Set.delete p.param (Set.union predAliveBase extraPredFvs)
                                  pBind = if p.param /= "_" then
                                    if pIsI32 then "let mut " <> p.param <> ": i32 = __rf_i; "
                                    else "let mut " <> p.param <> ": i64 = __rf_i as i64; "
                                    else ""
                                  pRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse pCtx aritiesMap globalClassFields pBound pAlive false p.body
                                  pRetTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound p.body
                              in "{ " <> pBind <> boxUnbox renames valueEnums globalClassFields currentMod Boolean pRetTy pRaw <> " }"
                          matchStridePred p =
                            let isParam e = localVarName e == Just p.param
                                matchBitEq lhs rhs = case stripCodegenWrappers lhs, stripCodegenWrappers rhs of
                                  NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)), NeutralExpr (Lit (LitInt r)) ->
                                    case isParam a, stripCodegenWrappers b, isParam b, stripCodegenWrappers a of
                                      true, NeutralExpr (Lit (LitInt mask)), _, _ | mask >= 1 && (mask .&. (mask + 1)) == 0 && r >= 0 && r <= mask ->
                                        Just { stride: mask + 1, rem: r, isPow2: true }
                                      _, _, true, NeutralExpr (Lit (LitInt mask)) | mask >= 1 && (mask .&. (mask + 1)) == 0 && r >= 0 && r <= mask ->
                                        Just { stride: mask + 1, rem: r, isPow2: true }
                                      _, _, _, _ -> Nothing
                                  NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b)), NeutralExpr (Lit (LitInt r))
                                    | isParam a
                                    , NeutralExpr (Lit (LitInt m)) <- stripCodegenWrappers b
                                    , m >= 2 && m <= 256 && r >= 0 && r < m ->
                                        Just { stride: m, rem: r, isPow2: (m .&. (m - 1)) == 0 }
                                  NeutralExpr (App mFn mArgs), NeutralExpr (Lit (LitInt r))
                                    | directCallName currentMod mFn == Just "Data_EuclideanRing_intMod"
                                    , [ a, b ] <- NonEmptyArray.toArray mArgs
                                    , isParam a
                                    , NeutralExpr (Lit (LitInt m)) <- stripCodegenWrappers b
                                    , m >= 2 && m <= 256 && r >= 0 && r < m ->
                                        Just { stride: m, rem: r, isPow2: (m .&. (m - 1)) == 0 }
                                  _, _ -> Nothing
                                go e = case stripCodegenWrappers e of
                                  NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b)) ->
                                    case matchBitEq a b of
                                      Just x -> Just x
                                      Nothing -> matchBitEq b a
                                  NeutralExpr (PrimOp (Op2 (OpIntOrd OpNotEq) a b)) ->
                                    case matchBitEq a b of
                                      Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                                      _ -> case matchBitEq b a of
                                        Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                                        _ -> Nothing
                                  NeutralExpr (PrimOp (Op1 OpBooleanNot inner)) ->
                                    case go inner of
                                      Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                                      _ -> Nothing
                                  _ -> Nothing
                            in if p.param == "_" then Nothing else go p.body
                          mbStride = mbPred >>= matchStridePred
                          step32Uncond = bindAccI32 <> bindElI32 <> "            __fl_acc_i32 = " <> stepI32 <> ";\n"
                          step32 =
                            if predCondI32 == "" then
                              step32Uncond
                            else
                              "            if " <> predCondI32 <> " {\n" <> bindAccI32 <> bindElI32 <> "                __fl_acc_i32 = " <> stepI32 <> ";\n            }\n"
                      in case mbStride of
                        Just st ->
                          let sLit = show st.stride <> "_i32"
                              rLit = show st.rem <> "_i32"
                              mLit = show (st.stride - 1) <> "_i32"
                              adjUp = if st.isPow2
                                then "(" <> rLit <> ".wrapping_sub(__rf_lo32)) & " <> mLit
                                else "(" <> rLit <> " - __rf_lo32.rem_euclid(" <> sLit <> ")).rem_euclid(" <> sLit <> ")"
                              adjDn = if st.isPow2
                                then "(__rf_lo32.wrapping_sub(" <> rLit <> ")) & " <> mLit
                                else "(__rf_lo32.rem_euclid(" <> sLit <> ") - " <> rLit <> ").rem_euclid(" <> sLit <> ")"
                          in "    if ((__fl_acc as i32) as i64) == __fl_acc && __rf_lo > (i32::MIN as i64 + " <> show st.stride <> ") && __rf_lo < (i32::MAX as i64 - " <> show st.stride <> ") && __rf_hi > (i32::MIN as i64 + " <> show st.stride <> ") && __rf_hi < (i32::MAX as i64 - " <> show st.stride <> ") {\n" <>
                             "        let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                             "        let __rf_lo32: i32 = __rf_lo as i32;\n" <>
                             "        let __rf_hi32: i32 = __rf_hi as i32;\n" <>
                             "        if __rf_lo32 <= __rf_hi32 {\n" <>
                             "            let mut __rf_i: i32 = __rf_lo32 + (" <> adjUp <> ");\n" <>
                             "            while __rf_i <= __rf_hi32 {\n" <> step32Uncond <> "                __rf_i += " <> sLit <> ";\n            }\n" <>
                             (if bidir then
                               "        } else {\n" <>
                               "            let mut __rf_i: i32 = __rf_lo32 - (" <> adjDn <> ");\n" <>
                               "            while __rf_i >= __rf_hi32 {\n" <> step32Uncond <> "                __rf_i -= " <> sLit <> ";\n            }\n" <>
                               "        }\n"
                             else "        }\n") <>
                             "        __fl_acc = __fl_acc_i32 as i64;\n" <>
                             "    } else {\n" <> loop64 <> "    }\n"
                        Nothing ->
                          "    if ((__fl_acc as i32) as i64) == __fl_acc && ((__rf_lo as i32) as i64) == __rf_lo && ((__rf_hi as i32) as i64) == __rf_hi && __rf_hi < (i32::MAX as i64) && __rf_lo < (i32::MAX as i64) {\n" <>
                          "        let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                          "        let __rf_lo32: i32 = __rf_lo as i32;\n" <>
                          "        let __rf_hi32: i32 = __rf_hi as i32;\n" <>
                          "        if __rf_lo32 <= __rf_hi32 {\n" <>
                          "            for __rf_i in __rf_lo32..(__rf_hi32 + 1) {\n" <> step32 <> "            }\n" <>
                          (if bidir then
                            "        } else {\n            for __rf_i in (__rf_hi32..(__rf_lo32 + 1)).rev() {\n" <> step32 <> "            }\n        }\n"
                          else "        }\n") <>
                          "        __fl_acc = __fl_acc_i32 as i64;\n" <>
                          "    } else {\n" <> loop64 <> "    }\n"
              in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __rf_lo: i64 = " <> loCode <> ";\n    let __rf_hi: i64 = " <> hiCode <> ";\n" <> loopBody <> "    __fl_acc\n}")
      in case matchRangeProd arr of
        Just rg -> emitRangeLoop rg Nothing
        Nothing -> case matchFilterProd arr of
          Just fp -> case extractDirectAbsParams 1 fp.pred of
            Just (Tuple pParams pBody) ->
              let pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fp.pred)
                  pParam = fromMaybe "_" (Array.index pParams 0)
                  pTy = fromMaybe elTy (Array.index pArgTys 0)
              in case matchRangeProd fp.arr of
                Just rg -> emitRangeLoop rg (Just { param: pParam, ty: pTy, body: pBody })
                Nothing ->
                  let predAliveBase = Set.union alive (freeVariables fExpr)
                      extraPredFvs = Set.delete pParam (freeVariables pBody)
                      innerArrCode = boxToWithAlive Any bound (Set.union predAliveBase extraPredFvs) fp.arr
                      pBound = if pParam /= "_" then Map.insert pParam pTy bound else bound
                      pAlive = Set.delete pParam (Set.union predAliveBase extraPredFvs)
                      pRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse Nothing aritiesMap globalClassFields pBound pAlive false pBody
                      pRetTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
                      pCondExpr = boxUnbox renames valueEnums globalClassFields currentMod Boolean pRetTy pRaw
                      pBindInt = if pParam /= "_" then
                        if unwrapType pTy == Int then "let mut " <> pParam <> ": i64 = __fl_el; "
                        else "let mut " <> pParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "crate::mk_int(__fl_el)" <> "; "
                        else ""
                      pBindNum = if pParam /= "_" then
                        if unwrapType pTy == Number then "let mut " <> pParam <> ": f64 = __fl_el; "
                        else "let mut " <> pParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "crate::mk_number(__fl_el)" <> "; "
                        else ""
                      pBindBoxed = if pParam /= "_" then
                        "let mut " <> pParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "__fl_el.clone()" <> "; "
                        else ""
                  in Just $
                    if unwrapType elTy == Int then
                      "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                      "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                      "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                      "            for &__fl_el32 in __fl_ints.iter() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                      "                if { " <> pBindInt <> pCondExpr <> " } {\n" <> bindAcc <> intBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n" <>
                      "        purust_core::IntItems::Ints(__fl_ints) => {\n" <>
                      "            for &__fl_el in __fl_ints.iter() {\n" <>
                      "                if { " <> pBindInt <> pCondExpr <> " } {\n" <> bindAcc <> intBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n" <>
                      "        _ => {\n" <>
                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                      "                if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n    }\n    __fl_acc\n}"
                    else if unwrapType elTy == Number then
                      "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                      "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                      "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <>
                      "            for &__fl_el in __fl_nums.iter() {\n" <>
                      "                if { " <> pBindNum <> pCondExpr <> " } {\n" <> bindAcc <> numBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n" <>
                      "        _ => {\n" <>
                      "            for __fl_el in __fl_arr.array_iter() {\n" <>
                      "                if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "                    __fl_acc = " <> (mkStepBody unit) <> ";\n                }\n            }\n        }\n    }\n    __fl_acc\n}"
                    else
                      "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                      "    for __fl_el in __fl_arr.array_iter() {\n" <>
                      "        if { " <> pBindBoxed <> pCondExpr <> " } {\n" <> bindAcc <> boxedBindEl <> "            __fl_acc = " <> (mkStepBody unit) <> ";\n        }\n    }\n    __fl_acc\n}"
            Nothing -> Nothing
          Nothing -> case matchMapProd arr of
            Just mp ->
              let mExtracted =
                    if mp.withIndex then
                      map (\(Tuple ps b) -> { idxParam: fromMaybe "_" (Array.index ps 0), valParam: fromMaybe "_" (Array.index ps 1), body: b, argIdx: 1 }) (extractDirectAbsParams 2 mp.fn)
                    else
                      map (\(Tuple ps b) -> { idxParam: "_", valParam: fromMaybe "_" (Array.index ps 0), body: b, argIdx: 0 }) (extractDirectAbsParams 1 mp.fn)
              in case mExtracted of
                Just { idxParam: mIdxParam, valParam: mParam, body: mBody, argIdx } ->
                  let mArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound mp.fn)
                      mInTy = fromMaybe Any (Array.index mArgTys argIdx)
                      mBound0 = if mIdxParam /= "_" then Map.insert mIdxParam Int bound else bound
                      mBound = if mParam /= "_" then Map.insert mParam mInTy mBound0 else mBound0
                      mFvs = Set.delete mIdxParam (Set.delete mParam (freeVariables mBody))
                      mAlive = Set.union alive (Set.union (freeVariables fExpr) mFvs)
                      mRaw = emitExpr renames valueEnums currentMod allZeroArity cleanedReuse Nothing aritiesMap globalClassFields mBound mAlive false mBody
                      mRetTy = inferTypeExpr currentMod aritiesMap globalClassFields mBound mBody
                      mValExpr = boxUnbox renames valueEnums globalClassFields currentMod elTy mRetTy mRaw
                      innerArrCode = boxToWithAlive Any bound (Set.union alive (Set.union (freeVariables fExpr) mFvs)) mp.arr
                      mBindIdx = if mIdxParam /= "_" then "let mut " <> mIdxParam <> ": i64 = __fl_idx as i64; " else ""
                      elBindFromMap mBindIn =
                        if elParam /= "_" then
                          "            let mut " <> elParam <> " = { " <> mBindIdx <> mBindIn <> mValExpr <> " };\n"
                        else
                          "            drop({ " <> mBindIdx <> mBindIn <> mValExpr <> " });\n"
                  in case matchRangeProd mp.arr of
                    Just rg | not mp.withIndex && (unwrapType mInTy == Int || unwrapType mInTy == Any) ->
                      let loCode = boxToWithAlive Int bound (Set.unions [ alive, freeVariables fExpr, mFvs, freeVariables rg.hi ]) rg.lo
                          hiCode = boxToWithAlive Int bound (Set.unions [ alive, freeVariables fExpr, mFvs ]) rg.hi
                          mBindRg = if mParam /= "_" then
                            if unwrapType mInTy == Int then "let mut " <> mParam <> ": i64 = __rf_i; "
                            else "let mut " <> mParam <> " = crate::mk_int(__rf_i); "
                            else ""
                          stepM = elBindFromMap mBindRg <> bindAcc <> "            __fl_acc = " <> (mkStepBody unit) <> ";\n"
                      in Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __rf_lo: i64 = " <> loCode <> ";\n    let __rf_hi: i64 = " <> hiCode <> ";\n" <>
                               "    if __rf_lo <= __rf_hi {\n        for __rf_i in __rf_lo..=__rf_hi {\n" <> stepM <> "        }\n" <>
                               (if rg.bidir then "    } else {\n        for __rf_i in (__rf_hi..=__rf_lo).rev() {\n" <> stepM <> "        }\n    }\n" else "    }\n") <>
                               "    __fl_acc\n}")
                    _ ->
                      let mBindInt = if mParam /= "_" then
                            if unwrapType mInTy == Int then "let mut " <> mParam <> ": i64 = __fl_el; "
                            else "let mut " <> mParam <> " = crate::mk_int(__fl_el); "
                            else ""
                          mBindNum = if mParam /= "_" then
                            if unwrapType mInTy == Number then "let mut " <> mParam <> ": f64 = __fl_el; "
                            else "let mut " <> mParam <> " = crate::mk_number(__fl_el); "
                            else ""
                          mBindBoxed = if mParam /= "_" then
                            "let mut " <> mParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod mInTy Any "__fl_el" <> "; "
                            else ""
                          intFor = if mp.withIndex then "for (__fl_idx, &__fl_el) in __fl_ints.iter().enumerate()" else "for &__fl_el in __fl_ints.iter()"
                          numFor = if mp.withIndex then "for (__fl_idx, &__fl_el) in __fl_nums.iter().enumerate()" else "for &__fl_el in __fl_nums.iter()"
                          boxFor = if mp.withIndex then "for (__fl_idx, __fl_el) in __fl_arr.array_iter().enumerate()" else "for __fl_el in __fl_arr.array_iter()"
                      in if unwrapType mInTy == Int then
                           Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                                 "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                 "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                                 "            " <> (if mp.withIndex then "for (__fl_idx, &__fl_el32) in __fl_ints.iter().enumerate()" else "for &__fl_el32 in __fl_ints.iter()") <> " {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <> elBindFromMap mBindInt <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }\n        }\n" <>
                                 "        purust_core::IntItems::Ints(__fl_ints) => {\n" <>
                                 "            " <> intFor <> " {\n" <> elBindFromMap mBindInt <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }\n        }\n" <>
                                 "        _ => {\n" <>
                                 "            " <> boxFor <> " {\n" <> elBindFromMap mBindBoxed <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }\n        }\n    }\n    __fl_acc\n}")
                         else if unwrapType mInTy == Number then
                           Just ("{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> innerArrCode <> ";\n" <>
                                 "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                                 "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <>
                                 "            " <> numFor <> " {\n" <> elBindFromMap mBindNum <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }\n        }\n" <>
                                 "        _ => {\n" <>
                                 "            " <> boxFor <> " {\n" <> elBindFromMap mBindBoxed <> bindAcc <> "                __fl_acc = " <> (mkStepBody unit) <> ";\n            }\n        }\n    }\n    __fl_acc\n}")
                         else Nothing
                Nothing -> Nothing
            Nothing -> Nothing
