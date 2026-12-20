-- | Phase 9.3: 3-tier `Data.Array.scanl` emission:
-- | 1c sequential unboxed -> 14c CPU 2-pass (`par_scanl_i32_slice`) -> Blelloch GPU (`try_scanl_i32_resident`)
-- | for associative 32-bit Int monoids (`+`, `^`, `&`, `|`, `min`, `max`), preserving exact
-- | `Data.Traversable.scanl` semantics (`[] -> []`, `[a, b] -> [f init a, f (f init a) b]`).
module Purust.CodeGen.Array.EmitScanl
  ( emitScanlArray
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.CodeGen.Array.AutoGpu (rustRawWgsl, toWgslFoldOp)
import Purust.CodeGen.Array.AutoPar (FoldAssocOp(..), foldAssocCombineRust, matchAssocIntFold)
import Purust.CodeGen.Array.ExplainRouting (explainScanlSite)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purwgsl.Kernel as Kernel

scanOpKey :: FoldAssocOp -> String
scanOpKey = case _ of
  FoldAddI32 -> "add"
  FoldBitAndI32 -> "and"
  FoldBitOrI32 -> "or"
  FoldBitXorI32 -> "xor"
  FoldMinI32 -> "min"
  FoldMaxI32 -> "max"
  FoldMulI32 -> "mul"

emitScanlArray
  :: EmitExprFn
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
  -> ExprType
  -> { fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
  -> String
emitScanlArray emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy { fn: fExpr, init, arr } =
  let
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in case extractDirectAbsParams 2 fExpr of
    Just (Tuple params body) ->
      let
        argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accParam = fromMaybe "_" (Array.index params 0)
        elParam = fromMaybe "_" (Array.index params 1)
        accTy0 = fromMaybe Any (Array.index argTys 0)
        elTy0 = fromMaybe Any (Array.index argTys 1)
        initInferred = inferTypeExpr currentMod aritiesMap globalClassFields bound init
        accTy = if unwrapType accTy0 == Any then initInferred else accTy0
        elTy = case unwrapType elTy0 of
          Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
            Array inner -> inner
            _ -> elTy0
          _ -> elTy0
        b0 = if accParam /= "_" then Map.insert accParam accTy bound else bound
        loopBound = if elParam /= "_" then Map.insert elParam elTy b0 else b0
        outerFree = Set.delete elParam (Set.delete accParam (freeVariables body))
        loopAlive = Set.delete elParam (Set.delete accParam (Set.union alive outerFree))
        initCode = boxToWithAlive accTy bound (Set.union alive (Set.union (freeVariables arr) outerFree)) init
        arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
        bodyReuse = shadowReuseVars [ accParam, elParam ] baseCtx
        bodyRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields loopBound loopAlive false body
        bodyCode = boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) bodyRaw
        accIsInt = unwrapType accTy == Int
        accIsNum = unwrapType accTy == Number
        elIsInt = unwrapType elTy == Int || unwrapType elTy == Any
        elIsNum = unwrapType elTy == Number || unwrapType elTy == Any
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod false accTy
        outDecl = if accIsInt then "std::vec::Vec<i32>" else if accIsNum then "std::vec::Vec<f64>" else "std::vec::Vec<crate::UnknownType>"
        outWrap = if accIsInt then "crate::mk_int32_array(__sc_out)" else if accIsNum then "crate::mk_number_array(__sc_out)" else "crate::mk_array(__sc_out)"
        pushAcc = if accIsInt then "__sc_out.push(__sc_acc as i32);" else if accIsNum then "__sc_out.push(__sc_acc);" else "__sc_out.push(" <> boxUnbox renames valueEnums globalClassFields currentMod Any accTy "__sc_acc.clone()" <> ");"
        bindAcc = if accParam /= "_" then "                let mut " <> accParam <> ": " <> accTyStr <> " = __sc_acc;\n" else ""
        bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "                let mut " <> elParam <> ": i64 = __sc_el;\n" else "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__sc_el)" <> ";\n" else ""
        bindElNum = if elParam /= "_" then if unwrapType elTy == Number then "                let mut " <> elParam <> ": f64 = __sc_el;\n" else "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__sc_el)" <> ";\n" else ""
        bindElBox = if elParam /= "_" then "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__sc_el" <> ";\n" else ""
        stepBlock = bindAcc <> "                __sc_acc = " <> bodyCode <> ";\n                " <> pushAcc <> "\n"
        seqI32 =
          "            let mut __sc_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__sc_ints.len());\n"
            <> "            let mut __sc_acc: " <> accTyStr <> " = __sc_init;\n"
            <> "            for &__sc_el32 in __sc_ints.iter() {\n"
            <> "                let __sc_el: i64 = __sc_el32 as i64;\n" <> bindElInt <> stepBlock
            <> "            }\n            " <> outWrap
        seqI64 =
          "            let mut __sc_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__sc_ints.len());\n"
            <> "            let mut __sc_acc: " <> accTyStr <> " = __sc_init;\n"
            <> "            for &__sc_el in __sc_ints.iter() {\n" <> bindElInt <> stepBlock
            <> "            }\n            " <> outWrap
        seqNum =
          "            let mut __sc_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__sc_nums.len());\n"
            <> "            let mut __sc_acc: " <> accTyStr <> " = __sc_init;\n"
            <> "            for &__sc_el in __sc_nums.iter() {\n" <> bindElNum <> stepBlock
            <> "            }\n            " <> outWrap
        seqGen =
          "            let mut __sc_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__sc_arr.array_len());\n"
            <> "            let mut __sc_acc: " <> accTyStr <> " = __sc_init;\n"
            <> "            for __sc_el in __sc_arr.array_iter() {\n" <> bindElBox <> stepBlock
            <> "            }\n            " <> outWrap
        assocMb =
          if accIsInt && elIsInt && accParam /= "_" && elParam /= "_" && accParam /= elParam
             && baseCtx.autoPar && not (isJust baseCtx.activeArena) && not (isJust baseCtx.activeScopedEnv) then
            case matchAssocIntFold currentMod accParam body of
              Just m | m.op /= FoldMulI32 && localVarName m.elemExpr == Just elParam -> Just m.op
              _ -> Nothing
          else Nothing
        gpuScanMb = case assocMb, baseCtx.gpuCtx of
          Just op, Just _ -> case Kernel.tryCompileScanKernel Kernel.defaultKernelOptions { assocOp: toWgslFoldOp op } of
            Right art -> Just { op, art, key: scanOpKey op }
            Left _ -> Nothing
          _, _ -> Nothing
        armI32 = case assocMb of
          Just op ->
            let comb = foldAssocCombineRust op
            in "            if __sc_ints.len() >= 262144usize && ((__sc_init as i32) as i64) == __sc_init {\n"
                 <> "                crate::mk_int32_array(purust_core::purust_par::par_scanl_i32_slice(__sc_ints, __sc_init as i32, 32768usize, " <> comb <> "))\n"
                 <> "            } else {\n" <> seqI32 <> "\n            }"
          Nothing -> seqI32
        cpuMatch =
          "    match purust_core::IntItemsRef::from(&__sc_arr) {\n"
            <> (if elIsInt then
                  "        purust_core::IntItemsRef::Ints32(__sc_ints) => {\n" <> armI32 <> "\n        }\n"
                  <> "        purust_core::IntItemsRef::Ints(__sc_ints) => {\n" <> seqI64 <> "\n        }\n"
                else "")
            <> (if elIsNum then
                  "        purust_core::IntItemsRef::Numbers(__sc_nums) => {\n" <> seqNum <> "\n        }\n"
                else "")
            <> "        _ => {\n" <> seqGen <> "\n        }\n    }"
        bodyWithGpu = case gpuScanMb of
          Nothing -> cpuMatch
          Just g ->
            let comb = foldAssocCombineRust g.op
            in "    let __sc_n = __sc_arr.array_len();\n"
                 <> "    let __gpu_sc: std::option::Option<crate::UnknownType> = if (__sc_n >= purust_gpu::effective_gpu_min_len(2000000usize, true) || (__sc_n >= 1024usize && purust_gpu::is_gpu_resident_i32(&__sc_arr))) && ((__sc_init as i32) as i64) == __sc_init {\n"
                 <> "        const __SCAN_P1: &str = " <> rustRawWgsl g.art.blockScanWgsl <> ";\n"
                 <> "        const __SCAN_P2: &str = " <> rustRawWgsl g.art.applyPrefixWgsl <> ";\n"
                 <> "        purust_gpu::try_scanl_i32_resident(" <> show ("__scan_p1_" <> g.key) <> ", __SCAN_P1, " <> show ("__scan_p2_" <> g.key) <> ", __SCAN_P2, " <> show g.art.workgroupSize <> "u32, __sc_init as i32, &__sc_arr, " <> comb <> ")\n"
                 <> "    } else { std::option::Option::None };\n"
                 <> "    if let std::option::Option::Some(__gpu_v) = __gpu_sc { __gpu_v } else {\n"
                 <> cpuMatch <> "\n    }"
        code =
          "{\n    let __sc_init: " <> accTyStr <> " = " <> initCode <> ";\n"
            <> "    let __sc_arr = " <> arrCode <> ";\n"
            <> bodyWithGpu <> "\n}"
        explained = explainScanlSite currentMod baseCtx accTy elTy (isJust assocMb) (isJust gpuScanMb) code
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any explained
    Nothing -> "unimplemented!()"
