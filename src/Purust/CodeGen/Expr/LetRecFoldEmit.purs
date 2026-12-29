-- | Specialized map-fold worker and direct entry call emission for local LetRec loops.
module Purust.CodeGen.Expr.LetRecFoldEmit
  ( emitFlatMapFoldWorker
  , emitAnyMapFoldWorker
  , emitLetRecDirectCall
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (boxedTyForUnboxed, inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, boxUnboxedRet, codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, localIdentOf, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unboxedVarRustIdent, unwrapType)
import Purust.CodeGen.Types (ActiveArenaSpec, ExprCtx, FlatMapKind(..), UnboxedRetKind(..), WorklistSlotKind(..), WorklistTupleParam)
import Purust.Opt.ArenaRegion.Emit (emitArenaValueArg)
import Purust.Opt.LoopVecOpt (matchTupleCtor, worklistSlotExprType, worklistSlotFromValue, worklistVecRustType)
import Purust.Utf16 (rustStrLiteral)

emitFlatMapFoldWorker
  :: ExprCtx
  -> Array (Tuple String ExprType)
  -> Array ExprType
  -> ExprType
  -> Array String
  -> Set.Set String
  -> String
  -> String
  -> { accIdx :: Int, mapIdx :: Int, accParam :: String, stepExpr :: NeutralExpr, flatKind :: FlatMapKind }
  -> String
emitFlatMapFoldWorker { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound } paramPairs refinedArgTypes refinedRetType capturedArgs loopBodyAlive fnName retTyStr fmSpec =
  let
    accTy = fromMaybe Any (Array.index refinedArgTypes fmSpec.accIdx)
    mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    fmFuncArgs = Array.mapWithIndex (\i (Tuple p ty) ->
      if i == fmSpec.mapIdx then case fmSpec.flatKind of
        FlatStrHashMap -> "__fm_hm: &std::collections::HashMap<" <> mapPfx <> "__PurustFlatStrKey, crate::UnknownType, purust_core::PurustFxBuildHasher>"
        FlatStrBorrowedHashMap -> "__fm_hm: &std::collections::HashMap<std::borrow::Cow<'_, str>, crate::UnknownType, purust_core::PurustFxBuildHasher>"
        FlatStrIntBorrowedHashMap -> "__fm_hm: &" <> mapPfx <> "__PurustLinearStringMap<i64>"
        FlatTupleHashMap -> "__fm_hm: &std::collections::HashMap<(i64, " <> mapPfx <> "__PurustFlatStrKey), crate::UnknownType, purust_core::PurustFxBuildHasher>"
        FlatTupleBorrowedIntHashMap -> "__fm_hm: &std::collections::HashMap<(i64, &str), i64, purust_core::PurustFxBuildHasher>"
        _ -> "__fm_slice: &[(crate::UnknownType, crate::UnknownType)]"
      else "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs
    fmAllArgs = String.joinWith ", " (capturedArgs <> fmFuncArgs)
    tuplePfx = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
    rewriteTupleKeyProj e@(NeutralExpr syn') = case syn' of
      Typed ty inner -> NeutralExpr (Typed ty (rewriteTupleKeyProj inner))
      Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (rewriteTupleKeyProj inner) t)
      Accessor base (GetCtorField _ _ _ (Ident "Tuple") _ fIdx) | localVarName base == Just "__fm_k" ->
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
        let lNm = localIdentOf lId lLvl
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
    hasLiveUse :: String -> NeutralExpr -> Boolean
    hasLiveUse target = goUse (Set.singleton target)
      where
      goUse aliases e =
        if Set.isEmpty (Set.intersection aliases (freeVariables e)) then false
        else case stripCodegenWrappers e of
          NeutralExpr (Let mbId lvl val body) ->
            let lNm = localIdentOf mbId lvl
            in case localVarName val of
                 Just vn | Set.member vn aliases -> goUse (Set.insert lNm aliases) body
                 _ -> goUse aliases val || goUse (Set.delete lNm aliases) body
          NeutralExpr (Local _ _) -> maybe false (\vn -> Set.member vn aliases) (localVarName e)
          _ -> Array.any (goUse aliases) (exprChildren e)
    kBorrowStr = usesK && not isFlatTupleKind && hasLiveUse "__fm_k" effStepExpr && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_k" effStepExpr
    vBorrowStr = usesV && not isFlatIntValKind && hasLiveUse "__fm_v" effStepExpr && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_v" effStepExpr
    checkIntOnlyUses targetNm = goInt
      where
      isIntOp2 op2 = case op2 of
        OpIntNum _ -> true
        OpIntBitAnd -> true
        OpIntBitOr -> true
        OpIntBitXor -> true
        OpIntBitShiftLeft -> true
        OpIntBitShiftRight -> true
        OpIntBitZeroFillShiftRight -> true
        _ -> false
      goInt e@(NeutralExpr syn') = case syn' of
        Typed ty inner ->
          if unwrapType ty == Int && localVarName inner == Just targetNm then true else goInt inner
        Syn.TypeApp inner _ -> goInt inner
        PrimOp (Op1 op1 a) ->
          if localVarName a == Just targetNm then
            case op1 of
              OpIntNegate -> true
              OpIntBitNot -> true
              _ -> false
          else goInt a
        PrimOp (Op2 op2 a b) ->
          (if isIntOp2 op2 && localVarName a == Just targetNm then true else goInt a)
            && (if isIntOp2 op2 && localVarName b == Just targetNm then true else goInt b)
        Local mbId lvl -> localIdentOf mbId lvl /= targetNm
        Let mbId lvl v b -> goInt v && (localIdentOf mbId lvl == targetNm || goInt b)
        Abs _ _ -> not (Set.member targetNm (freeVariables e))
        UncurriedAbs _ _ -> not (Set.member targetNm (freeVariables e))
        UncurriedEffectAbs _ _ -> not (Set.member targetNm (freeVariables e))
        LetRec _ _ _ -> not (Set.member targetNm (freeVariables e))
        _ -> Array.all goInt (exprChildren e)
    vIsIntOnly = usesV && not isFlatIntValKind && not vBorrowStr && checkIntOnlyUses "__fm_v" effStepExpr
    fmBound0 = Map.insert fmSpec.accParam accTy bound
    fmBound1 =
      if canScalarTupleK then Map.insert "__fm_k0" Int (Map.insert "__fm_k1" String fmBound0)
      else if usesK then Map.insert "__fm_k" (if kBorrowStr then String else Any) fmBound0
      else fmBound0
    fmBound2 = if usesV then Map.insert "__fm_v" (if isFlatIntValKind || vIsIntOnly then Int else if vBorrowStr then String else Any) fmBound1 else fmBound1
    fmReuse0 = boxCtx
      { borrowedStrVars =
          let s0 = if kBorrowStr then Set.insert "__fm_k" boxCtx.borrowedStrVars else boxCtx.borrowedStrVars
              s1 = if canScalarTupleK then Set.insert "__fm_k1" s0 else s0
          in if vBorrowStr then Set.insert "__fm_v" s1 else s1
      }
    fmStepAlive = Set.delete "__fm_k0" (Set.delete "__fm_k1" (Set.delete "__fm_k" (Set.delete "__fm_v" (Set.delete fmSpec.accParam (Set.union loopBodyAlive stepFvs)))))
    stepRaw = emitExpr renames valueEnums currentMod allZeroArity fmReuse0 Nothing aritiesMap globalClassFields fmBound2 fmStepAlive false effStepExpr
    stepFinal = boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields fmBound2 effStepExpr) stepRaw
    kBind = if not usesK then ""
            else if fmSpec.flatKind == FlatStrHashMap || fmSpec.flatKind == FlatStrBorrowedHashMap || fmSpec.flatKind == FlatStrIntBorrowedHashMap then
              if kBorrowStr then "let mut __fm_k: &str = __fm_k_ref;\n            "
              else "let mut __fm_k: crate::UnknownType = purust_core::Value::String(__fm_k_ref.to_owned());\n            "
            else if isFlatTupleKind then
              "let mut __fm_k: crate::UnknownType = purust_core::Value::box_shared(std::rc::Rc::new(" <> tuplePfx <> "::Tuple(crate::mk_int(__fm_k0), purust_core::Value::String(__fm_k1.to_owned()))));\n            "
            else if kBorrowStr then "let mut __fm_k: &str = __fm_k_ref.unwrap_string_ref();\n            "
            else "let mut __fm_k: crate::UnknownType = __fm_k_ref.clone();\n            "
    vBind = if not usesV then ""
            else if isFlatIntValKind then "let mut __fm_v: i64 = __fm_v_ref;\n            "
            else if vIsIntOnly then "let mut __fm_v: i64 = __fm_v_ref.unwrap_int();\n            "
            else if vBorrowStr then "let mut __fm_v: &str = __fm_v_ref.unwrap_string_ref();\n            "
            else "let mut __fm_v: crate::UnknownType = __fm_v_ref.clone();\n            "
    retFinal = boxUnbox renames valueEnums globalClassFields currentMod refinedRetType accTy fmSpec.accParam
    iterHeader = case fmSpec.flatKind of
      FlatStrHashMap -> "for (_, __fm_k_ref, __fm_v_ref) in " <> mapPfx <> "__purust_strhm_sorted_refs(__fm_hm).into_iter() {"
      FlatStrBorrowedHashMap -> "for (_, __fm_k_ref, __fm_v_ref) in " <> mapPfx <> "__purust_strref_hm_sorted_refs(__fm_hm).into_iter() {"
      FlatStrIntBorrowedHashMap ->
        if usesK then "for (__fm_k_owned, __fm_v_ref) in " <> mapPfx <> "__purust_strref_i64hm_sorted_refs(__fm_hm).into_iter() {\n            let __fm_k_ref: &str = __fm_k_owned.as_str();"
        else "for __fm_v_ref in " <> mapPfx <> "__purust_strref_i64hm_sorted_vals(__fm_hm).into_iter() {"
      FlatTupleHashMap -> "for (__fm_k0, _, __fm_k1, __fm_v_ref) in " <> mapPfx <> "__purust_tuplehm_sorted_refs(__fm_hm).into_iter() {"
      FlatTupleBorrowedIntHashMap -> "for (__fm_k0, _, __fm_k1, __fm_v_ref) in " <> mapPfx <> "__purust_tupleref_i64hm_sorted_refs(__fm_hm).into_iter() {"
      _ -> "for (__fm_k_ref, __fm_v_ref) in __fm_slice.iter() {"
    sortedLoopBody = iterHeader <> "\n            " <> kBind <> vBind <> fmSpec.accParam <> " = " <> stepFinal <> ";\n        }\n        " <> retFinal
    unorderedIterPrefix = case fmSpec.flatKind of
      FlatStrHashMap ->
        Just ("for (__fm_k_raw, __fm_v_ref) in __fm_hm.iter() {\n            "
          <> (if usesK then "let __fm_k_ref: &str = __fm_k_raw.as_str();\n            " else "let _ = __fm_k_raw;\n            ")
          <> (if usesV then "" else "let _ = __fm_v_ref;\n            "))
      FlatStrBorrowedHashMap ->
        Just ("for (__fm_k_raw, __fm_v_ref) in __fm_hm.iter() {\n            "
          <> (if usesK then "let __fm_k_ref: &str = __fm_k_raw.as_ref();\n            " else "let _ = __fm_k_raw;\n            ")
          <> (if usesV then "" else "let _ = __fm_v_ref;\n            "))
      FlatStrIntBorrowedHashMap ->
        if usesK then
          Just ("for (__fm_k_raw, __fm_v_ref) in " <> mapPfx <> "__purust_lsm_i64_iter(__fm_hm) {\n            let __fm_k_ref: &str = __fm_k_raw.as_str();\n            "
            <> (if usesV then "" else "let _ = __fm_v_ref;\n            "))
        else
          Just ("for &__fm_v_ref in __fm_hm.short_entries_slice().iter().map(|__e| &__e.1).chain(__fm_hm.long_map_ref().into_iter().flat_map(|__lm| __lm.values())) {\n            "
            <> (if usesV then "" else "let _ = __fm_v_ref;\n            "))
      FlatTupleHashMap ->
        Just ("for (&(__fm_k0, ref __fm_k1_raw), __fm_v_ref) in __fm_hm.iter() {\n            "
          <> (if usesK || Set.member "__fm_k1" stepFvs then "let __fm_k1: &str = __fm_k1_raw.as_str();\n            " else "let _ = __fm_k1_raw;\n            ")
          <> (if usesK || Set.member "__fm_k0" stepFvs then "" else "let _ = __fm_k0;\n            ")
          <> (if usesV then "" else "let _ = __fm_v_ref;\n            "))
      FlatTupleBorrowedIntHashMap ->
        Just ("for (&(__fm_k0, __fm_k1), &__fm_v_ref) in __fm_hm.iter() {\n            "
          <> (if usesK || Set.member "__fm_k0" stepFvs then "" else "let _ = __fm_k0;\n            ")
          <> (if usesK || Set.member "__fm_k1" stepFvs then "" else "let _ = __fm_k1;\n            ")
          <> (if usesV then "" else "let _ = __fm_v_ref;\n            "))
      _ -> Nothing
    isSafePureTerm = goSafe
      where
      isKnownTotalFn fn = case directCallName currentMod fn of
        Just "Data_String_CodeUnits_length" -> true
        Just "Data_String_CodePoints_length" -> true
        Just "Data_Array_length" -> true
        Just "Data_Enum_fromEnum" -> true
        Just "Data_Int_Bits_and" -> true
        Just "Data_Int_Bits_or" -> true
        Just "Data_Int_Bits_xor" -> true
        Just "Data_Int_Bits_shl" -> true
        Just "Data_Int_Bits_shr" -> true
        Just "Data_Int_Bits_zshr" -> true
        Just "Data_Int_Bits_complement" -> true
        _ -> false
      goSafe e@(NeutralExpr syn') =
        if Set.member fmSpec.accParam (freeVariables e) then false
        else case syn' of
          Typed _ inner -> goSafe inner
          Syn.TypeApp inner _ -> goSafe inner
          Lit _ -> true
          Local _ _ -> true
          Var _ -> true
          Accessor base _ -> goSafe base
          PrimOp (Op1 _ a) -> goSafe a
          PrimOp (Op2 _ a b) -> goSafe a && goSafe b
          App fn args -> isKnownTotalFn fn && Array.all goSafe (NonEmptyArray.toArray args)
          UncurriedApp fn args -> isKnownTotalFn fn && Array.all goSafe args
          Let lId lLvl lVal lBody -> localIdentOf lId lLvl /= fmSpec.accParam && goSafe lVal && goSafe lBody
          _ -> false
    opKindOf op2 = case op2 of
      OpIntNum OpAdd -> Just "add"
      OpIntBitXor -> Just "xor"
      OpIntBitOr -> Just "or"
      OpIntBitAnd -> Just "and"
      _ -> Nothing
    collectAssocTerms wantKind = goT
      where
      goT e =
        if localVarName e == Just fmSpec.accParam then Just []
        else case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 op2 a b)) | opKindOf op2 == Just wantKind ->
            if not (Set.member fmSpec.accParam (freeVariables b)) && isSafePureTerm b then
              map (\ts -> Array.snoc ts b) (goT a)
            else if not (Set.member fmSpec.accParam (freeVariables a)) && isSafePureTerm a then
              map (\ts -> Array.snoc ts a) (goT b)
            else Nothing
          _ -> Nothing
    emitTermInt t =
      let raw = emitExpr renames valueEnums currentMod allZeroArity fmReuse0 Nothing aritiesMap globalClassFields fmBound2 fmStepAlive false t
      in boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields fmBound2 t) raw
    unorderedBodyMb = case unorderedIterPrefix of
      Just uIter | unwrapType accTy == Int ->
        case stripCodegenWrappers effStepExpr of
          NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) inner modExpr))
            | NeutralExpr (Lit (LitInt modK)) <- stripCodegenWrappers modExpr
            , modK >= 1 && modK <= 1073741823 ->
                case collectAssocTerms "add" inner of
                  Just terms | not (Array.null terms) && Array.length terms <= 16 ->
                    let tDecls = String.joinWith "\n            " (Array.mapWithIndex (\ti t ->
                          "let __fm_t_" <> show ti <> ": i64 = ((" <> emitTermInt t <> ") as i32) as i64;"
                        ) terms)
                        negCheck = String.joinWith " || " (Array.mapWithIndex (\ti _ -> "__fm_t_" <> show ti <> " < 0") terms)
                        sumExpr = String.joinWith " + " (Array.mapWithIndex (\ti _ -> "__fm_t_" <> show ti) terms)
                        retFast = boxUnbox renames valueEnums globalClassFields currentMod refinedRetType accTy "(__fm_acc % __FM_MOD)"
                    in Just $
                      "const __FM_MOD: i64 = " <> show modK <> "_i64;\n        "
                      <> "const __FM_MAX_STEP: i64 = (i32::MAX as i64) - (__FM_MOD - 1);\n        "
                      <> "if " <> fmSpec.accParam <> " >= 0 && " <> fmSpec.accParam <> " < __FM_MOD {\n        "
                      <> "    let mut __fm_ok = true;\n        "
                      <> "    let mut __fm_acc: i64 = " <> fmSpec.accParam <> ";\n        "
                      <> "    " <> uIter <> kBind <> vBind <> tDecls <> "\n        "
                      <> "        if " <> negCheck <> " { __fm_ok = false; break; }\n        "
                      <> "        let __fm_step: i64 = " <> sumExpr <> ";\n        "
                      <> "        if __fm_step > __FM_MAX_STEP { __fm_ok = false; break; }\n        "
                      <> "        __fm_acc += __fm_step;\n        "
                      <> "        if __fm_acc >= (1_i64 << 50) { __fm_acc %= __FM_MOD; }\n        "
                      <> "    }\n        "
                      <> "    if __fm_ok { return " <> retFast <> "; }\n        "
                      <> "}\n        "
                      <> sortedLoopBody
                  _ -> Nothing
          NeutralExpr (PrimOp (Op2 op2 _ _))
            | Just opK <- opKindOf op2 ->
                case collectAssocTerms opK effStepExpr of
                  Just terms | not (Array.null terms) && Array.length terms <= 16 ->
                    let applyStep t = case opK of
                          "add" -> "__fm_acc = __fm_acc.wrapping_add((" <> emitTermInt t <> ") as i32);"
                          "xor" -> "__fm_acc ^= (" <> emitTermInt t <> ") as i32;"
                          "or" -> "__fm_acc |= (" <> emitTermInt t <> ") as i32;"
                          _ -> "__fm_acc &= (" <> emitTermInt t <> ") as i32;"
                        steps = String.joinWith "\n            " (map applyStep terms)
                    in Just $
                      "if !__fm_hm.is_empty() {\n        "
                      <> "    let mut __fm_acc: i32 = " <> fmSpec.accParam <> " as i32;\n        "
                      <> "    " <> uIter <> kBind <> vBind <> steps <> "\n        "
                      <> "    }\n        "
                      <> "    " <> fmSpec.accParam <> " = __fm_acc as i64;\n        "
                      <> "}\n        "
                      <> retFinal
                  _ -> Nothing
          _ -> Nothing
      _ -> Nothing
    finalFnBody = fromMaybe sortedLoopBody unorderedBodyMb
  in "fn " <> fnName <> "(" <> fmAllArgs <> ") -> " <> retTyStr <> " {\n        " <> finalFnBody <> "\n    }"

emitAnyMapFoldWorker
  :: ExprCtx
  -> Array String
  -> Array ExprType
  -> ExprType
  -> Set.Set String
  -> String
  -> String
  -> String
  -> String
  -> { accIdx :: Int, mapIdx :: Int, accParam :: String, stepExpr :: NeutralExpr }
  -> String
emitAnyMapFoldWorker { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound } dedupedParams refinedArgTypes refinedRetType loopBodyAlive fnName ltDecl allArgsCode retTyStr fmSpec =
  let
    accTy = fromMaybe Any (Array.index refinedArgTypes fmSpec.accIdx)
    mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    mapParamName = sanitizeIdent (fromMaybe "_" (Array.index dedupedParams fmSpec.mapIdx))
    stepFvs = freeVariables fmSpec.stepExpr
    usesK = Set.member "__fm_k" stepFvs
    usesV = Set.member "__fm_v" stepFvs
    hasLiveUse :: String -> NeutralExpr -> Boolean
    hasLiveUse target = goUse (Set.singleton target)
      where
      goUse aliases e =
        if Set.isEmpty (Set.intersection aliases (freeVariables e)) then false
        else case stripCodegenWrappers e of
          NeutralExpr (Let mbId lvl val body) ->
            let lNm = localIdentOf mbId lvl
            in case localVarName val of
                 Just vn | Set.member vn aliases -> goUse (Set.insert lNm aliases) body
                 _ -> goUse aliases val || goUse (Set.delete lNm aliases) body
          NeutralExpr (Local _ _) -> maybe false (\vn -> Set.member vn aliases) (localVarName e)
          _ -> Array.any (goUse aliases) (exprChildren e)
    kBorrowStr = usesK && hasLiveUse "__fm_k" fmSpec.stepExpr && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_k" fmSpec.stepExpr
    vBorrowStr = usesV && hasLiveUse "__fm_v" fmSpec.stepExpr && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_v" fmSpec.stepExpr
    checkIntOnlyUses targetNm = goInt
      where
      isIntOp2 = case _ of
        OpIntNum _ -> true
        OpIntOrd _ -> true
        OpIntBitAnd -> true
        OpIntBitOr -> true
        OpIntBitXor -> true
        OpIntBitShiftLeft -> true
        OpIntBitShiftRight -> true
        OpIntBitZeroFillShiftRight -> true
        _ -> false
      isIntFn fn = case directCallName currentMod fn of
        Just "Data_EuclideanRing_intDiv" -> true
        Just "Data_EuclideanRing_intMod" -> true
        Just "Data_Int_Bits_and" -> true
        Just "Data_Int_Bits_or" -> true
        Just "Data_Int_Bits_xor" -> true
        Just "Data_Int_Bits_shl" -> true
        Just "Data_Int_Bits_shr" -> true
        Just "Data_Int_Bits_zshr" -> true
        Just "Data_Int_Bits_complement" -> true
        Just "Data_Semiring_intAdd" -> true
        Just "Data_Semiring_intMul" -> true
        Just "Data_Ring_intSub" -> true
        _ -> false
      goInt e@(NeutralExpr syn') = case syn' of
        Typed ty inner ->
          if localVarName inner == Just targetNm then unwrapType ty == Int
          else goInt inner
        Syn.TypeApp inner _ -> goInt inner
        Local _ _ -> localVarName e /= Just targetNm
        PrimOp (Op1 OpIntNegate a) -> localVarName a == Just targetNm || goInt a
        PrimOp (Op2 op2 a b) | isIntOp2 op2 ->
          (localVarName a == Just targetNm || goInt a) && (localVarName b == Just targetNm || goInt b)
        App fn args | isIntFn fn ->
          Array.all (\a -> localVarName a == Just targetNm || goInt a) (NonEmptyArray.toArray args)
        UncurriedApp fn args | isIntFn fn ->
          Array.all (\a -> localVarName a == Just targetNm || goInt a) args
        Abs _ _ -> not (Set.member targetNm (freeVariables e))
        UncurriedAbs _ _ -> not (Set.member targetNm (freeVariables e))
        LetRec _ _ _ -> not (Set.member targetNm (freeVariables e))
        _ -> Array.all goInt (exprChildren e)
    vIsIntOnly = usesV && not usesK && not vBorrowStr && checkIntOnlyUses "__fm_v" fmSpec.stepExpr
    fmBound0 = Map.insert fmSpec.accParam accTy bound
    fmBound1 = if usesK then Map.insert "__fm_k" (if kBorrowStr then String else Any) fmBound0 else fmBound0
    fmBound2 = if usesV then Map.insert "__fm_v" (if vIsIntOnly then Int else if vBorrowStr then String else Any) fmBound1 else fmBound1
    fmReuse0 = boxCtx
      { borrowedStrVars =
          let s0 = if kBorrowStr then Set.insert "__fm_k" boxCtx.borrowedStrVars else boxCtx.borrowedStrVars
          in if vBorrowStr then Set.insert "__fm_v" s0 else s0
      }
    fmStepAlive = Set.delete "__fm_k" (Set.delete "__fm_v" (Set.delete fmSpec.accParam (Set.union loopBodyAlive stepFvs)))
    stepRaw = emitExpr renames valueEnums currentMod allZeroArity fmReuse0 Nothing aritiesMap globalClassFields fmBound2 fmStepAlive false fmSpec.stepExpr
    stepFinal = boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields fmBound2 fmSpec.stepExpr) stepRaw
    kBind = if not usesK || not (String.contains (Pattern "__fm_k") stepFinal) then "" else if kBorrowStr then "let mut __fm_k: &str = __fm_k_ref.unwrap_string_ref(); " else "let mut __fm_k: crate::UnknownType = __fm_k_ref.clone(); "
    vBind = if not usesV || not (String.contains (Pattern "__fm_v") stepFinal) then "" else if vBorrowStr then "let mut __fm_v: &str = __fm_v_ref.unwrap_string_ref(); " else "let mut __fm_v: crate::UnknownType = __fm_v_ref.clone(); "
    retFinal = boxUnbox renames valueEnums globalClassFields currentMod refinedRetType accTy fmSpec.accParam
    foldExpr =
      if not usesK && vIsIntOnly then mapPfx <> "__purust_map_fold_values_int(" <> mapParamName <> ".as_ref(), " <> fmSpec.accParam <> ", |mut " <> fmSpec.accParam <> ", mut __fm_v: i64| { " <> stepFinal <> " })"
      else if not usesK then mapPfx <> "__purust_map_fold_values(" <> mapParamName <> ".as_ref(), " <> fmSpec.accParam <> ", |mut " <> fmSpec.accParam <> ", __fm_v_ref| { " <> vBind <> stepFinal <> " })"
      else if kBorrowStr then mapPfx <> "__purust_map_fold_entries_str(" <> mapParamName <> ".as_ref(), " <> fmSpec.accParam <> ", |mut " <> fmSpec.accParam <> ", __fm_k: &str, __fm_v_ref| { " <> vBind <> stepFinal <> " })"
      else mapPfx <> "__purust_map_fold_entries(" <> mapParamName <> ".as_ref(), " <> fmSpec.accParam <> ", |mut " <> fmSpec.accParam <> ", __fm_k_ref, __fm_v_ref| { " <> kBind <> vBind <> stepFinal <> " })"
  in "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        let " <> fmSpec.accParam <> " = " <> foldExpr <> ";\n        " <> retFinal <> "\n    }"

type DirectCallEnv =
  { ctx :: ExprCtx
  , fnName :: String
  , dedupedParams :: Array String
  , refinedArgTypes :: Array ExprType
  , capturedArr :: Array String
  , borrowedRefCaps :: Set.Set String
  , borrowedRcCaps :: Set.Set String
  , borrowedFuncCaps :: Set.Set String
  , capAsciiParams :: Array String
  , workerAsciiParams :: Array Int
  , snocStrByIdx :: Map.Map Int String
  , snocVecByIdx :: Map.Map Int String
  , worklistByIdx :: Map.Map Int WorklistTupleParam
  , closedRecByIdx :: Map.Map Int { structName :: String, fieldSet :: Set.Set String }
  , stackStrAccSet :: Set.Set String
  , workerStrBorrowParams :: Set.Set Int
  , workerAdtBorrowParam :: Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String }
  , flatMapFoldSpec :: Maybe { accIdx :: Int, mapIdx :: Int, accParam :: String, stepExpr :: NeutralExpr, flatKind :: FlatMapKind }
  , hasInPlaceCompact :: Boolean
  , isRoStrMapCap :: String -> Boolean
  , activeSpineInitVec :: Maybe String
  , viewCandidate :: Maybe { source :: String, emitIntView :: Boolean }
  , dropViewSource :: Boolean
  , arenaCallSpec :: Maybe { ar :: ActiveArenaSpec, arenaParamIdxs :: Set.Set Int, takesArena :: Boolean }
  , directLinearStrMap :: Maybe { paramIdx :: Int, isIntVal :: Boolean }
  , omitArgIdxs :: Set.Set Int
  }

emitLetRecDirectCall :: DirectCallEnv -> Array NeutralExpr -> Set.Set String -> String
emitLetRecDirectCall { ctx: { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound }, fnName, dedupedParams, refinedArgTypes, capturedArr, borrowedRefCaps, borrowedRcCaps, borrowedFuncCaps, capAsciiParams, workerAsciiParams, snocStrByIdx, snocVecByIdx, worklistByIdx, closedRecByIdx, stackStrAccSet, workerStrBorrowParams, workerAdtBorrowParam, flatMapFoldSpec, hasInPlaceCompact, isRoStrMapCap, activeSpineInitVec, viewCandidate, dropViewSource, arenaCallSpec, directLinearStrMap, omitArgIdxs } callArgs aliveAfterCall =
  let
    argsFree = map freeVariables callArgs
    capSet = Set.fromFoldable capturedArr
    capAsciiSet = Set.fromFoldable capAsciiParams
    argDecls = Array.catMaybes (Array.mapWithIndex (\i arg ->
      if Set.member i omitArgIdxs then Nothing
      else Just $
      let aAlive = Set.union aliveAfterCall (Set.union capSet (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)))
      in if Map.member i snocStrByIdx then
           "let __lr_arg_" <> show i <> ": purust_core::InlineStrArray = purust_core::InlineStrArray::new();"
         else if Map.member i snocVecByIdx then
           "let __lr_arg_" <> show i <> ": std::vec::Vec<crate::UnknownType> = " <> (if hasInPlaceCompact then "std::vec::Vec::new()" else "std::vec::Vec::with_capacity(8)") <> ";"
         else if Map.member i worklistByIdx then
           let wl = case Map.lookup i worklistByIdx of
                 Just w -> w
                 Nothing -> { paramIdx: i, curVar: "", nextVar: "", snocFieldKey: "", fstKind: WlInt, sndKind: WlInt }
               vecTy = worklistVecRustType wl.fstKind wl.sndKind
               tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
               emitSlotExpr slotKind slotAlive slotE = case slotKind of
                 WlString -> case stripCodegenWrappers slotE of
                   NeutralExpr (Lit (LitString s)) -> "purust_core::SmallStr::from_str(" <> rustStrLiteral s <> ")"
                   _ -> case localVarName slotE of
                     Just nm | Set.member nm reuseContext.borrowedStrVars -> "purust_core::SmallStr::from_str(" <> nm <> ")"
                     Just nm | map unwrapType (Map.lookup nm bound) == Just String -> "purust_core::SmallStr::from_str(" <> nm <> ".as_str())"
                     _ ->
                       let sRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound slotAlive false slotE
                       in "purust_core::SmallStr::from_str((" <> boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound slotE) sRaw <> ").as_str())"
                 _ ->
                   let expTy = worklistSlotExprType slotKind
                       raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound slotAlive false slotE
                   in boxUnbox renames valueEnums globalClassFields currentMod expTy (inferTypeExpr currentMod aritiesMap globalClassFields bound slotE) raw
               litElemsMb = case stripCodegenWrappers arg of
                 NeutralExpr (Lit (LitArray xs)) -> traverse (matchTupleCtor currentMod) xs
                 _ -> Nothing
           in case litElemsMb of
             Just pairs ->
               let pCodes = Array.mapWithIndex (\j pr ->
                     let subP = Array.drop (j + 1) pairs
                         restFree = Array.foldl (\acc p2 -> Set.union acc (Set.union (freeVariables p2.fst) (freeVariables p2.snd))) Set.empty subP
                         e0Code = emitSlotExpr wl.fstKind (Set.union aAlive (Set.union (freeVariables pr.snd) restFree)) pr.fst
                         e1Code = emitSlotExpr wl.sndKind (Set.union aAlive restFree) pr.snd
                     in "(" <> e0Code <> ", " <> e1Code <> ")") pairs
               in "let __lr_arg_" <> show i <> ": " <> vecTy <> " = { let mut __wl_iv: " <> vecTy <> " = std::vec::Vec::with_capacity(" <> show (Array.length pairs) <> "); " <> String.joinWith " " (map (\p -> "__wl_iv.push(" <> p <> ");") pCodes) <> " __wl_iv };"
             Nothing ->
               let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                   aBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) aRaw
                   u0 = worklistSlotFromValue wl.fstKind "__w0"
                   u1 = worklistSlotFromValue wl.sndKind "__w1"
               in "let __lr_arg_" <> show i <> ": " <> vecTy <> " = { let __wl_ia = " <> aBox <> "; let mut __wl_iv: " <> vecTy <> " = std::vec::Vec::with_capacity(__wl_ia.array_len()); for __wl_e in __wl_ia.array_iter() { let " <> tupleRust <> "::Tuple(ref __w0, ref __w1) = *__wl_e.unwrap_class::<" <> tupleRust <> ">(); __wl_iv.push((" <> u0 <> ", " <> u1 <> ")); } __wl_iv };"
         else if fromMaybe false (map (\p -> Set.member (sanitizeIdent p) stackStrAccSet) (Array.index dedupedParams i)) then
           "let __lr_arg_" <> show i <> ": purust_core::StackStr<64> = purust_core::StackStr::new();"
         else if Set.member i workerStrBorrowParams then
           case stripCodegenWrappers arg of
             NeutralExpr (Lit (LitString s)) -> "let __lr_arg_" <> show i <> ": &str = " <> rustStrLiteral s <> ";"
             _ -> case localVarName arg of
               Just nm | Set.member nm reuseContext.borrowedStrVars -> "let __lr_arg_" <> show i <> ": &str = " <> nm <> ";"
               Just nm | map unwrapType (Map.lookup nm bound) == Just String -> "let __lr_arg_" <> show i <> ": &str = " <> nm <> ".as_str();"
               _ ->
                 let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                 in "let __lr_arg_own_" <> show i <> ": purust_core::PursString = " <> boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) aRaw <> "; let __lr_arg_" <> show i <> ": &str = __lr_arg_own_" <> show i <> ".as_str();"
         else if map _.mapIdx flatMapFoldSpec == Just i then
           case flatMapFoldSpec, localVarName arg of
             Just fm, Just fmNm -> "let __lr_arg_" <> show i <> " = " <> (if fm.flatKind == FlatSortedMap then fmNm <> ".as_slice()" else "&" <> fmNm) <> ";"
             _, _ -> ""
         else case workerAdtBorrowParam of
           Just ab | i == ab.paramIdx -> case localVarName arg of
             Just nm | Set.member nm reuseContext.borrowedAdtVars -> "let __lr_arg_" <> show i <> ": &" <> ab.innerAdt <> " = " <> nm <> ";"
             Just nm | codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == ab.adtRepr ->
               "let __lr_arg_" <> show i <> ": &" <> ab.innerAdt <> " = " <> nm <> ".as_ref();"
             _ ->
               let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                   pTy = fromMaybe Any (Array.index refinedArgTypes i)
               in "let __lr_arg_own_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) aRaw <> "; let __lr_arg_" <> show i <> ": &" <> ab.innerAdt <> " = __lr_arg_own_" <> show i <> ".as_ref();"
           _ -> case arenaCallSpec of
             Just ac | Set.member i ac.arenaParamIdxs ->
               let pTy = fromMaybe Any (Array.index refinedArgTypes i)
                   arVal = emitArenaValueArg ac.ar emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive pTy arg
               in "let __lr_arg_" <> show i <> " = " <> arVal <> ";"
             _ -> case directLinearStrMap of
               Just dlsm | i == dlsm.paramIdx ->
                 let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                     isMapMod mbM = mbM == Just (ModuleName "Data.Map.Internal") || (isNothing mbM && currentMod == "Data_Map_Internal")
                     isLeafE leafAliases e0 = case stripCodegenWrappers e0 of
                       NeutralExpr (Var (Qualified mbM (Ident "empty"))) -> isMapMod mbM
                       NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "Map") (Ident "Leaf") []) -> isMapMod mbM
                       _ -> maybe false (\nm -> Set.member nm leafAliases) (localVarName e0)
                     matchSingleton leafAliases e0 = case stripCodegenWrappers e0 of
                       NeutralExpr (Let lId lLvl lVal lBody) | isLeafE leafAliases lVal ->
                         matchSingleton (Set.insert (localIdentOf lId lLvl) leafAliases) lBody
                       NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "Map") (Ident "Node") [ _, _, Tuple _ kE, Tuple _ vE, Tuple _ lE, Tuple _ rE ])
                         | isMapMod mbM && isLeafE leafAliases lE && isLeafE leafAliases rE -> Just { kE, vE }
                       NeutralExpr (App fn as)
                         | directCallName currentMod fn == Just "Data_Map_Internal_singleton"
                         , [ kE, vE ] <- NonEmptyArray.toArray as -> Just { kE, vE }
                       _ -> Nothing
                     valTyStr = if dlsm.isIntVal then "<i64>" else ""
                     fromMethod = if dlsm.isIntVal then "from_map_int" else "from_map"
                     vTargetTy = if dlsm.isIntVal then Int else Any
                 in if isLeafE Set.empty arg then
                      "let __lr_arg_" <> show i <> ": " <> mapPfx <> "__PurustLinearStringMap" <> valTyStr <> " = " <> mapPfx <> "__PurustLinearStringMap::new();"
                    else case matchSingleton Set.empty arg of
                      Just sng ->
                        let kAlive = Set.union aAlive (freeVariables sng.vE)
                            Tuple kPre kRef = case stripCodegenWrappers sng.kE of
                              NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                              _ -> case localVarName sng.kE of
                                Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                                Just nm | map unwrapType (Map.lookup nm bound) == Just String -> Tuple "" (nm <> ".as_str()")
                                _ ->
                                  let kr = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound kAlive false sng.kE
                                  in Tuple ("let __dlsm_k_" <> show i <> ": purust_core::PursString = " <> boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound sng.kE) kr <> "; ") ("__dlsm_k_" <> show i <> ".as_str()")
                            vRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false sng.vE
                            vCode = boxUnbox renames valueEnums globalClassFields currentMod vTargetTy (inferTypeExpr currentMod aritiesMap globalClassFields bound sng.vE) vRaw
                        in "let __lr_arg_" <> show i <> ": " <> mapPfx <> "__PurustLinearStringMap" <> valTyStr <> " = { " <> kPre <> mapPfx <> "__PurustLinearStringMap::from_singleton_str(" <> kRef <> ", " <> vCode <> ") };"
                      Nothing ->
                        let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                            pTy = fromMaybe Any (Array.index refinedArgTypes i)
                            mCode = boxUnbox renames valueEnums globalClassFields currentMod pTy (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) aRaw
                        in "let __lr_arg_" <> show i <> ": " <> mapPfx <> "__PurustLinearStringMap" <> valTyStr <> " = { let __dlsm_m = " <> mCode <> "; " <> mapPfx <> "__PurustLinearStringMap::" <> fromMethod <> "(__dlsm_m.as_ref()) };"
               _ -> case Map.lookup i closedRecByIdx of
                 Just rec ->
                   let aRec = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord rec.structName) }) Nothing aritiesMap globalClassFields bound aAlive false arg
                   in "let __lr_arg_" <> show i <> ": purust_core::" <> rec.structName <> " = " <> aRec <> ";"
                 Nothing ->
                   let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                       pTy = fromMaybe Any (Array.index refinedArgTypes i)
                   in "let __lr_arg_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) aRaw <> ";"
    ) callArgs)
    capDecls = Array.mapWithIndex (\i c ->
      let cSan = sanitizeIdent c
          isArenaCap = case arenaCallSpec of
            Just ac -> Set.member c ac.ar.localArenaVars
            Nothing -> false
          exprStr = case Map.lookup c reuseContext.directRecPtrVars of
            Just dr -> dr.ptrVar
            Nothing ->
              if Set.member c reuseContext.borrowedStrVars || isRoStrMapCap c || isArenaCap then cSan
              else if Set.member c borrowedRefCaps then if Set.member c reuseContext.borrowedRefValVars then cSan else "&" <> cSan
              else if Set.member c borrowedRcCaps then if Set.member c reuseContext.borrowedRcAdtVars then cSan else "&" <> cSan
              else if Set.member c borrowedFuncCaps then if Set.member c reuseContext.borrowedFuncVars then cSan else "&" <> cSan
              else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars || Set.member c reuseContext.borrowedPursStrVars then "(*" <> cSan <> ").clone()"
              else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> cSan <> ")"
              else case Map.lookup c reuseContext.unboxedVars of
                Just uk | isBorrowedUnboxedCap uk ->
                  let vIdent = unboxedVarRustIdent cSan uk
                      vArg = case uk of
                        UnboxedRightTupleUnpacked _ _ _ -> if Set.member c aliveAfterCall then vIdent <> ".clone()" else vIdent
                        _ -> vIdent
                  in boxUnbox renames valueEnums globalClassFields currentMod (fromMaybe Any (Map.lookup c bound)) (boxedTyForUnboxed uk) (boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod uk vArg)
                _ -> if Set.member c aliveAfterCall || Set.member c capAsciiSet || Map.member c reuseContext.intArraySliceVars || Map.member c reuseContext.numArraySliceVars || Map.member c reuseContext.f32ArraySliceVars || Map.member c reuseContext.boxedArraySliceVars then cSan <> ".clone()" else cSan
      in "let __lr_cap_" <> show i <> " = " <> exprStr <> ";"
    ) capturedArr
    isBorrowedUnboxedCap = case _ of
      UnboxedMaybeRef -> true
      UnboxedMaybeStrRef -> true
      UnboxedMaybeAdtRef _ -> true
      UnboxedScalarDelta _ -> true
      UnboxedRightTupleUnpacked _ _ _ -> true
      _ -> false
    arenaCallLead = case arenaCallSpec of
      Just ac | ac.takesArena -> [ ac.ar.arenaVar ]
      _ -> []
    capRefs = Array.mapWithIndex (\i _ -> "__lr_cap_" <> show i) capturedArr
    argRefs = Array.catMaybes (Array.mapWithIndex (\i _ -> if Set.member i omitArgIdxs then Nothing else Just ("__lr_arg_" <> show i)) callArgs)
    fastCapAscii c = case Map.lookup c reuseContext.knownAsciiStrVars of
      Just av -> av
      Nothing ->
        let cSan = sanitizeIdent c
        in if Set.member c reuseContext.borrowedStrVars || Set.member c reuseContext.stackStrVars then cSan <> ".is_ascii()"
           else if not (Map.member c reuseContext.unboxedVars) && not (Map.member c reuseContext.packedStr7Vars) && not (Set.member c reuseContext.stackStrAccParams) && map unwrapType (Map.lookup c bound) == Just String then
             "(" <> cSan <> ").is_ascii_fast()"
           else if not (Map.member c reuseContext.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup c bound) == Just "crate::UnknownType" then
             "(" <> cSan <> ").str_is_ascii_fast()"
           else cSan <> ".is_ascii()"
    capAsciiRefs = map fastCapAscii capAsciiParams
    asciiRefs = map (\i -> case Array.index callArgs i of
      Just arg -> case stripCodegenWrappers arg of
        NeutralExpr (Lit (LitString s)) -> rustStrLiteral s <> ".is_ascii()"
        _ -> case localVarName arg of
          Just nm | Just av <- Map.lookup nm reuseContext.knownAsciiStrVars -> av
          Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams) && not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String ->
            "(" <> nm <> ").is_ascii_fast()"
          Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup nm bound) == Just "crate::UnknownType" ->
            "(" <> nm <> ").str_is_ascii_fast()"
          Just nm | Set.member nm reuseContext.borrowedStrVars || Set.member nm reuseContext.stackStrVars ->
            nm <> ".is_ascii()"
          Just nm | map unwrapType (Map.lookup nm bound) == Just String ->
            "__lr_arg_" <> show i <> ".is_ascii()"
          _ ->
            if Set.member i workerStrBorrowParams then "__lr_arg_own_" <> show i <> ".is_ascii_fast()"
            else "__lr_arg_" <> show i <> ".is_ascii()"
      Nothing -> "__lr_arg_" <> show i <> ".is_ascii()") workerAsciiParams
    spineInitRefs = Array.fromFoldable activeSpineInitVec
    useConstAscii = Array.length capAsciiParams + Array.length workerAsciiParams == 1
    isConstAsciiExpr s = s == "true" || s == "false" || String.indexOf (Pattern "__PURUST_ASCII_") s == Just 0
    allRefs = String.joinWith ", " (arenaCallLead <> capRefs <> argRefs <> (if useConstAscii then [] else capAsciiRefs <> asciiRefs) <> spineInitRefs)
    viewRefsFor srcIdx =
      let vCapRefs = if dropViewSource then Array.mapMaybe (\(Tuple i r) -> if i == srcIdx then Nothing else Just r) (Array.mapWithIndex Tuple capRefs) else capRefs
      in String.joinWith ", " (vCapRefs <> argRefs)
    directFnCall =
      if useConstAscii then
        let ascExpr = fromMaybe "false" (Array.head (capAsciiRefs <> asciiRefs))
        in if isConstAsciiExpr ascExpr then fnName <> "::<" <> ascExpr <> ">(" <> allRefs <> ")"
           else "if " <> ascExpr <> " { " <> fnName <> "::<true>(" <> allRefs <> ") } else { " <> fnName <> "::<false>(" <> allRefs <> ") }"
      else fnName <> "(" <> allRefs <> ")"
    callSite = case viewCandidate >>= \vc -> map (Tuple vc) (Array.findIndex (_ == vc.source) capturedArr) of
      Just (Tuple vc srcIdx) | vc.emitIntView && dropViewSource ->
        "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".byte_array_slice_now() { " <> fnName <> "_view8(__purust_items, " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int32_array_slice_now() { " <> fnName <> "_view32(__purust_items, " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int_array_slice_now() { " <> fnName <> "_view(__purust_items, " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_slice_now() { " <> fnName <> "_bview(__purust_items, " <> viewRefsFor srcIdx <> ") } else { " <> directFnCall <> " }"
      Just (Tuple vc srcIdx) | vc.emitIntView ->
        "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".byte_array_now() { " <> fnName <> "_view8(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int32_array_now() { " <> fnName <> "_view32(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int_array_now() { " <> fnName <> "_view(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else { " <> directFnCall <> " }"
      Just (Tuple _ srcIdx) | dropViewSource ->
        "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_slice_now() { " <> fnName <> "_bview(__purust_items, " <> viewRefsFor srcIdx <> ") } else { " <> directFnCall <> " }"
      Just (Tuple _ srcIdx) ->
        "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else { " <> directFnCall <> " }"
      Nothing -> directFnCall
  in "{\n        " <> String.joinWith "\n        " (argDecls <> capDecls) <> "\n        " <> callSite <> "\n    }"
