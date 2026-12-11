-- | Specialized map-fold worker and direct entry call emission for local LetRec loops.
module Purust.CodeGen.Expr.LetRecFoldEmit
  ( emitFlatMapFoldWorker
  , emitAnyMapFoldWorker
  , emitLetRecDirectCall
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, freeVariables, localIdentOf, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ActiveArenaSpec, ExprCtx, FlatMapKind(..))
import Purust.Opt.ArenaRegion.Emit (emitArenaValueArg)
import Purust.Opt.LoopVecOpt (matchTupleStrIntCtor)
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
emitFlatMapFoldWorker { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound } paramPairs refinedArgTypes refinedRetType capturedArgs loopBodyAlive fnName retTyStr fmSpec =
  let
    accTy = fromMaybe Any (Array.index refinedArgTypes fmSpec.accIdx)
    mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    fmFuncArgs = Array.mapWithIndex (\i (Tuple p ty) ->
      if i == fmSpec.mapIdx then case fmSpec.flatKind of
        FlatStrHashMap -> "__fm_hm: &std::collections::HashMap<" <> mapPfx <> "__PurustFlatStrKey, crate::UnknownType, purust_core::PurustFxBuildHasher>"
        FlatStrBorrowedHashMap -> "__fm_hm: &std::collections::HashMap<std::borrow::Cow<'_, str>, crate::UnknownType, purust_core::PurustFxBuildHasher>"
        FlatStrIntBorrowedHashMap -> "__fm_hm: &std::collections::HashMap<std::borrow::Cow<'_, str>, i64, purust_core::PurustFxBuildHasher>"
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
    kBorrowStr = usesK && not isFlatTupleKind && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_k" effStepExpr
    vBorrowStr = usesV && not isFlatIntValKind && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_v" effStepExpr
    fmBound0 = Map.insert fmSpec.accParam accTy bound
    fmBound1 =
      if canScalarTupleK then Map.insert "__fm_k0" Int (Map.insert "__fm_k1" String fmBound0)
      else if usesK then Map.insert "__fm_k" (if kBorrowStr then String else Any) fmBound0
      else fmBound0
    fmBound2 = if usesV then Map.insert "__fm_v" (if isFlatIntValKind then Int else if vBorrowStr then String else Any) fmBound1 else fmBound1
    fmReuse0 = reuseContext
      { borrowedStrVars =
          let s0 = if kBorrowStr then Set.insert "__fm_k" reuseContext.borrowedStrVars else reuseContext.borrowedStrVars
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
            else if vBorrowStr then "let mut __fm_v: &str = __fm_v_ref.unwrap_string_ref();\n            "
            else "let mut __fm_v: crate::UnknownType = __fm_v_ref.clone();\n            "
    retFinal = boxUnbox renames valueEnums globalClassFields currentMod refinedRetType accTy fmSpec.accParam
    iterHeader = case fmSpec.flatKind of
      FlatStrHashMap -> "for (_, __fm_k_ref, __fm_v_ref) in " <> mapPfx <> "__purust_strhm_sorted_refs(__fm_hm).into_iter() {"
      FlatStrBorrowedHashMap -> "for (_, __fm_k_ref, __fm_v_ref) in " <> mapPfx <> "__purust_strref_hm_sorted_refs(__fm_hm).into_iter() {"
      FlatStrIntBorrowedHashMap -> "for (_, __fm_k_ref, __fm_v_ref) in " <> mapPfx <> "__purust_strref_i64hm_sorted_refs(__fm_hm).into_iter() {"
      FlatTupleHashMap -> "for (__fm_k0, _, __fm_k1, __fm_v_ref) in " <> mapPfx <> "__purust_tuplehm_sorted_refs(__fm_hm).into_iter() {"
      FlatTupleBorrowedIntHashMap -> "for (__fm_k0, _, __fm_k1, __fm_v_ref) in " <> mapPfx <> "__purust_tupleref_i64hm_sorted_refs(__fm_hm).into_iter() {"
      _ -> "for (__fm_k_ref, __fm_v_ref) in __fm_slice.iter() {"
  in "fn " <> fnName <> "(" <> fmAllArgs <> ") -> " <> retTyStr <> " {\n        " <> iterHeader <> "\n            " <> kBind <> vBind <> fmSpec.accParam <> " = " <> stepFinal <> ";\n        }\n        " <> retFinal <> "\n    }"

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
emitAnyMapFoldWorker { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound } dedupedParams refinedArgTypes refinedRetType loopBodyAlive fnName ltDecl allArgsCode retTyStr fmSpec =
  let
    accTy = fromMaybe Any (Array.index refinedArgTypes fmSpec.accIdx)
    mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    mapParamName = sanitizeIdent (fromMaybe "_" (Array.index dedupedParams fmSpec.mapIdx))
    stepFvs = freeVariables fmSpec.stepExpr
    usesK = Set.member "__fm_k" stepFvs
    usesV = Set.member "__fm_v" stepFvs
    kBorrowStr = usesK && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_k" fmSpec.stepExpr
    vBorrowStr = usesV && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing "__fm_v" fmSpec.stepExpr
    fmBound0 = Map.insert fmSpec.accParam accTy bound
    fmBound1 = if usesK then Map.insert "__fm_k" (if kBorrowStr then String else Any) fmBound0 else fmBound0
    fmBound2 = if usesV then Map.insert "__fm_v" (if vBorrowStr then String else Any) fmBound1 else fmBound1
    fmReuse0 = reuseContext
      { borrowedStrVars =
          let s0 = if kBorrowStr then Set.insert "__fm_k" reuseContext.borrowedStrVars else reuseContext.borrowedStrVars
          in if vBorrowStr then Set.insert "__fm_v" s0 else s0
      }
    fmStepAlive = Set.delete "__fm_k" (Set.delete "__fm_v" (Set.delete fmSpec.accParam (Set.union loopBodyAlive stepFvs)))
    stepRaw = emitExpr renames valueEnums currentMod allZeroArity fmReuse0 Nothing aritiesMap globalClassFields fmBound2 fmStepAlive false fmSpec.stepExpr
    stepFinal = boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields fmBound2 fmSpec.stepExpr) stepRaw
    kBind = if not usesK then "" else if kBorrowStr then "let mut __fm_k: &str = __fm_k_ref.unwrap_string_ref(); " else "let mut __fm_k: crate::UnknownType = __fm_k_ref.clone(); "
    vBind = if not usesV then "" else if vBorrowStr then "let mut __fm_v: &str = __fm_v_ref.unwrap_string_ref(); " else "let mut __fm_v: crate::UnknownType = __fm_v_ref.clone(); "
    retFinal = boxUnbox renames valueEnums globalClassFields currentMod refinedRetType accTy fmSpec.accParam
    foldExpr =
      if not usesK then mapPfx <> "__purust_map_fold_values(" <> mapParamName <> ".as_ref(), " <> fmSpec.accParam <> ", |mut " <> fmSpec.accParam <> ", __fm_v_ref| { " <> vBind <> stepFinal <> " })"
      else if kBorrowStr then mapPfx <> "__purust_map_fold_entries_str(" <> mapParamName <> ".as_ref(), " <> fmSpec.accParam <> ", |mut " <> fmSpec.accParam <> ", __fm_k: &str, __fm_v_ref| { " <> vBind <> stepFinal <> " })"
      else mapPfx <> "__purust_map_fold_entries(" <> mapParamName <> ".as_ref(), " <> fmSpec.accParam <> ", |mut " <> fmSpec.accParam <> ", __fm_k_ref, __fm_v_ref| { " <> kBind <> vBind <> stepFinal <> " })"
  in "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        let " <> fmSpec.accParam <> " = " <> foldExpr <> ";\n        " <> retFinal <> "\n    }"

type DirectCallEnv =
  { ctx :: ExprCtx
  , fnName :: String
  , dedupedParams :: Array String
  , refinedArgTypes :: Array ExprType
  , capturedArr :: Array String
  , capAsciiParams :: Array String
  , workerAsciiParams :: Array Int
  , snocStrByIdx :: Map.Map Int String
  , snocVecByIdx :: Map.Map Int String
  , worklistByIdx :: Map.Map Int { paramIdx :: Int, curVar :: String, nextVar :: String, snocFieldKey :: String }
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
  }

emitLetRecDirectCall :: DirectCallEnv -> Array NeutralExpr -> Set.Set String -> String
emitLetRecDirectCall { ctx: { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound }, fnName, dedupedParams, refinedArgTypes, capturedArr, capAsciiParams, workerAsciiParams, snocStrByIdx, snocVecByIdx, worklistByIdx, stackStrAccSet, workerStrBorrowParams, workerAdtBorrowParam, flatMapFoldSpec, hasInPlaceCompact, isRoStrMapCap, activeSpineInitVec, viewCandidate, dropViewSource, arenaCallSpec } callArgs aliveAfterCall =
  let
    argsFree = map freeVariables callArgs
    capSet = Set.fromFoldable capturedArr
    capAsciiSet = Set.fromFoldable capAsciiParams
    argDecls = Array.mapWithIndex (\i arg ->
      let aAlive = Set.union aliveAfterCall (Set.union capSet (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)))
      in if Map.member i snocStrByIdx then
           "let __lr_arg_" <> show i <> ": purust_core::InlineStrArray = purust_core::InlineStrArray::new();"
         else if Map.member i snocVecByIdx then
           "let __lr_arg_" <> show i <> ": std::vec::Vec<crate::UnknownType> = " <> (if hasInPlaceCompact then "std::vec::Vec::new()" else "std::vec::Vec::with_capacity(8)") <> ";"
         else if Map.member i worklistByIdx then
           let tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
               litElemsMb = case stripCodegenWrappers arg of
                 NeutralExpr (Lit (LitArray xs)) -> traverse (matchTupleStrIntCtor currentMod) xs
                 _ -> Nothing
           in case litElemsMb of
             Just pairs ->
               let pCodes = Array.mapWithIndex (\j pr ->
                     let subP = Array.drop (j + 1) pairs
                         sAlive = Set.union aAlive (Set.union (freeVariables pr.snd) (Array.foldl (\acc p2 -> Set.union acc (Set.union (freeVariables p2.fst) (freeVariables p2.snd))) Set.empty subP))
                         iAlive = Set.union aAlive (Array.foldl (\acc p2 -> Set.union acc (Set.union (freeVariables p2.fst) (freeVariables p2.snd))) Set.empty subP)
                         sExpr = case stripCodegenWrappers pr.fst of
                           NeutralExpr (Lit (LitString s)) -> "purust_core::SmallStr::from_str(" <> rustStrLiteral s <> ")"
                           _ -> case localVarName pr.fst of
                             Just nm | Set.member nm reuseContext.borrowedStrVars -> "purust_core::SmallStr::from_str(" <> nm <> ")"
                             Just nm | map unwrapType (Map.lookup nm bound) == Just String -> "purust_core::SmallStr::from_str(" <> nm <> ".as_str())"
                             _ ->
                               let sRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound sAlive false pr.fst
                               in "purust_core::SmallStr::from_string(" <> boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound pr.fst) sRaw <> ")"
                         iRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound iAlive false pr.snd
                         iCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound pr.snd) iRaw
                     in "(" <> sExpr <> ", " <> iCode <> ")") pairs
               in "let __lr_arg_" <> show i <> ": std::vec::Vec<(purust_core::SmallStr, i64)> = vec![" <> String.joinWith ", " pCodes <> "];"
             Nothing ->
               let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                   aBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) aRaw
               in "let __lr_arg_" <> show i <> ": std::vec::Vec<(purust_core::SmallStr, i64)> = { let __wl_ia = " <> aBox <> "; let mut __wl_iv = std::vec::Vec::with_capacity(__wl_ia.array_len()); for __wl_e in __wl_ia.array_iter() { let " <> tupleRust <> "::Tuple(ref __w0, ref __w1) = *__wl_e.unwrap_class::<" <> tupleRust <> ">(); __wl_iv.push((purust_core::SmallStr::from_str(__w0.unwrap_string_ref()), __w1.unwrap_int())); } __wl_iv };"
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
                 in "let __lr_arg_own_" <> show i <> ": String = " <> boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) aRaw <> "; let __lr_arg_" <> show i <> ": &str = __lr_arg_own_" <> show i <> ".as_str();"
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
             _ ->
               let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aAlive false arg
                   pTy = fromMaybe Any (Array.index refinedArgTypes i)
               in "let __lr_arg_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) aRaw <> ";"
    ) callArgs
    capDecls = Array.mapWithIndex (\i c ->
      let cSan = sanitizeIdent c
          isArenaCap = case arenaCallSpec of
            Just ac -> Set.member c ac.ar.localArenaVars
            Nothing -> false
          exprStr = if Set.member c reuseContext.borrowedStrVars || isRoStrMapCap c || isArenaCap then cSan
                    else if Set.member c aliveAfterCall || Set.member c capAsciiSet || Map.member c reuseContext.intArraySliceVars then cSan <> ".clone()" else cSan
      in "let __lr_cap_" <> show i <> " = " <> exprStr <> ";"
    ) capturedArr
    arenaCallLead = case arenaCallSpec of
      Just ac | ac.takesArena -> [ ac.ar.arenaVar ]
      _ -> []
    capRefs = Array.mapWithIndex (\i _ -> "__lr_cap_" <> show i) capturedArr
    argRefs = Array.mapWithIndex (\i _ -> "__lr_arg_" <> show i) callArgs
    capAsciiRefs = map (\c -> fromMaybe (c <> ".is_ascii()") (Map.lookup c reuseContext.knownAsciiStrVars)) capAsciiParams
    asciiRefs = map (\i -> case Array.index callArgs i >>= localVarName >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
      Just av -> av
      Nothing -> "__lr_arg_" <> show i <> ".is_ascii()") workerAsciiParams
    spineInitRefs = Array.fromFoldable activeSpineInitVec
    allRefs = String.joinWith ", " (arenaCallLead <> capRefs <> argRefs <> capAsciiRefs <> asciiRefs <> spineInitRefs)
    viewRefsFor srcIdx =
      let vCapRefs = if dropViewSource then Array.mapMaybe (\(Tuple i r) -> if i == srcIdx then Nothing else Just r) (Array.mapWithIndex Tuple capRefs) else capRefs
      in String.joinWith ", " (vCapRefs <> argRefs)
    callSite = case viewCandidate >>= \vc -> map (Tuple vc) (Array.findIndex (_ == vc.source) capturedArr) of
      Just (Tuple vc srcIdx) | vc.emitIntView && dropViewSource ->
        "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int32_array_slice_now() { " <> fnName <> "_view32(__purust_items, " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int_array_slice_now() { " <> fnName <> "_view(__purust_items, " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_slice_now() { " <> fnName <> "_bview(__purust_items, " <> viewRefsFor srcIdx <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
      Just (Tuple vc srcIdx) | vc.emitIntView ->
        "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int32_array_now() { " <> fnName <> "_view32(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int_array_now() { " <> fnName <> "_view(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
      Just (Tuple _ srcIdx) | dropViewSource ->
        "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_slice_now() { " <> fnName <> "_bview(__purust_items, " <> viewRefsFor srcIdx <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
      Just (Tuple _ srcIdx) ->
        "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> viewRefsFor srcIdx <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
      Nothing -> fnName <> "(" <> allRefs <> ")"
  in "{\n        " <> String.joinWith "\n        " (argDecls <> capDecls) <> "\n        " <> callSite <> "\n    }"
