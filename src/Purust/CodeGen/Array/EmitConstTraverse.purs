-- | General Const-Applicative array traverse specialization (associative flat loops and exact balanced-tree folds).
module Purust.CodeGen.Array.EmitConstTraverse
  ( computeModulePhantomFunctors
  , emitConstArrayTraverse
  , isPureConstDictRecord
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Level)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)

data AssocMonoidKind
  = AssocIntAdd
  | AssocIntMul
  | AssocIntBitAnd
  | AssocIntBitOr
  | AssocIntBitXor
  | AssocBoolAnd
  | AssocBoolOr

-- | Detect top-level Functor dictionaries whose `map` ignores its function
-- | argument and returns the value unchanged (`\_ x -> x`, e.g. Const functors).
computeModulePhantomFunctors :: BackendModule -> Set.Set String
computeModulePhantomFunctors backendMod =
  let
    modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
  in
    Set.fromFoldable $ Array.concatMap (\g ->
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
        if isPhantomFunctorDictExpr modNameStr bExpr then
          Just (modNameStr <> "_" <> sanitizeIdent rawNm)
        else Nothing
      ) g.bindings
    ) backendMod.bindings

isLocalLevel :: Level -> NeutralExpr -> Boolean
isLocalLevel target e = case stripCodegenWrappers e of
  NeutralExpr (Local _ lvl) -> lvl == target
  _ -> false

isPhantomMapExpr :: String -> NeutralExpr -> Boolean
isPhantomMapExpr currentMod e = case stripCodegenWrappers e of
  NeutralExpr (Abs ps body) -> case NonEmptyArray.toArray ps of
    [ Tuple _ l0, Tuple _ l1 ] -> l0 /= l1 && isLocalLevel l1 body
    [ Tuple _ l0 ] -> case stripCodegenWrappers body of
      NeutralExpr (Abs ps2 body2)
        | [ Tuple _ l1 ] <- NonEmptyArray.toArray ps2 -> l0 /= l1 && isLocalLevel l1 body2
      NeutralExpr (UncurriedAbs [ Tuple _ l1 ] body2) -> l0 /= l1 && isLocalLevel l1 body2
      NeutralExpr (App idFn idArgs)
        | directCallName currentMod idFn == Just "Control_Category_identity"
        , [ catDict ] <- NonEmptyArray.toArray idArgs
        , directCallName currentMod catDict == Just "Control_Category_categoryFn" -> true
      _ -> false
    _ -> false
  NeutralExpr (UncurriedAbs [ Tuple _ l0, Tuple _ l1 ] body) -> l0 /= l1 && isLocalLevel l1 body
  _ -> false

isPhantomFunctorDictExpr :: String -> NeutralExpr -> Boolean
isPhantomFunctorDictExpr currentMod e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitRecord props)) -> case Array.find (\(Prop k _) -> k == "map") props of
    Just (Prop _ mapFn) -> isPhantomMapExpr currentMod mapFn
    Nothing -> false
  _ -> false

hasEffectSyntax :: NeutralExpr -> Boolean
hasEffectSyntax e = case stripCodegenWrappers e of
  NeutralExpr (EffectBind _ _ _ _) -> true
  NeutralExpr (EffectPure _) -> true
  NeutralExpr (EffectDefer _) -> true
  NeutralExpr (PrimEffect _) -> true
  NeutralExpr (UncurriedEffectAbs _ _) -> true
  NeutralExpr (UncurriedEffectApp _ _) -> true
  _ -> Array.any hasEffectSyntax (exprChildren e)

-- | True when a pure `Let` RHS is a dictionary record (`Apply`, `Applicative`,
-- | or `Functor`) that `matchConstApplicative` may need to resolve across outer
-- | `Let` bindings (for example when a dictionary is hoisted/shared across branches).
isPureConstDictRecord :: NeutralExpr -> Boolean
isPureConstDictRecord e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitRecord props)) ->
    Array.any (\(Prop k _) -> k == "apply" || k == "Apply0" || k == "map") props
      && not (hasEffectSyntax e)
  _ -> false

matchConstApplicative
  :: String
  -> Set.Set String
  -> Map.Map String { expr :: NeutralExpr, fvs :: Set.Set String }
  -> NeutralExpr
  -> Maybe { emptyBody :: NeutralExpr, combineExpr :: NeutralExpr }
matchConstApplicative currentMod phantomFunctors localConstDicts dictExpr =
  let
    peelLets env peeled e = case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl v b) | not (hasEffectSyntax v) ->
        let nm = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in peelLets (Map.insert nm v env) (Set.insert nm peeled) b
      _ -> { env, peeled, body: e }
    { env: letEnv, peeled: peeledNames, body: dictBody } = peelLets Map.empty Set.empty dictExpr
    resolve depth e
      | depth > 8 = e
      | otherwise = case localVarName e of
          Just nm -> case Map.lookup nm letEnv of
            Just v -> resolve (depth + 1) v
            Nothing -> case Map.lookup nm localConstDicts of
              Just d -> resolve (depth + 1) d.expr
              Nothing -> e
          Nothing -> e
    findProp k props = case Array.find (\(Prop pk _) -> pk == k) props of
      Just (Prop _ v) -> Just v
      Nothing -> Nothing
    extractThunkBody e = case stripCodegenWrappers e of
      NeutralExpr (Abs ps b) | [ _ ] <- NonEmptyArray.toArray ps -> Just b
      NeutralExpr (UncurriedAbs [ _ ] b) -> Just b
      _ -> Nothing
    extractConstPure e = case stripCodegenWrappers e of
      NeutralExpr (Abs ps b)
        | [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps ->
            let pNm = case mbId of
                  Just (Ident n) -> sanitizeIdent n
                  Nothing -> "lvl_" <> show (unwrap lvl)
            in if pNm == "_" || not (Set.member pNm (freeVariables b)) then Just b else Nothing
      NeutralExpr (UncurriedAbs [ Tuple mbId lvl ] b) ->
        let pNm = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in if pNm == "_" || not (Set.member pNm (freeVariables b)) then Just b else Nothing
      _ -> Nothing
  in do
    props <- case stripCodegenWrappers (resolve 0 dictBody) of
      NeutralExpr (Lit (LitRecord ps)) -> Just ps
      _ -> Nothing
    pureExpr <- findProp "pure" props
    emptyBody <- extractConstPure (resolve 0 pureExpr)
    apply0Expr <- findProp "Apply0" props
    apThunkBody <- extractThunkBody (resolve 0 apply0Expr)
    apProps <- case stripCodegenWrappers (resolve 0 apThunkBody) of
      NeutralExpr (Lit (LitRecord ps)) -> Just ps
      _ -> Nothing
    combineExpr <- findProp "apply" apProps
    fun0Expr <- findProp "Functor0" apProps
    funThunkBody <- extractThunkBody (resolve 0 fun0Expr)
    let funTarget = resolve 0 funThunkBody
        isPhantom =
          isPhantomFunctorDictExpr currentMod funTarget
            || case directCallName currentMod funTarget of
              Just nm -> Set.member nm phantomFunctors || nm == "Data_Const_functorConst"
              Nothing -> false
        referencedPeeled = Set.intersection peeledNames (Set.union (freeVariables emptyBody) (freeVariables combineExpr))
    if isPhantom && Set.isEmpty referencedPeeled && not (hasEffectSyntax emptyBody) && not (hasEffectSyntax combineExpr) then
      Just { emptyBody, combineExpr }
    else Nothing

classifyAssocMonoid :: NeutralExpr -> NeutralExpr -> Maybe AssocMonoidKind
classifyAssocMonoid emptyBody combineExpr = case extractDirectAbsParams 2 combineExpr of
  Just (Tuple [ pA, pB ] cBody)
    | pA /= "_" && pB /= "_" && pA /= pB ->
        let sameOrder lhs rhs =
              (localVarName lhs == Just pA && localVarName rhs == Just pB)
                || (localVarName lhs == Just pB && localVarName rhs == Just pA)
        in case stripCodegenWrappers cBody, stripCodegenWrappers emptyBody of
          NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) l r)), NeutralExpr (Lit (LitInt 0))
            | sameOrder l r -> Just AssocIntAdd
          NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) l r)), NeutralExpr (Lit (LitInt 1))
            | sameOrder l r -> Just AssocIntMul
          NeutralExpr (PrimOp (Op2 OpIntBitAnd l r)), NeutralExpr (Lit (LitInt (-1)))
            | sameOrder l r -> Just AssocIntBitAnd
          NeutralExpr (PrimOp (Op2 OpIntBitOr l r)), NeutralExpr (Lit (LitInt 0))
            | sameOrder l r -> Just AssocIntBitOr
          NeutralExpr (PrimOp (Op2 OpIntBitXor l r)), NeutralExpr (Lit (LitInt 0))
            | sameOrder l r -> Just AssocIntBitXor
          NeutralExpr (PrimOp (Op2 OpBooleanAnd l r)), NeutralExpr (Lit (LitBoolean true))
            | sameOrder l r -> Just AssocBoolAnd
          NeutralExpr (PrimOp (Op2 OpBooleanOr l r)), NeutralExpr (Lit (LitBoolean false))
            | sameOrder l r -> Just AssocBoolOr
          _, _ -> Nothing
  _ -> Nothing

onlyRecordPropReads :: String -> NeutralExpr -> Boolean
onlyRecordPropReads targetVar = go
  where
  go ex = case stripCodegenWrappers ex of
    NeutralExpr (Accessor base (GetProp _)) | localVarName base == Just targetVar -> true
    NeutralExpr (Local mbId lvl) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in nm /= targetVar
    NeutralExpr (Abs _ _) -> not (Set.member targetVar (freeVariables ex))
    NeutralExpr (UncurriedAbs _ _) -> not (Set.member targetVar (freeVariables ex))
    NeutralExpr (UncurriedEffectAbs _ _) -> not (Set.member targetVar (freeVariables ex))
    NeutralExpr (LetRec _ _ _) -> not (Set.member targetVar (freeVariables ex))
    _ -> Array.all go (exprChildren ex)

emitConstArrayTraverse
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
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitConstArrayTraverse emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args = do
  spec <- case stripCodegenWrappers fn, args of
    NeutralExpr (Accessor dict (GetProp "traverse")), [ appDict, fExpr, arr ]
      | directCallName currentMod dict == Just "Data_Traversable_traversableArray" ->
          Just { withIndex: false, appDict, fExpr, arr }
    _, [ travDict, appDict, fExpr, arr ]
      | directCallName currentMod fn == Just "Data_Traversable_traverse"
      , directCallName currentMod travDict == Just "Data_Traversable_traversableArray" ->
          Just { withIndex: false, appDict, fExpr, arr }
    NeutralExpr (Accessor dict (GetProp "traverseWithIndex")), [ appDict, fExpr, arr ]
      | directCallName currentMod dict == Just "Data_TraversableWithIndex_traversableWithIndexArray" ->
          Just { withIndex: true, appDict, fExpr, arr }
    _, [ travDict, appDict, fExpr, arr ]
      | (directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndex"
          || directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndexDefault")
      , directCallName currentMod travDict == Just "Data_TraversableWithIndex_traversableWithIndexArray" ->
          Just { withIndex: true, appDict, fExpr, arr }
    _, _ -> Nothing
  { emptyBody, combineExpr } <- matchConstApplicative currentMod reuseContext.phantomFunctors reuseContext.localConstDicts spec.appDict
  let
    arity = if spec.withIndex then 2 else 1
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive curReuse targetTy curBound curAlive expr =
      let inferred = inferTypeExpr currentMod aritiesMap globalClassFields curBound expr
          typedExpr = case unwrapType targetTy, unwrapType inferred of
            Int, Any -> NeutralExpr (Typed Int expr)
            Boolean, Any -> NeutralExpr (Typed Boolean expr)
            Number, Any -> NeutralExpr (Typed Number expr)
            _, _ -> expr
          raw = emitExpr renames valueEnums currentMod allZeroArity curReuse argLoop aritiesMap globalClassFields curBound curAlive false typedExpr
          rawTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound typedExpr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy rawTy raw
    arrInferredElem = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.arr) of
      Array elemT -> case unwrapType elemT of
        Record (Row _ Nothing) -> Just elemT
        _ -> Nothing
      _ -> Nothing
    refineElTy rawElTy = case unwrapType rawElTy, arrInferredElem of
      Any, Just recTy -> recTy
      TypeVar _, Just recTy -> recTy
      _, _ -> rawElTy
    allOtherFvs = Set.union (freeVariables spec.fExpr) (Set.union (freeVariables emptyBody) (freeVariables combineExpr))
    borrowedArrRefMb = case localVarName spec.arr of
      Just nm
        | codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.arr) == "crate::UnknownType"
        , not (Map.member nm reuseContext.unboxedVars)
        , not (Map.member nm reuseContext.unboxedRecStateVars)
        , not (Map.member nm reuseContext.directRecPtrVars)
        , not (Map.member nm reuseContext.intArraySliceVars)
        , not (Map.member nm reuseContext.numArraySliceVars)
        , not (Map.member nm reuseContext.boxedArraySliceVars)
        , not (Map.member nm reuseContext.adtArraySliceVars)
        , not (Map.member nm reuseContext.intSTArrVars)
        , not (Map.member nm reuseContext.snocVecParams)
        , not (Map.member nm reuseContext.stackListParams)
        , not (Map.member nm reuseContext.twoListQueues)
        , not (Map.member nm reuseContext.worklistTupleParams)
        , not (Map.member nm reuseContext.borrowedTupleVars)
        , not (Map.member nm reuseContext.linearLoopMaps)
        , not (Map.member nm reuseContext.flatMapVars)
        , not (Map.member nm reuseContext.intRefVars)
        , not (Set.member nm reuseContext.borrowedAdtVars)
        , not (Set.member nm reuseContext.borrowedRcAdtVars)
        , not (Set.member nm reuseContext.borrowedStrVars) ->
            Just (if Set.member nm reuseContext.borrowedRefValVars then nm else "&" <> nm)
      _ -> Nothing
    arrBindDecl = case borrowedArrRefMb of
      Just refExpr -> "let __ct_arr: &crate::UnknownType = " <> refExpr <> ";"
      Nothing -> "let __ct_arr = " <> boxToWithAlive baseCtx Any bound (Set.union alive allOtherFvs) spec.arr <> ";"
    arrRefArg = case borrowedArrRefMb of
      Just _ -> "__ct_arr"
      Nothing -> "&__ct_arr"
  case classifyAssocMonoid emptyBody combineExpr of
    Just monoidKind ->
      let
        isBool = case monoidKind of
          AssocBoolAnd -> true
          AssocBoolOr -> true
          _ -> false
        accTy = if isBool then Boolean else Int
        accTyStr = if isBool then "bool" else "i64"
        initVal = case monoidKind of
          AssocIntAdd -> "0_i64"
          AssocIntMul -> "1_i64"
          AssocIntBitAnd -> "-1_i64"
          AssocIntBitOr -> "0_i64"
          AssocIntBitXor -> "0_i64"
          AssocBoolAnd -> "true"
          AssocBoolOr -> "false"
        updateAcc vExpr = case monoidKind of
          AssocIntAdd -> "__ct_acc = ((__ct_acc as i32).wrapping_add((" <> vExpr <> ") as i32)) as i64;"
          AssocIntMul -> "__ct_acc = purust_core::int_mul(__ct_acc, " <> vExpr <> ");"
          AssocIntBitAnd -> "__ct_acc = ((__ct_acc as i32) & ((" <> vExpr <> ") as i32)) as i64;"
          AssocIntBitOr -> "__ct_acc = ((__ct_acc as i32) | ((" <> vExpr <> ") as i32)) as i64;"
          AssocIntBitXor -> "__ct_acc = ((__ct_acc as i32) ^ ((" <> vExpr <> ") as i32)) as i64;"
          AssocBoolAnd -> "{ let __ct_v: bool = " <> vExpr <> "; __ct_acc = __ct_acc && __ct_v; }"
          AssocBoolOr -> "{ let __ct_v: bool = " <> vExpr <> "; __ct_acc = __ct_acc || __ct_v; }"
        loopBody = case extractDirectAbsParams arity spec.fExpr of
          Just (Tuple params body) ->
            let
              argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.fExpr)
              idxParam = if spec.withIndex then fromMaybe "_" (Array.index params 0) else "_"
              elParam = fromMaybe "_" (Array.index params (if spec.withIndex then 1 else 0))
              elTy = refineElTy (fromMaybe Any (Array.index argTys (if spec.withIndex then 1 else 0)))
              b0 = if spec.withIndex && idxParam /= "_" then Map.insert idxParam Int bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy b0 else b0
              outerFree = Set.delete elParam (Set.delete idxParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete idxParam (Set.union alive outerFree))
              elIsValueRepr = codegenExprTypeWithValueEnums valueEnums currentMod true elTy == "crate::UnknownType"
              canBorrowRefVal = elParam /= "_" && elIsValueRepr && onlyRecordPropReads elParam body
              stepReuse = if canBorrowRefVal then baseCtx { borrowedRefValVars = Set.insert elParam baseCtx.borrowedRefValVars } else baseCtx
              valCodeOwned = boxToWithAlive baseCtx accTy loopBound loopAlive body
              valCodeBorrowed = boxToWithAlive stepReuse accTy loopBound loopAlive body
              bindIdx = if spec.withIndex && idxParam /= "_" then "            let mut " <> idxParam <> ": i64 = __ct_i as i64;\n" else ""
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __ct_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__ct_el)" <> ";\n" else ""
              bindElNum = if elParam /= "_" then if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __ct_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__ct_el)" <> ";\n" else ""
              bindElSlice =
                if elParam == "_" then ""
                else if canBorrowRefVal then "            let " <> elParam <> ": &crate::UnknownType = __ct_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__ct_el.clone()" <> ";\n"
              bindElIter = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__ct_el" <> ";\n" else ""
              sliceValCode = if canBorrowRefVal then valCodeBorrowed else valCodeOwned
              mkForLoop header bindCode vCode =
                header <> "\n" <> bindIdx <> bindCode <> "            " <> updateAcc vCode <> "\n        }"
              int32Loop =
                if spec.withIndex then
                  mkForLoop "        for (__ct_i, &__ct_el32) in __ct_ints.iter().enumerate() {\n            let __ct_el: i64 = __ct_el32 as i64;" bindElInt valCodeOwned
                else
                  mkForLoop "        for &__ct_el32 in __ct_ints.iter() {\n            let __ct_el: i64 = __ct_el32 as i64;" bindElInt valCodeOwned
              intLoop =
                if spec.withIndex then
                  mkForLoop "        for (__ct_i, &__ct_el) in __ct_ints.iter().enumerate() {" bindElInt valCodeOwned
                else
                  mkForLoop "        for &__ct_el in __ct_ints.iter() {" bindElInt valCodeOwned
              numLoop =
                if spec.withIndex then
                  mkForLoop "        for (__ct_i, &__ct_el) in __ct_nums.iter().enumerate() {" bindElNum valCodeOwned
                else
                  mkForLoop "        for &__ct_el in __ct_nums.iter() {" bindElNum valCodeOwned
              sliceLoop =
                if spec.withIndex then
                  mkForLoop "        for (__ct_i, __ct_el) in __ct_vals.iter().enumerate() {" bindElSlice sliceValCode
                else
                  mkForLoop "        for __ct_el in __ct_vals.iter() {" bindElSlice sliceValCode
              iterLoop =
                if spec.withIndex then
                  mkForLoop "        for (__ct_i, __ct_el) in __ct_arr.array_iter().enumerate() {" bindElIter valCodeOwned
                else
                  mkForLoop "        for __ct_el in __ct_arr.array_iter() {" bindElIter valCodeOwned
              useScalarFast = unwrapType elTy == Int || unwrapType elTy == Number || unwrapType elTy == Any
              useCtClos = String.length valCodeOwned > 180
                && not (String.contains (Pattern "return ") valCodeOwned)
                && not (String.contains (Pattern "break '") valCodeOwned)
                && not (String.contains (Pattern "continue '") valCodeOwned)
            in
              if useCtClos then
                let idxArgDecl = if spec.withIndex then "__ct_i: usize, " else ""
                    idxCall = if spec.withIndex then "__ct_i, " else ""
                    iterSuffix = if spec.withIndex then ".enumerate()" else ""
                    bindElClos =
                      if canBorrowRefVal then if elParam /= "_" then "            let " <> elParam <> " = __ct_el;\n" else ""
                      else if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__ct_el.clone()" <> ";\n" else ""
                    vExpr = if canBorrowRefVal then valCodeBorrowed else valCodeOwned
                in "    let mut __ct_step = |mut __ct_acc: " <> accTyStr <> ", " <> idxArgDecl <> "__ct_el: &crate::UnknownType| -> " <> accTyStr <> " {\n" <> bindIdx <> bindElClos <> "        " <> updateAcc vExpr <> "\n        __ct_acc\n    };\n" <>
                   "    if let std::option::Option::Some(__ct_vals) = __ct_arr.boxed_array_slice_now() {\n" <>
                   "        for " <> (if spec.withIndex then "(__ct_i, __ct_el)" else "__ct_el") <> " in __ct_vals.iter()" <> iterSuffix <> " { __ct_acc = __ct_step(__ct_acc, " <> idxCall <> "__ct_el); }\n" <>
                   "    } else {\n" <>
                   "        for " <> (if spec.withIndex then "(__ct_i, __ct_el)" else "__ct_el") <> " in __ct_arr.array_iter()" <> iterSuffix <> " { __ct_acc = __ct_step(__ct_acc, " <> idxCall <> "&__ct_el); }\n" <>
                   "    }\n"
              else if useScalarFast then
                "    match purust_core::IntItemsRef::from(" <> arrRefArg <> ") {\n" <>
                (if unwrapType elTy == Int || unwrapType elTy == Any then "        purust_core::IntItemsRef::Ints32(__ct_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::IntItemsRef::Ints(__ct_ints) => {\n" <> intLoop <> "\n        }\n" else "") <>
                (if unwrapType elTy == Number || unwrapType elTy == Any then "        purust_core::IntItemsRef::Numbers(__ct_nums) => {\n" <> numLoop <> "\n        }\n" else "") <>
                "        purust_core::IntItemsRef::Boxed(__ct_vals) => {\n" <> sliceLoop <> "\n        }\n" <>
                "        _ => {\n" <> iterLoop <> "\n        },\n    }\n"
              else
                "    if let std::option::Option::Some(__ct_vals) = __ct_arr.boxed_array_slice_now() {\n" <> sliceLoop <> "\n    } else {\n" <> iterLoop <> "\n    }\n"
          Nothing ->
            let
              fnExpectedTy = if spec.withIndex then Func [ Int, Any ] accTy else Func [ Any ] accTy
              fnCode = boxToWithAlive baseCtx fnExpectedTy bound alive spec.fExpr
              callCode = if spec.withIndex then "(__ct_fn)(__ct_i as i64, __ct_el)" else "(__ct_fn)(__ct_el)"
            in
              "    let __ct_fn = " <> fnCode <> ";\n" <>
              (if spec.withIndex then
                "    for (__ct_i, __ct_el) in __ct_arr.array_iter().enumerate() {\n        " <> updateAcc callCode <> "\n    }\n"
              else
                "    for __ct_el in __ct_arr.array_iter() {\n        " <> updateAcc callCode <> "\n    }\n")
        code = "{\n    " <> arrBindDecl <> "\n    let mut __ct_acc: " <> accTyStr <> " = " <> initVal <> ";\n" <> loopBody <> "    __ct_acc\n}"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy code)

    Nothing ->
      -- Non-associative or general semigroup (e.g. IEEE-754 Number, String, records, ADTs):
      -- preserve Data.Traversable.traverseArrayImpl's exact balanced binary tree splits.
      let
        rawRetTy =
          let eTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound emptyBody)
          in if eTy /= Any then eTy else unwrapType appTy
        retTy = case rawRetTy of
          Int -> Int
          Number -> Number
          Boolean -> Boolean
          Char -> Char
          String -> String
          _ -> Any
        retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true retTy
        emptyAlive = Set.union alive (Set.union (freeVariables spec.fExpr) (freeVariables combineExpr))
        emptyCode = boxToWithAlive baseCtx retTy bound emptyAlive emptyBody
        combineAlive = Set.union alive (freeVariables spec.fExpr)
        combineSetupAndFn = case extractDirectAbsParams 2 combineExpr of
          Just (Tuple [ pA, pB ] cBody) ->
            let
              b0 = if pA /= "_" then Map.insert pA retTy bound else bound
              cBound = if pB /= "_" then Map.insert pB retTy b0 else b0
              cOuter = Set.delete pA (Set.delete pB (freeVariables cBody))
              cAlive = Set.delete pA (Set.delete pB (Set.union combineAlive cOuter))
              cCode = boxToWithAlive baseCtx retTy cBound cAlive cBody
              bindA = if pA /= "_" then "let mut " <> pA <> ": " <> retTyStr <> " = __ct_l; " else "drop(__ct_l); "
              bindB = if pB /= "_" then "let mut " <> pB <> ": " <> retTyStr <> " = __ct_r; " else "drop(__ct_r); "
            in { setup: "", fnCode: "|__ct_l: " <> retTyStr <> ", __ct_r: " <> retTyStr <> "| -> " <> retTyStr <> " { " <> bindA <> bindB <> cCode <> " }" }
          _ ->
            let cFn = boxToWithAlive baseCtx (Func [ retTy, retTy ] retTy) bound combineAlive combineExpr
            in { setup: "        let __ct_cfn = " <> cFn <> ";\n", fnCode: "|__ct_l: " <> retTyStr <> ", __ct_r: " <> retTyStr <> "| -> " <> retTyStr <> " { (__ct_cfn)(__ct_l, __ct_r) }" }
        evalSetupAndFn = case extractDirectAbsParams arity spec.fExpr of
          Just (Tuple params body) ->
            let
              argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.fExpr)
              idxParam = if spec.withIndex then fromMaybe "_" (Array.index params 0) else "_"
              elParam = fromMaybe "_" (Array.index params (if spec.withIndex then 1 else 0))
              elTy = refineElTy (fromMaybe Any (Array.index argTys (if spec.withIndex then 1 else 0)))
              b0 = if spec.withIndex && idxParam /= "_" then Map.insert idxParam Int bound else bound
              fBound = if elParam /= "_" then Map.insert elParam elTy b0 else b0
              fOuter = Set.delete elParam (Set.delete idxParam (freeVariables body))
              fAlive = Set.delete elParam (Set.delete idxParam (Set.union alive (Set.union (freeVariables combineExpr) fOuter)))
              fCode = boxToWithAlive baseCtx retTy fBound fAlive body
              bindIdx = if spec.withIndex && idxParam /= "_" then "let mut " <> idxParam <> ": i64 = __ct_i as i64; " else ""
              bindEl = if elParam /= "_" then "let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__ct_arr.array_get(__ct_i)" <> "; " else ""
            in { setup: "", fnCode: "|__ct_i: usize| -> " <> retTyStr <> " { " <> bindIdx <> bindEl <> fCode <> " }" }
          Nothing ->
            let
              fnExpectedTy = if spec.withIndex then Func [ Int, Any ] retTy else Func [ Any ] retTy
              fFn = boxToWithAlive baseCtx fnExpectedTy bound (Set.union alive (freeVariables combineExpr)) spec.fExpr
              callCode = if spec.withIndex then "(__ct_ffn)(__ct_i as i64, __ct_arr.array_get(__ct_i))" else "(__ct_ffn)(__ct_arr.array_get(__ct_i))"
            in { setup: "        let __ct_ffn = " <> fFn <> ";\n", fnCode: "|__ct_i: usize| -> " <> retTyStr <> " { " <> callCode <> " }" }
        recHelper =
          "    fn __ct_rec<F: Fn(usize) -> " <> retTyStr <> ", C: Fn(" <> retTyStr <> ", " <> retTyStr <> ") -> " <> retTyStr <> ">(f: &F, c: &C, lo: usize, len: usize) -> " <> retTyStr <> " {\n" <>
          "        match len {\n" <>
          "            1 => f(lo),\n" <>
          "            2 => c(f(lo), f(lo + 1)),\n" <>
          "            3 => c(c(f(lo), f(lo + 1)), f(lo + 2)),\n" <>
          "            _ => {\n" <>
          "                let pivot = (len / 4) * 2;\n" <>
          "                c(__ct_rec(f, c, lo, pivot), __ct_rec(f, c, lo + pivot, len - pivot))\n" <>
          "            }\n" <>
          "        }\n" <>
          "    }\n"
        code =
          "{\n" <>
          "    " <> arrBindDecl <> "\n" <>
          "    let __ct_len = __ct_arr.array_len();\n" <>
          "    if __ct_len == 0 {\n" <>
          "        " <> emptyCode <> "\n" <>
          "    } else {\n" <>
          recHelper <>
          evalSetupAndFn.setup <>
          combineSetupAndFn.setup <>
          "        let __ct_eval = " <> evalSetupAndFn.fnCode <> ";\n" <>
          "        let __ct_comb = " <> combineSetupAndFn.fnCode <> ";\n" <>
          "        __ct_rec(&__ct_eval, &__ct_comb, 0, __ct_len)\n" <>
          "    }\n" <>
          "}"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy retTy code)
