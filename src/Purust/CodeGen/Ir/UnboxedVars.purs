-- | Local constructor/record helper discovery, fused-option matching, and unboxed variable access analysis.
module Purust.CodeGen.Ir.UnboxedVars
  ( copyScalarType
  , matchFusedOptCall
  , extractTupleCtorArgs
  , computeLocalCtorHelpers
  , matchUnboxedAdtCtorExpr
  , onlyCtorFieldOrTagReads
  , varUsesTagOrField
  , matchUnboxedVarAccess
  , unboxedAccessFieldTy
  , unboxedVarRefValExpr
  , unboxedVarStrRefExpr
  , computeLocalRecordHelpers
  , disjointTupleMoveVars
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), StackUnboxedAdt, StackUnboxedCtor, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums, isValueEnum)

copyScalarType :: ValueEnums -> String -> ExprType -> Boolean
copyScalarType enums current ty = case unwrapType ty of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  ADT _ fqn _ -> case Array.last fqn of
    Just name -> isValueEnum enums (if Array.length fqn < 2 then current else String.joinWith "_" (Array.dropEnd 1 fqn)) name
    Nothing -> false
  _ -> false

matchFusedOptCall :: String -> NeutralExpr -> Maybe FusedOptCall
matchFusedOptCall currentMod val =
  let isJustFn e = directCallName currentMod e == Just "Data_Maybe_Just"
      isNothingVal e = case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
        _ -> directCallName currentMod e == Just "Data_Maybe_Nothing"
      matchFnArgs fn args = case directCallName currentMod fn, args of
        Just "Data_Number_fromStringImpl", [ sArg, finArg, jArg, nArg ]
          | directCallName currentMod finArg == Just "Data_Number_isFinite"
          , isJustFn jArg
          , isNothingVal nArg -> Just (OptFromString sArg)
        Just "Data_Int_fromString", [ sArg ] ->
          Just (OptIntFromString (NeutralExpr (Lit (LitInt 10))) sArg)
        Just "Data_Int_fromStringAsImpl", [ jArg, nArg, rArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptIntFromString rArg sArg)
        Just "Data_String_CodeUnits_indexOf", [ patArg, sArg ] ->
          Just (OptStrIndexOf patArg sArg)
        Just "Data_String_CodeUnits__indexOf", [ jArg, nArg, patArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptStrIndexOf patArg sArg)
        Just "Data_String_CodeUnits_indexOf_prime", [ patArg, startArg, sArg ] ->
          Just (OptStrIndexOfStartingAt patArg startArg sArg)
        Just "Data_String_CodeUnits__indexOfStartingAt", [ jArg, nArg, patArg, startArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptStrIndexOfStartingAt patArg startArg sArg)
        Just "Data_String_CodeUnits_lastIndexOf", [ patArg, sArg ] ->
          Just (OptStrLastIndexOf patArg sArg)
        Just "Data_String_CodeUnits__lastIndexOf", [ jArg, nArg, patArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptStrLastIndexOf patArg sArg)
        Just "Data_String_CodeUnits_lastIndexOf_prime", [ patArg, startArg, sArg ] ->
          Just (OptStrLastIndexOfStartingAt patArg startArg sArg)
        Just "Data_String_CodeUnits__lastIndexOfStartingAt", [ jArg, nArg, patArg, startArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptStrLastIndexOfStartingAt patArg startArg sArg)
        Just "Data_Enum_charToEnum", [ nArg ] ->
          Just (OptCharToEnum nArg)
        Just "Data_String_CodeUnits_charAt", [ idxArg, sArg ] ->
          Just (OptCharAt idxArg sArg)
        Just "Data_String_CodeUnits__charAt", [ jArg, nArg, idxArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptCharAt idxArg sArg)
        Just "Data_Array_indexImpl", [ jArg, nArg, arrArg, idxArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptArrayIndex arrArg idxArg)
        Just "Data_Array__updateAt", [ jArg, nArg, idxArg, valArg, arrArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptArrayUpdateAt idxArg valArg arrArg)
        Just "Data_Array_updateAt", [ idxArg, valArg, arrArg ] ->
          Just (OptArrayUpdateAt idxArg valArg arrArg)
        Just "Data_Array_findIndexImpl", [ jArg, nArg, predArg, arrArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptArrayFindIndex predArg arrArg)
        Just "Data_Array_findIndex", [ predArg, arrArg ] ->
          Just (OptArrayFindIndex predArg arrArg)
        Just "Foreign_Object__lookup", [ nArg, jArg, keyArg, objArg ]
          | isNothingVal nArg && isJustFn jArg -> Just (OptForeignObjectLookup keyArg objArg)
        Just "Foreign_Object_lookup", [ keyArg, objArg ] ->
          Just (OptForeignObjectLookup keyArg objArg)
        _, _ -> Nothing
  in case stripCodegenWrappers val of
    NeutralExpr (App fn args) -> matchFnArgs fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> matchFnArgs fn args
    _ -> Nothing

extractTupleCtorArgs :: String -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
extractTupleCtorArgs currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident "Tuple") [ Tuple _ e0, Tuple _ e1 ])
    | (case mbMod of
        Just (ModuleName "Data.Tuple") -> true
        Nothing -> currentMod == "Data_Tuple"
        _ -> false) -> Just (Tuple e0 e1)
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Tuple_Tuple"
    , [ e0, e1 ] <- NonEmptyArray.toArray args -> Just (Tuple e0 e1)
  _ -> Nothing

-- | Collect small non-recursive same-module functions whose every leaf builds a
-- | saturated ADT constructor (e.g., `Either`/`Maybe`/`Tuple` step helpers) so
-- | `let x = helper args in branchOnTag(x)` can inline and eliminate intermediate
-- | ADT allocations via `inlineCtorBranchLet`.
computeLocalCtorHelpers
  :: String
  -> Map.Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
computeLocalCtorHelpers modNameStr aritiesMap groups =
  let
    allLeavesCtor depth e
      | depth <= 0 = false
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated _ _ _ _ _) -> true
          NeutralExpr (Fail _) -> true
          NeutralExpr (Let _ _ _ b) -> allLeavesCtor (depth - 1) b
          NeutralExpr (Branch pairs def) ->
            Array.all (\(Pair _ b) -> allLeavesCtor (depth - 1) b) (NonEmptyArray.toArray pairs)
              && allLeavesCtor (depth - 1) def
          _ -> false
    extractOne g =
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in case Map.lookup identName aritiesMap of
          Nothing -> Nothing
          Just fnTy ->
            let argTypes = extractAllArgTypes fnTy
                arity = Array.length argTypes
            in if rawNm == "main" || arity == 0 || not (exprSizeWithin 450 expr) then Nothing
               else case extractAbsParams arity expr of
                 Just (Tuple params body)
                   | allLeavesCtor 12 body ->
                       Just (Tuple identName { params: map sanitizeIdent (dedupArgs params), argTypes, body })
                 _ -> Nothing
      ) g.bindings
  in Map.fromFoldable (Array.concatMap extractOne groups)

matchUnboxedAdtCtorExpr :: String -> StackUnboxedAdt -> NeutralExpr -> Maybe { ctor :: StackUnboxedCtor, arg :: Maybe NeutralExpr }
matchUnboxedAdtCtorExpr currentMod ua expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident ctorNm) fields) ->
    let modName = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        ctorFqn = modName <> "_" <> sanitizeIdent ctorNm
    in Array.find (\c -> c.ctorFqn == ctorFqn && c.arity == Array.length fields) ua.ctors
         <#> \c -> { ctor: c, arg: map (\(Tuple _ v) -> v) (Array.index fields 0) }
  NeutralExpr (App fn args) -> do
    fnNm <- directCallName currentMod fn
    let as = NonEmptyArray.toArray args
    c <- Array.find (\x -> x.ctorFqn == fnNm && x.arity == Array.length as) ua.ctors
    pure { ctor: c, arg: Array.index as 0 }
  NeutralExpr (UncurriedApp fn args) -> do
    fnNm <- directCallName currentMod fn
    c <- Array.find (\x -> x.ctorFqn == fnNm && x.arity == Array.length args) ua.ctors
    pure { ctor: c, arg: Array.index args 0 }
  NeutralExpr (Var (Qualified mbMod (Ident ctorNm))) ->
    let modName = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        ctorFqn = modName <> "_" <> sanitizeIdent ctorNm
    in Array.find (\c -> c.ctorFqn == ctorFqn && c.arity == 0) ua.ctors
         <#> \c -> { ctor: c, arg: Nothing }
  _ -> Nothing

onlyCtorFieldOrTagReads :: String -> NeutralExpr -> Boolean
onlyCtorFieldOrTagReads targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident nm) -> sanitizeIdent nm
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) =
    if not (Set.member targetVar (freeVariables e)) then true
    else case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just targetVar -> true
      Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just targetVar -> true
      Local _ _ -> false
      Let mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
      _ -> Array.all go (exprChildren e)

varUsesTagOrField :: String -> NeutralExpr -> Boolean
varUsesTagOrField targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident nm) -> sanitizeIdent nm
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) =
    if not (Set.member targetVar (freeVariables e)) then false
    else case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just targetVar -> true
      Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just targetVar -> true
      Accessor base (GetProp _) | localVarName base == Just targetVar -> true
      Let mbId lvl v b -> go v || (identOf mbId lvl /= targetVar && go b)
      _ -> Array.any go (exprChildren e)

matchUnboxedVarAccess :: String -> Map String UnboxedRetKind -> NeutralExpr -> Maybe { varName :: String, kind :: UnboxedRetKind, path :: String }
matchUnboxedVarAccess currentMod unboxedVars expr = case stripCodegenWrappers expr of
  NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ idx)) ->
    let m = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        c = sanitizeIdent cn
    in case localVarName base >>= \nm -> map (Tuple nm) (Map.lookup nm unboxedVars) of
      Just (Tuple nm uk@(UnboxedTuple _ _)) | m == "Data_Tuple" && c == "Tuple" && (idx == 0 || idx == 1) ->
        Just { varName: nm, kind: uk, path: if idx == 0 then "t0" else "t1" }
      Just (Tuple nm uk@(UnboxedMaybe _)) | m == "Data_Maybe" && c == "Just" && idx == 0 ->
        Just { varName: nm, kind: uk, path: "some" }
      Just (Tuple nm UnboxedMaybeRef) | m == "Data_Maybe" && c == "Just" && idx == 0 ->
        Just { varName: nm, kind: UnboxedMaybeRef, path: "some" }
      Just (Tuple nm UnboxedMaybeStrRef) | m == "Data_Maybe" && c == "Just" && idx == 0 ->
        Just { varName: nm, kind: UnboxedMaybeStrRef, path: "some" }
      Just (Tuple nm uk@(UnboxedMaybeAdtRef _)) | m == "Data_Maybe" && c == "Just" && idx == 0 ->
        Just { varName: nm, kind: uk, path: "some" }
      Just (Tuple nm uk) | (case uk of
            UnboxedEither _ _ -> true
            UnboxedEitherTuple _ _ _ -> true
            _ -> false) && m == "Data_Either" && c == "Left" && idx == 0 ->
        Just { varName: nm, kind: uk, path: "left" }
      Just (Tuple nm uk) | (case uk of
            UnboxedEither _ _ -> true
            UnboxedEitherTuple _ _ _ -> true
            UnboxedRightTupleUnpacked _ _ _ -> true
            _ -> false) && m == "Data_Either" && c == "Right" && idx == 0 ->
        Just { varName: nm, kind: uk, path: "right" }
      Just (Tuple nm uk@(UnboxedAdt u)) | m == u.modName, Just fs <- Map.lookup c u.ctors, idx >= 0 && idx < Array.length fs ->
        Just { varName: nm, kind: uk, path: "adt:" <> c <> ":" <> show idx }
      _ ->
        if m == "Data_Tuple" && c == "Tuple" && (idx == 0 || idx == 1) then
          case stripCodegenWrappers base of
            NeutralExpr (Accessor innerBase (GetCtorField (Qualified iMbMod _) _ _ (Ident iCn) _ 0)) ->
              let im = case iMbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
              in if im == "Data_Either" && sanitizeIdent iCn == "Right" then
                   case localVarName innerBase >>= \nm -> map (Tuple nm) (Map.lookup nm unboxedVars) of
                     Just (Tuple nm uk@(UnboxedEitherTuple _ _ _)) ->
                       Just { varName: nm, kind: uk, path: if idx == 0 then "rt0" else "rt1" }
                     Just (Tuple nm uk@(UnboxedRightTupleUnpacked _ _ _)) ->
                       Just { varName: nm, kind: uk, path: if idx == 0 then "t0" else "t1" }
                     _ -> Nothing
                 else Nothing
            _ -> Nothing
        else Nothing
  _ -> Nothing

unboxedAccessFieldTy :: { varName :: String, kind :: UnboxedRetKind, path :: String } -> Maybe ExprType
unboxedAccessFieldTy acc = case acc.kind, acc.path of
  UnboxedTuple t0 _, "t0" -> Just t0
  UnboxedTuple _ t1, "t1" -> Just t1
  UnboxedRightTupleUnpacked _ t0 _, "t0" -> Just t0
  UnboxedRightTupleUnpacked _ _ t1, "t1" -> Just t1
  UnboxedEither lTy _, "left" -> Just lTy
  UnboxedEither _ rTy, "right" -> Just rTy
  UnboxedEitherTuple lTy _ _, "left" -> Just lTy
  UnboxedEitherTuple _ t0 _, "rt0" -> Just t0
  UnboxedEitherTuple _ _ t1, "rt1" -> Just t1
  UnboxedMaybe t, "some" -> Just t
  UnboxedMaybeRef, "some" -> Just Any
  UnboxedMaybeStrRef, "some" -> Just String
  UnboxedAdt u, path -> case String.split (Pattern ":") path of
    [ "adt", c, idxStr ] -> Int.fromString idxStr >>= \i -> Map.lookup c u.ctors >>= \fs -> Array.index fs i
    _ -> Nothing
  _, _ -> Nothing

-- | Borrow `&crate::UnknownType` directly from a field projection of an unboxed
-- | local without reboxing or moving the container.
unboxedVarRefValExpr
  :: ValueEnums
  -> String
  -> Map String UnboxedRetKind
  -> NeutralExpr
  -> Maybe { varName :: String, refExpr :: String }
unboxedVarRefValExpr valueEnums currentMod unboxedVars expr =
  case matchUnboxedVarAccess currentMod unboxedVars expr of
    Just acc ->
      let tupExpr = case acc.kind of
            UnboxedRightTupleUnpacked tv _ _ -> tv
            _ -> acc.varName
      in case acc.kind, acc.path of
        UnboxedMaybeRef, "some" ->
          Just { varName: acc.varName, refExpr: "(match " <> acc.varName <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() })" }
        _, _ -> do
          fTy <- unboxedAccessFieldTy acc
          guard (codegenExprTypeWithValueEnums valueEnums currentMod true fTy == "crate::UnknownType")
          refExpr <- case acc.path of
            "t0" -> Just ("(&" <> tupExpr <> ".0)")
            "t1" -> Just ("(&" <> tupExpr <> ".1)")
            "some" -> Just ("(match &" <> acc.varName <> " { std::option::Option::Some(ref __uf) => __uf, _ => unreachable!() })")
            "left" -> Just ("(match &" <> acc.varName <> " { std::result::Result::Err(ref __uf) => __uf, _ => unreachable!() })")
            "right" -> Just ("(match &" <> acc.varName <> " { std::result::Result::Ok(ref __uf) => __uf, _ => unreachable!() })")
            "rt0" -> Just ("(match &" <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => __uf, _ => unreachable!() })")
            "rt1" -> Just ("(match &" <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => __uf, _ => unreachable!() })")
            _ -> case acc.kind of
              UnboxedAdt u -> case String.split (Pattern ":") acc.path of
                [ "adt", c, idxStr ] -> do
                  idx <- Int.fromString idxStr
                  fs <- Map.lookup c u.ctors
                  let pat = String.joinWith ", " (Array.mapWithIndex (\i _ -> if i == idx then "ref __uf" else "_") fs)
                      fb = if Map.size u.ctors == 1 then "" else ", _ => unreachable!()"
                  pure ("(match &" <> acc.varName <> " { crate::" <> u.tyName <> "::" <> c <> "(" <> pat <> ") => __uf" <> fb <> " })")
                _ -> Nothing
              _ -> Nothing
          pure { varName: acc.varName, refExpr }
    Nothing -> case stripCodegenWrappers expr of
      NeutralExpr (Accessor base (GetProp k))
        | Just bNm <- localVarName base
        , Just (UnboxedRecord fs) <- Map.lookup bNm unboxedVars
        , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
        , Just (Tuple _ fTy) <- Array.index fs fIdx
        , codegenExprTypeWithValueEnums valueEnums currentMod true fTy == "crate::UnknownType" ->
            Just { varName: bNm, refExpr: "(&" <> bNm <> "." <> show fIdx <> ")" }
      _ -> Nothing

-- | Borrow `&str` directly from a field projection of an unboxed local
-- | (`Tuple`, `Maybe`, `Either`, `EitherTuple`, `RightTupleUnpacked`, `Adt`)
-- | without cloning or reboxing the container.
unboxedVarStrRefExpr
  :: ValueEnums
  -> String
  -> Map String UnboxedRetKind
  -> NeutralExpr
  -> Maybe { varName :: String, strRef :: String }
unboxedVarStrRefExpr valueEnums currentMod unboxedVars expr = do
  acc <- matchUnboxedVarAccess currentMod unboxedVars expr
  let tupExpr = case acc.kind of
        UnboxedRightTupleUnpacked tv _ _ -> tv
        _ -> acc.varName
      strOf fTy refVar =
        let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
        in if fRepr == "purust_core::PursString" || fRepr == "String" then Just (refVar <> ".as_str()")
           else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then Just (refVar <> ".unwrap_string_ref()")
           else Nothing
  case acc.kind, acc.path of
    UnboxedMaybeStrRef, "some" ->
      Just { varName: acc.varName, strRef: "{ match " <> acc.varName <> " { std::option::Option::Some(__f) => __f, _ => unreachable!() } }" }
    UnboxedMaybeRef, "some" ->
      Just { varName: acc.varName, strRef: "{ match " <> acc.varName <> " { std::option::Option::Some(__f) => __f.unwrap_string_ref(), _ => unreachable!() } }" }
    _, _ -> do
      fTy <- unboxedAccessFieldTy acc
      strRef <- case acc.path of
        "t0" -> strOf fTy ("(" <> tupExpr <> ").0")
        "t1" -> strOf fTy ("(" <> tupExpr <> ").1")
        "some" -> map (\fb -> "{ match &" <> acc.varName <> " { std::option::Option::Some(ref __f) => " <> fb <> ", _ => unreachable!() } }") (strOf fTy "__f")
        "left" -> map (\fb -> "{ match &" <> acc.varName <> " { std::result::Result::Err(ref __f) => " <> fb <> ", _ => unreachable!() } }") (strOf fTy "__f")
        "right" -> map (\fb -> "{ match &" <> acc.varName <> " { std::result::Result::Ok(ref __f) => " <> fb <> ", _ => unreachable!() } }") (strOf fTy "__f")
        "rt0" -> map (\fb -> "{ match &" <> acc.varName <> " { std::result::Result::Ok((ref __f, _)) => " <> fb <> ", _ => unreachable!() } }") (strOf fTy "__f")
        "rt1" -> map (\fb -> "{ match &" <> acc.varName <> " { std::result::Result::Ok((_, ref __f)) => " <> fb <> ", _ => unreachable!() } }") (strOf fTy "__f")
        _ -> case acc.kind of
          UnboxedAdt u -> case String.split (Pattern ":") acc.path of
            [ "adt", c, idxStr ] -> do
              idx <- Int.fromString idxStr
              fs <- Map.lookup c u.ctors
              fb <- strOf fTy "__f"
              let pat = String.joinWith ", " (Array.mapWithIndex (\i _ -> if i == idx then "ref __f" else "_") fs)
                  fbArm = if Map.size u.ctors == 1 then "" else ", _ => unreachable!()"
              pure ("{ match &" <> acc.varName <> " { crate::" <> u.tyName <> "::" <> c <> "(" <> pat <> ") => " <> fb <> fbArm <> " } }")
            _ -> Nothing
          _ -> Nothing
      pure { varName: acc.varName, strRef }

-- | Collect small same-module non-recursive helpers returning a record literal
-- | so `(helper args).field` can project directly without allocating a heap
-- | record (or closure when a lambda argument is applied inside the field).
computeLocalRecordHelpers
  :: String
  -> Map.Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, props :: Map.Map String NeutralExpr }
computeLocalRecordHelpers modNameStr aritiesMap groups =
  let
    isPureFieldVal (NeutralExpr syn) = case syn of
      Typed _ inner -> isPureFieldVal inner
      Syn.TypeApp inner _ -> isPureFieldVal inner
      Local _ _ -> true
      Var _ -> true
      Lit (LitArray xs) -> Array.all isPureFieldVal xs
      Lit (LitRecord ps) -> Array.all (\(Prop _ v) -> isPureFieldVal v) ps
      Lit _ -> true
      PrimUndefined -> true
      CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> isPureFieldVal v) fs
      Accessor b _ -> isPureFieldVal b
      PrimOp (Op1 _ a) -> isPureFieldVal a
      PrimOp (Op2 _ a b) -> isPureFieldVal a && isPureFieldVal b
      App fn args -> isJust (localVarName fn) && Array.all isPureFieldVal (NonEmptyArray.toArray args)
      _ -> false
    extractOne g =
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in case Map.lookup identName aritiesMap of
          Nothing -> Nothing
          Just fnTy ->
            let argTypes = extractAllArgTypes fnTy
                arity = Array.length argTypes
            in if rawNm == "main" || arity == 0 || not (exprSizeWithin 200 expr) then Nothing
               else case extractAbsParams arity expr of
                 Just (Tuple params body) -> case stripCodegenWrappers body of
                   NeutralExpr (Lit (LitRecord ps))
                     | not (Array.null ps)
                     , Array.all (\(Prop _ v) -> isPureFieldVal v) ps ->
                         Just (Tuple identName
                           { params: map sanitizeIdent (dedupArgs params)
                           , argTypes
                           , props: Map.fromFoldable (map (\(Prop k v) -> Tuple k v) ps)
                           })
                   _ -> Nothing
                 Nothing -> Nothing
      ) g.bindings
  in Map.fromFoldable (Array.concatMap extractOne groups)

-- | Scalarize a mutated `Int`-field record parameter of a top-level TCO loop
-- | (e.g. a StateT record updated on every step via `Update`) into scalar `i64`
-- | loop variables + a dirty flag, reconstructing the record only on loop exit.
disjointTupleMoveVars :: ValueEnums -> String -> Map String UnboxedRetKind -> Set String -> NeutralExpr -> Array NeutralExpr -> Set String
disjointTupleMoveVars valueEnums currentMod unboxedVars outerAlive curExpr laterExprs =
  if Map.isEmpty unboxedVars || Array.null laterExprs then Set.empty
  else
    let identOf mbId lvl = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        usage isRightUnpacked mbRecFields targetVar e@(NeutralExpr syn) = case syn of
          Typed _ inner -> usage isRightUnpacked mbRecFields targetVar inner
          Syn.TypeApp inner _ -> usage isRightUnpacked mbRecFields targetVar inner
          Accessor base (GetProp k)
            | Just fs <- mbRecFields
            , localVarName base == Just targetVar
            , Just idx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs ->
                Just { count: 1, fields: Set.singleton idx }
          Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ idx)
            | isNothing mbRecFields
            , not isRightUnpacked
            , localVarName base == Just targetVar
            , modName <- case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
            , modName == "Data_Tuple" && sanitizeIdent cn == "Tuple" && (idx == 0 || idx == 1) ->
                Just { count: 1, fields: Set.singleton idx }
            | isNothing mbRecFields
            , isRightUnpacked
            , modName <- case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
            , modName == "Data_Tuple" && sanitizeIdent cn == "Tuple" && (idx == 0 || idx == 1)
            , NeutralExpr (Accessor innerBase (GetCtorField (Qualified rMbMod _) _ _ (Ident rCn) _ 0)) <- stripCodegenWrappers base
            , rModName <- case rMbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
            , rModName == "Data_Either" && sanitizeIdent rCn == "Right"
            , localVarName innerBase == Just targetVar ->
                Just { count: 1, fields: Set.singleton idx }
          Local mbId lvl ->
            if identOf mbId lvl == targetVar then Nothing
            else Just { count: 0, fields: Set.empty }
          Abs _ _ ->
            if Set.member targetVar (freeVariables e) then Nothing else Just { count: 0, fields: Set.empty }
          UncurriedAbs _ _ ->
            if Set.member targetVar (freeVariables e) then Nothing else Just { count: 0, fields: Set.empty }
          UncurriedEffectAbs _ _ ->
            if Set.member targetVar (freeVariables e) then Nothing else Just { count: 0, fields: Set.empty }
          EffectDefer _ ->
            if Set.member targetVar (freeVariables e) then Nothing else Just { count: 0, fields: Set.empty }
          LetRec _ bs b ->
            let bsArr = NonEmptyArray.toArray bs
                shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) bsArr
            in if Array.any (\(Tuple _ v) -> Set.member targetVar (freeVariables v)) bsArr then Nothing
               else if shadowed then Just { count: 0, fields: Set.empty }
               else usage isRightUnpacked mbRecFields targetVar b
          Let mbId lvl v b -> do
            uv <- usage isRightUnpacked mbRecFields targetVar v
            if identOf mbId lvl == targetVar then Just uv
            else do
              ub <- usage isRightUnpacked mbRecFields targetVar b
              Just { count: uv.count + ub.count, fields: Set.union uv.fields ub.fields }
          EffectBind mbId lvl v b -> do
            uv <- usage isRightUnpacked mbRecFields targetVar v
            if identOf mbId lvl == targetVar then Just uv
            else do
              ub <- usage isRightUnpacked mbRecFields targetVar b
              Just { count: uv.count + ub.count, fields: Set.union uv.fields ub.fields }
          _ ->
            Array.foldl (\mbAcc ch -> do
              acc <- mbAcc
              u <- usage isRightUnpacked mbRecFields targetVar ch
              pure { count: acc.count + u.count, fields: Set.union acc.fields u.fields }
            ) (Just { count: 0, fields: Set.empty }) (exprChildren e)
        checkCandidate v isRightUnpacked t0 t1 =
          if Set.member v outerAlive then Nothing
          else do
            uCur <- usage isRightUnpacked Nothing v curExpr
            guard (uCur.count > 0)
            uLaters <- traverse (usage isRightUnpacked Nothing v) laterExprs
            let laterFields = Array.foldl (\s u -> Set.union s u.fields) Set.empty uLaters
                copy0 = copyScalarType valueEnums currentMod t0
                copy1 = copyScalarType valueEnums currentMod t1
            guard (copy0 || not (Set.member 0 uCur.fields && Set.member 0 laterFields))
            guard (copy1 || not (Set.member 1 uCur.fields && Set.member 1 laterFields))
            pure v
        checkRecordCandidate v fs =
          if Set.member v outerAlive then Nothing
          else do
            uCur <- usage false (Just fs) v curExpr
            guard (uCur.count > 0)
            uLaters <- traverse (usage false (Just fs) v) laterExprs
            let laterFields = Array.foldl (\s u -> Set.union s u.fields) Set.empty uLaters
            guard (Array.all (\(Tuple idx (Tuple _ fTy)) ->
              copyScalarType valueEnums currentMod fTy || not (Set.member idx uCur.fields && Set.member idx laterFields)
            ) (Array.mapWithIndex Tuple fs))
            pure v
        candidates = Array.mapMaybe (\(Tuple v uk) -> case uk of
          UnboxedTuple t0 t1 -> checkCandidate v false t0 t1
          UnboxedRightTupleUnpacked _ t0 t1 -> checkCandidate v true t0 t1
          UnboxedRecord fs -> checkRecordCandidate v fs
          _ -> Nothing
        ) (Map.toUnfoldable unboxedVars :: Array (Tuple String UnboxedRetKind))
    in Set.fromFoldable candidates
