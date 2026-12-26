-- | Key-order comparators, pure key equality, stack-list/linear-map matchers, and unboxed return adapters.
module Purust.CodeGen.Ir.KeyOrd
  ( keyOrdValueCmpBody
  , keyOrdTupleRefCmpBody
  , emitStackTupleKeyPart
  , foldHashMapKeyRustType
  , foldHashMapKeyExprs
  , isStateIdAppExpr
  , allDirectRecPropsValid
  , countDirectPropReads
  , hasLitRecordMentioning
  , eqPureKeyExpr
  , matchIntRefRead
  , matchScalarRefRead
  , collectAppSpine
  , matchLinearLetUpdate
  , isStackMod
  , stackUpdateHasSame
  , stackUpdateFreeVars
  , boxedTyForUnboxed
  , unboxRet
  , refinedRetMatchesUnboxed
  , varUsedOnlyAsOrdTupleIntIntKey
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, fieldBase, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (LinearLoopMapInfo, LinearLoopMapKind(..), ReuseContext, StackAdtSpec, StackListUpdate(..), UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics

keyOrdValueCmpBody :: String -> Int -> KeyOrd -> String -> String -> String
keyOrdValueCmpBody tupleRust depth kind a b = case kind of
  OrdInt -> a <> ".unwrap_int().cmp(&" <> b <> ".unwrap_int())"
  OrdString -> a <> ".unwrap_string_ref().cmp(" <> b <> ".unwrap_string_ref())"
  OrdNumber ->
    "{ let __x = " <> a <> ".unwrap_number(); let __y = " <> b <> ".unwrap_number(); if __x < __y { std::cmp::Ordering::Less } else if __x == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }"
  OrdTuple ka kb ->
    let s = show depth
        a0 = "__a0_" <> s
        a1 = "__a1_" <> s
        b0 = "__b0_" <> s
        b1 = "__b1_" <> s
    in "{ let " <> tupleRust <> "::Tuple(ref " <> a0 <> ", ref " <> a1 <> ") = *" <> a <> ".unwrap_class::<" <> tupleRust <> ">(); let " <> tupleRust <> "::Tuple(ref " <> b0 <> ", ref " <> b1 <> ") = *" <> b <> ".unwrap_class::<" <> tupleRust <> ">(); " <>
       keyOrdValueCmpBody tupleRust (depth + 1) ka a0 b0 <> ".then_with(|| " <> keyOrdValueCmpBody tupleRust (depth + 1) kb a1 b1 <> ") }"

keyOrdTupleRefCmpBody :: String -> KeyOrd -> KeyOrd -> String -> String -> String
keyOrdTupleRefCmpBody tupleRust ka kb kRef vRef =
  "{ let " <> tupleRust <> "::Tuple(ref __a0_0, ref __a1_0) = *" <> kRef <> "; let " <> tupleRust <> "::Tuple(ref __b0_0, ref __b1_0) = *" <> vRef <> ".unwrap_class::<" <> tupleRust <> ">(); " <>
  keyOrdValueCmpBody tupleRust 1 ka "__a0_0" "__b0_0" <> ".then_with(|| " <> keyOrdValueCmpBody tupleRust 1 kb "__a1_0" "__b1_0" <> ") }"

emitStackTupleKeyPart
  :: String
  -> (ExprType -> Set.Set String -> NeutralExpr -> String)
  -> KeyOrd
  -> String
  -> String
  -> String
  -> Set.Set String
  -> NeutralExpr
  -> { bind :: String, tyStr :: String, cmpExpr :: String }
emitStackTupleKeyPart tupleRust emitBoxed kind varName fieldExpr otherValRef argAlive expr = case kind of
  OrdInt ->
    { bind: "let " <> varName <> ": i64 = " <> emitBoxed Int argAlive expr <> "; "
    , tyStr: "i64"
    , cmpExpr: fieldExpr <> ".cmp(&" <> otherValRef <> ".unwrap_int())"
    }
  OrdNumber ->
    { bind: "let " <> varName <> ": f64 = " <> emitBoxed Number argAlive expr <> "; "
    , tyStr: "f64"
    , cmpExpr: "{ let __y = " <> otherValRef <> ".unwrap_number(); if " <> fieldExpr <> " < __y { std::cmp::Ordering::Less } else if " <> fieldExpr <> " == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }"
    }
  OrdString ->
    { bind: "let " <> varName <> ": purust_core::PursString = " <> emitBoxed String argAlive expr <> "; "
    , tyStr: "purust_core::PursString"
    , cmpExpr: fieldExpr <> ".as_str().cmp(" <> otherValRef <> ".unwrap_string_ref())"
    }
  other ->
    { bind: "let " <> varName <> ": crate::UnknownType = " <> emitBoxed Any argAlive expr <> "; "
    , tyStr: "crate::UnknownType"
    , cmpExpr: keyOrdValueCmpBody tupleRust 1 other ("(&" <> fieldExpr <> ")") otherValRef
    }

-- | Rust HashMap key type for exact-order hashable KeyOrds.
-- | `OrdNumber` is intentionally excluded because IEEE-754 `f64` violates
-- | total `Eq`/`Hash`/`Ord` (e.g. `NaN`, `-0.0 == +0.0`).
foldHashMapKeyRustType :: KeyOrd -> Maybe String
foldHashMapKeyRustType = case _ of
  OrdInt -> Just "i64"
  OrdString -> Just "String"
  OrdTuple OrdInt OrdInt -> Just "(i64, i64)"
  OrdTuple OrdInt OrdString -> Just "(i64, String)"
  OrdTuple OrdString OrdInt -> Just "(String, i64)"
  OrdTuple OrdString OrdString -> Just "(String, String)"
  _ -> Nothing

foldHashMapKeyExprs :: String -> KeyOrd -> Boolean -> String -> Maybe String -> { refExpr :: String, ownedExpr :: String }
foldHashMapKeyExprs tupleRust keyKind hasStackTuple keyRef mbUnboxedPair = case keyKind of
  OrdInt -> { refExpr: "&__mk_k", ownedExpr: "__mk_k" }
  OrdString -> { refExpr: keyRef, ownedExpr: "(" <> keyRef <> ").to_owned()" }
  OrdTuple ka kb ->
    if hasStackTuple then
      { refExpr: "&__mk_kt", ownedExpr: "__mk_kt" }
    else case ka, kb, mbUnboxedPair of
      OrdInt, OrdInt, Just uVar -> { refExpr: "&" <> uVar, ownedExpr: uVar }
      _, _, _ ->
        let unwrapPart k var = case k of
              OrdInt -> var <> ".unwrap_int()"
              _ -> var <> ".unwrap_string_ref().to_owned()"
            pairE = "{ let " <> tupleRust <> "::Tuple(ref __p0, ref __p1) = *" <> keyRef <> "; (" <> unwrapPart ka "__p0" <> ", " <> unwrapPart kb "__p1" <> ") }"
        in { refExpr: "&(" <> pairE <> ")", ownedExpr: pairE }
  _ -> { refExpr: keyRef, ownedExpr: keyRef }

-- | Replace whole identifiers only: `purs_local_6` must not match inside
-- | `purs_local_6_rec_0`. Used when a rewritten closure body must reference a
-- | pre-cloned capture binding.

isStateIdAppExpr :: String -> ReuseContext -> NeutralExpr -> Boolean
isStateIdAppExpr currentMod reuseContext e = case directCallName currentMod e of
  Just nm | Set.member nm reuseContext.localStateIdApps -> true
  _ -> case stripCodegenWrappers e of
    NeutralExpr (App fn args)
      | [ a0 ] <- NonEmptyArray.toArray args
      , directCallName currentMod fn == Just "Control_Monad_State_Trans_applicativeStateT"
      , directCallName currentMod a0 == Just "Data_Identity_monadIdentity" -> true
    _ -> false

allDirectRecPropsValid :: String -> Set.Set String -> NeutralExpr -> Boolean
allDirectRecPropsValid targetVar allowedFields = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Accessor base (GetProp k) | localVarName base == Just targetVar -> Set.member k allowedFields
    Local mbId lvl -> identOf mbId lvl /= targetVar
    EffectDefer _ -> not (exprMentionsVar targetVar e)
    Let mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
    EffectBind mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
    Abs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) (NonEmptyArray.toArray ps) then true
      else not (exprMentionsVar targetVar e)
    UncurriedAbs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    UncurriedEffectAbs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    LetRec _ bs _ ->
      if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) (NonEmptyArray.toArray bs) then true
      else not (exprMentionsVar targetVar e)
    _ -> Array.all go (exprChildren e)

countDirectPropReads :: String -> NeutralExpr -> Int
countDirectPropReads targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Accessor base (GetProp _) | localVarName base == Just targetVar -> 1
    Let mbId lvl v b -> go v + (if identOf mbId lvl == targetVar then 0 else go b)
    EffectBind mbId lvl v b -> go v + (if identOf mbId lvl == targetVar then 0 else go b)
    Abs _ _ -> 0
    UncurriedAbs _ _ -> 0
    UncurriedEffectAbs _ _ -> 0
    EffectDefer _ -> 0
    LetRec _ _ _ -> 0
    _ -> Array.foldl (\acc c -> acc + go c) 0 (exprChildren e)

hasLitRecordMentioning :: String -> NeutralExpr -> Boolean
hasLitRecordMentioning targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Lit (LitRecord props) -> Array.any (\(Prop _ v) -> exprMentionsVar targetVar v) props
    Let mbId lvl v b -> go v || (identOf mbId lvl /= targetVar && go b)
    EffectBind mbId lvl v b -> go v || (identOf mbId lvl /= targetVar && go b)
    Abs _ _ -> false
    UncurriedAbs _ _ -> false
    UncurriedEffectAbs _ _ -> false
    EffectDefer _ -> false
    LetRec _ _ _ -> false
    _ -> Array.any go (exprChildren e)

eqPureKeyExpr :: NeutralExpr -> NeutralExpr -> Boolean
eqPureKeyExpr a b = case stripCodegenWrappers a, stripCodegenWrappers b of
  NeutralExpr (Local m1 l1), NeutralExpr (Local m2 l2) ->
    let n1 = case m1 of
          Just (Ident s) -> sanitizeIdent s
          Nothing -> "lvl_" <> show (unwrap l1)
        n2 = case m2 of
          Just (Ident s) -> sanitizeIdent s
          Nothing -> "lvl_" <> show (unwrap l2)
    in n1 == n2
  NeutralExpr (Var q1), NeutralExpr (Var q2) -> q1 == q2
  NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
  NeutralExpr (Lit (LitString x)), NeutralExpr (Lit (LitString y)) -> x == y
  NeutralExpr (Lit (LitBoolean x)), NeutralExpr (Lit (LitBoolean y)) -> x == y
  NeutralExpr (Lit (LitChar x)), NeutralExpr (Lit (LitChar y)) -> x == y
  NeutralExpr (Accessor b1 (GetProp k1)), NeutralExpr (Accessor b2 (GetProp k2)) ->
    k1 == k2 && eqPureKeyExpr b1 b2
  NeutralExpr (Accessor b1 (GetCtorField q1 _ _ c1 _ i1)), NeutralExpr (Accessor b2 (GetCtorField q2 _ _ c2 _ i2)) ->
    q1 == q2 && c1 == c2 && i1 == i2 && eqPureKeyExpr b1 b2
  _, _ -> false

matchIntRefRead :: String -> ReuseContext -> NeutralExpr -> Maybe String
matchIntRefRead currentMod reuseContext expr = case stripCodegenWrappers expr of
  NeutralExpr (EffectDefer inner) -> matchIntRefRead currentMod reuseContext inner
  NeutralExpr (PrimEffect (EffectRefRead refE)) ->
    localVarName refE >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
      Just h | h.isST -> Just h.valVar
      _ -> Nothing
  NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
    Just "Control_Monad_ST_Internal_read", [ refE ] ->
      localVarName refE >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
        Just h | h.isST -> Just h.valVar
        _ -> Nothing
    Just "Effect_Ref_read", [ refE ] ->
      localVarName refE >>= \nm -> case Map.lookup nm reuseContext.intRefVars of
        Just h | not h.isST -> Just h.valVar
        _ -> Nothing
    _, _ -> Nothing
  _ -> Nothing

matchScalarRefRead :: String -> ReuseContext -> NeutralExpr -> Maybe { valVar :: String, scalarTy :: ExprType }
matchScalarRefRead currentMod reuseContext expr =
  let lookupRef isST refE = localVarName refE >>= \nm ->
        case Map.lookup nm reuseContext.intRefVars of
          Just h | h.isST == isST -> Just { valVar: h.valVar, scalarTy: Int }
          _ -> case Map.lookup nm reuseContext.valRefVars of
            Just h | h.isST == isST, Just sTy <- h.scalarTy -> Just { valVar: h.valVar, scalarTy: sTy }
            _ -> Nothing
  in case stripCodegenWrappers expr of
    NeutralExpr (EffectDefer inner) -> matchScalarRefRead currentMod reuseContext inner
    NeutralExpr (PrimEffect (EffectRefRead refE)) -> lookupRef true refE
    NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
      Just "Control_Monad_ST_Internal_read", [ refE ] -> lookupRef true refE
      Just "Effect_Ref_read", [ refE ] -> lookupRef false refE
      _, _ -> Nothing
    _ -> Nothing

-- | Collect nested `App` spine into `(headFn, allArgs)`.
collectAppSpine :: NeutralExpr -> Tuple NeutralExpr (Array NeutralExpr)
collectAppSpine = go []
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (App fn args) -> go (NonEmptyArray.toArray args <> acc) fn
    _ -> Tuple e acc

matchLinearLetUpdate
  :: String
  -> Map String KeyOrd
  -> Map String LinearLoopMapInfo
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { lm :: LinearLoopMapInfo }
matchLinearLetUpdate currentMod localOrdKinds linearMaps val body =
  if Map.isEmpty linearMaps then Nothing
  else
  let isRoKind k = k == LinearRoDenseIntMap || k == LinearRoStrHashMap
      findLm e = localVarName e >>= \nm -> case Map.lookup nm linearMaps of
        Just lm | not (isRoKind lm.kind) -> Just lm
        _ -> Nothing
      bodyFvs = freeVariables body
      checkMp expectedStr mp = do
        mpNm <- localVarName mp
        lm <- Map.lookup mpNm linearMaps
        if isRoKind lm.kind || (lm.kind == LinearStringMap || lm.kind == LinearStringIntMap) /= expectedStr || Set.member mpNm bodyFvs then Nothing else Just { lm }
      fromCall fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
        Just (MapInsert { keyKind: Just OrdInt, map: mp }) -> checkMp false mp
        Just (MapDelete { keyKind: Just OrdInt, map: mp }) -> checkMp false mp
        Just (MapInsert { keyKind: Just OrdString, map: mp }) -> checkMp true mp
        Just (MapDelete { keyKind: Just OrdString, map: mp }) -> checkMp true mp
        _ -> Nothing
  in case findLm val of
    Just lm -> case localVarName val of
      Just srcNm | not (Set.member srcNm bodyFvs) -> Just { lm }
      _ -> Nothing
    Nothing -> case stripCodegenWrappers val of
      NeutralExpr (App fn args) -> fromCall fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) -> fromCall fn args
      _ -> Nothing

isStackMod :: String -> StackAdtSpec -> Maybe ModuleName -> Boolean
isStackMod currentMod spec mbMod =
  mbMod == Just (ModuleName spec.adtModDotted) || (isNothing mbMod && currentMod == spec.adtMod)

stackUpdateHasSame :: StackListUpdate -> Boolean
stackUpdateHasSame = case _ of
  StackTail -> false
  StackSame -> true
  StackCons _ rest -> stackUpdateHasSame rest
  StackFoldrCons _ _ _ _ rest -> stackUpdateHasSame rest

stackUpdateFreeVars :: StackListUpdate -> Set String
stackUpdateFreeVars = case _ of
  StackTail -> Set.empty
  StackSame -> Set.empty
  StackCons h rest -> Set.union (freeVariables h) (stackUpdateFreeVars rest)
  StackFoldrCons arr _ elParam elemExpr rest ->
    Set.unions [ freeVariables arr, Set.delete elParam (freeVariables elemExpr), stackUpdateFreeVars rest ]

boxedTyForUnboxed :: UnboxedRetKind -> ExprType
boxedTyForUnboxed = case _ of
  UnboxedTuple _ _ -> ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
  UnboxedEither _ _ -> ADT "Either" [ "Data", "Either", "Either" ] []
  UnboxedEitherTuple _ _ _ -> ADT "Either" [ "Data", "Either", "Either" ] []
  UnboxedRightTupleUnpacked _ _ _ -> ADT "Either" [ "Data", "Either", "Either" ] []
  UnboxedMaybe _ -> ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  UnboxedMaybeRef -> ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  UnboxedMaybeStrRef -> ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  UnboxedMaybeAdtRef _ -> ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  UnboxedRecord _ -> Any
  UnboxedClosedRecord _ -> Any
  UnboxedScalarDelta _ -> Any
  UnboxedStrArray -> Any
  UnboxedAdt u -> u.origTy

unboxRet :: Map String String -> ValueEnums -> Map String (Array (Tuple String ExprType)) -> String -> UnboxedRetKind -> String -> String
unboxRet renames valueEnums globalClassFields currentMod uk code =
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
      maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      fromAny t v = boxUnbox renames valueEnums globalClassFields currentMod t Any v
  in case uk of
    UnboxedTuple t0 t1 ->
      "{ let __ub_t = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_t) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__ub_0, __ub_1)) => (" <> fromAny t0 "__ub_0" <> ", " <> fromAny t1 "__ub_1" <> "), std::result::Result::Err(__ub_r) => match __ub_r.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__ub_0, __ub_1) => (" <> fromAny t0 "__ub_0.clone()" <> ", " <> fromAny t1 "__ub_1.clone()" <> ") } } }"
    UnboxedEither lTy rTy ->
      let errVal v = if unwrapType lTy == Unit then "()" else fromAny lTy v
      in "{ let __ub_e = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_e) { std::result::Result::Ok(" <> eitherPrefix <> "Either::Right(__ub_r)) => std::result::Result::Ok(" <> fromAny rTy "__ub_r" <> "), std::result::Result::Ok(" <> eitherPrefix <> "Either::Left(__ub_l)) => std::result::Result::Err(" <> errVal "__ub_l" <> "), std::result::Result::Err(__ub_r) => match __ub_r.as_ref() { " <> eitherPrefix <> "Either::Right(__ub_r) => std::result::Result::Ok(" <> fromAny rTy "__ub_r.clone()" <> "), " <> eitherPrefix <> "Either::Left(__ub_l) => std::result::Result::Err(" <> errVal "__ub_l.clone()" <> ") } } }"
    UnboxedEitherTuple lTy t0 t1 ->
      let errVal v = if unwrapType lTy == Unit then "()" else fromAny lTy v
      in "{ let __ub_e = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_e) { std::result::Result::Ok(" <> eitherPrefix <> "Either::Right(__ub_r)) => { let __ub_t = __ub_r.unwrap_class_shared::<" <> tuplePrefix <> "Tuple>(); match std::rc::Rc::try_unwrap(__ub_t) { std::result::Result::Ok(" <> tuplePrefix <> "Tuple::Tuple(__ub_0, __ub_1)) => std::result::Result::Ok((" <> fromAny t0 "__ub_0" <> ", " <> fromAny t1 "__ub_1" <> ")), std::result::Result::Err(__ub_tr) => match __ub_tr.as_ref() { " <> tuplePrefix <> "Tuple::Tuple(__ub_0, __ub_1) => std::result::Result::Ok((" <> fromAny t0 "__ub_0.clone()" <> ", " <> fromAny t1 "__ub_1.clone()" <> ")) } } }, std::result::Result::Ok(" <> eitherPrefix <> "Either::Left(__ub_l)) => std::result::Result::Err(" <> errVal "__ub_l" <> "), std::result::Result::Err(__ub_r) => match __ub_r.as_ref() { " <> eitherPrefix <> "Either::Right(__ub_rv) => { let " <> tuplePrefix <> "Tuple::Tuple(ref __ub_0, ref __ub_1) = *__ub_rv.unwrap_class::<" <> tuplePrefix <> "Tuple>(); std::result::Result::Ok((" <> fromAny t0 "__ub_0.clone()" <> ", " <> fromAny t1 "__ub_1.clone()" <> ")) }, " <> eitherPrefix <> "Either::Left(__ub_l) => std::result::Result::Err(" <> errVal "__ub_l.clone()" <> ") } } }"
    UnboxedMaybe t ->
      "{ let __ub_m = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_m) { std::result::Result::Ok(" <> maybePrefix <> "Maybe::Just(__ub_v)) => std::option::Option::Some(" <> fromAny t "__ub_v" <> "), std::result::Result::Ok(" <> maybePrefix <> "Maybe::Nothing) => std::option::Option::None, std::result::Result::Err(__ub_r) => match __ub_r.as_ref() { " <> maybePrefix <> "Maybe::Just(__ub_v) => std::option::Option::Some(" <> fromAny t "__ub_v.clone()" <> "), " <> maybePrefix <> "Maybe::Nothing => std::option::Option::None } } }"
    UnboxedMaybeRef -> "compile_error!(\"purust internal error: unboxRet called for UnboxedMaybeRef\")"
    UnboxedMaybeStrRef -> "compile_error!(\"purust internal error: unboxRet called for UnboxedMaybeStrRef\")"
    UnboxedMaybeAdtRef _ -> "compile_error!(\"purust internal error: unboxRet called for UnboxedMaybeAdtRef\")"
    UnboxedRightTupleUnpacked _ _ _ -> "unreachable!()"
    UnboxedRecord fs ->
      let vals = map (\(Tuple k t) -> fromAny t ("(__ub_r).get_" <> fieldBase renames k <> "()")) fs
      in "{ let __ub_r = " <> code <> "; (" <> String.joinWith ", " vals <> (if Array.length vals == 1 then ",)" else ")") <> " }"
    UnboxedClosedRecord sn ->
      "{ let __ub_v = " <> code <> "; if let std::option::Option::Some(__ub_r) = purust_core::" <> sn <> "::borrow_from_value(&__ub_v) { (*__ub_r).clone() } else { *__ub_v.__purust_materialize_" <> sn <> "() } }"
    UnboxedScalarDelta _ -> "unreachable!()"
    UnboxedStrArray -> "purust_core::InlineStrArray::from_value(" <> code <> ")"
    UnboxedAdt _ ->
      "{ let __ub_a = " <> code <> "; match std::rc::Rc::try_unwrap(__ub_a) { std::result::Result::Ok(__ub_v) => __ub_v, std::result::Result::Err(__ub_r) => (*__ub_r).clone() } }"

refinedRetMatchesUnboxed :: ValueEnums -> String -> Map String ExprType -> ExprType -> UnboxedRetKind -> Boolean
refinedRetMatchesUnboxed valueEnums currentMod aritiesMap retTy uk =
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
      maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      repr = codegenExprTypeWithValueEnums valueEnums currentMod true retTy
  in case uk of
    UnboxedTuple _ _ ->
      repr == "std::rc::Rc<" <> tuplePrefix <> "Tuple>"
        && Map.member "Data_Tuple_Tuple" aritiesMap
    UnboxedEither _ _ ->
      repr == "std::rc::Rc<" <> eitherPrefix <> "Either>"
        && Map.member "Data_Either_Left" aritiesMap
        && Map.member "Data_Either_Right" aritiesMap
    UnboxedEitherTuple _ _ _ ->
      repr == "std::rc::Rc<" <> eitherPrefix <> "Either>"
        && Map.member "Data_Either_Left" aritiesMap
        && Map.member "Data_Either_Right" aritiesMap
        && Map.member "Data_Tuple_Tuple" aritiesMap
    UnboxedMaybe _ ->
      repr == "std::rc::Rc<" <> maybePrefix <> "Maybe>"
        && Map.member "Data_Maybe_Just" aritiesMap
        && Map.member "Data_Maybe_Nothing" aritiesMap
    UnboxedMaybeRef -> false
    UnboxedMaybeStrRef -> false
    UnboxedMaybeAdtRef _ -> false
    UnboxedStrArray -> repr == "crate::UnknownType"
    UnboxedAdt u -> repr == "std::rc::Rc<crate::" <> u.tyName <> ">"
    UnboxedClosedRecord _ -> repr == "crate::UnknownType"
    UnboxedScalarDelta _ -> false
    UnboxedRightTupleUnpacked _ _ _ -> false
    UnboxedRecord fs ->
      case unwrapType retTy of
        Record (Row ps Nothing) ->
          let sortedPs = Array.sortWith (\(Tuple k _) -> k) ps
              fieldOk (Tuple pk pTy) (Tuple fk fTy) =
                pk == fk &&
                  let pRepr = codegenExprTypeWithValueEnums valueEnums currentMod true pTy
                      fRepr = codegenExprTypeWithValueEnums valueEnums currentMod true fTy
                  in pRepr == fRepr || fRepr == "crate::UnknownType"
          in Array.length sortedPs == Array.length fs && Array.all identity (Array.zipWith fieldOk sortedPs fs)
        _ -> false

varUsedOnlyAsOrdTupleIntIntKey :: String -> Map String KeyOrd -> String -> NeutralExpr -> Boolean
varUsedOnlyAsOrdTupleIntIntKey currentMod localOrdKinds targetVar rootExpr =
  let identOf mbId lvl = case mbId of
        Just (Ident nm) -> sanitizeIdent nm
        Nothing -> "lvl_" <> show (unwrap lvl)
      matchCallOf e = case stripCodegenWrappers e of
        NeutralExpr (App f as) -> Just (Tuple f (NonEmptyArray.toArray as))
        NeutralExpr (UncurriedApp f as) -> Just (Tuple f as)
        _ -> Nothing
      hasKeyUse e =
        if not (Set.member targetVar (freeVariables e)) then false
        else case matchCallOf e >>= \(Tuple f as) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true f as of
          Just (MapLookup { keyKind: Just (OrdTuple OrdInt OrdInt), key }) | localVarName key == Just targetVar -> true
          Just (MapMember { keyKind: Just (OrdTuple OrdInt OrdInt), key }) | localVarName key == Just targetVar -> true
          Just (MapInsert { keyKind: Just (OrdTuple OrdInt OrdInt), key }) | localVarName key == Just targetVar -> true
          Just (MapDelete { keyKind: Just (OrdTuple OrdInt OrdInt), key }) | localVarName key == Just targetVar -> true
          _ -> case e of
            NeutralExpr (Let mbId lvl v b) -> hasKeyUse v || (identOf mbId lvl /= targetVar && hasKeyUse b)
            _ -> Array.any hasKeyUse (exprChildren e)
      onlySafe e =
        if not (Set.member targetVar (freeVariables e)) then true
        else case stripCodegenWrappers e of
          NeutralExpr (Local _ _) -> localVarName e /= Just targetVar
          NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ idx))
            | (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && currentMod == "Data_Tuple"))
            , sanitizeIdent cn == "Tuple" && (idx == 0 || idx == 1)
            , localVarName base == Just targetVar -> true
          NeutralExpr (Let mbId lvl v b) -> onlySafe v && (identOf mbId lvl == targetVar || onlySafe b)
          NeutralExpr (Abs _ _) -> false
          NeutralExpr (UncurriedAbs _ _) -> false
          NeutralExpr (UncurriedEffectAbs _ _) -> false
          NeutralExpr (LetRec _ _ _) -> false
          _ -> case matchCallOf e >>= \(Tuple f as) -> MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true f as of
            Just (MapLookup { keyKind: Just (OrdTuple OrdInt OrdInt), key, map: mp })
              | localVarName key == Just targetVar -> onlySafe mp
            Just (MapMember { keyKind: Just (OrdTuple OrdInt OrdInt), key, map: mp })
              | localVarName key == Just targetVar -> onlySafe mp
            Just (MapInsert { keyKind: Just (OrdTuple OrdInt OrdInt), key, val: v, map: mp })
              | localVarName key == Just targetVar -> onlySafe v && onlySafe mp
            Just (MapDelete { keyKind: Just (OrdTuple OrdInt OrdInt), key, map: mp })
              | localVarName key == Just targetVar -> onlySafe mp
            _ -> Array.all onlySafe (exprChildren e)
  in hasKeyUse rootExpr && onlySafe rootExpr
