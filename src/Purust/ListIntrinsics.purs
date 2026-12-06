module Purust.ListIntrinsics
  ( ListOrdKind(..)
  , ListEqKind(..)
  , ListCall(..)
  , hasStandardListAdt
  , emitListTypesRuntimeHelpers
  , emitListRuntimeHelpers
  , overrideListTypesBinding
  , overrideListBinding
  , matchListIntrinsicCall
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))

data ListOrdKind = ListOrdInt | ListOrdString
data ListEqKind = ListEqInt | ListEqString

data ListCall
  = ListLength { list :: NeutralExpr }
  | ListSortBy { cmpKind :: Maybe ListOrdKind, cmp :: NeutralExpr, list :: NeutralExpr }
  | ListGroupBy { eqKind :: Maybe ListEqKind, eq :: NeutralExpr, list :: NeutralExpr }
  | ListFoldlZipReverseSelf { foldFn :: NeutralExpr, init :: NeutralExpr, zipFn :: NeutralExpr, list :: NeutralExpr }
  | ListFoldlZip { foldFn :: NeutralExpr, init :: NeutralExpr, zipFn :: NeutralExpr, left :: NeutralExpr, right :: NeutralExpr }
  | ListFoldl { foldFn :: NeutralExpr, init :: NeutralExpr, list :: NeutralExpr }

stripWrappers :: NeutralExpr -> NeutralExpr
stripWrappers (NeutralExpr (Typed _ inner)) = stripWrappers inner
stripWrappers (NeutralExpr (TypeApp inner _)) = stripWrappers inner
stripWrappers expr = expr

hasStandardListAdt :: Array DataDecl -> Boolean
hasStandardListAdt decls =
  Array.any (\decl ->
    decl.name == "List"
      && Array.any (\c -> c.name == "Nil" && Array.null c.fields) decl.constructors
      && Array.any (\c -> c.name == "Cons" && Array.length c.fields == 2) decl.constructors
  ) decls

isVarIn :: String -> String -> String -> NeutralExpr -> Boolean
isVarIn currentMod modDotted targetName expr = case stripWrappers expr of
  NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
    let modUnder = String.replaceAll (Pattern ".") (Replacement "_") modDotted
    in nm == targetName && case mbMod of
      Just (ModuleName mn) -> mn == modDotted
      Nothing -> currentMod == modUnder
  _ -> false

isOrderingCtor :: String -> NeutralExpr -> Boolean
isOrderingCtor ctorName expr = case stripWrappers expr of
  NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Ordering")) _) _ _ (Ident nm) []) -> nm == ctorName
  NeutralExpr (Var (Qualified (Just (ModuleName "Data.Ordering")) (Ident nm))) -> nm == ctorName
  _ -> false

classifyListCmp :: String -> NeutralExpr -> Maybe ListOrdKind
classifyListCmp currentMod expr = case stripWrappers expr of
  NeutralExpr (Accessor dict (GetProp "compare"))
    | isVarIn currentMod "Data.Ord" "ordInt" dict -> Just ListOrdInt
    | isVarIn currentMod "Data.Ord" "ordString" dict -> Just ListOrdString
  NeutralExpr (App fn args) -> case NEA.toArray args of
    [ ltArg, eqArg, gtArg ]
      | isOrderingCtor "LT" ltArg && isOrderingCtor "EQ" eqArg && isOrderingCtor "GT" gtArg ->
          if isVarIn currentMod "Data.Ord" "ordIntImpl" fn then Just ListOrdInt
          else if isVarIn currentMod "Data.Ord" "ordStringImpl" fn then Just ListOrdString
          else Nothing
    _ -> Nothing
  _ -> Nothing

classifyListEq :: String -> NeutralExpr -> Maybe ListEqKind
classifyListEq currentMod expr
  | isVarIn currentMod "Data.Eq" "eqIntImpl" expr = Just ListEqInt
  | isVarIn currentMod "Data.Eq" "eqStringImpl" expr = Just ListEqString
  | otherwise = case stripWrappers expr of
      NeutralExpr (Accessor dict (GetProp "eq"))
        | isVarIn currentMod "Data.Eq" "eqInt" dict -> Just ListEqInt
        | isVarIn currentMod "Data.Eq" "eqString" dict -> Just ListEqString
      _ -> Nothing

localIdentName :: NeutralExpr -> Maybe String
localIdentName expr = case stripWrappers expr of
  NeutralExpr (Local (Just (Ident n)) _) -> Just n
  _ -> Nothing

matchFoldlList :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { foldFn :: NeutralExpr, init :: NeutralExpr, list :: NeutralExpr }
matchFoldlList currentMod fn args = case stripWrappers fn, args of
  NeutralExpr (Accessor dict (GetProp "foldl")), [ foldFn, init, list ]
    | isVarIn currentMod "Data.List.Types" "foldableList" dict ->
        Just { foldFn, init, list }
  _, [ dict, foldFn, init, list ]
    | isVarIn currentMod "Data.Foldable" "foldl" fn
    , isVarIn currentMod "Data.List.Types" "foldableList" dict ->
        Just { foldFn, init, list }
  _, _ -> Nothing

matchListIntrinsicCall :: String -> Boolean -> Boolean -> NeutralExpr -> Array NeutralExpr -> Maybe ListCall
matchListIntrinsicCall currentMod hasListTypes hasListMod fn args
  | not hasListTypes = Nothing
  | Just { foldFn, init, list } <- matchFoldlList currentMod fn args =
      case stripWrappers list of
        NeutralExpr (App zfn zargs)
          | isVarIn currentMod "Data.List" "zipWith" zfn
          , [ zipFn, left, right ] <- NEA.toArray zargs ->
              case stripWrappers right of
                NeutralExpr (App rfn rargs)
                  | isVarIn currentMod "Data.List" "reverse" rfn
                  , [ revArg ] <- NEA.toArray rargs
                  , Just lName <- localIdentName left
                  , Just rName <- localIdentName revArg
                  , lName == rName ->
                      Just (ListFoldlZipReverseSelf { foldFn, init, zipFn, list: left })
                _ -> Just (ListFoldlZip { foldFn, init, zipFn, left, right })
        _ -> Just (ListFoldl { foldFn, init, list })
  | not hasListMod = Nothing
  | otherwise = case stripWrappers fn of
      NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
        let modUnder = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
        in case modUnder, nm, args of
          "Data_List", "length", [ list ] ->
            Just (ListLength { list })
          "Data_List", "sortBy", [ cmp, list ] ->
            Just (ListSortBy { cmpKind: classifyListCmp currentMod cmp, cmp, list })
          "Data_List", "groupBy", [ eq, list ] ->
            Just (ListGroupBy { eqKind: classifyListEq currentMod eq, eq, list })
          _, _, _ -> Nothing
      _ -> Nothing

overrideListTypesBinding :: String -> Array String -> Maybe String
overrideListTypesBinding rawName params = case rawName, params of
  "listMap", [ pF, pXs ] -> Just $
    "{ let __lf = " <> pF <> "; crate::__purust_list_map_by(&|__x| __lf(__x), " <> pXs <> ") }"
  _, _ -> Nothing

overrideListBinding :: String -> Array String -> Maybe String
overrideListBinding rawName params = case rawName, params of
  "length", [ pXs ] -> Just $
    "crate::__purust_list_length(" <> pXs <> ".as_ref())"
  "reverse", [ pXs ] -> Just $
    "crate::__purust_list_reverse(" <> pXs <> ")"
  "filter", [ pPred, pXs ] -> Just $
    "{ let __lp = " <> pPred <> "; crate::__purust_list_filter_by(&|__x: &crate::UnknownType| __lp(__x.clone()), " <> pXs <> ") }"
  "sortBy", [ pCmp, pXs ] -> Just $
    "{ let __lc = " <> pCmp <> "; crate::__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| match __lc(__a.clone(), __b.clone()) { Purs_Data_Ordering::Ordering::LT => std::cmp::Ordering::Less, Purs_Data_Ordering::Ordering::EQ => std::cmp::Ordering::Equal, Purs_Data_Ordering::Ordering::GT => std::cmp::Ordering::Greater }, " <> pXs <> ") }"
  "groupBy", [ pEq, pXs ] -> Just $
    "{ let __le = " <> pEq <> "; crate::__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __le(__a.clone(), __b.clone()), " <> pXs <> ".as_ref()) }"
  "zipWith", [ pF, pA, pB ] -> Just $
    "{ let __lf = " <> pF <> "; crate::__purust_list_zip_with_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __lf(__a.clone(), __b.clone()), " <> pA <> ".as_ref(), " <> pB <> ".as_ref()) }"
  _, _ -> Nothing

emitListTypesRuntimeHelpers :: String
emitListTypesRuntimeHelpers =
  String.joinWith "\n"
    [ "// Native runtime helpers for Data.List.Types (ABI-compatible with List enum)."
    , "#[inline(always)]"
    , "pub fn __purust_list_nil() -> std::rc::Rc<crate::List> {"
    , "    std::thread_local! { static NIL: std::rc::Rc<crate::List> = std::rc::Rc::new(crate::List::Nil); }"
    , "    NIL.with(std::rc::Rc::clone)"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_map_by<F: Fn(crate::UnknownType) -> crate::UnknownType>("
    , "    f: &F,"
    , "    mut xs: std::rc::Rc<crate::List>,"
    , ") -> std::rc::Rc<crate::List> {"
    , "    if std::rc::Rc::strong_count(&xs) == 1 {"
    , "        let mut cur: &mut std::rc::Rc<crate::List> = &mut xs;"
    , "        loop {"
    , "            if std::rc::Rc::strong_count(cur) == 1 {"
    , "                match std::rc::Rc::get_mut(cur).unwrap() {"
    , "                    crate::List::Nil => return xs,"
    , "                    crate::List::Cons(h, t) => {"
    , "                        let old_h = std::mem::replace(h, purust_core::Value::Unit);"
    , "                        *h = f(old_h);"
    , "                        cur = t;"
    , "                    }"
    , "                }"
    , "            } else {"
    , "                let mut tail_vals: Vec<crate::UnknownType> = Vec::new();"
    , "                let mut r: &crate::List = cur.as_ref();"
    , "                while let crate::List::Cons(ref h, ref t) = *r {"
    , "                    tail_vals.push(f(h.clone()));"
    , "                    r = t.as_ref();"
    , "                }"
    , "                let mut acc = __purust_list_nil();"
    , "                for v in tail_vals.into_iter().rev() {"
    , "                    acc = std::rc::Rc::new(crate::List::Cons(v, acc));"
    , "                }"
    , "                *cur = acc;"
    , "                return xs;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut vals: Vec<crate::UnknownType> = Vec::new();"
    , "    let mut cur: &crate::List = xs.as_ref();"
    , "    while let crate::List::Cons(ref h, ref t) = *cur {"
    , "        vals.push(f(h.clone()));"
    , "        cur = t.as_ref();"
    , "    }"
    , "    let mut acc = __purust_list_nil();"
    , "    for v in vals.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(crate::List::Cons(v, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    ]

emitListRuntimeHelpers :: String
emitListRuntimeHelpers =
  String.joinWith "\n"
    [ "// Native runtime helpers for Data.List (ABI-compatible with Purs_Data_List_Types::List)."
    , "#[inline(always)]"
    , "fn __purust_list_nil_local() -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    std::thread_local! { static NIL: std::rc::Rc<Purs_Data_List_Types::List> = std::rc::Rc::new(Purs_Data_List_Types::List::Nil); }"
    , "    NIL.with(std::rc::Rc::clone)"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_length(mut cur: &Purs_Data_List_Types::List) -> i64 {"
    , "    let mut n: i64 = 0;"
    , "    while let Purs_Data_List_Types::List::Cons(_, ref t) = *cur {"
    , "        n = (n as i32).wrapping_add(1) as i64;"
    , "        cur = t.as_ref();"
    , "    }"
    , "    n"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_reverse(mut xs: std::rc::Rc<Purs_Data_List_Types::List>) -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut acc = __purust_list_nil_local();"
    , "    while let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut xs) {"
    , "        match slot {"
    , "            Purs_Data_List_Types::List::Nil => return acc,"
    , "            Purs_Data_List_Types::List::Cons(_, t) => {"
    , "                let next = std::mem::replace(t, acc);"
    , "                acc = xs;"
    , "                xs = next;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut cur: &Purs_Data_List_Types::List = xs.as_ref();"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(h.clone(), acc));"
    , "        cur = t.as_ref();"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_filter_by<P: Fn(&crate::UnknownType) -> bool>("
    , "    pred: &P,"
    , "    mut xs: std::rc::Rc<Purs_Data_List_Types::List>,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut kept: Vec<crate::UnknownType> = Vec::new();"
    , "    while let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut xs) {"
    , "        match std::mem::replace(slot, Purs_Data_List_Types::List::Nil) {"
    , "            Purs_Data_List_Types::List::Nil => {"
    , "                let mut acc = __purust_list_nil_local();"
    , "                for v in kept.into_iter().rev() {"
    , "                    acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "                }"
    , "                return acc;"
    , "            }"
    , "            Purs_Data_List_Types::List::Cons(h, t) => {"
    , "                if pred(&h) { kept.push(h); }"
    , "                xs = t;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut cur: &Purs_Data_List_Types::List = xs.as_ref();"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        if pred(h) { kept.push(h.clone()); }"
    , "        cur = t.as_ref();"
    , "    }"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for v in kept.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_sort_by<C: Fn(&crate::UnknownType, &crate::UnknownType) -> std::cmp::Ordering>("
    , "    cmp: C,"
    , "    mut xs: std::rc::Rc<Purs_Data_List_Types::List>,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut items: Vec<crate::UnknownType> = Vec::new();"
    , "    while let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut xs) {"
    , "        match std::mem::replace(slot, Purs_Data_List_Types::List::Nil) {"
    , "            Purs_Data_List_Types::List::Nil => {"
    , "                items.sort_by(|a, b| cmp(a, b));"
    , "                let mut acc = __purust_list_nil_local();"
    , "                for v in items.into_iter().rev() {"
    , "                    acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "                }"
    , "                return acc;"
    , "            }"
    , "            Purs_Data_List_Types::List::Cons(h, t) => {"
    , "                items.push(h);"
    , "                xs = t;"
    , "            }"
    , "        }"
    , "    }"
    , "    let mut cur: &Purs_Data_List_Types::List = xs.as_ref();"
    , "    while let Purs_Data_List_Types::List::Cons(ref h, ref t) = *cur {"
    , "        items.push(h.clone());"
    , "        cur = t.as_ref();"
    , "    }"
    , "    items.sort_by(|a, b| cmp(a, b));"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for v in items.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_group_by<E: Fn(&crate::UnknownType, &crate::UnknownType) -> bool>("
    , "    eq: E,"
    , "    mut cur: &Purs_Data_List_Types::List,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut groups: Vec<crate::UnknownType> = Vec::new();"
    , "    let mut run: Vec<crate::UnknownType> = Vec::new();"
    , "    while let Purs_Data_List_Types::List::Cons(ref head, ref tail) = *cur {"
    , "        run.clear();"
    , "        let mut next: &Purs_Data_List_Types::List = tail.as_ref();"
    , "        while let Purs_Data_List_Types::List::Cons(ref x, ref t) = *next {"
    , "            if eq(head, x) {"
    , "                run.push(x.clone());"
    , "                next = t.as_ref();"
    , "            } else {"
    , "                break;"
    , "            }"
    , "        }"
    , "        let mut tail_list = __purust_list_nil_local();"
    , "        for v in run.drain(..).rev() {"
    , "            tail_list = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, tail_list));"
    , "        }"
    , "        groups.push(purust_core::Value::ClassShared(std::rc::Rc::new(Purs_Data_NonEmpty::NonEmpty::NonEmpty(head.clone(), purust_core::Value::ClassShared(tail_list)))));"
    , "        cur = next;"
    , "    }"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for g in groups.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(g, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    , "#[inline]"
    , "pub fn __purust_list_zip_with_by<F: Fn(&crate::UnknownType, &crate::UnknownType) -> crate::UnknownType>("
    , "    f: F,"
    , "    mut a: &Purs_Data_List_Types::List,"
    , "    mut b: &Purs_Data_List_Types::List,"
    , ") -> std::rc::Rc<Purs_Data_List_Types::List> {"
    , "    let mut items: Vec<crate::UnknownType> = Vec::new();"
    , "    while let (Purs_Data_List_Types::List::Cons(ref ha, ref ta), Purs_Data_List_Types::List::Cons(ref hb, ref tb)) = (a, b) {"
    , "        items.push(f(ha, hb));"
    , "        a = ta.as_ref();"
    , "        b = tb.as_ref();"
    , "    }"
    , "    let mut acc = __purust_list_nil_local();"
    , "    for v in items.into_iter().rev() {"
    , "        acc = std::rc::Rc::new(Purs_Data_List_Types::List::Cons(v, acc));"
    , "    }"
    , "    acc"
    , "}"
    , ""
    ]
