module Purust.StateIdentityOps
  ( emitStateIdentityHelpers
  , hasStandardStateTrans
  , matchStateIdentityCall
  ) where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.ModuleValues as ModuleValues

-- Specialize `Control.Monad.State.Trans` dictionaries instantiated on
-- `Data.Identity` (`type State s = StateT s Identity`).
-- Because `Identity` is a zero-cost newtype, `StateT s Identity a` is directly
-- `s -> Tuple a s`: eliminating `ap`'s double `bind` + `Identity` closure layers
-- removes nested closures per `map`/`apply`/`bind` and caches the dictionaries
-- through `purust_core::module_values::Cell`.

hasStandardStateTrans :: String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Boolean
hasStandardStateTrans modNameStr globalAritiesMap globalClassFields =
  modNameStr == "Control_Monad_State_Trans"
    && Map.member "Data_Tuple_Tuple" globalAritiesMap
    && hasFields "Data_Functor_Functor" [ "map" ]
    && hasFields "Control_Apply_Apply" [ "Functor0", "apply" ]
    && hasFields "Control_Applicative_Applicative" [ "Apply0", "pure" ]
    && hasFields "Control_Bind_Bind" [ "Apply0", "bind" ]
    && hasFields "Control_Monad_Monad" [ "Applicative0", "Bind1" ]
  where
  hasFields cls expected = case Map.lookup cls globalClassFields of
    Just fields -> Array.all (\nm -> Array.any (\(Tuple f _) -> f == nm) fields) expected
      && Array.length fields == Array.length expected
    Nothing -> false

stripWrappers :: NeutralExpr -> NeutralExpr
stripWrappers = case _ of
  NeutralExpr (Typed _ inner) -> stripWrappers inner
  NeutralExpr (Syn.TypeApp inner _) -> stripWrappers inner
  other -> other

isQualified :: String -> String -> String -> NeutralExpr -> Boolean
isQualified currentMod targetMod targetName expr = case stripWrappers expr of
  NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
    nm == targetName && case mbMod of
      Just (ModuleName m) -> m == targetMod
      Nothing -> currentMod == String.replaceAll (Pattern ".") (Replacement "_") targetMod
  _ -> false

matchStateIdentityCall
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe { helper :: String, retType :: ExprType }
matchStateIdentityCall currentMod aritiesMap globalClassFields fn args =
  if not (Map.member "Data_Tuple_Tuple" aritiesMap) then Nothing
  else case args of
    [ arg ] ->
      let
        prefix = if currentMod == "Control_Monad_State_Trans" then "crate::" else "Purs_Control_Monad_State_Trans::"
        hasFields cls expected = case Map.lookup cls globalClassFields of
          Just fields -> Array.all (\nm -> Array.any (\(Tuple f _) -> f == nm) fields) expected
            && Array.length fields == Array.length expected
          Nothing -> false
        allStdClasses =
          hasFields "Data_Functor_Functor" [ "map" ]
            && hasFields "Control_Apply_Apply" [ "Functor0", "apply" ]
            && hasFields "Control_Applicative_Applicative" [ "Apply0", "pure" ]
            && hasFields "Control_Bind_Bind" [ "Apply0", "bind" ]
            && hasFields "Control_Monad_Monad" [ "Applicative0", "Bind1" ]
      in
        if not allStdClasses then Nothing
        else if isQualified currentMod "Control.Monad.State.Trans" "functorStateT" fn
          && isQualified currentMod "Data.Identity" "functorIdentity" arg then
          Just { helper: prefix <> "__purust_state_id_functor()", retType: ADT "Functor" [ "Data", "Functor", "Functor" ] [] }
        else if isQualified currentMod "Control.Monad.State.Trans" "applyStateT" fn
          && isQualified currentMod "Data.Identity" "monadIdentity" arg then
          Just { helper: prefix <> "__purust_state_id_apply()", retType: ADT "Apply" [ "Control", "Apply", "Apply" ] [] }
        else if isQualified currentMod "Control.Monad.State.Trans" "applicativeStateT" fn
          && isQualified currentMod "Data.Identity" "monadIdentity" arg then
          Just { helper: prefix <> "__purust_state_id_applicative()", retType: ADT "Applicative" [ "Control", "Applicative", "Applicative" ] [] }
        else if isQualified currentMod "Control.Monad.State.Trans" "bindStateT" fn
          && isQualified currentMod "Data.Identity" "monadIdentity" arg then
          Just { helper: prefix <> "__purust_state_id_bind()", retType: ADT "Bind" [ "Control", "Bind", "Bind" ] [] }
        else if isQualified currentMod "Control.Monad.State.Trans" "monadStateT" fn
          && isQualified currentMod "Data.Identity" "monadIdentity" arg then
          Just { helper: prefix <> "__purust_state_id_monad()", retType: ADT "Monad" [ "Control", "Monad", "Monad" ] [] }
        else Nothing
    _ -> Nothing

emitStateIdentityHelpers :: Boolean -> String
emitStateIdentityHelpers threaded =
  let
    memo name ty body = ModuleValues.memoizedBody threaded name ty body
  in
  "\npub fn __purust_state_id_functor() -> std::rc::Rc<Purs_Data_Functor::Functor> {\n"
    <> memo "__purust_state_id_functor" "std::rc::Rc<Purs_Data_Functor::Functor>"
      ( "std::rc::Rc::new(Purs_Data_Functor::Functor {\n"
        <> "    map: purust_core::Func2::Static(|_f: purust_core::Func1<crate::UnknownType, crate::UnknownType>, _v: crate::UnknownType| -> crate::UnknownType {\n"
        <> "        let _vf = _v.unwrap_func1();\n"
        <> "        purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_s: crate::UnknownType| -> crate::UnknownType {\n"
        <> "            let mut _tup = (_vf)(_s).unwrap_class_shared::<Purs_Data_Tuple::Tuple>();\n"
        <> "            if let std::option::Option::Some(Purs_Data_Tuple::Tuple::Tuple(_a, _)) = std::rc::Rc::get_mut(&mut _tup) {\n"
        <> "                let _old = std::mem::replace(_a, purust_core::Value::Unit);\n"
        <> "                *_a = (_f)(_old);\n"
        <> "                purust_core::Value::ClassShared(_tup)\n"
        <> "            } else {\n"
        <> "                let Purs_Data_Tuple::Tuple::Tuple(_a, _s1) = _tup.as_ref();\n"
        <> "                purust_core::Value::ClassShared(std::rc::Rc::new(Purs_Data_Tuple::Tuple::Tuple((_f)(_a.clone()), _s1.clone())))\n"
        <> "            }\n"
        <> "        })))\n"
        <> "    } as fn(purust_core::Func1<crate::UnknownType, crate::UnknownType>, crate::UnknownType) -> crate::UnknownType),\n"
        <> "})"
      )
    <> "\n}\n"
    <> "\npub fn __purust_state_id_apply() -> std::rc::Rc<Purs_Control_Apply::Apply> {\n"
    <> memo "__purust_state_id_apply" "std::rc::Rc<Purs_Control_Apply::Apply>"
      ( "std::rc::Rc::new(Purs_Control_Apply::Apply {\n"
        <> "    Functor0: purust_core::Func1::Static(|_u: crate::UnknownType| -> std::rc::Rc<Purs_Data_Functor::Functor> {\n"
        <> "        drop(_u);\n"
        <> "        __purust_state_id_functor()\n"
        <> "    } as fn(crate::UnknownType) -> std::rc::Rc<Purs_Data_Functor::Functor>),\n"
        <> "    apply: purust_core::Func2::Static(|_f: crate::UnknownType, _a: crate::UnknownType| -> crate::UnknownType {\n"
        <> "        let _ff = _f.unwrap_func1();\n"
        <> "        let _af = _a.unwrap_func1();\n"
        <> "        purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_s: crate::UnknownType| -> crate::UnknownType {\n"
        <> "            let _t1 = (_ff)(_s).unwrap_class_shared::<Purs_Data_Tuple::Tuple>();\n"
        <> "            let (_g, _s1) = match std::rc::Rc::try_unwrap(_t1) {\n"
        <> "                std::result::Result::Ok(Purs_Data_Tuple::Tuple::Tuple(_gv, _sv)) => (_gv.unwrap_func1(), _sv),\n"
        <> "                std::result::Result::Err(_r) => match _r.as_ref() {\n"
        <> "                    Purs_Data_Tuple::Tuple::Tuple(_gv, _sv) => (_gv.unwrap_func1(), _sv.clone()),\n"
        <> "                },\n"
        <> "            };\n"
        <> "            let mut _t2 = (_af)(_s1).unwrap_class_shared::<Purs_Data_Tuple::Tuple>();\n"
        <> "            if let std::option::Option::Some(Purs_Data_Tuple::Tuple::Tuple(_v, _)) = std::rc::Rc::get_mut(&mut _t2) {\n"
        <> "                let _old = std::mem::replace(_v, purust_core::Value::Unit);\n"
        <> "                *_v = (_g)(_old);\n"
        <> "                purust_core::Value::ClassShared(_t2)\n"
        <> "            } else {\n"
        <> "                let Purs_Data_Tuple::Tuple::Tuple(_v, _s2) = _t2.as_ref();\n"
        <> "                purust_core::Value::ClassShared(std::rc::Rc::new(Purs_Data_Tuple::Tuple::Tuple((_g)(_v.clone()), _s2.clone())))\n"
        <> "            }\n"
        <> "        })))\n"
        <> "    } as fn(crate::UnknownType, crate::UnknownType) -> crate::UnknownType),\n"
        <> "})"
      )
    <> "\n}\n"
    <> "\npub fn __purust_state_id_applicative() -> std::rc::Rc<Purs_Control_Applicative::Applicative> {\n"
    <> memo "__purust_state_id_applicative" "std::rc::Rc<Purs_Control_Applicative::Applicative>"
      ( "std::rc::Rc::new(Purs_Control_Applicative::Applicative {\n"
        <> "    Apply0: purust_core::Func1::Static(|_u: crate::UnknownType| -> std::rc::Rc<Purs_Control_Apply::Apply> {\n"
        <> "        drop(_u);\n"
        <> "        __purust_state_id_apply()\n"
        <> "    } as fn(crate::UnknownType) -> std::rc::Rc<Purs_Control_Apply::Apply>),\n"
        <> "    pure: purust_core::Func1::Static(|_a: crate::UnknownType| -> crate::UnknownType {\n"
        <> "        purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_s: crate::UnknownType| -> crate::UnknownType {\n"
        <> "            purust_core::Value::ClassShared(std::rc::Rc::new(Purs_Data_Tuple::Tuple::Tuple(_a.clone(), _s)))\n"
        <> "        })))\n"
        <> "    } as fn(crate::UnknownType) -> crate::UnknownType),\n"
        <> "})"
      )
    <> "\n}\n"
    <> "\npub fn __purust_state_id_bind() -> std::rc::Rc<Purs_Control_Bind::Bind> {\n"
    <> memo "__purust_state_id_bind" "std::rc::Rc<Purs_Control_Bind::Bind>"
      ( "std::rc::Rc::new(Purs_Control_Bind::Bind {\n"
        <> "    Apply0: purust_core::Func1::Static(|_u: crate::UnknownType| -> std::rc::Rc<Purs_Control_Apply::Apply> {\n"
        <> "        drop(_u);\n"
        <> "        __purust_state_id_apply()\n"
        <> "    } as fn(crate::UnknownType) -> std::rc::Rc<Purs_Control_Apply::Apply>),\n"
        <> "    bind: purust_core::Func2::Static(|_v: crate::UnknownType, _f: purust_core::Func1<crate::UnknownType, crate::UnknownType>| -> crate::UnknownType {\n"
        <> "        let _vf = _v.unwrap_func1();\n"
        <> "        purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_s: crate::UnknownType| -> crate::UnknownType {\n"
        <> "            let _t = (_vf)(_s).unwrap_class_shared::<Purs_Data_Tuple::Tuple>();\n"
        <> "            let (_a, _s1) = match std::rc::Rc::try_unwrap(_t) {\n"
        <> "                std::result::Result::Ok(Purs_Data_Tuple::Tuple::Tuple(_av, _sv)) => (_av, _sv),\n"
        <> "                std::result::Result::Err(_r) => match _r.as_ref() {\n"
        <> "                    Purs_Data_Tuple::Tuple::Tuple(_av, _sv) => (_av.clone(), _sv.clone()),\n"
        <> "                },\n"
        <> "            };\n"
        <> "            ((_f)(_a)).unwrap_func1()(_s1)\n"
        <> "        })))\n"
        <> "    } as fn(crate::UnknownType, purust_core::Func1<crate::UnknownType, crate::UnknownType>) -> crate::UnknownType),\n"
        <> "})"
      )
    <> "\n}\n"
    <> "\npub fn __purust_state_id_monad() -> std::rc::Rc<Purs_Control_Monad::Monad> {\n"
    <> memo "__purust_state_id_monad" "std::rc::Rc<Purs_Control_Monad::Monad>"
      ( "std::rc::Rc::new(Purs_Control_Monad::Monad {\n"
        <> "    Applicative0: purust_core::Func1::Static(|_u: crate::UnknownType| -> std::rc::Rc<Purs_Control_Applicative::Applicative> {\n"
        <> "        drop(_u);\n"
        <> "        __purust_state_id_applicative()\n"
        <> "    } as fn(crate::UnknownType) -> std::rc::Rc<Purs_Control_Applicative::Applicative>),\n"
        <> "    Bind1: purust_core::Func1::Static(|_u: crate::UnknownType| -> std::rc::Rc<Purs_Control_Bind::Bind> {\n"
        <> "        drop(_u);\n"
        <> "        __purust_state_id_bind()\n"
        <> "    } as fn(crate::UnknownType) -> std::rc::Rc<Purs_Control_Bind::Bind>),\n"
        <> "})"
      )
    <> "\n}\n"
