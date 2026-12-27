-- | Value boxing, unboxing, and scalar/closure coercion rules between PureScript and Rust types.
module Purust.CodeGen.TypeRepr.Boxing
  ( stripLeadingComment
  , stripLeadingComments
  , balancedInside
  , stripBoxedScalarWrapper
  , stripIntoStringSuffix
  , isClosedStaticFunc
  , boxUnboxPure
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.TypeRepr.Names (recordFieldIdentReference, recordStructNameReference, sanitizeIdentPure)
import Purust.CodeGen.TypeRepr.Render (codegenExprTypeWithValueEnumsPure, isFloat32Type, unwrapType)
import Purust.DataLayout (ValueEnums, isForeignHandle, isNativeBytesType, isValueEnum)

stripLeadingComment :: String -> String
stripLeadingComment s =
  let trimmed = String.trim s
  in if SCU.take 2 trimmed == "/*" then
    case String.indexOf (Pattern "*/") trimmed of
      Just idx -> stripLeadingComment (SCU.drop (idx + 2) trimmed)
      Nothing -> trimmed
  else trimmed

isClosedStaticFunc :: Int -> String -> Boolean
isClosedStaticFunc actArity s =
  let stripped = stripLeadingComment s
      prefix = "purust_core::Func" <> show actArity <> "::Static("
  in SCU.take (SCU.length prefix) stripped == prefix
    && SCU.drop (SCU.length stripped - 1) stripped == ")"

isDivergingTcoBlock :: String -> Boolean
isDivergingTcoBlock code =
  let tail = SCU.takeRight 96 code
      stripTrailing s =
        let n = SCU.length s
        in if n == 0 then s
           else case SCU.takeRight 1 s of
             "}" -> stripTrailing (SCU.take (n - 1) s)
             "\n" -> stripTrailing (SCU.take (n - 1) s)
             " " -> stripTrailing (SCU.take (n - 1) s)
             _ -> s
      trimmed = stripTrailing tail
  in SCU.take 1 code == "{" &&
       (SCU.takeRight 9 trimmed == "continue;"
         || case String.lastIndexOf (Pattern "continue '__purust_tco_") trimmed of
              Just idx ->
                let rest = SCU.drop idx trimmed
                in SCU.takeRight 1 rest == ";"
                  && not (String.contains (Pattern "\n") rest)
                  && not (String.contains (Pattern "}") rest)
              Nothing -> false)

-- Keep every recursive step of the reference independent of the native path.
boxUnboxPure :: Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnboxPure renames valueEnums globalClassFields currentMod expected actual code =
  let
    expStr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true expected
    actStr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true actual
  in
    -- Equal representations need no inspection of the (potentially large)
    -- generated body. Rust syntax checks use code units: counting code points
    -- allocates an array for every character in the native strings library.
    if expStr == actStr then code
    else if SCU.take (SCU.length "unimplemented!()") code == "unimplemented!()" || (SCU.take (SCU.length "/* Typed ") code == "/* Typed " && String.contains (Pattern "unimplemented!()") code && not (String.contains (Pattern "\n") code)) then code
    else if isDivergingTcoBlock code then code
    else case unwrapType expected, unwrapType actual of
      Func expArgs expRet, Func actArgs actRet ->
        let expArity = Array.length expArgs
            actArity = Array.length actArgs
        in if expArity == actArity && expArity > 0 && expArity <= maxNativeFunctionArity then
             let
               expArgTypes = map (codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               argsCall = String.joinWith ", " (Array.mapWithIndex (\i (Tuple expTy actTy) -> boxUnboxPure renames valueEnums globalClassFields currentMod actTy expTy ("_a" <> show i)) (Array.zip expArgs actArgs))
               retStr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true expRet
             in if expArity == 2 && expArgTypes == [ "crate::UnknownType", "crate::UnknownType" ]
                  && isClosedStaticFunc 2 code
                  && SCU.take 26 code == "purust_core::Func2::Static"
                  && String.contains (Pattern "_a0.as_str().cmp(_a1.as_str())") code
                  && codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true actRet == retStr then
                  String.replaceAll (Pattern "_a0.as_str().cmp(_a1.as_str())") (Replacement "_a0.unwrap_string_ref().cmp(_a1.unwrap_string_ref())")
                    (String.replaceAll (Pattern "purust_core::PursString, purust_core::PursString") (Replacement "crate::UnknownType, crate::UnknownType")
                      (String.replaceAll (Pattern "_a0: purust_core::PursString, _a1: purust_core::PursString") (Replacement "_a0: crate::UnknownType, _a1: crate::UnknownType") code))
                else if isClosedStaticFunc actArity code then
                  "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet actRet ("(" <> code <> ")(" <> argsCall <> ")") <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  "{ let __af = (" <> code <> "); if let std::option::Option::Some(__orig) = __af.try_unwrap_orig::<" <> expStr <> ">() { __orig } else { let _f = __af.clone(); purust_core::Func" <> show expArity <> "::adapted(__af, move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet actRet ("_f(" <> argsCall <> ")") <> " }) } }"
           else if actArity > expArity && expArity > 0 && actArity <= maxNativeFunctionArity then
             let
               expArgTypes = map (codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               retStr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true expRet
               
               remainingActArgs = Array.drop expArity actArgs
               remArity = Array.length remainingActArgs
               isStatic = isClosedStaticFunc actArity code
               directAnyInner = (retStr == "crate::UnknownType" || retStr == "purust_core::Value") && remArity >= 1 && remArity <= maxNativeFunctionArity
               innerParamTys = if directAnyInner then Array.replicate remArity Any else remainingActArgs
               innerRetTy = if directAnyInner then Any else actRet
               remArgTypes = map (codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false) innerParamTys
               remArgsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show (expArity + i) <> ": " <> ty) remArgTypes)
               remRetStr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true innerRetTy
               outerPreCode = String.joinWith "" (Array.mapWithIndex (\i expTy ->
                 let actTy = fromMaybe Any (Array.index actArgs i)
                 in "let _c" <> show i <> " = " <> boxUnboxPure renames valueEnums globalClassFields currentMod actTy expTy ("_a" <> show i) <> "; "
               ) expArgs)
               allArgsCall = String.joinWith ", " (Array.mapWithIndex (\i actTy -> 
                 if i < expArity then "_c" <> show i <> ".clone()"
                 else
                   let paramTy = fromMaybe Any (Array.index innerParamTys (i - expArity))
                   in boxUnboxPure renames valueEnums globalClassFields currentMod actTy paramTy ("_a" <> show i)
               ) actArgs)
               
               callExpr = (if isStatic then "(" <> code <> ")" else "_f2") <> "(" <> allArgsCall <> ")"
               callResult = if directAnyInner then boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet callExpr else callExpr
               innerClosure = if isStatic then
                   "purust_core::Func" <> show remArity <> "::Shared(std::rc::Rc::new(move |" <> remArgsDecl <> "| -> " <> remRetStr <> " { " <> callResult <> " }))"
                 else
                   "purust_core::Func" <> show remArity <> "::Shared(std::rc::Rc::new({ let _f2 = _f.clone(); move |" <> remArgsDecl <> "| -> " <> remRetStr <> " { " <> callResult <> " } }))"
               bodyExpr = outerPreCode <> (if directAnyInner then
                   "purust_core::Value::Func" <> show remArity <> "(" <> innerClosure <> ")"
                 else
                   boxUnboxPure renames valueEnums globalClassFields currentMod expRet (Func remainingActArgs actRet) innerClosure)
               
             in if isStatic then
                  "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> bodyExpr <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  "purust_core::Func" <> show expArity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> "); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> bodyExpr <> " } }))"
           else
             let
               expArgTypes = map (codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               retStr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true expRet
               
               buildCall :: Int -> ExprType -> String -> Tuple ExprType String
               buildCall idx currentTy accCode = 
                 if idx >= expArity then Tuple currentTy accCode
                 else 
                   case unwrapType currentTy of
                     Func actArgTys actRetTy | Array.length actArgTys > 0 ->
                       let stepArity = Array.length actArgTys
                           remaining = expArity - idx
                           argsToPass = Array.slice idx (idx + min stepArity remaining) expArgs
                           argsStrs = Array.mapWithIndex (\i paramTy ->
                               let actArgTy = fromMaybe Any (Array.index actArgTys i)
                               in boxUnboxPure renames valueEnums globalClassFields currentMod actArgTy paramTy ("_a" <> show (idx + i))
                             ) argsToPass
                       in if remaining >= stepArity then
                            let nextCode = "(" <> accCode <> ").invoke(" <> String.joinWith ", " argsStrs <> ")"
                            in buildCall (idx + stepArity) actRetTy nextCode
                          else
                            let remArgTys = Array.drop remaining actArgTys
                                remNeeded = Array.length remArgTys
                                capDecls = Array.mapWithIndex (\i s -> "let __p_cap_" <> show i <> " = " <> s <> "; ") argsStrs
                                remDecls = Array.mapWithIndex (\i ty -> "mut __p_rem_" <> show i <> ": " <> codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false ty) remArgTys
                                remRetStr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true actRetTy
                                invokeArgs = Array.mapWithIndex (\i _ -> "__p_cap_" <> show i <> ".clone()") argsStrs <> Array.mapWithIndex (\i _ -> "__p_rem_" <> show i) remArgTys
                                partialCode = "{ let __p_fn = (" <> accCode <> "); " <> String.joinWith "" capDecls <> "purust_core::Func" <> show remNeeded <> "::Shared(std::rc::Rc::new(move |" <> String.joinWith ", " remDecls <> "| -> " <> remRetStr <> " { (__p_fn).invoke(" <> String.joinWith ", " invokeArgs <> ") })) }"
                            in Tuple (Func remArgTys actRetTy) partialCode
                     _ -> 
                       -- currentTy is Any (Value), so it must be unwrapped
                       let paramTy = fromMaybe Any (Array.index expArgs idx)
                           boxedArg = boxUnboxPure renames valueEnums globalClassFields currentMod Any paramTy ("_a" <> show idx)
                           nextCode = "(" <> accCode <> ").call_func1(" <> boxedArg <> ")"
                       in buildCall (idx + 1) Any nextCode
                   
             in if isClosedStaticFunc actArity code && expArity > 0 && expArity <= maxNativeFunctionArity then
                  let Tuple finalActRet allArgsCall = buildCall 0 (Func actArgs actRet) ("(" <> code <> ")")
                  in "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet finalActRet allArgsCall <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  let Tuple finalActRet allArgsCall = buildCall 0 (Func actArgs actRet) "_f"
                  in "purust_core::Func" <> show expArity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> "); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet finalActRet allArgsCall <> " } }))"
      
      Func expArgs expRet, _ ->
        let arity = Array.length expArgs
            -- When the boxed function already has the expected Value-level
            -- signature, unwrap it directly. The general path below would
            -- allocate an Rc closure whose body only forwards its arguments.
            alreadyBoxed = arity > 0
              && Array.all (\expTy -> codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false expTy == "crate::UnknownType") expArgs
              && codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true expRet == "crate::UnknownType"
        in if (actStr == "crate::UnknownType" || actStr == "purust_core::Value") && arity > 0 && arity <= maxNativeFunctionArity then
             if alreadyBoxed then "(" <> code <> ").unwrap_func" <> show arity <> "()"
             else
               let
                 expArgTypes = map (codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false) expArgs
                 argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
                 argsCall = String.joinWith ", " (Array.mapWithIndex (\i expTy -> boxUnboxPure renames valueEnums globalClassFields currentMod Any expTy ("_a" <> show i)) expArgs)
                 retStr = codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true expRet
                 fallbackFn = "{ let __f_dyn = __tf_v.unwrap_func" <> show arity <> "(); if let std::option::Option::Some(__orig) = __f_dyn.try_unwrap_orig::<" <> expStr <> ">() { __orig } else { let _f = __f_dyn.clone(); purust_core::Func" <> show arity <> "::adapted(__f_dyn, move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet Any ("_f.invoke(" <> argsCall <> ")") <> " }) } }"
               in "{ let __tf_v = (" <> code <> "); if let std::option::Option::Some(__tf_f) = __tf_v.try_unwrap_typed_func::<" <> expStr <> ">() { __tf_f } else { " <> fallbackFn <> " } }"
           else code

      _, Func actArgs actRet ->
        let arity = Array.length actArgs
            -- A function already typed at Value level keeps its Static/Shared
            -- variant instead of gaining an Rc forwarding closure, so the
            -- callee can still dispatch statically after unwrap_funcN.
            alreadyBoxed = arity > 0
              && Array.all (\actTy -> codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false actTy == "crate::UnknownType") actArgs
              && codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true actRet == "crate::UnknownType"
        in if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && arity > 0 && arity <= maxNativeFunctionArity then
             if alreadyBoxed then "purust_core::Value::Func" <> show arity <> "(" <> code <> ")"
             else
               let
                 argsDecl = String.joinWith ", " (Array.mapWithIndex (\i _ -> "mut _a" <> show i <> ": crate::UnknownType") actArgs)
                 argsCall = String.joinWith ", " (Array.mapWithIndex (\i actTy -> boxUnboxPure renames valueEnums globalClassFields currentMod actTy Any ("_a" <> show i)) actArgs)
                 argTysDecl = String.joinWith ", " (map (\_ -> "crate::UnknownType") actArgs)
               in if isClosedStaticFunc arity code && SCU.length code <= 240 then
                    "purust_core::Value::mk_typed_func_lazy::<" <> actStr <> ", _>((" <> code <> "), |_: " <> actStr <> "| purust_core::Value::Func" <> show arity <> "(purust_core::Func" <> show arity <> "::Static(|" <> argsDecl <> "| -> crate::UnknownType { " <> boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet ("(" <> code <> ")(" <> argsCall <> ")") <> " } as fn(" <> argTysDecl <> ") -> crate::UnknownType)))"
                  else
                    let dynFuncTy = "purust_core::Func" <> show arity <> "<" <> String.joinWith ", " (Array.replicate (arity + 1) "crate::UnknownType") <> ">"
                    in "purust_core::Value::mk_typed_func_lazy::<" <> actStr <> ", _>((" <> code <> "), |_f: " <> actStr <> "| { let __dyn_fn = if let std::option::Option::Some(__orig) = _f.try_unwrap_orig::<" <> dynFuncTy <> ">() { __orig } else { let _f_dyn = _f.clone(); purust_core::Func" <> show arity <> "::adapted(_f.clone(), move |" <> argsDecl <> "| -> crate::UnknownType { " <> boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet ("_f_dyn(" <> argsCall <> ")") <> " }) }; purust_core::Value::Func" <> show arity <> "(__dyn_fn) })"
           else code

      _, _ ->
        let isActADT = not (isFloat32Type actual) && not (isNativeBytesType actual) && case unwrapType actual of
              ADT _ _ _ -> true
              _ -> false
            isExpADT = not (isFloat32Type expected) && not (isNativeBytesType expected) && case unwrapType expected of
              ADT _ _ _ -> true
              _ -> false
            -- A class dictionary is a native struct; box it as the record shape so
            -- the dynamic field accessors (get_/__purust_get_field) and the
            -- record-to-class unboxing can read it. Class-boxing it hides the
            -- fields (`Value::Class` has no projection arm).
            classDictShape = case unwrapType actual of
              ADT _ fqn _ ->
                let
                  modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                  name = sanitizeIdentPure (fromMaybe "" (Array.last fqn))
                in case Map.lookup (modName <> "_" <> name) globalClassFields of
                     Just fields | not (Array.null fields) ->
                       Just (Tuple (recordStructNameReference renames (map (\(Tuple field _) -> field) fields)) fields)
                     _ -> Nothing
              _ -> Nothing
        in if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && isActADT then
             case classDictShape of
               Just (Tuple shape fields) ->
                 let
                   fieldInits = String.joinWith ", " (map (\(Tuple field fieldType) ->
                         recordFieldIdentReference renames field <> ": Some(" <>
                           boxUnboxPure renames valueEnums globalClassFields currentMod Any fieldType
                             ("(__purust_boxed)." <> recordFieldIdentReference renames field <> ".clone()") <> ")") fields)
                   fieldPairs = String.joinWith ", " (map (\(Tuple field fieldType) ->
                         "(" <> show field <> ", " <>
                           boxUnboxPure renames valueEnums globalClassFields currentMod Any fieldType
                             ("(__purust_boxed)." <> recordFieldIdentReference renames field <> ".clone()") <> ")") fields)
                 in "{ let __purust_boxed = " <> code <> "; " <>
                    (if shape == "Record_a"
                       then "purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(purust_core::Record_a::from_fields(vec![" <> fieldPairs <> "])))"
                       else "purust_core::" <> shape <> "::into_value(purust_core::" <> shape <> " { " <> fieldInits <> " })") <> " }"
               Nothing ->
                 let
                    -- Foreign data handles keep the legacy carrier consumed by
                    -- their native FFI. Only generated ADTs use ClassShared.
                    -- Object also keeps this ABI for direct codegen callers.
                   nativeHandle = case unwrapType actual of
                     ADT className fqn _ ->
                       let
                         modName = String.replaceAll (Pattern ".") (Replacement "_")
                           (String.joinWith "_" (Array.dropEnd 1 fqn))
                         -- Layout facts retain the PureScript name, including
                         -- apostrophes; Rust identifier mangling is separate.
                         name = fromMaybe className (Array.last fqn)
                         isFastSharedStdlibHandle =
                           (modName == "Data_Lazy" && name == "Lazy")
                             || (modName == "Data_String_Regex" && name == "Regex")
                         in (isForeignHandle valueEnums modName name && not isFastSharedStdlibHandle) || (modName == "Foreign_Object" && name == "Object")
                     _ -> false
                   valueEnumActual = case unwrapType actual of
                     ADT className fqn _ ->
                       let
                         modName = String.replaceAll (Pattern ".") (Replacement "_")
                           (String.joinWith "_" (Array.dropEnd 1 fqn))
                         name = fromMaybe className (Array.last fqn)
                       in isValueEnum valueEnums modName name
                     _ -> false
                   -- A shared ADT is already an owned Rc. Erase that owner
                   -- unsized instead of nesting a second Rc around it, which
                   -- would allocate and free an extra box per dynamic crossing.
                 in if valueEnumActual
                   then "(" <> code <> ").__purust_box()"
                   else if nativeHandle
                   then "purust_core::Value::Class(std::rc::Rc::new(" <> code <> "))"
                   else if String.take (String.length "std::rc::Rc<") actStr == "std::rc::Rc<" then
                     let actInner = String.take (String.length actStr - String.length "std::rc::Rc<" - 1) (String.drop (String.length "std::rc::Rc<") actStr)
                     in case stripIntoMethodSuffix (").into_class_shared::<" <> actInner <> ">()") code of
                          Just inner -> inner
                          Nothing -> "/*pbx:" <> actInner <> "*/purust_core::Value::box_shared(" <> code <> ")"
                     else "purust_core::Value::Class(std::rc::Rc::new(" <> code <> "))"
        else if (actStr == "crate::UnknownType" || actStr == "purust_core::Value") && isExpADT then
          let
            -- `std::rc::Rc<X>` is the shared ADT representation before the
            -- threaded Rc -> Arc rewrite (see Purust.Threading). Its owner is
            -- stored unsized in the shared carrier: unboxing hands it back
            -- with one refcount bump instead of rebuilding a nested box.
            rcPrefix = "std::rc::Rc<"
            sharedExpected = String.take (String.length rcPrefix) expStr == rcPrefix
            sharedInner = String.take (String.length expStr - String.length rcPrefix - 1) (String.drop (String.length rcPrefix) expStr)
            downcast value = if sharedExpected
              then fromMaybe ("(" <> value <> ").into_class_shared::<" <> sharedInner <> ">()") (stripBoxSharedOf sharedInner value)
              else "(" <> value <> ").unwrap_class::<" <> expStr <> ">().clone()"
          in case unwrapType expected of
            ADT className fqn _ ->
              let modName = String.replaceAll (Pattern ".") (Replacement "_")
                    (String.joinWith "_" (Array.dropEnd 1 fqn))
                  name = sanitizeIdentPure (fromMaybe className (Array.last fqn))
                  nativeName = (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> name
              in if modName == "Foreign_Object" && name == "Object" then
                "(" <> code <> ").__purust_foreign_object_into()"
              else case Map.lookup (modName <> "_" <> name) globalClassFields of
                Nothing -> downcast code
                Just fields ->
                  let fieldValues = map (\(Tuple field fieldType) ->
                        let projection = "__purust_class_value.__purust_get_field(" <> show field <> ")"
                            message = show ("Missing field " <> field <> " for class " <> name)
                            converted = case unwrapType fieldType of
                              Func arguments result | Array.length arguments > 0 && Array.length arguments <= maxNativeFunctionArity ->
                                -- TAST can omit an unused dictionary. Preserve that
                                -- laziness: a missing method fails only if called.
                                let parameters = Array.mapWithIndex (\index argument -> "_argument_" <> show index <> ": " <>
                                      codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod false argument) arguments
                                in "match " <> projection <> " { Some(__purust_method) => " <>
                                  boxUnboxPure renames valueEnums globalClassFields currentMod fieldType Any "__purust_method" <>
                                  ", None => purust_core::Func" <> show (Array.length arguments) <>
                                  "::Static(|" <> String.joinWith ", " parameters <> "| -> " <>
                                  codegenExprTypeWithValueEnumsPure (Set.toMap valueEnums) currentMod true result <> " { panic!(" <> message <> ") }) }"
                              _ -> boxUnboxPure renames valueEnums globalClassFields currentMod fieldType Any (projection <> ".expect(" <> message <> ")")
                        in recordFieldIdentReference renames field <> ": " <> converted
                      ) fields
                  in "{ let __purust_class_value = " <> code <> "; " <>
                     "if matches!(__purust_class_value.resolve(), purust_core::Value::FastPerceus(_) | purust_core::Value::FastClass(_) | purust_core::Value::Class(_) | purust_core::Value::ClassShared(_)) { " <>
                     downcast "__purust_class_value" <> " } else { std::rc::Rc::new(" <>
                     nativeName <> " { " <> String.joinWith ", " fieldValues <> " }) } }"
            _ -> downcast code
        else if expStr == "()" && actStr == "crate::UnknownType" then "(" <> code <> ").into_unit()"
        else if expStr == "crate::UnknownType" && actStr == "()" then "crate::mk_unit(" <> code <> ")"
        else if expStr == "i64" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").into_int()") (stripBoxedScalarWrapper "crate::mk_int(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "i64" then
          fromMaybe ("crate::mk_int(" <> code <> ")") (stripIntoMethodSuffix ").into_int()" code)
        else if expStr == "bool" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").into_bool()") (stripBoxedScalarWrapper "crate::mk_bool(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "bool" then
          fromMaybe ("crate::mk_bool(" <> code <> ")") (stripIntoMethodSuffix ").into_bool()" code)
        else if expStr == "f64" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").into_number()") (stripBoxedScalarWrapper "crate::mk_number(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "f64" then "crate::mk_number(" <> code <> ")"
        else if expStr == "f32" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").into_float32()") (stripBoxedScalarWrapper "crate::mk_float32(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "f32" then
          fromMaybe ("crate::mk_float32(" <> code <> ")") (stripIntoMethodSuffix ").into_float32()" code)
        else if expStr == "f64" && actStr == "i64" then "(" <> code <> " as f64)"
        else if expStr == "i64" && actStr == "f64" then "(" <> code <> " as i64)"
        else if expStr == "f64" && actStr == "f32" then "(" <> code <> " as f64)"
        else if expStr == "f32" && actStr == "f64" then "(" <> code <> " as f32)"
        else if expStr == "char" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          fromMaybe ("(" <> code <> ").into_char()") (stripBoxedScalarWrapper "crate::mk_char(" code)
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "char" then
          fromMaybe ("crate::mk_char(" <> code <> ")") (stripIntoMethodSuffix ").into_char()" code)
        else if expStr == "purust_core::PursString" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          case stripBoxedScalarWrapper "purust_core::mk_shared_string(" code of
            Just inner -> inner
            Nothing -> fromMaybe ("(" <> code <> ").into_purs_string()") (stripBoxedScalarWrapper "purust_core::Value::SharedString(" code)
        -- An owned PursString gives a diverging expression a sized expected type.
        -- Borrowing it as &str first makes Rust infer an unsized `str` for !.
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "purust_core::PursString" then
          fromMaybe ("purust_core::Value::SharedString(" <> code <> ")") (stripIntoStringSuffix code)
        else if expStr == "std::rc::Rc<Vec<u8>>" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
          case stripBoxedScalarWrapper "purust_core::mk_bytes(" code of
            Just inner -> "purust_core::mk_bytes_shared(" <> inner <> ")"
            Nothing -> "(" <> code <> ").into_bytes()"
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "std::rc::Rc<Vec<u8>>" then
          fromMaybe ("purust_core::Value::box_shared(" <> code <> ")") (stripIntoMethodSuffix ").into_bytes()" code)
        -- Function adapters and unsafeCoerce/Variant branches can bridge distinct
        -- concrete scalars or nominal ADTs. Route through Value so runtime tags
        -- are preserved and any incompatible branch compiles and fails cleanly
        -- only if dynamically reached.
        else if (isActADT && Array.elem expStr [ "()", "i64", "f64", "f32", "bool", "char", "purust_core::PursString", "std::rc::Rc<Vec<u8>>" ])
             || (isExpADT && actStr == "std::rc::Rc<Vec<u8>>")
             || (Array.elem actStr [ "()", "i64", "f64", "f32", "bool", "char", "purust_core::PursString", "std::rc::Rc<Vec<u8>>" ] && Array.elem expStr [ "()", "i64", "f64", "f32", "bool", "char", "purust_core::PursString", "std::rc::Rc<Vec<u8>>" ])
             || (isActADT && isExpADT) then
          boxUnboxPure renames valueEnums globalClassFields currentMod expected Any
            (boxUnboxPure renames valueEnums globalClassFields currentMod Any actual code)
        else code

stripLeadingComments :: String -> String
stripLeadingComments str =
  if SCU.take 2 str == "/*" then
    case SCU.indexOf (Pattern "*/") str of
      Just idx -> stripLeadingComments (String.trim (SCU.drop (idx + 2) str))
      Nothing -> str
  else str

balancedInside :: String -> Boolean
balancedInside str = go 0 false false 0 (SCU.toCharArray str)
  where
  go idx inStr esc depth arr = case Array.index arr idx of
    Nothing -> depth == 0 && not inStr
    Just ch ->
      if inStr then
        if esc then go (idx + 1) true false depth arr
        else if ch == '\\' then go (idx + 1) true true depth arr
        else if ch == '"' then go (idx + 1) false false depth arr
        else go (idx + 1) true false depth arr
      else if ch == '\'' then
        case Array.index arr (idx + 1), Array.index arr (idx + 2), Array.index arr (idx + 3) of
          Just '\\', Just _, Just '\'' -> go (idx + 4) false false depth arr
          Just _, Just '\'', _ -> go (idx + 3) false false depth arr
          _, _, _ -> go (idx + 1) false false depth arr
      else if ch == '"' then go (idx + 1) true false depth arr
      else if ch == '(' then go (idx + 1) false false (depth + 1) arr
      else if ch == ')' then
        if depth == 0 then false
        else go (idx + 1) false false (depth - 1) arr
      else go (idx + 1) false false depth arr

stripBoxedScalarWrapper :: String -> String -> Maybe String
stripBoxedScalarWrapper prefix raw =
  let s = stripLeadingComments (String.trim raw)
      pLen = SCU.length prefix
  in if SCU.take pLen s == prefix && SCU.takeRight 1 s == ")" then
       let inner = SCU.drop pLen (SCU.dropRight 1 s)
       in if balancedInside inner then Just inner else Nothing
     else Nothing

stripIntoMethodSuffix :: String -> String -> Maybe String
stripIntoMethodSuffix sfx raw =
  let s = stripLeadingComments (String.trim raw)
      sLen = SCU.length sfx
  in if SCU.take 1 s == "(" && SCU.takeRight sLen s == sfx then
       let inner = SCU.drop 1 (SCU.dropRight sLen s)
       in if balancedInside inner then Just inner else Nothing
     else Nothing

stripIntoStringSuffix :: String -> Maybe String
stripIntoStringSuffix = stripIntoMethodSuffix ").into_purs_string()"

stripBoxSharedOf :: String -> String -> Maybe String
stripBoxSharedOf targetInner raw =
  let s = String.trim raw
      tag = "/*pbx:" <> targetInner <> "*/purust_core::Value::box_shared("
      tLen = SCU.length tag
  in if SCU.take tLen s == tag && SCU.takeRight 1 s == ")" then
       let inner = SCU.drop tLen (SCU.dropRight 1 s)
       in if balancedInside inner then Just inner else Nothing
     else Nothing
