-- | Effect closure (`emitEffectClosure`) emission with fast typed-capture cloning.
module Purust.CodeGen.Expr.EffectClosureEmit
  ( emitEffectClosure
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)
import Purust.CodeGen.TypeRepr (closedRecordStruct, codegenExprTypeWithValueEnums, freeVariables, sanitizeIdent, unwrapType)
import Purust.CodeGen.Types (ExprCtx)

emitEffectClosure :: ExprCtx -> String
emitEffectClosure { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, expr } =
  let
    freeVars = expandLocalFnCaptures reuseContext.localDirectFns (freeVariables expr)
    toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity))
      (Array.fromFoldable (Set.intersection freeVars (Set.unions [ alive, Map.keys reuseContext.intArraySliceVars, Map.keys reuseContext.asciiStrByteSliceVars, reuseContext.borrowedRefValVars, reuseContext.borrowedRcAdtVars, reuseContext.borrowedFuncVars, reuseContext.borrowedPursStrVars, reuseContext.borrowedStrVars, Map.keys reuseContext.directRecPtrVars ])))
    outsideClonesCode = String.joinWith "" (map (\v ->
      let sv = sanitizeIdent v
          rhs = case Map.lookup v reuseContext.directRecPtrVars of
            Just dr -> "purust_core::" <> dr.structName <> "::into_value((*" <> dr.ptrVar <> ").clone())"
            Nothing ->
              if Set.member v reuseContext.borrowedRefValVars || Set.member v reuseContext.borrowedFuncVars || Set.member v reuseContext.borrowedPursStrVars then "(*" <> sv <> ").clone()"
              else if Set.member v reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> sv <> ")"
              else if Set.member v reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> sv <> ")"
              else sv <> ".clone()"
      in "let mut " <> sv <> " = " <> rhs <> ";\n    ") toCloneOutside)
    toCloneInside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable freeVars)
    insideClonesCode = "// FREEVARS: " <> String.joinWith ", " (Array.fromFoldable freeVars) <> "\n" <> String.joinWith "" (map (\v ->
      let sv = sanitizeIdent v
          boundTy = fromMaybe Any (Map.lookup sv bound)
          isUnknownVal = case Map.lookup sv reuseContext.deferredDirectEffVars of
            Just info -> info.arity == 1 && Map.member sv reuseContext.knownValPayloadTys
            Nothing -> not (Map.member sv reuseContext.unboxedVars)
              && codegenExprTypeWithValueEnums valueEnums currentMod false boundTy == "crate::UnknownType"
          payloadTy = case Map.lookup sv reuseContext.knownValPayloadTys of
            Just pTy -> Just pTy
            Nothing -> case unwrapType boundTy of
              Any -> Nothing
              TypeVar _ -> Nothing
              _ -> Just boundTy
          cloneExpr =
            if not isUnknownVal then sv <> ".clone()"
            else case payloadTy >>= closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes of
              Just rec | rec.structName /= "Record_a" ->
                "purust_core::" <> rec.structName <> "::clone_if_value(&" <> sv <> ").unwrap_or_else(|| " <> sv <> ".clone())"
              _ -> case map unwrapType payloadTy of
                Just Int -> "match &" <> sv <> " { purust_core::Value::Int(__n) => purust_core::Value::Int(*__n), __rb => __rb.clone() }"
                Just Number -> "match &" <> sv <> " { purust_core::Value::Number(__n) => purust_core::Value::Number(*__n), __rb => __rb.clone() }"
                Just Boolean -> "match &" <> sv <> " { purust_core::Value::Bool(__b) => purust_core::Value::Bool(*__b), __rb => __rb.clone() }"
                Just Char -> "match &" <> sv <> " { purust_core::Value::Char(__c) => purust_core::Value::Char(*__c), __rb => __rb.clone() }"
                Just String -> "match &" <> sv <> " { purust_core::Value::SharedString(ref __s) => purust_core::Value::SharedString(__s.clone()), __rb => __rb.clone() }"
                Just (Array Int) -> "match &" <> sv <> " { purust_core::Value::ByteArray(ref __a) => purust_core::Value::ByteArray(perceus_ptr::PerceusPtr::clone(__a)), purust_core::Value::Int32Array(ref __a) => purust_core::Value::Int32Array(perceus_ptr::PerceusPtr::clone(__a)), purust_core::Value::IntArray(ref __a) => purust_core::Value::IntArray(perceus_ptr::PerceusPtr::clone(__a)), __rb => __rb.clone() }"
                Just (Array Number) -> "match &" <> sv <> " { purust_core::Value::NumberArray(ref __a) => purust_core::Value::NumberArray(perceus_ptr::PerceusPtr::clone(__a)), __rb => __rb.clone() }"
                _ -> sv <> ".clone()"
      in "    let mut " <> sv <> " = " <> cloneExpr <> ";\n") toCloneInside)
    localFnCaps = Set.fromFoldable (Array.concatMap _.captures (Array.fromFoldable (Map.values reuseContext.localDirectFns)))
    bodyAlive = Set.union (Set.difference freeVars (Set.fromFoldable toCloneInside)) (Set.intersection freeVars localFnCaps)
    bodyReuse = reuseContext
      { deadCellCandidates = Map.empty
      , targetArrayPush = Nothing
      , hoistedCtorFields = Map.empty
      , intArraySliceVars = Map.empty
      , int32SliceVars = Set.empty, byteSliceVars = Set.empty, polyIntSliceVars = Set.empty, asciiStrByteSliceVars = Map.empty
      , numArraySliceVars = Map.empty
      , f32ArraySliceVars = Map.empty
      , boxedArraySliceVars = Map.empty
      , borrowedFrozenSTArrs = Map.empty
      , flatRecSliceVars = Map.empty
      , sliceOnlyIntVars = Set.empty
      , adtArraySliceVars = Map.empty
      , countedLoopBounds = Nothing
      , sliceBce = Nothing
      , localInt32Vars = Set.empty
      , lazySelfVars = Map.empty
      , smallMulIntVars = Set.empty
      , smallMulMaybeIntVars = Set.empty
      , provenIntCtorVars = Map.empty
      , altFailJoin = Nothing
      , directRecPtrVars = Map.empty
      , ownedDirectRecVars = Map.empty
      , activeArena = Nothing
      , localArenaRecLoops = Map.empty
      , activeScopedEnv = Nothing
      , borrowedRefValVars = Set.empty
      , borrowedRcAdtVars = Set.empty
      , borrowedFuncVars = Set.empty
      , borrowedPursStrVars = Set.empty
      , borrowedStrVars = Set.empty
      }
    bodyCode = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields bound bodyAlive true expr
  in
    if Array.length toCloneInside == 0 then
      "{\n    " <> outsideClonesCode <> "purust_core::Value::Func1(purust_core::Func1::Static(|mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
      "        _u.drop_fast();\n        " <> bodyCode <> "\n" <>
      "    } as fn(crate::UnknownType) -> crate::UnknownType))\n}"
    else if Array.length toCloneOutside > 0 then
      "{\n    " <> outsideClonesCode <> "purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
      "    _u.drop_fast();\n" <> insideClonesCode <> "        " <> bodyCode <> "\n" <>
      "    })))\n}"
    else
      "{\n    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
      "    _u.drop_fast();\n" <> insideClonesCode <> "        " <> bodyCode <> "\n" <>
      "    })))\n}"
