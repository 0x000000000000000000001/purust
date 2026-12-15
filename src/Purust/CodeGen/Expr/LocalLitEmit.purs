-- | Local variable, literal (scalar/array/record with dead-cell reuse), variable, index, and effect-closure emission.
module Purust.CodeGen.Expr.LocalLitEmit
  ( emitEffectClosure
  , emitAccessorIndexArm
  , emitVarArm
  , emitLocalArm
  , emitLitArm
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level)
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (fieldKindBoxExpr, fieldKindExprType, fieldKindStoreExpr, isInlineCopyRecord, lookupRecordFieldKind, matchesTargetRecordStruct, resolveSpecializedRecordStruct)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, copyScalarType)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, boxedTyForUnboxed, inferTypeExpr, shadowReuseVars, unboxRet, viewSliceOf)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures, rewriteDeadRecordBaseAccesses)
import Purust.CodeGen.Loop.Analysis (borrowedReadVars, convertUnboxedRet, onlyBorrowedRefPropUses)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, boxUnboxedRet, closedRecordStruct, codegenExprTypeWithValueEnums, emitRecordFieldMut, exprChildren, extractAllArgTypes, fieldBase, freeVariables, localIdentOf, localVarName, recordFieldIdent, recordStructName, sanitizeIdent, unwrapType)
import Purust.CodeGen.Types (ArrayPushTarget(..), ExprCtx, LinearLoopMapKind(..), UnboxedRetKind(..))
import Purust.Utf16 (rustCharLiteral, rustStrLiteral)

emitEffectClosure :: ExprCtx -> String
emitEffectClosure { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, expr } =
  let
    freeVars = expandLocalFnCaptures reuseContext.localDirectFns (freeVariables expr)
    toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity))
      (Array.fromFoldable (Set.intersection freeVars (Set.unions [ alive, Map.keys reuseContext.intArraySliceVars, reuseContext.borrowedRefValVars, reuseContext.borrowedRcAdtVars, reuseContext.borrowedStrVars, Map.keys reuseContext.directRecPtrVars ])))
    outsideClonesCode = String.joinWith "" (map (\v ->
      let sv = sanitizeIdent v
          rhs = case Map.lookup v reuseContext.directRecPtrVars of
            Just dr -> "purust_core::" <> dr.structName <> "::into_value((*" <> dr.ptrVar <> ").clone())"
            Nothing ->
              if Set.member v reuseContext.borrowedRefValVars then "(*" <> sv <> ").clone()"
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
                "match &" <> sv <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => purust_core::Value::" <> rec.structName <> "(__rr.clone()), __rb => __rb.clone() }"
              _ -> case map unwrapType payloadTy of
                Just Int -> "match &" <> sv <> " { purust_core::Value::Int(__n) => purust_core::Value::Int(*__n), __rb => __rb.clone() }"
                Just Number -> "match &" <> sv <> " { purust_core::Value::Number(__n) => purust_core::Value::Number(*__n), __rb => __rb.clone() }"
                Just Boolean -> "match &" <> sv <> " { purust_core::Value::Bool(__b) => purust_core::Value::Bool(*__b), __rb => __rb.clone() }"
                Just Char -> "match &" <> sv <> " { purust_core::Value::Char(__c) => purust_core::Value::Char(*__c), __rb => __rb.clone() }"
                Just String -> "match &" <> sv <> " { purust_core::Value::SharedString(ref __s) => purust_core::Value::SharedString(__s.clone()), __rb => __rb.clone() }"
                Just (Array Int) -> "match &" <> sv <> " { purust_core::Value::Int32Array(ref __a) => purust_core::Value::Int32Array(std::rc::Rc::clone(__a)), purust_core::Value::IntArray(ref __a) => purust_core::Value::IntArray(std::rc::Rc::clone(__a)), __rb => __rb.clone() }"
                Just (Array Number) -> "match &" <> sv <> " { purust_core::Value::NumberArray(ref __a) => purust_core::Value::NumberArray(std::rc::Rc::clone(__a)), __rb => __rb.clone() }"
                _ -> sv <> ".clone()"
      in "    let mut " <> sv <> " = " <> cloneExpr <> ";\n") toCloneInside)
    bodyAlive = Set.difference freeVars (Set.fromFoldable toCloneInside)
    bodyReuse = reuseContext
      { deadCellCandidates = Map.empty
      , targetArrayPush = Nothing
      , hoistedCtorFields = Map.empty
      , intArraySliceVars = Map.empty
      , int32SliceVars = Set.empty
      , boxedArraySliceVars = Map.empty
      , sliceOnlyIntVars = Set.empty
      , adtArraySliceVars = Map.empty
      , countedLoopBounds = Nothing
      , localInt32Vars = Set.empty
      , lazySelfVars = Map.empty
      , smallMulIntVars = Set.empty
      , smallMulMaybeIntVars = Set.empty
      , provenIntCtorVars = Map.empty
      , altFailJoin = Nothing
      , directRecPtrVars = Map.empty
      , activeArena = Nothing
      , localArenaRecLoops = Map.empty
      , activeScopedEnv = Nothing
      , borrowedRefValVars = Set.empty
      , borrowedRcAdtVars = Set.empty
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

emitAccessorIndexArm :: ExprCtx -> NeutralExpr -> Int -> String
emitAccessorIndexArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } base index =
  case viewSliceOf mbLoop base of
    Just view ->
      if view.int32 then "(" <> view.arg <> "[" <> show index <> "] as i64)"
      else if not view.boxed then view.arg <> "[" <> show index <> "]"
      else
        let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
        in case unwrapType baseTy of
          Array Int -> "match &" <> view.arg <> "[" <> show index <> "] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
          _ -> view.arg <> "[" <> show index <> "].clone()"
    Nothing ->
      let baseCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.difference alive (borrowedReadVars base)) false base
          baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
      in case unwrapType baseTy of
        Array Int -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any baseTy baseCode <> ").array_get_int(" <> show index <> ")"
        _ -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any baseTy baseCode <> ").array_get(" <> show index <> ")"

emitVarArm :: ExprCtx -> Qualified Ident -> String
emitVarArm { renames, valueEnums, currentMod, reuseContext, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } (Qualified mbMod (Ident name)) =
  let
    modPrefix = case mbMod of
      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
      Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_"
    cleanNm = sanitizeIdent name
    fullName = modPrefix <> cleanNm
    key = if fullName == "main" then "main" else fullName
    expectedArgsLength = case Map.lookup key aritiesMap of
      Just ty -> Array.length (extractAllArgTypes ty)
      Nothing -> 0
    varCode =
      if inEffectBlock && fullName == "Data_Array_ST_new" then
        (if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::") <> "Data_Array_ST_new_now()"
      else if expectedArgsLength == 0 then
        fullName <> "()"
      else
        "purust_core::Func" <> show expectedArgsLength <> "::Static(" <> fullName <> ")"
    baseCode = if Set.member fullName alive then varCode <> ".clone()" else varCode
  in case reuseContext.targetUnboxedRet of
    Just (UnboxedAdt u) | modPrefix == u.modName <> "_", Just [] <- Map.lookup cleanNm u.ctors ->
      "crate::" <> u.tyName <> "::" <> cleanNm
    Just uk | fullName == "Data_Maybe_Nothing", (case uk of
      UnboxedMaybe _ -> true
      UnboxedMaybeRef -> true
      UnboxedMaybeStrRef -> true
      UnboxedMaybeAdtRef _ -> true
      _ -> false) -> "std::option::Option::None"
    Just tk ->
      let varTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      in unboxRet renames valueEnums globalClassFields currentMod tk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed tk) varTy baseCode)
    Nothing -> baseCode

emitLocalArm :: ExprCtx -> Maybe Ident -> Level -> String
emitLocalArm { renames, valueEnums, currentMod, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } mbId lvl =
  let
    name = localIdentOf mbId lvl
    vExprFor f = if Set.member f.varName (activeInt32Vars reuseContext mbLoop) && unwrapType f.ty == Int then "(" <> f.varName <> " as i64)" else f.varName
    scalarTyOf ty = case unwrapType ty of
      Number -> Number
      Boolean -> Boolean
      _ -> Int
    localBase = case Map.lookup name reuseContext.lazySelfVars of
      Just mkSelfCall -> mkSelfCall
      Nothing -> scalarBase
    scalarBase = case Map.lookup name reuseContext.scalarizedRecExitVars of
      Just sr ->
        let baseExpr = if Set.member name alive then name <> ".clone()" else name
            mkVal f =
              let vExpr = vExprFor f
              in case unwrapType f.ty of
                Number -> "crate::mk_number(" <> vExpr <> ")"
                Boolean -> "crate::mk_bool(" <> vExpr <> ")"
                _ -> "crate::mk_int(" <> vExpr <> ")"
            slowSetters outVar = String.joinWith " " (map (\f -> outVar <> ".set_" <> fieldBase renames f.prop <> "(" <> mkVal f <> ");") sr.fields)
        in if Set.member name reuseContext.borrowedRefValVars then
          case sr.structName of
            Just sn ->
              let directSetters = String.joinWith " " (map (\f ->
                    emitRecordFieldMut (lookupRecordFieldKind reuseContext.typedRecordLayouts sn f.prop) "__nr" (recordFieldIdent renames f.prop) (scalarTyOf f.ty) (vExprFor f)
                  ) sr.fields)
              in "{ if " <> sr.dirtyVar <> " { match " <> name <> " { purust_core::Value::" <> sn <> "(ref __rr) => { let mut __nr = (**__rr).clone(); " <> directSetters <> " purust_core::" <> sn <> "::into_value(__nr) }, __rb => { let mut __tsr_out = __rb.clone(); " <> slowSetters "__tsr_out" <> " __tsr_out } } } else { match " <> name <> " { purust_core::Value::" <> sn <> "(ref __rr) => purust_core::Value::" <> sn <> "(__rr.clone()), __rb => __rb.clone() } } }"
            Nothing -> "{ let mut __tsr_out = (*" <> name <> ").clone(); if " <> sr.dirtyVar <> " { " <> slowSetters "__tsr_out" <> " } __tsr_out }"
        else
          let updBlock = case sr.structName of
                Just sn ->
                  let fastSetters = String.joinWith " " (map (\f ->
                        emitRecordFieldMut (lookupRecordFieldKind reuseContext.typedRecordLayouts sn f.prop) "__rm" (recordFieldIdent renames f.prop) (scalarTyOf f.ty) (vExprFor f)
                      ) sr.fields)
                  in "if let purust_core::Value::" <> sn <> "(ref mut __rr) = __tsr_out { let __rm = purust_core::RecordSlot::rec_make_mut(__rr); " <> fastSetters <> " } else { " <> slowSetters "__tsr_out" <> " }"
                Nothing -> slowSetters "__tsr_out"
          in "{ let mut __tsr_out = " <> baseExpr <> "; if " <> sr.dirtyVar <> " { " <> updBlock <> " } __tsr_out }"
      Nothing ->
        if Set.member name (activeInt32Vars reuseContext mbLoop) then "(" <> name <> " as i64)"
        else if Set.member name reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> name <> ")"
        else if Set.member name reuseContext.stackStrVars then
          if Set.member name alive || Set.member name reuseContext.stackStrAccParams then name <> ".to_purs_string()" else name <> ".into_purs_string()"
        else case Map.lookup name reuseContext.snocStrParams, Map.lookup name reuseContext.snocVecParams, Map.lookup name reuseContext.linearLoopMaps of
          Just vecVar, _, _ ->
            if reuseContext.targetUnboxedRet == Just UnboxedStrArray then vecVar else vecVar <> ".into_value()"
          Nothing, Just vecVar, _ -> case reuseContext.inPlaceCompact of
            Just ip | ip.svParam == name ->
              "{ " <> ip.vecVar <> ".truncate(" <> ip.writeVar <> "); *std::rc::Rc::get_mut(&mut " <> ip.rcVar <> ").unwrap() = " <> ip.vecVar <> "; purust_core::Value::Array(" <> ip.rcVar <> ") }"
            _ -> "crate::mk_array(" <> vecVar <> ")"
          Nothing, Nothing, Just lm | lm.kind == LinearStringMap -> lm.varName <> ".into_map()"
          Nothing, Nothing, Just lm | lm.kind == LinearStringIntMap -> lm.varName <> ".into_map_int()"
          _, _, _ -> case reuseContext.activeArena of
            Just ar | Set.member name ar.localArenaVars -> name
            Just ar | Set.member name ar.rcInParams -> name <> ".__purust_to_arena(" <> ar.arenaVar <> ")"
            _ ->
              if Set.member name reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> name <> ")"
              else if Set.member name reuseContext.borrowedRefValVars then "(*" <> name <> ").clone()"
              else case Map.lookup name reuseContext.deferredDirectEffVars of
                Just d | inEffectBlock ->
                  let argPass =
                        if d.arity == 0 then ""
                        else if d.arity == 1 then (if Set.member name alive then name <> ".clone()" else name)
                        else String.joinWith ", " (Array.mapWithIndex (\i _ -> name <> "." <> show i <> (if Set.member name alive then ".clone()" else "")) (Array.replicate d.arity unit))
                  in d.effName <> "(" <> argPass <> ")"
                _ -> case Map.lookup name reuseContext.hoParamVars of
                  Just sig ->
                    let rawHo = if Set.member name alive then name <> ".clone()" else name
                        isI32Ho = Array.all (\t -> unwrapType t == Int) sig.argTys && unwrapType sig.retTy == Int
                    in if isI32Ho then
                      let ar = Array.length sig.argTys
                          pNames = Array.mapWithIndex (\i _ -> "__ho_w_" <> show i) sig.argTys
                          pDecls = String.joinWith ", " (map (\p -> "mut " <> p <> ": i64") pNames)
                          pCalls = String.joinWith ", " (map (\p -> "(" <> p <> ") as i32") pNames)
                      in "purust_core::Func" <> show ar <> "::Shared(std::rc::Rc::new({ let __ho_wf = " <> rawHo <> "; move |" <> pDecls <> "| -> i64 { ((__ho_wf)(" <> pCalls <> ")) as i64 } }))"
                    else "purust_core::Func" <> show (Array.length sig.argTys) <> "::Shared(std::rc::Rc::new(" <> rawHo <> "))"
                  Nothing ->
                    if Set.member name alive
                      || Map.member name reuseContext.intArraySliceVars
                      || Map.member name reuseContext.numArraySliceVars
                      || Map.member name reuseContext.boxedArraySliceVars
                      || Map.member name reuseContext.adtArraySliceVars
                    then name <> ".clone()"
                    else name
  in case Map.lookup name reuseContext.unboxedRecStateVars, reuseContext.targetUnboxedRet of
    Just rs, Just (UnboxedRecord fs) | Array.length fs == Array.length rs.fields && Array.all (\(Tuple (Tuple k _) f) -> k == f.prop) (Array.zip fs rs.fields) ->
      "(" <> String.joinWith ", " (map (\f -> if Set.member name alive && not (copyScalarType valueEnums currentMod f.ty) then f.varName <> ".clone()" else f.varName) rs.fields) <> ")"
    Just rs, Nothing ->
      let stateFs = map (\f -> Tuple f.prop f.ty) rs.fields
          tupE = "(" <> String.joinWith ", " (map (\f -> if Set.member name alive && not (copyScalarType valueEnums currentMod f.ty) then f.varName <> ".clone()" else f.varName) rs.fields) <> ")"
      in boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod (UnboxedRecord stateFs) tupE
    _, _ -> case Map.lookup name reuseContext.unboxedVars, reuseContext.targetUnboxedRet of
      Just vk, Just tk ->
        let raw = if Set.member name alive then name <> ".clone()" else name
        in convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod vk tk raw
      Just vk, Nothing ->
        boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod vk (if Set.member name alive then name <> ".clone()" else name)
      Nothing, Just tk ->
        if tk == UnboxedStrArray && Map.member name reuseContext.snocStrParams then
          case reuseContext.fusedInlineStr of
            Just fis | fis.accParam == name ->
              "{ __fia_out.finish_inline(__fia_blen as u8, __fia_ends, __fia_cnt as u8); __fia_out }"
            _ -> localBase
        else case Map.lookup name reuseContext.scalarizedRecExitVars, tk of
          Just sr, UnboxedScalarDelta _ ->
            let vals = map vExprFor sr.fields
            in case vals of
              [ v ] -> v
              _ -> "(" <> String.joinWith ", " vals <> ")"
          Just sr, UnboxedClosedRecord sn | sr.structName == Just sn ->
            let directSetters = String.joinWith " " (map (\f ->
                  emitRecordFieldMut (lookupRecordFieldKind reuseContext.typedRecordLayouts sn f.prop) "__nr" (recordFieldIdent renames f.prop) (scalarTyOf f.ty) (vExprFor f)
                ) sr.fields)
                derefP = if Set.member name reuseContext.borrowedRefValVars then name else "&" <> name
            in "{ let mut __nr = match " <> derefP <> " { purust_core::Value::" <> sn <> "(ref __rr) => (**__rr).clone(), __rb => *__rb.clone().__purust_materialize_" <> sn <> "() }; if " <> sr.dirtyVar <> " { " <> directSetters <> " } __nr }"
          _, _ ->
            let localTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
            in unboxRet renames valueEnums globalClassFields currentMod tk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed tk) localTy localBase)
      Nothing, Nothing -> localBase

emitLitArm :: ExprCtx -> Literal NeutralExpr -> String
emitLitArm ctx lit = case lit of
  LitInt i ->
    if i > top || i < bottom then "(" <> show i <> "_i64 as i32 as i64)" else show i
  LitNumber n
    -- Rust has no `Infinity`/`NaN` literals, and PureScript's Show instance
    -- loses the sign of negative zero.
    | n /= n -> "f64::NAN"
    | n == 1.0 / 0.0 -> "f64::INFINITY"
    | n == -(1.0 / 0.0) -> "f64::NEG_INFINITY"
    | n == 0.0 && 1.0 / n < 0.0 -> "-0.0"
    | otherwise -> show n
  LitString s -> "purust_core::PursString::from_static(" <> rustStrLiteral s <> ")"
  LitChar c -> rustCharLiteral c
  LitBoolean b -> if b then "true" else "false"
  LitArray arr -> emitLitArray ctx arr
  LitRecord props -> emitLitRecord ctx props

emitLitArray :: ExprCtx -> Array NeutralExpr -> String
emitLitArray { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, aritiesMap, globalClassFields, bound, alive } arr =
  case reuseContext.targetArrayPush of
    Just target ->
      if Array.null arr then "{}"
      else
        let pushes = Array.mapWithIndex (\i a ->
              let subsequent = Array.drop (i + 1) arr
                  aliveForA = Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))
              in case target of
                PushVec pushVec ->
                  let aCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForA false a
                      aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                  in pushVec <> ".push(" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy aCode <> ");"
                YieldStr cbName -> case localVarName a of
                  Just nm | Set.member nm reuseContext.stackStrVars -> cbName <> "(0u64, " <> nm <> ".as_str());"
                  Just nm | Set.member nm reuseContext.borrowedStrVars -> cbName <> "(0u64, " <> nm <> ");"
                  _ ->
                    let aCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForA false a
                        aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
                    in cbName <> "(0u64, (" <> boxUnbox renames valueEnums globalClassFields currentMod String aTy aCode <> ").as_str());"
            ) arr
        in "{ " <> String.joinWith " " pushes <> " }"
    Nothing ->
      if Array.null arr then "purust_core::empty_array()"
      else
        let
          n = Array.length arr
          allInt = Array.all (\a -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound a) == Int) arr
          allNum = not allInt && Array.all (\a -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound a) == Number) arr
          elemFvs = map freeVariables arr
          isClosed = Array.all Set.isEmpty elemFvs
          canChunk = n > 64 && isClosed && isNothing reuseContext.activeArena && isNothing reuseContext.activeScopedEnv
          elemReuse = if canChunk then boxCtx else reuseContext
          suffixAlive =
            if isClosed then Array.replicate n alive
            else Array.fromFoldable (Array.foldr (\fv acc -> { cur: Set.union fv acc.cur, out: List.Cons acc.cur acc.out }) { cur: alive, out: List.Nil } elemFvs).out
          emitElems targetTy = Array.zipWith (\a aliveForA ->
            let aCode = emitExpr renames valueEnums currentMod allZeroArity elemReuse Nothing aritiesMap globalClassFields bound aliveForA false a
                aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
            in boxUnbox renames valueEnums globalClassFields currentMod targetTy aTy aCode
          ) arr suffixAlive
          emitChunkedVec elemTyStr elems =
            let chunkSize = 64
                numChunks = (n + chunkSize - 1) / chunkSize
                chunks = Array.mapWithIndex (\ci _ ->
                  let slice = Array.slice (ci * chunkSize) ((ci + 1) * chunkSize) elems
                      pushes = String.joinWith "\n" (map (\e -> "        __v.push(" <> e <> ");") slice)
                  in "    #[inline(never)] fn __purust_arr_c" <> show ci <> "(__v: &mut Vec<" <> elemTyStr <> ">) {\n" <> pushes <> "\n    }\n    __purust_arr_c" <> show ci <> "(&mut __v);"
                ) (Array.replicate numChunks unit)
            in "{\n    let mut __v: Vec<" <> elemTyStr <> "> = Vec::with_capacity(" <> show n <> ");\n" <> String.joinWith "\n" chunks <> "\n    __v\n}"
          emitDirectPushVec elemTyStr elems =
            "{\n    let mut __v: Vec<" <> elemTyStr <> "> = Vec::with_capacity(" <> show n <> ");\n" <>
            String.joinWith "\n" (map (\e -> "    __v.push(" <> e <> ");") elems) <>
            "\n    __v\n}"
          emitVec elemTyStr elems =
            if canChunk then emitChunkedVec elemTyStr elems
            else if n > 64 then emitDirectPushVec elemTyStr elems
            else "vec![" <> String.joinWith ", " elems <> "]"
        in if allInt then
          "crate::mk_int32_array(" <> emitVec "i32" (map (\c -> "(" <> c <> ") as i32") (emitElems Int)) <> ")"
        else if allNum then
          "crate::mk_number_array(" <> emitVec "f64" (emitElems Number) <> ")"
        else
          "crate::mk_array(" <> emitVec "crate::UnknownType" (emitElems Any) <> ")"

emitLitRecord :: ExprCtx -> Array (Prop NeutralExpr) -> String
emitLitRecord { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive } props =
  case reuseContext.targetUnboxedRet of
    Just (UnboxedRecord fs) | Array.length fs == Array.length props ->
      let propMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) props)
      in case traverse (\(Tuple k fTy) -> map (Tuple fTy) (Map.lookup k propMap)) fs of
        Just fieldExprs ->
          let vals = Array.mapWithIndex (\i (Tuple fTy v) ->
                let subsequent = Array.drop (i + 1) fieldExprs
                    aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Tuple _ sv) -> freeVariables sv) subsequent))
                    vCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (map (\l -> l { tco = false }) mbLoop) aritiesMap globalClassFields bound aliveForV false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                in boxUnbox renames valueEnums globalClassFields currentMod fTy vTy vCode
              ) fieldExprs
          in "(" <> String.joinWith ", " vals <> (if Array.length vals == 1 then ",)" else ")")
        Nothing -> "unreachable!()"
    Just (UnboxedClosedRecord targetSn) | matchesTargetRecordStruct (recordStructName renames) reuseContext.typedRecordLayouts targetSn (map (\(Prop k _) -> k) props) && targetSn /= "Record_a" ->
      let fields = String.joinWith ", " (Array.mapWithIndex (\i (Prop k v) ->
            let subsequent = Array.drop (i + 1) props
                aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
                vCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForV false v
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                targetTy = case lookupRecordFieldKind reuseContext.typedRecordLayouts targetSn k of
                  Just fk -> fieldKindExprType fk
                  Nothing -> Any
                vFinal = boxUnbox renames valueEnums globalClassFields currentMod targetTy vTy vCode
            in case lookupRecordFieldKind reuseContext.typedRecordLayouts targetSn k of
              Just fk -> recordFieldIdent renames k <> ": " <> fieldKindStoreExpr fk vFinal
              Nothing -> recordFieldIdent renames k <> ": Some(" <> vFinal <> ")"
          ) props)
      in targetSn <> " { " <> fields <> (if Array.length props > 0 then ", " else "") <> "..Default::default() }"
    _ ->
      let
        arrProps = props
        shapeKey = String.joinWith "," (Array.nub (Array.sortBy compare (map (\(Prop k _) -> k) arrProps)))
        useDynamicRec = reuseContext.devMode && not (Array.null arrProps) && not (Set.member shapeKey reuseContext.knownRecordShapes)
        baseStructName = recordStructName renames (map (\(Prop k _) -> k) arrProps)
        propTys = map (\(Prop k v) -> Tuple k (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound v))) arrProps
        structName = if useDynamicRec then "Record_a" else resolveSpecializedRecordStruct reuseContext.typedRecordLayouts baseStructName propTys
        propVars = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty arrProps
        allBoundInProps = Array.foldl (\acc (Prop _ v) -> Set.union acc (boundNames v)) Set.empty arrProps
        collectPropBases e@(NeutralExpr syn') = case syn' of
          Accessor b (GetProp _) -> case localVarName b of
            Just nm -> [ nm ]
            Nothing -> collectPropBases b
          _ -> Array.concatMap collectPropBases (exprChildren e)
        deadRecCellCands = Array.fromFoldable (Map.lookup ("Record:" <> structName) reuseContext.deadCellCandidates)
        candidateBases = if reuseContext.devMode then [] else Array.nub (deadRecCellCands <> Array.concatMap (\(Prop _ v) -> collectPropBases v) arrProps)
        isScalarFieldTy t = case unwrapType t of
          Int -> true
          Number -> true
          Boolean -> true
          Char -> true
          Unit -> true
          _ -> false
        tryDeadRecSource srcNm = do
          guard (structName /= "Record_a" && not (Array.null arrProps))
          guard (not (Set.member srcNm alive))
          guard (not (Set.member srcNm reuseContext.borrowedRefValVars))
          guard (not (Set.member srcNm reuseContext.borrowedStrVars))
          guard (not (Set.member srcNm reuseContext.borrowedAdtVars))
          guard (not (Set.member srcNm reuseContext.borrowedRcAdtVars))
          guard (not (Map.member srcNm reuseContext.unboxedVars))
          guard (not (Map.member srcNm reuseContext.unboxedRecStateVars))
          guard (not (Map.member srcNm reuseContext.scalarizedRecExitVars))
          guard (not (Map.member srcNm reuseContext.directRecPtrVars))
          srcTy <- Map.lookup srcNm bound
          guard (codegenExprTypeWithValueEnums valueEnums currentMod false srcTy == "crate::UnknownType")
          let collectReadKeys e@(NeutralExpr syn') = case syn' of
                Accessor b (GetProp k) | localVarName b == Just srcNm -> Set.singleton k
                _ -> Array.foldl (\acc ch -> Set.union acc (collectReadKeys ch)) Set.empty (exprChildren e)
              readKeys = Array.foldl (\acc (Prop _ v) -> Set.union acc (collectReadKeys v)) Set.empty arrProps
              detachCandidates = case unwrapType srcTy of
                Record (Row rowFields Nothing) ->
                  Set.filter (\k -> case Array.find (\(Tuple fk _) -> fk == k) rowFields of
                    Just (Tuple _ ft) | isScalarFieldTy ft -> false
                    _ -> true) readKeys
                _ -> readKeys
          rwProps <- traverse (\(Prop k v) -> map (\r -> { k, expr: r.expr, detached: r.detached }) (rewriteDeadRecordBaseAccesses renames srcNm detachCandidates v)) arrProps
          let detachedKeys = Array.foldl (\acc r -> Set.union acc r.detached) Set.empty rwProps
              detachedList = Array.fromFoldable detachedKeys
              detachedVarNames = map (\k -> "__purust_upd_" <> fieldBase renames k) detachedList
              mbSrcClosed = closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes srcTy
              sameStruct = case mbSrcClosed of
                Just rec -> rec.structName == structName
                  && Array.length arrProps == Set.size rec.fieldSet
                  && Array.all (\(Prop k _) -> Set.member k rec.fieldSet) arrProps
                Nothing -> false
              hygienic = (not (Array.null detachedList) || sameStruct)
                && not (Set.member "_base" propVars)
                && not (Set.member "_base" alive)
                && not (Set.member "_base" allBoundInProps)
                && Array.all (\vn -> not (Set.member vn propVars) && not (Set.member vn alive) && not (Set.member vn allBoundInProps)) detachedVarNames
          guard hygienic
          pure { srcNm, srcTy, mbSrcClosed, sameStruct, detachedList, detachedVarNames, rwProps }
        deadRecPlan =
          let plans = Array.mapMaybe tryDeadRecSource candidateBases
          in case Array.find _.sameStruct plans of
            Just p -> Just p
            Nothing -> Array.head plans
        propCodeWith ctx curBound listProps setter i (Prop k v) =
          let subsequent = Array.drop (i + 1) listProps
              aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
              vCode = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields curBound aliveForV false v
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
          in if setter then
            "(" <> show k <> ", " <> boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode <> ")"
          else case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
            Just fk ->
              recordFieldIdent renames k <> ": " <> fieldKindStoreExpr fk (boxUnbox renames valueEnums globalClassFields currentMod (fieldKindExprType fk) vTy vCode)
            Nothing ->
              recordFieldIdent renames k <> ": Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode <> ")"
      in case deadRecPlan of
        Just dp ->
          let stagedBound = Array.foldl (\b vn -> Map.insert vn Any b) (Map.insert "_base" dp.srcTy bound) dp.detachedVarNames
              stagedReuse = shadowReuseVars (Array.cons "_base" dp.detachedVarNames) reuseContext
              rwArr = map (\r -> Prop r.k r.expr) dp.rwProps
              baseCode = "    let mut _base = " <> dp.srcNm <> ";\n"
              detachCode = if Array.null dp.detachedList then "" else
                case dp.mbSrcClosed of
                  Just rec | Array.all (\k -> Set.member k rec.fieldSet) dp.detachedList ->
                    let lhs = case dp.detachedList of
                          [ k ] -> "let mut __purust_upd_" <> fieldBase renames k
                          ks -> "let (" <> String.joinWith ", " (map (\k -> "mut __purust_upd_" <> fieldBase renames k) ks) <> ")"
                        fastExprs = map (\k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                          Just fk -> fieldKindBoxExpr fk ("__rm." <> recordFieldIdent renames k)
                          Nothing -> "__rm." <> recordFieldIdent renames k <> ".take().unwrap()") dp.detachedList
                        fastBody = case fastExprs of
                          [ e0 ] -> e0
                          es -> "(" <> String.joinWith ", " es <> ")"
                        sharedExprs = map (\k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                          Just fk -> fieldKindBoxExpr fk ("__rr." <> recordFieldIdent renames k)
                          Nothing -> "__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().clone()") dp.detachedList
                        sharedBody = case sharedExprs of
                          [ e0 ] -> e0
                          es -> "(" <> String.joinWith ", " es <> ")"
                        slowBinds = Array.mapWithIndex (\i k ->
                          let fk = fieldBase renames k
                          in "let __d" <> show i <> " = _base.get_" <> fk <> "();" <> if dp.sameStruct then " _base.set_" <> fk <> "(purust_core::Value::Unit);" else "") dp.detachedList
                        slowRet = case dp.detachedList of
                          [ _ ] -> "__d0"
                          ks -> "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> "__d" <> show i) ks) <> ")"
                        closedMatchBody =
                          if dp.sameStruct then
                            "let __rm = purust_core::RecordSlot::rec_make_mut(__rr); " <> fastBody
                          else
                            "if __rr.is_unique() { let __rm = purust_core::RecordSlot::rec_make_mut(__rr); " <> fastBody <> " } else { " <> sharedBody <> " }"
                    in "    " <> lhs <> " = if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { " <> closedMatchBody <> " } else { " <> String.joinWith " " slowBinds <> " " <> slowRet <> " };\n"
                  _ ->
                    let stmts = Array.concatMap (\k ->
                          let fk = fieldBase renames k
                              vn = "__purust_upd_" <> fk
                          in if dp.sameStruct then [ "let mut " <> vn <> " = _base.get_" <> fk <> "();", "_base.set_" <> fk <> "(purust_core::Value::Unit);" ]
                             else [ "let mut " <> vn <> " = _base.get_" <> fk <> "();" ]) dp.detachedList
                    in "    " <> String.joinWith "\n    " stmts <> "\n"
              emitValStmtsWith valCtx = Array.mapWithIndex (\i (Prop k v) ->
                let subsequent = Array.drop (i + 1) rwArr
                    aliveForV = Set.union (if dp.sameStruct then Set.insert "_base" alive else alive) (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
                    vCode = emitExpr renames valueEnums currentMod allZeroArity valCtx Nothing aritiesMap globalClassFields stagedBound aliveForV false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields stagedBound v
                    targetTy = case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                      Just fk -> fieldKindExprType fk
                      Nothing -> Any
                    vFinal = boxUnbox renames valueEnums globalClassFields currentMod targetTy vTy vCode
                in "    let _lit_v_" <> show i <> " = " <> vFinal <> ";\n") rwArr
              valStmts = emitValStmtsWith stagedReuse
              fieldInits = String.joinWith ", " (Array.mapWithIndex (\i (Prop k _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                Just fk -> recordFieldIdent renames k <> ": " <> fieldKindStoreExpr fk ("_lit_v_" <> show i)
                Nothing -> recordFieldIdent renames k <> ": Some(_lit_v_" <> show i <> ")") rwArr)
              buildNew = "purust_core::" <> structName <> "::into_value(" <> structName <> " { " <> fieldInits <> ", ..Default::default() })"
              canHoistSameStructMatch = dp.sameStruct && Array.null dp.detachedList && case dp.mbSrcClosed of
                Just rec | rec.structName == structName && structName /= "Record_a" ->
                  Array.all (\(Prop _ v) -> onlyBorrowedRefPropUses "_base" v && allDirectRecPropsValid "_base" rec.fieldSet v) rwArr
                _ -> false
              finishCode = if dp.sameStruct then
                let detachedSet = Set.fromFoldable dp.detachedList
                    fastAssigns = Array.mapWithIndex (\i (Prop k _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                      Just fk -> "__rm." <> recordFieldIdent renames k <> " = " <> fieldKindStoreExpr fk ("_lit_v_" <> show i) <> ";"
                      Nothing ->
                        if Set.member k detachedSet then
                          "std::mem::forget(std::mem::replace(&mut __rm." <> recordFieldIdent renames k <> ", std::option::Option::Some(_lit_v_" <> show i <> ")));"
                        else
                          "__rm." <> recordFieldIdent renames k <> " = std::option::Option::Some(_lit_v_" <> show i <> ");") rwArr
                in "    if let purust_core::Value::" <> structName <> "(ref mut __rr) = _base {\n        let __rm = purust_core::RecordSlot::rec_make_mut(__rr);\n        " <> String.joinWith "\n        " fastAssigns <> "\n        _base\n    } else {\n        " <> buildNew <> "\n    }\n"
              else
                "    drop(_base);\n    " <> buildNew <> "\n"
          in if canHoistSameStructMatch then
            let recFieldSet = case dp.mbSrcClosed of
                  Just rec -> rec.fieldSet
                  Nothing -> Set.empty
                fastValCtx = stagedReuse { directRecPtrVars = Map.insert "_base" { structName, fieldSet: recFieldSet, ptrVar: "__rr", isMut: false, stSlot: Nothing } stagedReuse.directRecPtrVars }
                fastValStmts = emitValStmtsWith fastValCtx
                fastAssigns = Array.mapWithIndex (\i (Prop k _) -> case lookupRecordFieldKind reuseContext.typedRecordLayouts structName k of
                  Just fk -> "__rm." <> recordFieldIdent renames k <> " = " <> fieldKindStoreExpr fk ("_lit_v_" <> show i) <> ";"
                  Nothing -> "__rm." <> recordFieldIdent renames k <> " = std::option::Option::Some(_lit_v_" <> show i <> ");") rwArr
            in "{\n" <> baseCode <>
               "    if let purust_core::Value::" <> structName <> "(ref mut __rr) = _base {\n" <>
               String.joinWith "" fastValStmts <>
               "        let __rm = purust_core::RecordSlot::rec_make_mut(__rr);\n        " <> String.joinWith "\n        " fastAssigns <> "\n        _base\n    } else {\n" <>
               String.joinWith "" valStmts <>
               "        " <> buildNew <> "\n    }\n}"
          else
            "{\n" <> baseCode <> detachCode <> String.joinWith "" valStmts <> finishCode <> "}"
        Nothing ->
          let isPureConstField e@(NeutralExpr syn') = case syn' of
                Typed _ inner -> isPureConstField inner
                Syn.TypeApp inner _ -> isPureConstField inner
                Lit (LitInt _) -> true
                Lit (LitNumber _) -> true
                Lit (LitString _) -> true
                Lit (LitChar _) -> true
                Lit (LitBoolean _) -> true
                Lit (LitArray xs) -> Array.all isPureConstField xs
                Lit (LitRecord ps) -> Array.all (\(Prop _ pv) -> isPureConstField pv) ps
                CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ fv) -> isPureConstField fv) fs
                CtorDef _ _ _ _ -> true
                Abs _ _ -> Set.isEmpty (freeVariables e)
                UncurriedAbs _ _ -> Set.isEmpty (freeVariables e)
                Var (Qualified mbMod (Ident nm)) ->
                  let modPrefix = case mbMod of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                        Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_"
                      key = modPrefix <> sanitizeIdent nm
                  in case Map.lookup key aritiesMap of
                    Just ty -> not (Array.null (extractAllArgTypes ty))
                    Nothing -> false
                _ -> false
              canHoistConst = structName /= "Record_a"
                && not (Array.null arrProps)
                && not (isInlineCopyRecord reuseContext.typedRecordLayouts structName (map (\(Prop k _) -> k) arrProps))
                && Set.isEmpty propVars
                && Array.all (\(Prop _ pv) -> isPureConstField pv) arrProps
              fields = String.joinWith ", " (Array.mapWithIndex (propCodeWith boxCtx bound arrProps false) arrProps)
              recVal = "purust_core::" <> structName <> "::into_value(" <> structName <> " { " <> fields <> (if Array.length props > 0 then ", " else "") <> "..Default::default() })"
          in if useDynamicRec then
            "purust_core::Value::record_raw([" <>
            String.joinWith ", " (Array.mapWithIndex (propCodeWith boxCtx bound arrProps true) arrProps) <>
            "])"
          else if structName == "Record_a" then
            "purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(crate::Record_a::from_fields(vec![" <>
            String.joinWith ", " (Array.mapWithIndex (propCodeWith boxCtx bound arrProps true) arrProps) <>
            "])))"
          else if canHoistConst && not reuseContext.devMode then
            "{ std::thread_local! { static __PURUST_CONST_REC: std::cell::OnceCell<purust_core::Value> = const { std::cell::OnceCell::new() }; } __PURUST_CONST_REC.with(|__slot| __slot.get_or_init(|| { " <> recVal <> " }).clone()) }"
          else
            recVal
