-- | Direct lowering of standard Prelude Ord, Eq, Semiring, Ring, and local Eq dictionary method calls.
module Purust.CodeGen.Expr.AppPreludeEmit
  ( isKnownPreludeDict
  , tryEmitPreludeDictCall
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.Analysis.RecordLayouts (fieldKindBoxExpr, fieldKindMatchesType, fieldKindReadExpr, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldBoxExpr)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), EnumMaybeInner(..), lookupEnumFieldKindCtx)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr, isExactInt32Mul)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, fieldBase, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.Opt.ArenaRegion.Analysis (isArenaValueExpr)
import Purust.Opt.ArenaRegion.Emit (emitArenaValueArg)

isKnownPreludeDict :: String -> NeutralExpr -> Boolean
isKnownPreludeDict currentMod e = case directCallName currentMod e of
  Just "Data_Ord_ordInt" -> true
  Just "Data_Ord_ordNumber" -> true
  Just "Data_Ord_ordChar" -> true
  Just "Data_Ord_ordBoolean" -> true
  Just "Data_Ord_ordString" -> true
  Just "Data_Eq_eqInt" -> true
  Just "Data_Eq_eqNumber" -> true
  Just "Data_Eq_eqChar" -> true
  Just "Data_Eq_eqBoolean" -> true
  Just "Data_Eq_eqString" -> true
  Just "Data_Semiring_semiringInt" -> true
  Just "Data_Semiring_semiringNumber" -> true
  Just "Data_Ring_ringInt" -> true
  Just "Data_Ring_ringNumber" -> true
  Just "Data_HeytingAlgebra_heytingAlgebraBoolean" -> true
  _ -> false

tryEmitPreludeDictCall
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
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe (Tuple ExprType String)
tryEmitPreludeDictCall emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive fn originalArgs =
  let
    operandType operand = codegenExprTypeWithValueEnums valueEnums modNameStr false
      (inferTypeExpr modNameStr aritiesMap globalClassFields bound operand)
    resolvePreludeDict dictBase = case directCallName modNameStr dictBase of
      Just d -> Just d
      Nothing ->
        localVarName dictBase >>= \nm ->
          Map.lookup nm reuseContext.localConstDicts >>= \entry ->
            directCallName modNameStr entry.expr
    preludeDictTarget = case stripCodegenWrappers fn of
      NeutralExpr (Accessor dictBase (GetProp meth)) ->
        map (\d -> Tuple d meth) (resolvePreludeDict dictBase)
      _ ->
        directCallName modNameStr fn >>= \aliasFqn ->
          map (\dictFqn -> Tuple dictFqn "eq") (Map.lookup aliasFqn reuseContext.localEqAliases)
    emitBorrowedScalar expected argExpr argAlive =
      let fallback =
            let raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
                ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
            in boxUnbox renames valueEnums globalClassFields modNameStr expected ty raw
      in if reuseContext.devMode then fallback else case stripCodegenWrappers argExpr of
        NeutralExpr (Accessor recBase (GetProp f))
          | Just v <- localVarName recBase
          , operandType recBase == "crate::UnknownType" ->
              let unwrapM = case expected of
                    Int -> Just "unwrap_int"
                    Number -> Just "unwrap_number"
                    Boolean -> Just "unwrap_bool"
                    Char -> Just "unwrap_char"
                    _ -> Nothing
                  recTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound recBase
                  refE = if Set.member v reuseContext.borrowedRefValVars then v else "&(" <> v <> ")"
              in case unwrapM of
                Just um -> case Map.lookup v reuseContext.directRecPtrVars of
                  Just dr | Set.member f dr.fieldSet ->
                    case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName f of
                      Just fk ->
                        if fieldKindMatchesType fk expected then fieldKindReadExpr modNameStr fk (dr.ptrVar <> "." <> recordFieldIdent renames f)
                        else fieldKindBoxExpr fk (dr.ptrVar <> "." <> recordFieldIdent renames f) <> "." <> um <> "()"
                      Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName f of
                        Just rk -> refFieldBoxExpr rk (dr.ptrVar <> "." <> recordFieldIdent renames f) <> "." <> um <> "()"
                        Nothing -> dr.ptrVar <> "." <> recordFieldIdent renames f <> ".as_ref().unwrap()." <> um <> "()"
                  _ -> case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy of
                    Just rec | Set.member f rec.fieldSet ->
                      let directVal = case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName f of
                            Just fk ->
                              if fieldKindMatchesType fk expected then fieldKindReadExpr modNameStr fk ("__rr." <> recordFieldIdent renames f)
                              else fieldKindBoxExpr fk ("__rr." <> recordFieldIdent renames f) <> "." <> um <> "()"
                            Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName f of
                              Just rk -> refFieldBoxExpr rk ("__rr." <> recordFieldIdent renames f) <> "." <> um <> "()"
                              Nothing -> "__rr." <> recordFieldIdent renames f <> ".as_ref().unwrap()." <> um <> "()"
                      in "{ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> directVal <> " } else { (__rb.__purust_borrow_" <> fieldBase renames f <> "_slow())." <> um <> "() } }"
                    _ -> "(" <> refE <> ".__purust_borrow_" <> fieldBase renames f <> "())." <> um <> "()"
                Nothing -> fallback
        _ -> fallback
  in case preludeDictTarget, originalArgs of
    Just (Tuple dictName meth), [ a0, a1 ] ->
      let a0Alive = Set.union alive (freeVariables a1)
          ordPrefix = if modNameStr == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
          ordTy = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
          mkOrd tag =
            if isValueEnum valueEnums "Data_Ordering" "Ordering"
              then ordPrefix <> "Ordering::" <> tag
              else "std::rc::Rc::new(" <> ordPrefix <> "Ordering::" <> tag <> ")"
          hasOrdering = Map.member "Data_Ordering_LT" aritiesMap
      in case Just dictName, meth of
        Just "Data_Ord_ordInt", "compare" | hasOrdering ->
          let c0 = emitBorrowedScalar Int a0 a0Alive
              c1 = emitBorrowedScalar Int a1 alive
          in Just (Tuple ordTy ("{ let __pa: i64 = " <> c0 <> "; let __pb: i64 = " <> c1 <> "; if __pa < __pb { " <> mkOrd "LT" <> " } else if __pa > __pb { " <> mkOrd "GT" <> " } else { " <> mkOrd "EQ" <> " } }"))
        Just "Data_Ord_ordNumber", "compare" | hasOrdering ->
          let c0 = emitBorrowedScalar Number a0 a0Alive
              c1 = emitBorrowedScalar Number a1 alive
          in Just (Tuple ordTy ("{ let __pa: f64 = " <> c0 <> "; let __pb: f64 = " <> c1 <> "; if __pa < __pb { " <> mkOrd "LT" <> " } else if __pa == __pb { " <> mkOrd "EQ" <> " } else { " <> mkOrd "GT" <> " } }"))
        Just "Data_Ord_ordChar", "compare" | hasOrdering ->
          let c0 = emitBorrowedScalar Char a0 a0Alive
              c1 = emitBorrowedScalar Char a1 alive
          in Just (Tuple ordTy ("{ let __pa: char = " <> c0 <> "; let __pb: char = " <> c1 <> "; if __pa < __pb { " <> mkOrd "LT" <> " } else if __pa > __pb { " <> mkOrd "GT" <> " } else { " <> mkOrd "EQ" <> " } }"))
        Just "Data_Ord_ordBoolean", "compare" | hasOrdering ->
          let c0 = emitBorrowedScalar Boolean a0 a0Alive
              c1 = emitBorrowedScalar Boolean a1 alive
          in Just (Tuple ordTy ("{ let __pa: bool = " <> c0 <> "; let __pb: bool = " <> c1 <> "; if !__pa && __pb { " <> mkOrd "LT" <> " } else if __pa && !__pb { " <> mkOrd "GT" <> " } else { " <> mkOrd "EQ" <> " } }"))
        Just "Data_Ord_ordString", "compare" | hasOrdering ->
          let c0 = emitBorrowedScalar String a0 a0Alive
              c1 = emitBorrowedScalar String a1 alive
          in Just (Tuple ordTy ("match (" <> c0 <> ").as_str().cmp((" <> c1 <> ").as_str()) { std::cmp::Ordering::Less => " <> mkOrd "LT" <> ", std::cmp::Ordering::Equal => " <> mkOrd "EQ" <> ", std::cmp::Ordering::Greater => " <> mkOrd "GT" <> " }"))
        Just "Data_Eq_eqInt", "eq" ->
          Just (Tuple Boolean ("(" <> emitBorrowedScalar Int a0 a0Alive <> " == " <> emitBorrowedScalar Int a1 alive <> ")"))
        Just "Data_Eq_eqNumber", "eq" ->
          Just (Tuple Boolean ("(" <> emitBorrowedScalar Number a0 a0Alive <> " == " <> emitBorrowedScalar Number a1 alive <> ")"))
        Just "Data_Eq_eqChar", "eq" ->
          Just (Tuple Boolean ("(" <> emitBorrowedScalar Char a0 a0Alive <> " == " <> emitBorrowedScalar Char a1 alive <> ")"))
        Just "Data_Eq_eqBoolean", "eq" ->
          Just (Tuple Boolean ("(" <> emitBorrowedScalar Boolean a0 a0Alive <> " == " <> emitBorrowedScalar Boolean a1 alive <> ")"))
        Just "Data_Eq_eqString", "eq" ->
          Just (Tuple Boolean ("((" <> emitBorrowedScalar String a0 a0Alive <> ").as_str() == (" <> emitBorrowedScalar String a1 alive <> ").as_str())"))
        Just "Data_Semiring_semiringInt", "add" ->
          Just (Tuple Int ("((((" <> emitBorrowedScalar Int a0 a0Alive <> ") as i32).wrapping_add((" <> emitBorrowedScalar Int a1 alive <> ") as i32)) as i64)"))
        Just "Data_Semiring_semiringInt", "mul" ->
          if isExactInt32Mul a0 a1 then
            Just (Tuple Int ("((((" <> emitBorrowedScalar Int a0 a0Alive <> ") as i32).wrapping_mul((" <> emitBorrowedScalar Int a1 alive <> ") as i32)) as i64)"))
          else
            Just (Tuple Int ("purust_core::int_mul(" <> emitBorrowedScalar Int a0 a0Alive <> ", " <> emitBorrowedScalar Int a1 alive <> ")"))
        Just "Data_Ring_ringInt", "sub" ->
          Just (Tuple Int ("((((" <> emitBorrowedScalar Int a0 a0Alive <> ") as i32).wrapping_sub((" <> emitBorrowedScalar Int a1 alive <> ") as i32)) as i64)"))
        Just "Data_Semiring_semiringNumber", "add" ->
          Just (Tuple Number ("(" <> emitBorrowedScalar Number a0 a0Alive <> " + " <> emitBorrowedScalar Number a1 alive <> ")"))
        Just "Data_Semiring_semiringNumber", "mul" ->
          Just (Tuple Number ("(" <> emitBorrowedScalar Number a0 a0Alive <> " * " <> emitBorrowedScalar Number a1 alive <> ")"))
        Just "Data_Ring_ringNumber", "sub" ->
          Just (Tuple Number ("(" <> emitBorrowedScalar Number a0 a0Alive <> " - " <> emitBorrowedScalar Number a1 alive <> ")"))
        Just dictFqn, "eq" | Just eqW <- Map.lookup dictFqn reuseContext.localEqWorkers ->
          let arenaEqMb = case reuseContext.activeArena of
                Just ar
                  | eqW.enumName == "crate::" <> ar.adt.rustEnumName
                  , Set.member dictFqn reuseContext.arenaEqWorkers
                  , isArenaValueExpr ar valueEnums modNameStr reuseContext aritiesMap globalClassFields bound a0
                      || isArenaValueExpr ar valueEnums modNameStr reuseContext aritiesMap globalClassFields bound a1 ->
                      let arenaEqFn = if eqW.reflexive then eqW.workerName <> "__arena__fast" else eqW.workerName <> "__arena"
                          ar0 = emitArenaValueArg ar emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound a0Alive eqW.adtTy a0
                          ar1 = emitArenaValueArg ar emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive eqW.adtTy a1
                      in Just (Tuple Boolean (arenaEqFn <> "(" <> ar0 <> ", " <> ar1 <> ")"))
                _ -> Nothing
              isVirtualVar v =
                Map.member v reuseContext.borrowedTupleVars
                  || Map.member v reuseContext.unboxedVars
                  || Map.member v reuseContext.unboxedTupleElemVars
                  || Map.member v reuseContext.stackListParams
                  || Map.member v reuseContext.flatMapVars
                  || Map.member v reuseContext.linearLoopMaps
                  || Map.member v reuseContext.scalarizedRecExitVars
                  || Map.member v reuseContext.directRecPtrVars
              borrowChain expectedEnum e = case stripCodegenWrappers e of
                NeutralExpr (Local _ _) | Just v <- localVarName e ->
                  if Set.member v reuseContext.borrowedAdtVars then Just v
                  else if Set.member v reuseContext.borrowedRcAdtVars then Just ("(" <> v <> ").as_ref()")
                  else if isVirtualVar v then Nothing
                  else case Map.lookup v reuseContext.downcastAdtVars of
                    Just d | d.innerAdt == expectedEnum -> Just d.refVar
                    _ ->
                      let r = codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup v bound))
                      in if r == "std::rc::Rc<" <> expectedEnum <> ">" then Just ("(" <> v <> ").as_ref()")
                         else if r == "crate::UnknownType" || r == "purust_core::Value" then
                           Just ((if Set.member v reuseContext.borrowedRefValVars then v else "(&" <> v <> ")") <> ".unwrap_class::<" <> expectedEnum <> ">()")
                         else Nothing
                NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyStr) (Ident cNm) _ fIdx)) ->
                  let mN = case mbM of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> modNameStr
                      cSan = sanitizeIdent cNm
                  in case mN == "Data_Maybe" && cSan == "Just" && fIdx == 0, stripCodegenWrappers base of
                    true, NeutralExpr (Accessor outerBase (GetCtorField (Qualified oMbM _) _ (ProperName oTyStr) (Ident oCNm) _ oIdx))
                      | oMod <- case oMbM of
                          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                          Nothing -> modNameStr
                      , not (oMod == "Data_Map_Internal" && sanitizeIdent oTyStr == "Map")
                      , not (isValueEnum valueEnums oMod oTyStr)
                      , EnumFieldMaybe inner <- lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields oMod oTyStr oCNm oIdx ->
                          let oEnum = if oMod == modNameStr then "crate::" <> sanitizeIdent oTyStr else "Purs_" <> oMod <> "::" <> sanitizeIdent oTyStr
                              oCSan = sanitizeIdent oCNm
                              oArgs = String.joinWith ", " (map (\i -> if i == oIdx then "ref __bf" else "_") (Array.range 0 oIdx)) <> ", .."
                              mbLeaf = case inner of
                                MaybeInnerNative innerTy ->
                                  let iR = codegenExprTypeWithValueEnums valueEnums modNameStr false innerTy
                                  in if iR == "std::rc::Rc<" <> expectedEnum <> ">" then Just "__ef.as_ref()"
                                     else if iR == "crate::UnknownType" || iR == "purust_core::Value" then Just ("__ef.unwrap_class::<" <> expectedEnum <> ">()")
                                     else Nothing
                                MaybeInnerValue -> Just ("__ef.unwrap_class::<" <> expectedEnum <> ">()")
                                _ -> Nothing
                          in mbLeaf >>= \leaf -> map (\bRef ->
                               "{ match " <> bRef <> " { " <> oEnum <> "::" <> oCSan <> "(" <> oArgs <> ") => match __bf { std::option::Option::Some(ref __ef) => " <> leaf <> ", std::option::Option::None => unreachable!() }, _ => unreachable!() } }"
                             ) (borrowChain oEnum outerBase)
                    _, _ -> case localVarName base >>= \bv -> Map.lookup bv reuseContext.unboxedVars of
                      Just (UnboxedMaybe innerTy) | mN == "Data_Maybe" && cSan == "Just" && fIdx == 0 ->
                        let bv = fromMaybe "" (localVarName base)
                            iR = codegenExprTypeWithValueEnums valueEnums modNameStr false innerTy
                        in if iR == "std::rc::Rc<" <> expectedEnum <> ">" then Just ("(" <> bv <> ").as_ref().unwrap().as_ref()")
                           else if iR == "crate::UnknownType" || iR == "purust_core::Value" then Just ("(" <> bv <> ").as_ref().unwrap().unwrap_class::<" <> expectedEnum <> ">()")
                           else Nothing
                      _ -> case localVarName base >>= \bv -> Map.lookup bv reuseContext.borrowedTupleVars of
                        Just tv | mN == "Data_Tuple" && cSan == "Tuple" && ((fIdx == 0 && not tv.kIsStr) || fIdx == 1) ->
                          Just ("(" <> (if fIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_class::<" <> expectedEnum <> ">()")
                        _ ->
                          let eN = if mN == modNameStr then "crate::" <> sanitizeIdent tyStr else "Purs_" <> mN <> "::" <> sanitizeIdent tyStr
                              cFqn = mN <> "_" <> cSan
                              fTy = case Map.lookup cFqn aritiesMap of
                                Just cT -> fromMaybe Any (Array.index (extractAllArgTypes cT) fIdx)
                                Nothing -> Any
                              fR = codegenExprTypeWithValueEnums valueEnums modNameStr false fTy
                              mArgs = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                          in if not (mN == "Data_Map_Internal" && sanitizeIdent tyStr == "Map")
                                && not (isValueEnum valueEnums mN tyStr)
                                && lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields mN tyStr cNm fIdx == EnumFieldDefault
                                && (fR == "std::rc::Rc<" <> expectedEnum <> ">" || fR == "crate::UnknownType" || fR == "purust_core::Value") then
                               map (\bRef ->
                                 let leaf = if fR == "std::rc::Rc<" <> expectedEnum <> ">" then "(__bf).as_ref()" else "(__bf).unwrap_class::<" <> expectedEnum <> ">()"
                                 in "{ match " <> bRef <> " { " <> eN <> "::" <> cSan <> "(" <> mArgs <> ") => " <> leaf <> ", _ => unreachable!() } }"
                               ) (borrowChain eN base)
                             else Nothing
                _ -> Nothing
              emitEqRef targetExpr targetAlive =
                case borrowChain eqW.enumName targetExpr of
                  Just bRef -> bRef
                  Nothing ->
                    let raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound targetAlive false targetExpr
                        tTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound targetExpr
                        conv = boxUnbox renames valueEnums globalClassFields modNameStr eqW.adtTy tTy raw
                    in "(" <> conv <> ").as_ref()"
              r0 = emitEqRef a0 a0Alive
              r1 = emitEqRef a1 alive
              eqFn = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
          in case arenaEqMb of
            Just arRes -> Just arRes
            Nothing -> Just (Tuple Boolean (eqFn <> "(" <> r0 <> ", " <> r1 <> ")"))
        _, _ -> Nothing
    _, [ a0, a1 ] -> case stripCodegenWrappers fn of
      NeutralExpr (Accessor innerEq (GetProp "eq"))
        | NeutralExpr (App eqArrFn eqArrArgs) <- stripCodegenWrappers innerEq
        , directCallName modNameStr eqArrFn == Just "Data_Eq_eqArray"
        , [ elemDict ] <- NonEmptyArray.toArray eqArrArgs
        , Just dictFqn <- directCallName modNameStr elemDict
        , Just eqW <- Map.lookup dictFqn reuseContext.localEqWorkers ->
            let eqFn = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
                a0Alive = Set.union alive (freeVariables a1)
                xsRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound a0Alive false a0
                xsTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound a0
                xsCode = boxUnbox renames valueEnums globalClassFields modNameStr Any xsTy xsRaw
                ysRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false a1
                ysTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound a1
                ysCode = boxUnbox renames valueEnums globalClassFields modNameStr Any ysTy ysRaw
            in Just (Tuple Boolean ("{ let __eq_a = (" <> xsCode <> ").unwrap_array(); let __eq_b = (" <> ysCode <> ").unwrap_array(); __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| " <> eqFn <> "(__x.unwrap_class::<" <> eqW.enumName <> ">(), __y.unwrap_class::<" <> eqW.enumName <> ">())) }"))
      _ -> Nothing
    _, _ -> Nothing
