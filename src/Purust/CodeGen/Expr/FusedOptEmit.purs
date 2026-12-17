-- | Inline Ord comparator lowering and fused Option-producing call emission.
module Purust.CodeGen.Expr.FusedOptEmit
  ( emitInlineOrdImplCall
  , emitFusedOptExpr
  , emitUnboxedFusedOptCall
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (FlatMapKind(..), ReuseContext, LoopContext, FusedOptCall(..), EmitExprFn, UnboxedRetKind(..))
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, isArenaLocalVar, isArenaRcInVar)
import Purust.CodeGen.TypeRepr (boxUnbox, classifyOrderingTag, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext)

emitInlineOrdImplCall
  :: EmitExprFn -> Map.Map String String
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
emitInlineOrdImplCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    ordPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
    ordAdt = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
    ordTyStr = ordPrefix <> "Ordering"
    tagCtor tag = ordPrefix <> "Ordering::" <> tag
    emitBoxed expectedTy argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
          useTyped = isScalarExpected && unwrapType actualTy == Any
          effExpr = if useTyped then NeutralExpr (Typed expectedTy expr) else expr
          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
          effActualTy = if useTyped then expectedTy else actualTy
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
    -- Borrow a `&str` without cloning `String` for literals, live locals, or ctor field reads!
    emitStrRefBinding tagPrefix argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          clean = stripCodegenWrappers expr
      in case clean of
        NeutralExpr (Lit (LitString s)) ->
          Tuple "" (rustStrLiteral s)
        NeutralExpr (Local (Just (Ident n)) _) ->
          let nSan = sanitizeIdent n
              localTy = fromMaybe actualTy (Map.lookup nSan bound)
          in if Set.member nSan reuseContext.borrowedStrVars then Tuple "" nSan
             else if unwrapType localTy == String then Tuple "" (nSan <> ".as_str()")
             else Tuple "" (nSan <> ".unwrap_string_ref()")
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
          | isNothing (localVarName base >>= flip Map.lookup reuseContext.stackListParams)
          , not (tyNameStr == "Map" && (mbMod == Just (ModuleName "Data.Map.Internal") || (isNothing mbMod && currentMod == "Data_Map_Internal"))) ->
          let modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
              cName = sanitizeIdent ctorName
              matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
              expectedBaseTy = ADT tyNameStr [ modName, tyNameStr ] []
              ctorFqn = modName <> "_" <> cName
              declaredFieldTy = case Map.lookup ctorFqn aritiesMap of
                Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) fieldIdx)
                Nothing -> Any
              baseVar = "__ord_b_" <> tagPrefix
              fieldBorrow = if unwrapType declaredFieldTy == String then "&**__f" else "__f.unwrap_string_ref()"
          in case localVarName base of
               Just bNm | Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm ->
                 let effEnum = arenaEnumForVar reuseContext.activeArena bNm enumName
                 in Tuple "" ("{ match " <> bNm <> " { " <> effEnum <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() } }")
               _ ->
                 let baseCode = emitBoxed expectedBaseTy argAlive base
                 in Tuple ("let " <> baseVar <> " = " <> baseCode <> "; ")
                          ("{ match (" <> baseVar <> ").as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() } }")
        _ ->
          let tmpVar = "__ord_s_" <> tagPrefix
          in if unwrapType actualTy == String then
               Tuple ("let " <> tmpVar <> " = " <> emitBoxed String argAlive expr <> "; ") (tmpVar <> ".as_str()")
             else
               Tuple ("let " <> tmpVar <> " = " <> emitBoxed Any argAlive expr <> "; ") (tmpVar <> ".unwrap_string_ref()")
  in case directCallName currentMod fn, argsArr of
    -- Partial 3-arg comparators: zero-alloc Func2::Static!
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: i64, _a1: i64| -> " <> ordTyStr <> " { match _a0.cmp(&_a1) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } } as fn(i64, i64) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Int, Int ] ordAdt) staticFn)
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: String, _a1: String| -> " <> ordTyStr <> " { match _a0.as_str().cmp(_a1.as_str()) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } } as fn(String, String) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ String, String ] ordAdt) staticFn)
    Just "Data_Ord_ordNumberImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: f64, _a1: f64| -> " <> ordTyStr <> " { if _a0 < _a1 { " <> tagCtor tLt <> " } else if _a0 > _a1 { " <> tagCtor tGt <> " } else { " <> tagCtor tEq <> " } } as fn(f64, f64) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Number, Number ] ordAdt) staticFn)
    -- Saturated 5-arg comparators: direct inline zero-clone comparison!
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt, a, b ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let aCode = emitBoxed Int (Set.union alive (freeVariables b)) a
              bCode = emitBoxed Int alive b
              cmpCode = "match (" <> aCode <> ").cmp(&(" <> bCode <> ")) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy ordAdt cmpCode)
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt, a, b ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let Tuple bindA refA = emitStrRefBinding "a" (Set.union alive (freeVariables b)) a
              Tuple bindB refB = emitStrRefBinding "b" alive b
              cmpCode = "{ " <> bindA <> bindB <> "match (" <> refA <> ").cmp(" <> refB <> ") { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy ordAdt cmpCode)
    _, _ -> Nothing

emitFusedOptExpr
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> FusedOptCall
  -> Tuple String String
emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive optCall =
  let
    emitBoxed expectedTy argAlive e =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
    emitBorrowedStr tag argAlive e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
      _ -> case localVarName e of
        Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
        Just nm -> case map unwrapType (Map.lookup nm bound) of
          Just String -> Tuple "" (nm <> ".as_str()")
          Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
          _ -> Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
        Nothing ->
          let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound e
          in if unwrapType ty == String then
               Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
             else
               Tuple ("let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ") (tag <> ".unwrap_string_ref()")
    emitBorrowedAny tag argAlive e = case localVarName e of
      Just nm | codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == "crate::UnknownType" ->
        Tuple "" (if Set.member nm reuseContext.borrowedRefValVars then nm else "(&" <> nm <> ")")
      _ -> Tuple ("let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ") ("(&" <> tag <> ")")
  in case optCall of
    OptFromString sExpr ->
      let numPrefix = if currentMod == "Data_Number" then "crate::" else "Purs_Data_Number::"
          Tuple sBind sRef = emitBorrowedStr "__purust_num_s" alive sExpr
      in Tuple sBind (numPrefix <> "Data_Number_fromString_fast(" <> sRef <> ")")
    OptIntFromString rExpr sExpr ->
      let rCode = emitBoxed Int (Set.union alive (freeVariables sExpr)) rExpr
          Tuple sBind sRef = emitBorrowedStr "__purust_int_s" alive sExpr
      in Tuple ("let __purust_int_r: i64 = " <> rCode <> "; " <> sBind) ("purust_core::purust_int_from_string_opt(__purust_int_r, " <> sRef <> ")")
    OptStrIndexOf patExpr sExpr ->
      let Tuple pBind pRef = emitBorrowedStr "__purust_idx_p" (Set.union alive (freeVariables sExpr)) patExpr
          sIsVal = case localVarName sExpr of
            Just nm ->
              not (Set.member nm reuseContext.borrowedStrVars)
                && let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
                   in repr == "crate::UnknownType" || repr == "purust_core::Value"
            Nothing ->
              let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr)
              in repr == "crate::UnknownType" || repr == "purust_core::Value"
      in if sIsVal then
           let Tuple sBind sRef = emitBorrowedAny "__purust_idx_sv" alive sExpr
           in Tuple (pBind <> sBind) ("purust_core::purust_str_index_of_val_opt(" <> pRef <> ", " <> sRef <> ")")
         else
           let Tuple sBind sRef = emitBorrowedStr "__purust_idx_s" alive sExpr
           in Tuple (pBind <> sBind) ("purust_core::purust_str_index_of_opt(" <> pRef <> ", " <> sRef <> ")")
    OptCharToEnum nExpr ->
      let nCode = emitBoxed Int alive nExpr
      in Tuple "" ("purust_core::purust_char_to_enum_opt(" <> nCode <> ")")
    OptCharAt idxExpr sExpr ->
      let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
          idxCode = emitBoxed Int (Set.union alive (freeVariables sExpr)) idxExpr
          Tuple sBind sRef = emitBorrowedStr "__purust_cu_s" alive sExpr
          callExpr = case localVarName sExpr >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
            Just av -> cuPrefix <> "Data_String_CodeUnits__charAt_fast_ascii(__purust_cu_i, " <> sRef <> ", " <> av <> ")"
            Nothing -> cuPrefix <> "Data_String_CodeUnits__charAt_fast(__purust_cu_i, " <> sRef <> ")"
      in Tuple ("let __purust_cu_i: i64 = " <> idxCode <> "; " <> sBind) callExpr
    OptArrayIndex arrExpr idxExpr ->
      case localVarName arrExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars) of
        Just (Tuple nm sliceVar) ->
          let idxCode = emitBoxed Int alive idxExpr
              elExpr = if Set.member nm reuseContext.int32SliceVars then sliceVar <> "[__ia_i as usize] as i64" else sliceVar <> "[__ia_i as usize]"
          in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 && (__ia_i as usize) < " <> sliceVar <> ".len() { std::option::Option::Some(crate::mk_int(" <> elExpr <> ")) } else { std::option::Option::None } }")
        Nothing -> case localVarName arrExpr >>= \nm -> Map.lookup nm reuseContext.numArraySliceVars of
          Just sliceVar ->
            let idxCode = emitBoxed Int alive idxExpr
            in Tuple "" ("{ let __na_i: i64 = " <> idxCode <> "; if __na_i >= 0 && (__na_i as usize) < " <> sliceVar <> ".len() { std::option::Option::Some(crate::mk_number(" <> sliceVar <> "[__na_i as usize])) } else { std::option::Option::None } }")
          Nothing -> case localVarName arrExpr >>= \nm -> Map.lookup nm reuseContext.boxedArraySliceVars of
            Just sliceVar ->
              let idxCode = emitBoxed Int alive idxExpr
              in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sliceVar <> ".get(__ba_i as usize).cloned() } else { std::option::Option::None } }")
            Nothing ->
              let Tuple aBind aRef = emitBorrowedAny "__purust_arr_a" (Set.union alive (freeVariables idxExpr)) arrExpr
                  idxCode = emitBoxed Int alive idxExpr
              in Tuple aBind (aRef <> ".array_get_opt(" <> idxCode <> ")")
    OptForeignObjectLookup keyExpr objExpr ->
      let objTypeName = if currentMod == "Foreign_Object" then "crate::Object" else "Purs_Foreign_Object::Object"
          objTy = ADT "Object" [ "Foreign", "Object", "Object" ] []
          objRepr = codegenExprTypeWithValueEnums valueEnums currentMod false objTy
          Tuple kBind kRef = emitBorrowedStr "__purust_fo_k" (Set.union alive (freeVariables objExpr)) keyExpr
      in case localVarName objExpr of
        Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatForeignObject ->
          Tuple kBind (nm <> ".1.get(" <> kRef <> ").map(|&__i| " <> nm <> ".0[__i].1.clone())")
        Just nm | Just guardRef <- Map.lookup nm reuseContext.hoistedForeignObjVars ->
          Tuple kBind (guardRef <> ".get_indexed(" <> kRef <> ").cloned()")
        _ ->
          let Tuple oBind oRef = case localVarName objExpr of
                Just nm ->
                  let lRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
                  in if lRepr == objRepr then Tuple "" (nm <> ".as_ref()")
                     else if lRepr == "crate::UnknownType" then Tuple "" ("(" <> nm <> ").unwrap_class::<std::rc::Rc<" <> objTypeName <> ">>()")
                     else Tuple ("let __purust_fo_o = " <> emitBoxed objTy alive objExpr <> "; ") "__purust_fo_o.as_ref()"
                Nothing -> Tuple ("let __purust_fo_o = " <> emitBoxed objTy alive objExpr <> "; ") "__purust_fo_o.as_ref()"
          in Tuple (kBind <> oBind) (oRef <> ".get(" <> kRef <> ")")

-- | Directly emit a fused Option-producing call (`OptArrayIndex`, `OptIntFromString`, etc.)
-- | for an unboxed `targetUnboxedRet` without boxing into `Rc<Maybe>` and unboxing back.
-- | Required for borrowed-ref targets (`UnboxedMaybeRef`, `UnboxedMaybeStrRef`, `UnboxedMaybeAdtRef`)
-- | when a `Let` wrapper prevented `tryEmitUnboxedLet` from matching at the outer binding.
emitUnboxedFusedOptCall
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> UnboxedRetKind
  -> FusedOptCall
  -> Maybe String
emitUnboxedFusedOptCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive targetUk optCall =
  let
    emitIdx idxExpr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false idxExpr
      in boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxExpr) raw
    emitDirectNative =
      let Tuple optBind optExpr = emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive optCall
      in Just (if optBind == "" then optExpr else "{ " <> optBind <> optExpr <> " }")
  in case targetUk, optCall of
    UnboxedMaybeRef, OptArrayIndex arrExpr idxExpr
      | Just arrNm <- localVarName arrExpr
      , Just sv <- Map.lookup arrNm boxCtx.boxedArraySliceVars ->
          Just ("{ let __ba_i: i64 = " <> emitIdx idxExpr <> "; if __ba_i >= 0 { " <> sv <> ".get(__ba_i as usize) } else { std::option::Option::None } }")
    UnboxedMaybeStrRef, OptArrayIndex arrExpr idxExpr
      | Just arrNm <- localVarName arrExpr
      , Map.lookup arrNm boxCtx.unboxedVars == Just UnboxedStrArray ->
          Just (arrNm <> ".get_str(" <> emitIdx idxExpr <> ")")
    UnboxedMaybeAdtRef _, OptArrayIndex arrExpr idxExpr
      | Just arrNm <- localVarName arrExpr
      , Just ai <- Map.lookup arrNm boxCtx.adtArraySliceVars ->
          let getExpr = if ai.isScalarAdt then ai.sliceVar <> ".get(__ba_i as usize)" else ai.sliceVar <> ".get(__ba_i as usize).copied()"
          in Just ("{ let __ba_i: i64 = " <> emitIdx idxExpr <> "; if __ba_i >= 0 { " <> getExpr <> " } else { std::option::Option::None } }")
    UnboxedMaybe Int, OptArrayIndex arrExpr idxExpr
      | Just arrNm <- localVarName arrExpr
      , Just sv <- Map.lookup arrNm boxCtx.intArraySliceVars ->
          let isI32 = Set.member arrNm boxCtx.int32SliceVars
          in Just ("{ let __ia_i: i64 = " <> emitIdx idxExpr <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize)" <> (if isI32 then ".copied().map(|__x| __x as i64)" else ".copied()") <> " } else { std::option::Option::None } }")
    UnboxedMaybe Number, OptArrayIndex arrExpr idxExpr
      | Just arrNm <- localVarName arrExpr
      , Just sv <- Map.lookup arrNm boxCtx.numArraySliceVars ->
          Just ("{ let __na_i: i64 = " <> emitIdx idxExpr <> "; if __na_i >= 0 { " <> sv <> ".get(__na_i as usize).copied() } else { std::option::Option::None } }")
    UnboxedMaybe targetTy, OptFromString _ | unwrapType targetTy == Number -> emitDirectNative
    UnboxedMaybe targetTy, OptIntFromString _ _ | unwrapType targetTy == Int -> emitDirectNative
    UnboxedMaybe targetTy, OptStrIndexOf _ _ | unwrapType targetTy == Int -> emitDirectNative
    UnboxedMaybe targetTy, OptCharToEnum _ | unwrapType targetTy == Char -> emitDirectNative
    UnboxedMaybe targetTy, OptCharAt _ _ | unwrapType targetTy == Char -> emitDirectNative
    UnboxedMaybe targetTy, OptArrayIndex _ _ | unwrapType targetTy == Any -> emitDirectNative
    UnboxedMaybe targetTy, OptForeignObjectLookup _ _ | unwrapType targetTy == Any -> emitDirectNative
    _, _ -> Nothing
