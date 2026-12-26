-- | Inline Ord comparator lowering and fused Option-producing call emission.
module Purust.CodeGen.Expr.FusedOptEmit
  ( emitInlineOrdImplCall
  , emitFusedOptExpr
  , emitBoxedFusedOptCall
  , emitUnboxedFusedOptCall
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.Analysis.RecordLayouts (lookupRecordFieldKind)
import Purust.CodeGen.Types (FlatMapKind(..), ReuseContext, LoopContext, FusedOptCall(..), EmitExprFn, STArrElemKind(..), UnboxedRetKind(..))
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, borrowValueLocalExpr, isArenaLocalVar, isArenaRcInVar, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, classifyOrderingTag, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, isTrivialPureArg, localIdentOf, localVarName, recordFieldIdent, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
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
    boxCtx = reuseContext { targetUnboxedRet = Nothing, targetArrayPush = Nothing, targetStrOut = Nothing }
    emitBoxed expectedTy argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
          useTyped = isScalarExpected && unwrapType actualTy == Any
          effExpr = if useTyped then NeutralExpr (Typed expectedTy expr) else expr
          raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
          effActualTy = if useTyped then expectedTy else actualTy
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
    unboxedFieldStrBorrow fTy refVar =
      let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
      in if fRepr == "purust_core::PursString" || fRepr == "String" then Just (refVar <> ".as_str()")
         else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then Just (refVar <> ".unwrap_string_ref()")
         else Nothing
    -- Borrow a `&str` without cloning `String` for literals, live locals, or ctor field reads!
    emitStrRefBinding tagPrefix argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          clean = stripCodegenWrappers expr
          fallbackStr =
            let tmpVar = "__ord_s_" <> tagPrefix
            in if unwrapType actualTy == String then
                 Tuple ("let " <> tmpVar <> " = " <> emitBoxed String argAlive expr <> "; ") (tmpVar <> ".as_str()")
               else
                 Tuple ("let " <> tmpVar <> " = " <> emitBoxed Any argAlive expr <> "; ") (tmpVar <> ".unwrap_string_ref()")
      in case clean of
        NeutralExpr (Lit (LitString s)) ->
          Tuple "" (rustStrLiteral s)
        NeutralExpr (Local (Just (Ident n)) _) ->
          let nSan = sanitizeIdent n
              localTy = fromMaybe actualTy (Map.lookup nSan bound)
          in if Set.member nSan reuseContext.borrowedStrVars then Tuple "" nSan
             else if Map.member nSan reuseContext.unboxedVars || Map.member nSan reuseContext.borrowedTupleVars || Map.member nSan reuseContext.stackListParams then fallbackStr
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
               Just bNm | Just uk <- Map.lookup bNm reuseContext.unboxedVars -> case uk of
                 UnboxedMaybe fTy | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                   case unboxedFieldStrBorrow fTy "__f" of
                     Just fb -> Tuple "" ("{ match &" <> bNm <> " { std::option::Option::Some(ref __f) => " <> fb <> ", _ => unreachable!() } }")
                     Nothing -> fallbackStr
                 UnboxedMaybeRef | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                   Tuple "" ("{ match " <> bNm <> " { std::option::Option::Some(__f) => __f.unwrap_string_ref(), _ => unreachable!() } }")
                 UnboxedMaybeStrRef | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                   Tuple "" ("{ match " <> bNm <> " { std::option::Option::Some(__f) => __f, _ => unreachable!() } }")
                 UnboxedEither _ rTy | modName == "Data_Either" && cName == "Right" && fieldIdx == 0 ->
                   case unboxedFieldStrBorrow rTy "__f" of
                     Just fb -> Tuple "" ("{ match &" <> bNm <> " { std::result::Result::Ok(ref __f) => " <> fb <> ", _ => unreachable!() } }")
                     Nothing -> fallbackStr
                 UnboxedEither lTy _ | modName == "Data_Either" && cName == "Left" && fieldIdx == 0 ->
                   case unboxedFieldStrBorrow lTy "__f" of
                     Just fb -> Tuple "" ("{ match &" <> bNm <> " { std::result::Result::Err(ref __f) => " <> fb <> ", _ => unreachable!() } }")
                     Nothing -> fallbackStr
                 UnboxedEitherTuple lTy _ _ | modName == "Data_Either" && cName == "Left" && fieldIdx == 0 ->
                   case unboxedFieldStrBorrow lTy "__f" of
                     Just fb -> Tuple "" ("{ match &" <> bNm <> " { std::result::Result::Err(ref __f) => " <> fb <> ", _ => unreachable!() } }")
                     Nothing -> fallbackStr
                 UnboxedTuple t0 t1 | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                   let fTy = if fieldIdx == 0 then t0 else t1
                       fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                   in if fRepr == "purust_core::PursString" || fRepr == "String" then Tuple "" ("(" <> bNm <> ")." <> show fieldIdx <> ".as_str()")
                      else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then Tuple "" ("(" <> bNm <> ")." <> show fieldIdx <> ".unwrap_string_ref()")
                      else fallbackStr
                 _ -> fallbackStr
               Just bNm | Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm ->
                 let effEnum = arenaEnumForVar reuseContext.activeArena bNm enumName
                 in Tuple "" ("{ match " <> bNm <> " { " <> effEnum <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() } }")
               _ ->
                 let baseCode = emitBoxed expectedBaseTy argAlive base
                 in Tuple ("let " <> baseVar <> " = " <> baseCode <> "; ")
                          ("{ match (" <> baseVar <> ").as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() } }")
        _ -> fallbackStr
  in case directCallName currentMod fn, argsArr of
    -- Partial 3-arg comparators: zero-alloc Func2::Static!
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: i64, _a1: i64| -> " <> ordTyStr <> " { match _a0.cmp(&_a1) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } } as fn(i64, i64) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Int, Int ] ordAdt) staticFn)
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: purust_core::PursString, _a1: purust_core::PursString| -> " <> ordTyStr <> " { match _a0.as_str().cmp(_a1.as_str()) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } } as fn(purust_core::PursString, purust_core::PursString) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ String, String ] ordAdt) staticFn)
    Just "Data_Ord_ordNumberImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: f64, _a1: f64| -> " <> ordTyStr <> " { if _a0 < _a1 { " <> tagCtor tLt <> " } else if _a0 == _a1 { " <> tagCtor tEq <> " } else { " <> tagCtor tGt <> " } } as fn(f64, f64) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Number, Number ] ordAdt) staticFn)
    -- Saturated 5-arg comparators: direct inline zero-clone comparison!
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt, a, b ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let aCode = emitBoxed Int (Set.union alive (freeVariables b)) a
              bCode = emitBoxed Int alive b
              cmpCode = "match (" <> aCode <> ").cmp(&(" <> bCode <> ")) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy ordAdt cmpCode)
    Just "Data_Ord_ordNumberImpl", [ lt, eq, gt, a, b ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let aCode = emitBoxed Number (Set.union alive (freeVariables b)) a
              bCode = emitBoxed Number alive b
              cmpCode = "{ let __pa: f64 = " <> aCode <> "; let __pb: f64 = " <> bCode <> "; if __pa < __pb { " <> tagCtor tLt <> " } else if __pa == __pb { " <> tagCtor tEq <> " } else { " <> tagCtor tGt <> " } }"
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
    emitBorrowedAny tag argAlive e = case stripCodegenWrappers e of
      _ | Just nm <- localVarName e
        , isDirectValueLocal reuseContext nm
        , codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == "crate::UnknownType" ->
          Tuple "" ("(" <> borrowValueLocalExpr reuseContext nm <> ")")
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
        | Just bNm <- localVarName base
        , not (Map.member bNm reuseContext.stackListParams)
        , not (Map.member bNm reuseContext.unboxedVars)
        , Just bTy <- Map.lookup bNm bound ->
            let modName = case mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> currentMod
                baseEnumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                enumName = arenaEnumForVar reuseContext.activeArena bNm baseEnumName
                cName = sanitizeIdent ctorName
                ctorFqn = modName <> "_" <> cName
                fieldTy = case Map.lookup ctorFqn aritiesMap of
                  Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                  Nothing -> Any
                fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
                isRc = bRepr == ("std::rc::Rc<" <> baseEnumName <> ">")
                isBorrowed = Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm
                isBorrowedRc = Set.member bNm reuseContext.borrowedRcAdtVars
            in if (fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value") && not (modName == "Data_Map_Internal" && tyNameStr == "Map") && (isRc || isBorrowed || isBorrowedRc) then
                 let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                     baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
                 in Tuple "" ("({ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => __f, _ => unreachable!() } })")
               else Tuple ("let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ") ("(&" <> tag <> ")")
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
        , Set.member k dr.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
            Tuple "" ("(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap())")
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , not (Map.member bNm reuseContext.unboxedVars)
        , not (Map.member bNm reuseContext.unboxedRecStateVars)
        , not (Map.member bNm reuseContext.directRecPtrVars)
        , Just bTy <- Map.lookup bNm bound
        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
        , Set.member k rec.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
            in Tuple ("let " <> tag <> "_cow: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ") } }; ") ("(&*" <> tag <> "_cow)")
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
          sAlive = if String.null pBind then Set.union alive (freeVariables patExpr) else alive
          sIsVal = case localVarName sExpr of
            Just nm ->
              not (Set.member nm reuseContext.borrowedStrVars)
                && let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
                   in repr == "crate::UnknownType" || repr == "purust_core::Value"
            Nothing ->
              let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr)
              in repr == "crate::UnknownType" || repr == "purust_core::Value"
      in case localVarName sExpr >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
           Just av ->
             let Tuple sBind sRef = emitBorrowedStr "__purust_idx_s" sAlive sExpr
             in Tuple (pBind <> sBind) ("purust_core::purust_str_index_of_ascii_opt(" <> pRef <> ", " <> sRef <> ", " <> av <> ")")
           Nothing ->
             if sIsVal then
               let Tuple sBind sRef = emitBorrowedAny "__purust_idx_sv" sAlive sExpr
               in Tuple (pBind <> sBind) ("purust_core::purust_str_index_of_val_opt(" <> pRef <> ", " <> sRef <> ")")
             else
               let Tuple sBind sRef = emitBorrowedStr "__purust_idx_s" sAlive sExpr
               in Tuple (pBind <> sBind) ("purust_core::purust_str_index_of_opt(" <> pRef <> ", " <> sRef <> ")")
    OptStrIndexOfStartingAt patExpr startExpr sExpr ->
      let Tuple pBind pRef = emitBorrowedStr "__purust_idxa_p" (Set.union alive (Set.union (freeVariables startExpr) (freeVariables sExpr))) patExpr
          sAlive = if String.null pBind then Set.union alive (freeVariables patExpr) else alive
          startCode = emitBoxed Int (Set.union sAlive (freeVariables sExpr)) startExpr
          sIsVal = case localVarName sExpr of
            Just nm ->
              not (Set.member nm reuseContext.borrowedStrVars)
                && let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
                   in repr == "crate::UnknownType" || repr == "purust_core::Value"
            Nothing ->
              let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr)
              in repr == "crate::UnknownType" || repr == "purust_core::Value"
      in case localVarName sExpr >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
           Just av ->
             let Tuple sBind sRef = emitBorrowedStr "__purust_idxa_s" sAlive sExpr
             in Tuple (pBind <> "let __purust_idxa_i: i64 = " <> startCode <> "; " <> sBind) ("purust_core::purust_str_index_of_at_ascii_opt(" <> pRef <> ", __purust_idxa_i, " <> sRef <> ", " <> av <> ")")
           Nothing ->
             if sIsVal then
               let Tuple sBind sRef = emitBorrowedAny "__purust_idxa_sv" sAlive sExpr
               in Tuple (pBind <> "let __purust_idxa_i: i64 = " <> startCode <> "; " <> sBind) ("purust_core::purust_str_index_of_at_val_opt(" <> pRef <> ", __purust_idxa_i, " <> sRef <> ")")
             else
               let Tuple sBind sRef = emitBorrowedStr "__purust_idxa_s" sAlive sExpr
               in Tuple (pBind <> "let __purust_idxa_i: i64 = " <> startCode <> "; " <> sBind) ("purust_core::purust_str_index_of_at_opt(" <> pRef <> ", __purust_idxa_i, " <> sRef <> ")")
    OptStrLastIndexOf patExpr sExpr ->
      let Tuple pBind pRef = emitBorrowedStr "__purust_lidx_p" (Set.union alive (freeVariables sExpr)) patExpr
          sAlive = if String.null pBind then Set.union alive (freeVariables patExpr) else alive
          sIsVal = case localVarName sExpr of
            Just nm ->
              not (Set.member nm reuseContext.borrowedStrVars)
                && let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
                   in repr == "crate::UnknownType" || repr == "purust_core::Value"
            Nothing ->
              let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr)
              in repr == "crate::UnknownType" || repr == "purust_core::Value"
      in case localVarName sExpr >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
           Just av ->
             let Tuple sBind sRef = emitBorrowedStr "__purust_lidx_s" sAlive sExpr
             in Tuple (pBind <> sBind) ("purust_core::purust_str_last_index_of_ascii_opt(" <> pRef <> ", " <> sRef <> ", " <> av <> ")")
           Nothing ->
             if sIsVal then
               let Tuple sBind sRef = emitBorrowedAny "__purust_lidx_sv" sAlive sExpr
               in Tuple (pBind <> sBind) ("purust_core::purust_str_last_index_of_val_opt(" <> pRef <> ", " <> sRef <> ")")
             else
               let Tuple sBind sRef = emitBorrowedStr "__purust_lidx_s" sAlive sExpr
               in Tuple (pBind <> sBind) ("purust_core::purust_str_last_index_of_opt(" <> pRef <> ", " <> sRef <> ")")
    OptStrLastIndexOfStartingAt patExpr startExpr sExpr ->
      let Tuple pBind pRef = emitBorrowedStr "__purust_lidxa_p" (Set.union alive (Set.union (freeVariables startExpr) (freeVariables sExpr))) patExpr
          sAlive = if String.null pBind then Set.union alive (freeVariables patExpr) else alive
          startCode = emitBoxed Int (Set.union sAlive (freeVariables sExpr)) startExpr
          sIsVal = case localVarName sExpr of
            Just nm ->
              not (Set.member nm reuseContext.borrowedStrVars)
                && let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
                   in repr == "crate::UnknownType" || repr == "purust_core::Value"
            Nothing ->
              let repr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr)
              in repr == "crate::UnknownType" || repr == "purust_core::Value"
      in case localVarName sExpr >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
           Just av ->
             let Tuple sBind sRef = emitBorrowedStr "__purust_lidxa_s" sAlive sExpr
             in Tuple (pBind <> "let __purust_lidxa_i: i64 = " <> startCode <> "; " <> sBind) ("purust_core::purust_str_last_index_of_at_ascii_opt(" <> pRef <> ", __purust_lidxa_i, " <> sRef <> ", " <> av <> ")")
           Nothing ->
             if sIsVal then
               let Tuple sBind sRef = emitBorrowedAny "__purust_lidxa_sv" sAlive sExpr
               in Tuple (pBind <> "let __purust_lidxa_i: i64 = " <> startCode <> "; " <> sBind) ("purust_core::purust_str_last_index_of_at_val_opt(" <> pRef <> ", __purust_lidxa_i, " <> sRef <> ")")
             else
               let Tuple sBind sRef = emitBorrowedStr "__purust_lidxa_s" sAlive sExpr
               in Tuple (pBind <> "let __purust_lidxa_i: i64 = " <> startCode <> "; " <> sBind) ("purust_core::purust_str_last_index_of_at_opt(" <> pRef <> ", __purust_lidxa_i, " <> sRef <> ")")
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
      case Tuple (localVarName arrExpr >>= flip Map.lookup reuseContext.borrowedFrozenSTArrs) (localVarName arrExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars)) of
        Tuple (Just fz) _ ->
          let idxCode = emitBoxed Int alive idxExpr
              optVal = case fz.elemKind of
                STArrInt -> "usize::try_from(__fz_i).ok().and_then(|__u| " <> fz.vecVar <> ".get(__u).copied()).map(|__x| crate::mk_int(__x as i64))"
                STArrNumber -> "usize::try_from(__fz_i).ok().and_then(|__u| " <> fz.vecVar <> ".get(__u).copied()).map(crate::mk_number)"
                STArrBool -> "usize::try_from(__fz_i).ok().and_then(|__u| " <> fz.vecVar <> ".get(__u).copied()).map(crate::mk_bool)"
                STArrAdt _ _ _ -> "usize::try_from(__fz_i).ok().and_then(|__u| " <> fz.vecVar <> ".get(__u).cloned()).map(purust_core::Value::box_shared)"
                STArrBoxed -> "usize::try_from(__fz_i).ok().and_then(|__u| " <> fz.vecVar <> ".get(__u).cloned())"
          in Tuple "" ("{ let __fz_i: i64 = " <> idxCode <> "; " <> optVal <> " }")
        Tuple Nothing (Just (Tuple nm sliceVar)) ->
          let idxCode = emitBoxed Int alive idxExpr
              elExpr = if Set.member nm reuseContext.int32SliceVars then sliceVar <> "[__ia_i as usize] as i64" else sliceVar <> "[__ia_i as usize]"
          in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 && (__ia_i as usize) < " <> sliceVar <> ".len() { std::option::Option::Some(crate::mk_int(" <> elExpr <> ")) } else { std::option::Option::None } }")
        Tuple Nothing Nothing -> case localVarName arrExpr >>= \nm -> Map.lookup nm reuseContext.numArraySliceVars of
          Just sliceVar ->
            let idxCode = emitBoxed Int alive idxExpr
            in Tuple "" ("{ let __na_i: i64 = " <> idxCode <> "; if __na_i >= 0 && (__na_i as usize) < " <> sliceVar <> ".len() { std::option::Option::Some(crate::mk_number(" <> sliceVar <> "[__na_i as usize])) } else { std::option::Option::None } }")
          Nothing -> case localVarName arrExpr >>= \nm -> Map.lookup nm reuseContext.f32ArraySliceVars of
            Just sliceVar ->
              let idxCode = emitBoxed Int alive idxExpr
              in Tuple "" ("{ let __fa_i: i64 = " <> idxCode <> "; if __fa_i >= 0 && (__fa_i as usize) < " <> sliceVar <> ".len() { std::option::Option::Some(crate::mk_float32(" <> sliceVar <> "[__fa_i as usize])) } else { std::option::Option::None } }")
            Nothing -> case Tuple (localVarName arrExpr >>= flip Map.lookup reuseContext.flatRecSliceVars) (localVarName arrExpr >>= flip Map.lookup reuseContext.boxedArraySliceVars) of
              Tuple (Just fr) _ ->
                let idxCode = emitBoxed Int alive idxExpr
                in Tuple "" ("{ let __fr_i: i64 = " <> idxCode <> "; if __fr_i >= 0 { " <> fr.sliceVar <> ".get(__fr_i as usize).cloned().map(purust_core::" <> fr.structName <> "::into_value) } else { std::option::Option::None } }")
              Tuple Nothing (Just sliceVar) ->
                let idxCode = emitBoxed Int alive idxExpr
                in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sliceVar <> ".get(__ba_i as usize).cloned() } else { std::option::Option::None } }")
              Tuple Nothing Nothing -> case directCallName currentMod arrExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.constStaticSliceCafs) of
                Just (Tuple nm cs) ->
                  let idxCode = emitBoxed Int alive idxExpr
                      boxEl = case cs.kind of
                        "i32" -> "crate::mk_int(__v as i64)"
                        "f64" -> "crate::mk_number(__v)"
                        "bool" -> "crate::mk_bool(__v)"
                        k -> "purust_core::" <> String.drop 4 k <> "::into_value(__v)"
                  in Tuple "" ("{ let __si: i64 = " <> idxCode <> "; if __si >= 0 { " <> nm <> "__static_slice().get(__si as usize).copied().map(|__v| " <> boxEl <> ") } else { std::option::Option::None } }")
                Nothing ->
                  case stripCodegenWrappers arrExpr of
                  NeutralExpr (Lit (LitArray elems)) | Array.length elems <= 32 ->
                    let n = Array.length elems
                        isSimplePure e = case stripCodegenWrappers e of
                          NeutralExpr (Local _ _) -> true
                          NeutralExpr (Lit (LitInt _)) -> true
                          NeutralExpr (Lit (LitNumber _)) -> true
                          NeutralExpr (Lit (LitBoolean _)) -> true
                          NeutralExpr (Lit (LitChar _)) -> true
                          NeutralExpr (Lit (LitString _)) -> true
                          _ -> false
                    in if n == 0 then
                         let idxCode = emitBoxed Int alive idxExpr
                         in Tuple "" ("{ let _ = " <> idxCode <> "; std::option::Option::None::<crate::UnknownType> }")
                       else if Array.all isSimplePure elems then
                         let elemsFvs = Array.foldl (\s e -> Set.union s (freeVariables e)) Set.empty elems
                             idxCode = emitBoxed Int (Set.union alive elemsFvs) idxExpr
                             arms = Array.mapWithIndex (\i el ->
                               show i <> " => std::option::Option::Some(" <> emitBoxed Any alive el <> ")"
                             ) elems
                         in Tuple "" ("match (" <> idxCode <> ") { " <> String.joinWith ", " arms <> ", _ => std::option::Option::None }")
                       else
                         let idxFvs = freeVariables idxExpr
                             emitElems i = case Array.index elems i of
                               Nothing -> []
                               Just el ->
                                 let restFvs = Array.foldl (\s e -> Set.union s (freeVariables e)) idxFvs (Array.drop (i + 1) elems)
                                     c = emitBoxed Any (Set.union alive restFvs) el
                                 in Array.cons c (emitElems (i + 1))
                             elCodes = emitElems 0
                             idxCode = emitBoxed Int alive idxExpr
                         in Tuple "" ("{ let mut __la: [crate::UnknownType; " <> show n <> "] = [" <> String.joinWith ", " elCodes <> "]; let __li: i64 = " <> idxCode <> "; if __li >= 0 && (__li as usize) < " <> show n <> "usize { std::option::Option::Some(std::mem::replace(&mut __la[__li as usize], purust_core::Value::Unit)) } else { std::option::Option::None } }")
                  _ ->
                    let Tuple aBind aRef = emitBorrowedAny "__purust_arr_a" (Set.union alive (freeVariables idxExpr)) arrExpr
                        idxAlive = if String.null aBind then Set.union alive (freeVariables arrExpr) else alive
                        idxCode = emitBoxed Int idxAlive idxExpr
                    in Tuple aBind (aRef <> ".array_get_opt(" <> idxCode <> ")")
    OptArrayUpdateAt idxExpr valExpr arrExpr ->
      let idxCode = emitBoxed Int (Set.unions [ alive, freeVariables valExpr, freeVariables arrExpr ]) idxExpr
          valCode = emitBoxed Any (Set.union alive (freeVariables arrExpr)) valExpr
          arrCode = emitBoxed Any alive arrExpr
      in Tuple "" ("{ let __ua_i: i64 = " <> idxCode <> "; let __ua_v = " <> valCode <> "; (" <> arrCode <> ").array_update_at_opt(__ua_i, __ua_v) }")
    OptArrayFindIndex predExpr arrExpr ->
      let
        baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
        Tuple aBind aRef = emitBorrowedAny "__fi_arr" (Set.union alive (freeVariables predExpr)) arrExpr
        arrAliveKeep = if String.null aBind then freeVariables arrExpr else Set.empty
        aliveWithArr = Set.union alive arrAliveKeep
        refineArrElemTy elTy0 = case unwrapType elTy0 of
          Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arrExpr) of
            Array elemT -> case unwrapType elemT of
              Record (Row _ Nothing) -> elemT
              Int -> Int
              Number -> Number
              String -> String
              _ -> elTy0
            _ -> elTy0
          _ -> elTy0
        emitLoop setupStmts elParam elTy borrowStrEl borrowRecEl predCode =
          let bindElInt =
                if elParam == "_" then ""
                else if borrowRecEl then "            let __fi_v = crate::mk_int(__fi_el);\n            let " <> elParam <> " = &__fi_v;\n"
                else if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __fi_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__fi_el)" <> ";\n"
              bindElNum =
                if elParam == "_" then ""
                else if borrowRecEl then "            let __fi_v = crate::mk_number(__fi_el);\n            let " <> elParam <> " = &__fi_v;\n"
                else if unwrapType elTy == Number then "            let mut " <> elParam <> ": f64 = __fi_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_number(__fi_el)" <> ";\n"
              bindElRef =
                if elParam == "_" then ""
                else if borrowStrEl then "            let " <> elParam <> ": &str = __fi_el.unwrap_string_ref();\n"
                else if borrowRecEl then "            let " <> elParam <> " = __fi_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fi_el.clone()" <> ";\n"
              bindElOwned =
                if elParam == "_" then ""
                else if borrowStrEl then "            let " <> elParam <> ": &str = __fi_el.unwrap_string_ref();\n"
                else if borrowRecEl then "            let " <> elParam <> " = &__fi_el;\n"
                else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fi_el" <> ";\n"
              loopCode =
                "{\n" <> setupStmts <> "    let mut __fi_res: std::option::Option<i64> = std::option::Option::None;\n    match purust_core::IntItemsRef::from(" <> aRef <> ") {\n" <>
                (if unwrapType elTy == Int || unwrapType elTy == Any then
                  "        purust_core::IntItemsRef::Ints32(__fi_ints) => {\n            for (__fi_i, &__fi_el32) in __fi_ints.iter().enumerate() {\n                let __fi_el: i64 = __fi_el32 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { __fi_res = std::option::Option::Some(__fi_i as i64); break; }\n            }\n        }\n" <>
                  "        purust_core::IntItemsRef::Ints(__fi_ints) => {\n            for (__fi_i, &__fi_el) in __fi_ints.iter().enumerate() {\n" <> bindElInt <> "                if " <> predCode <> " { __fi_res = std::option::Option::Some(__fi_i as i64); break; }\n            }\n        }\n"
                else "") <>
                (if unwrapType elTy == Number || unwrapType elTy == Any then
                  "        purust_core::IntItemsRef::Numbers(__fi_nums) => {\n            for (__fi_i, &__fi_el) in __fi_nums.iter().enumerate() {\n" <> bindElNum <> "                if " <> predCode <> " { __fi_res = std::option::Option::Some(__fi_i as i64); break; }\n            }\n        }\n"
                else "") <>
                "        purust_core::IntItemsRef::Boxed(__fi_vals) => {\n            for (__fi_i, __fi_el) in __fi_vals.iter().enumerate() {\n" <> bindElRef <> "                if " <> predCode <> " { __fi_res = std::option::Option::Some(__fi_i as i64); break; }\n            }\n        }\n" <>
                "        _ => {\n            for (__fi_i, __fi_el) in (" <> aRef <> ").array_iter().enumerate() {\n" <> bindElOwned <> "                if " <> predCode <> " { __fi_res = std::option::Option::Some(__fi_i as i64); break; }\n            }\n        }\n    }\n    __fi_res\n}"
          in Tuple aBind loopCode
        emitInlined setupStmts curBound curReuse elParam elTy body =
          let elTyRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
              noShadow = not (Set.member elParam (boundNames body))
              borrowStrEl = elParam /= "_" && unwrapType elTy == String && noShadow
                && strVarIsBorrowSafe currentMod aritiesMap curReuse.strBorrowFns Nothing elParam body
              borrowRecEl = not borrowStrEl && elParam /= "_" && elTyRepr == "crate::UnknownType" && noShadow
              loopBound = if elParam /= "_" then Map.insert elParam elTy curBound else curBound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union aliveWithArr outerFree)
              predReuse0 = if elParam /= "_" then shadowReuseVars [ elParam ] curReuse else curReuse
              predReuse =
                if borrowStrEl then predReuse0 { borrowedStrVars = Set.insert elParam predReuse0.borrowedStrVars }
                else if borrowRecEl then predReuse0 { borrowedRefValVars = Set.insert elParam predReuse0.borrowedRefValVars }
                else predReuse0
              predRaw = emitExpr renames valueEnums currentMod allZeroArity predReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound loopAlive false body
              predCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) predRaw
          in emitLoop setupStmts elParam elTy borrowStrEl borrowRecEl predCode
        peelLetsToAbs outerElTy curBound curReuse stmts e =
          let curElTy = case unwrapType outerElTy of
                Any -> fromMaybe Any (Array.head (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)))
                _ -> outerElTy
          in case extractDirectAbsParams 1 e of
            Just (Tuple params body) ->
              let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)
                  elParam = fromMaybe "_" (Array.index params 0)
                  inferredArgTy = fromMaybe Any (Array.index argTys 0)
                  elTy = refineArrElemTy (if unwrapType inferredArgTy == Any then curElTy else inferredArgTy)
              in Just { setupStmts: stmts, curBound, curReuse, elParam, elTy, body }
            Nothing -> case stripCodegenWrappers e of
              NeutralExpr (Let mbId lvl val inner) ->
                let nm = localIdentOf mbId lvl
                    valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                    valAlive = Set.union aliveWithArr (freeVariables inner)
                    valCode = emitExpr renames valueEnums currentMod allZeroArity curReuse (argLoopContext mbLoop) aritiesMap globalClassFields curBound valAlive false val
                    stmt = if nm == "_" then "    let _ = " <> valCode <> ";\n" else "    let mut " <> nm <> " = " <> valCode <> ";\n"
                    nextBound = if nm == "_" then curBound else Map.insert nm valTy curBound
                    nextReuse = if nm == "_" then curReuse else shadowReuseVars [ nm ] curReuse
                in peelLetsToAbs curElTy nextBound nextReuse (stmts <> stmt) inner
              _ -> Nothing
        tryDirectCallEta = case stripCodegenWrappers predExpr of
          _ | Just fullName <- directCallName currentMod predExpr
            , not (Set.member fullName allZeroArity)
            , Just fnTy <- Map.lookup fullName aritiesMap
            , [ elArgTy ] <- extractAllArgTypes fnTy ->
                let elIdent = Just (Ident "__purust_fi_el")
                    elLvl = Level (-1)
                    body = NeutralExpr (App predExpr (NonEmptyArray.singleton (NeutralExpr (Local elIdent elLvl))))
                in Just { elParam: "__purust_fi_el", elTy: refineArrElemTy elArgTy, body }
          NeutralExpr (App g partialArgs)
            | pArr <- NonEmptyArray.toArray partialArgs
            , Just fullName <- directCallName currentMod g
            , not (Set.member fullName allZeroArity)
            , Just fnTy <- Map.lookup fullName aritiesMap
            , argTys <- extractAllArgTypes fnTy
            , Array.length argTys == Array.length pArr + 1
            , Array.all (\a -> isJust (localVarName a) || isTrivialPureArg a) pArr
            , not (Set.member "__purust_fi_el" (freeVariables predExpr)) ->
                let elIdent = Just (Ident "__purust_fi_el")
                    elLvl = Level (-1)
                    elArgTy = fromMaybe Any (Array.last argTys)
                    body = NeutralExpr (App g (NonEmptyArray.snoc partialArgs (NeutralExpr (Local elIdent elLvl))))
                in Just { elParam: "__purust_fi_el", elTy: refineArrElemTy elArgTy, body }
          _ -> Nothing
      in case peelLetsToAbs Any bound baseCtx "" predExpr of
        Just r -> emitInlined r.setupStmts r.curBound r.curReuse r.elParam r.elTy r.body
        Nothing -> case tryDirectCallEta of
          Just r -> emitInlined "" bound baseCtx r.elParam r.elTy r.body
          Nothing ->
            let predTy = inferTypeExpr currentMod aritiesMap globalClassFields bound predExpr
                pArgTy = refineArrElemTy (fromMaybe Any (Array.head (extractAllArgTypes predTy)))
                pRetTy = extractFinalRetType predTy
                retIsBool = unwrapType pRetTy == Boolean
                targetPredTy = Func [ pArgTy ] (if retIsBool then Boolean else Any)
                predFnCode = emitBoxed targetPredTy aliveWithArr predExpr
                setupStmts = "    let __fi_pred = " <> predFnCode <> ";\n"
                invokeRaw = "(__fi_pred).invoke(__fi_v_el)"
                predCode = if retIsBool then invokeRaw else boxUnbox renames valueEnums globalClassFields currentMod Boolean Any invokeRaw
            in emitLoop setupStmts "__fi_v_el" pArgTy false false predCode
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
      | Just nm <- directCallName currentMod arrExpr
      , Just cs <- Map.lookup nm boxCtx.constStaticSliceCafs
      , cs.kind == "i32" ->
          Just ("{ let __si: i64 = " <> emitIdx idxExpr <> "; if __si >= 0 { " <> nm <> "__static_slice().get(__si as usize).copied().map(|__v| __v as i64) } else { std::option::Option::None } }")
    UnboxedMaybe Int, OptArrayIndex arrExpr idxExpr
      | Just arrNm <- localVarName arrExpr
      , Just sv <- Map.lookup arrNm boxCtx.intArraySliceVars ->
          let isI32 = Set.member arrNm boxCtx.int32SliceVars
          in Just ("{ let __ia_i: i64 = " <> emitIdx idxExpr <> "; if __ia_i >= 0 { " <> sv <> ".get(__ia_i as usize)" <> (if isI32 then ".copied().map(|__x| __x as i64)" else ".copied()") <> " } else { std::option::Option::None } }")
    UnboxedMaybe Number, OptArrayIndex arrExpr idxExpr
      | Just nm <- directCallName currentMod arrExpr
      , Just cs <- Map.lookup nm boxCtx.constStaticSliceCafs
      , cs.kind == "f64" ->
          Just ("{ let __si: i64 = " <> emitIdx idxExpr <> "; if __si >= 0 { " <> nm <> "__static_slice().get(__si as usize).copied() } else { std::option::Option::None } }")
    UnboxedMaybe Number, OptArrayIndex arrExpr idxExpr
      | Just arrNm <- localVarName arrExpr
      , Just sv <- Map.lookup arrNm boxCtx.numArraySliceVars ->
          Just ("{ let __na_i: i64 = " <> emitIdx idxExpr <> "; if __na_i >= 0 { " <> sv <> ".get(__na_i as usize).copied() } else { std::option::Option::None } }")
    UnboxedMaybe fTy, OptArrayIndex arrExpr idxExpr
      | isFloat32Type fTy
      , Just arrNm <- localVarName arrExpr
      , Just sv <- Map.lookup arrNm boxCtx.f32ArraySliceVars ->
          Just ("{ let __fa_i: i64 = " <> emitIdx idxExpr <> "; if __fa_i >= 0 { " <> sv <> ".get(__fa_i as usize).copied() } else { std::option::Option::None } }")
    UnboxedMaybe targetTy, OptFromString _ | unwrapType targetTy == Number -> emitDirectNative
    UnboxedMaybe targetTy, OptIntFromString _ _ | unwrapType targetTy == Int -> emitDirectNative
    UnboxedMaybe targetTy, OptStrIndexOf _ _ | unwrapType targetTy == Int -> emitDirectNative
    UnboxedMaybe targetTy, OptStrIndexOfStartingAt _ _ _ | unwrapType targetTy == Int -> emitDirectNative
    UnboxedMaybe targetTy, OptStrLastIndexOf _ _ | unwrapType targetTy == Int -> emitDirectNative
    UnboxedMaybe targetTy, OptStrLastIndexOfStartingAt _ _ _ | unwrapType targetTy == Int -> emitDirectNative
    UnboxedMaybe targetTy, OptArrayFindIndex _ _ | unwrapType targetTy == Int -> emitDirectNative
    UnboxedMaybe targetTy, OptCharToEnum _ | unwrapType targetTy == Char -> emitDirectNative
    UnboxedMaybe targetTy, OptCharAt _ _ | unwrapType targetTy == Char -> emitDirectNative
    UnboxedMaybe targetTy, OptArrayIndex _ _ | unwrapType targetTy == Any -> emitDirectNative
    UnboxedMaybe targetTy, OptArrayUpdateAt _ _ _ | unwrapType targetTy == Any -> emitDirectNative
    UnboxedMaybe targetTy, OptForeignObjectLookup _ _ | unwrapType targetTy == Any -> emitDirectNative
    _, _ -> Nothing

emitBoxedFusedOptCall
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
  -> FusedOptCall
  -> String
emitBoxedFusedOptCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy optCall =
  let maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
      maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
      Tuple optBind optExpr = emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive optCall
      optToMaybe = case optCall of
        OptFromString _ -> "match " <> optExpr <> " { std::option::Option::Some(__n) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_number(__n))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptIntFromString _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_int(__i))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptStrIndexOf _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_int(__i))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptStrIndexOfStartingAt _ _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_int(__i))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptStrLastIndexOf _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_int(__i))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptStrLastIndexOfStartingAt _ _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_int(__i))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptCharToEnum _ -> "match " <> optExpr <> " { std::option::Option::Some(__c) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(purust_core::Value::Char(__c))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptCharAt _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__c) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(purust_core::Value::Char(__c))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptArrayIndex _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(__v)), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptArrayUpdateAt _ _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(__v)), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptArrayFindIndex _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_int(__i))), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
        OptForeignObjectLookup _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(__v)), std::option::Option::None => " <> maybePrefix <> "Maybe::__purust_ctor_Nothing() }"
      rawOpt = if optBind == "" then optToMaybe else "{ " <> optBind <> optToMaybe <> " }"
  in boxUnbox renames valueEnums globalClassFields currentMod appTy maybeTy rawOpt
