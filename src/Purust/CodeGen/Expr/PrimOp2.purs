-- | Binary primitive operator emission (arithmetic, comparisons, bitwise, array/string ops).
module Purust.CodeGen.Expr.PrimOp2
  ( emitPrimOp2Arm
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), STArrElemKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, fieldBase, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stArrElemType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Ir.Core (inferTypeExpr, isExactInt32MulWith, isLargeIntMulLiteral, isNativeInt32ExprWith, literalPositiveInt32, literalPowerOfTwoMask, viewSliceOf)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, emitFastRemEuclidI32, unboxedVarStrRefExpr)
import Purust.CodeGen.Loop.Analysis (borrowedReadVars, isBorrowableLocal)
import Purust.CodeGen.Loop.SliceBceAnalysis (emitBceUsizeIndex, matchBceNoOverflowAdd, refineSliceBceForCond)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Expr.ArrayBorrow (emitCtorFieldArrayBorrow)
import Purust.CodeGen.Expr.BitPatternOpt (tryEmitBceAll8GeCmp, tryEmitBceU32LeLoad, tryEmitSplit16MulAdd)
import Purust.CodeGen.Expr.PrimEmit (emitStringAppendChain)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, borrowValueLocalExpr, canBorrowLocalExpr, intSliceGetExpr, intSliceGetUncheckedExpr, isArenaLocalVar, isArenaRcInVar, isDirectValueLocal)
import Purust.Opt.STArrayOpt (shiftFromPowerOfTwoMask)

emitPrimOp2Arm :: ExprCtx -> BackendOperator2 -> NeutralExpr -> NeutralExpr -> String
emitPrimOp2Arm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } op a b =
  let aliveForA = Set.union alive (freeVariables b)
      { scalarOperand: scalarOperandA } = mkExprHelpers (ctx { alive = aliveForA })
      { scalarOperand: scalarOperandB } = mkExprHelpers ctx
  in
    let aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
        bTy = inferTypeExpr currentMod aritiesMap globalClassFields bound b
        mkAStrRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForA false a
        -- The right operand of `&&`/`||` is the value of the whole expression
        -- when it is evaluated, so a tail-recursive call there is still a loop
        -- continuation. Everywhere else, an operand is not a tail position.
        bLoop = case op of
          OpBooleanAnd -> mbLoop
          OpBooleanOr -> mbLoop
          _ -> argLoopContext mbLoop
        mkBStrRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext bLoop aritiesMap globalClassFields bound alive false b
        aStrInt _ = scalarOperandA aliveForA Int a aTy mkAStrRaw
        bStrInt _ = scalarOperandB alive Int b bTy mkBStrRaw
        aStrBool _ = scalarOperandA aliveForA Boolean a aTy mkAStrRaw
        bStrBool _ = scalarOperandB alive Boolean b bTy mkBStrRaw
        aStrNum _ = scalarOperandA aliveForA Number a aTy mkAStrRaw
        bStrNum _ = scalarOperandB alive Number b bTy mkBStrRaw
        aStrChar _ = scalarOperandA aliveForA Char a aTy mkAStrRaw
        bStrChar _ = scalarOperandB alive Char b bTy mkBStrRaw
        aStrStr _ = boxUnbox renames valueEnums globalClassFields currentMod String aTy (mkAStrRaw unit)
        bStrStr _ = boxUnbox renames valueEnums globalClassFields currentMod String bTy (mkBStrRaw unit)
        strOrdOperand canBorrow operand _ mkFallbackStr =
          let operandType opExpr = codegenExprTypeWithValueEnums valueEnums currentMod false
                (inferTypeExpr currentMod aritiesMap globalClassFields bound opExpr)
          in case stripCodegenWrappers operand of
          NeutralExpr (Lit (LitString s)) -> rustStrLiteral s
          NeutralExpr (Accessor rec (GetProp field))
            | not reuseContext.devMode
            , Just nm <- localVarName rec
            , Just dr <- Map.lookup nm reuseContext.directRecPtrVars
            , Set.member field dr.fieldSet
            , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field)
            , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field == Just FieldString ->
                dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_str()"
          NeutralExpr (Accessor rec (GetProp field))
            | not reuseContext.devMode
            , Just nm <- localVarName rec
            , Just dr <- Map.lookup nm reuseContext.directRecPtrVars
            , Set.member field dr.fieldSet
            , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName field)
            , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName field) ->
                dr.ptrVar <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap().unwrap_string_ref()"
          NeutralExpr (Accessor rec (GetProp field))
            | not reuseContext.devMode
            , Just nm <- localVarName rec
            , not (Map.member nm reuseContext.unboxedVars)
            , not (Map.member nm reuseContext.unboxedRecStateVars)
            , not (Map.member nm reuseContext.directRecPtrVars)
            , not (Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ])
            , recTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound rec
            , codegenExprTypeWithValueEnums valueEnums currentMod false recTy == "crate::UnknownType"
            , canBorrow || Set.member nm alive || not (Set.member nm (freeVariables b)) ->
                case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy of
                  Just r
                    | Set.member field r.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts r.structName field) ->
                        let refE = if Set.member nm reuseContext.borrowedRefValVars then nm else "&(" <> nm <> ")"
                            fIdent = recordFieldIdent renames field
                            sf = fieldBase renames field
                        in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts r.structName field of
                          Just FieldString ->
                            "(&*({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> r.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fIdent <> ".as_str()) } else { std::borrow::Cow::Owned(__rb.__purust_borrow_" <> sf <> "_slow().unwrap_string()) } }))"
                          Nothing ->
                            "({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> r.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fIdent <> ".as_ref().unwrap()) } else { __rb.__purust_borrow_" <> sf <> "_slow() } }).unwrap_string_ref()"
                          _ ->
                            "((" <> refE <> ").__purust_borrow_" <> sf <> "()).unwrap_string_ref()"
                  _ ->
                    "((&" <> nm <> ").__purust_borrow_" <> fieldBase renames field <> "()).unwrap_string_ref()"
          NeutralExpr (Accessor rec (GetProp field))
            | not reuseContext.devMode
            , not (Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ])
            , Just mr <- (case stripCodegenWrappers rec of
                NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
                  | (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && currentMod == "Data_Maybe"))
                  , Just mbNm <- localVarName mbBase
                  , canBorrow || Set.member mbNm alive || not (Set.member mbNm (freeVariables b)) ->
                      case Map.lookup mbNm reuseContext.unboxedVars of
                        Just UnboxedMaybeRef ->
                          Just ("(match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() })")
                        Just (UnboxedMaybe fTy)
                          | codegenExprTypeWithValueEnums valueEnums currentMod false fTy == "crate::UnknownType" ->
                          Just ("(match &" <> mbNm <> " { std::option::Option::Some(ref __uf) => __uf, _ => unreachable!() })")
                        _ -> Nothing
                NeutralExpr (Accessor tupBase (GetCtorField (Qualified tMbMod _) _ (ProperName "Tuple") (Ident "Tuple") _ tIdx))
                  | (tMbMod == Just (ModuleName "Data.Tuple") || (isNothing tMbMod && currentMod == "Data_Tuple"))
                  , (tIdx == 0 || tIdx == 1)
                  , Just tNm <- localVarName tupBase
                  , Just tv <- Map.lookup tNm reuseContext.borrowedTupleVars
                  , not (tIdx == 0 && tv.kIsStr)
                  , canBorrow || Set.member tNm alive || not (Set.member tNm (freeVariables b)) ->
                      Just (if tIdx == 0 then tv.kVar else tv.vVar)
                _ -> Nothing)
            , recTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound rec
            , codegenExprTypeWithValueEnums valueEnums currentMod false recTy == "crate::UnknownType" ->
                case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy of
                  Just r
                    | Set.member field r.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts r.structName field) ->
                        let fIdent = recordFieldIdent renames field
                            sf = fieldBase renames field
                        in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts r.structName field of
                          Just FieldString ->
                            "(&*({ let __rb = " <> mr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> r.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fIdent <> ".as_str()) } else { std::borrow::Cow::Owned(__rb.__purust_borrow_" <> sf <> "_slow().unwrap_string()) } }))"
                          Nothing ->
                            "({ let __rb = " <> mr <> "; if let std::option::Option::Some(__rr) = purust_core::" <> r.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fIdent <> ".as_ref().unwrap()) } else { __rb.__purust_borrow_" <> sf <> "_slow() } }).unwrap_string_ref()"
                          _ ->
                            "(" <> mr <> ".__purust_borrow_" <> sf <> "()).unwrap_string_ref()"
                  _ ->
                    "(" <> mr <> ".__purust_borrow_" <> fieldBase renames field <> "()).unwrap_string_ref()"
          _ | Just uv <- unboxedVarStrRefExpr valueEnums currentMod reuseContext.unboxedVars operand
            , canBorrow || Set.member uv.varName alive || not (Set.member uv.varName (freeVariables b)) ->
                uv.strRef
          NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
            | not (tyNameStr == "Map" && (mbMod == Just (ModuleName "Data.Map.Internal") || (isNothing mbMod && currentMod == "Data_Map_Internal")))
            , lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields (case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod) tyNameStr ctorName fieldIdx == EnumFieldDefault
            , Just baseRefExpr <- (case localVarName base of
                Just nm | canBorrow || Set.member nm alive || not (Set.member nm (freeVariables b)) ->
                  let modName = case mbMod of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod
                      enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                      localRepr = map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup nm bound)
                      isVirtual = Map.member nm reuseContext.stackListParams
                        || Map.member nm reuseContext.twoListQueues
                        || Map.member nm reuseContext.snocVecParams
                        || Map.member nm reuseContext.snocStrParams
                        || Map.member nm reuseContext.linearLoopMaps
                        || Map.member nm reuseContext.flatMapVars
                        || Set.member nm reuseContext.borrowedStrVars
                        || Set.member nm reuseContext.stackStrVars
                        || Map.member nm reuseContext.intRefVars
                        || Map.member nm reuseContext.intSTArrVars
                        || Map.member nm reuseContext.directRecPtrVars
                        || Map.member nm reuseContext.unboxedTupleElemVars
                        || Map.member nm reuseContext.scalarizedRecExitVars
                  in if Map.member nm reuseContext.borrowedTupleVars || Map.member nm reuseContext.unboxedVars then Just ("__LOCAL:" <> nm)
                     else if isVirtual then Nothing
                     else if Set.member nm reuseContext.borrowedAdtVars then Just nm
                     else if Set.member nm reuseContext.borrowedRcAdtVars then Just ("(" <> nm <> ").as_ref()")
                     else if Set.member nm reuseContext.borrowedRefValVars || localRepr == Just "crate::UnknownType" then Just ("(" <> nm <> ").unwrap_class::<" <> enumName <> ">()")
                     else if isBorrowableLocal operandType base then Just ("(" <> nm <> ").as_ref()")
                     else Nothing
                Just _ -> Nothing
                Nothing -> case stripCodegenWrappers base of
                  NeutralExpr (Accessor tupBase (GetCtorField (Qualified tMbMod _) _ (ProperName "Tuple") (Ident "Tuple") _ tIdx))
                    | Just tNm <- localVarName tupBase
                    , Just tv <- Map.lookup tNm reuseContext.borrowedTupleVars
                    , tMod <- case tMbMod of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod
                    , tMod == "Data_Tuple" && ((tIdx == 0 && not tv.kIsStr) || tIdx == 1) ->
                        let modName = case mbMod of
                              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                              Nothing -> currentMod
                            enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                        in Just ("(" <> (if tIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_class::<" <> enumName <> ">()")
                  _ -> Nothing) ->
                let modName = case mbMod of
                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                      Nothing -> currentMod
                    cName = sanitizeIdent ctorName
                    enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                    matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                    ctorFqn = modName <> "_" <> cName
                    declaredFieldTy = case Map.lookup ctorFqn aritiesMap of
                      Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) fieldIdx)
                      Nothing -> Any
                    fieldBorrow = if unwrapType declaredFieldTy == String then "(&**__f)" else "__f.unwrap_string_ref()"
                    defaultMatch refE = "match " <> refE <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() }"
                in case String.stripPrefix (Pattern "__LOCAL:") baseRefExpr of
                  Nothing -> defaultMatch baseRefExpr
                  Just nm -> case Map.lookup nm reuseContext.borrowedTupleVars of
                    Just tv | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                      if fieldIdx == 0 && tv.kIsStr then tv.kVar
                      else "(" <> (if fieldIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_string_ref()"
                    _ ->
                      case Map.lookup nm reuseContext.unboxedVars of
                        Just (UnboxedEither _ rTy) | modName == "Data_Either" && cName == "Right" && fieldIdx == 0 ->
                          let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false rTy
                          in if fRepr == "purust_core::PursString" || fRepr == "String" then
                               "match &" <> nm <> " { std::result::Result::Ok(ref __f) => __f.as_str(), _ => unreachable!() }"
                             else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                               "match &" <> nm <> " { std::result::Result::Ok(ref __f) => __f.unwrap_string_ref(), _ => unreachable!() }"
                             else "(" <> mkFallbackStr unit <> ").as_str()"
                        Just (UnboxedEither lTy _) | modName == "Data_Either" && cName == "Left" && fieldIdx == 0 ->
                          let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false lTy
                          in if fRepr == "purust_core::PursString" || fRepr == "String" then
                               "match &" <> nm <> " { std::result::Result::Err(ref __f) => __f.as_str(), _ => unreachable!() }"
                             else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                               "match &" <> nm <> " { std::result::Result::Err(ref __f) => __f.unwrap_string_ref(), _ => unreachable!() }"
                             else "(" <> mkFallbackStr unit <> ").as_str()"
                        Just (UnboxedEitherTuple lTy _ _) | modName == "Data_Either" && cName == "Left" && fieldIdx == 0 ->
                          let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false lTy
                          in if fRepr == "purust_core::PursString" || fRepr == "String" then
                               "match &" <> nm <> " { std::result::Result::Err(ref __f) => __f.as_str(), _ => unreachable!() }"
                             else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                               "match &" <> nm <> " { std::result::Result::Err(ref __f) => __f.unwrap_string_ref(), _ => unreachable!() }"
                             else "(" <> mkFallbackStr unit <> ").as_str()"
                        Just (UnboxedTuple t0 t1) | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                          let fTy = if fieldIdx == 0 then t0 else t1
                              fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                          in if fRepr == "purust_core::PursString" || fRepr == "String" then "(" <> nm <> ")." <> show fieldIdx <> ".as_str()"
                             else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then "(" <> nm <> ")." <> show fieldIdx <> ".unwrap_string_ref()"
                             else "(" <> mkFallbackStr unit <> ").as_str()"
                        Just (UnboxedMaybe fTy) | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                          let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                          in if fRepr == "purust_core::PursString" || fRepr == "String" then
                               "match &" <> nm <> " { std::option::Option::Some(ref __f) => __f.as_str(), _ => unreachable!() }"
                             else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                               "match &" <> nm <> " { std::option::Option::Some(ref __f) => __f.unwrap_string_ref(), _ => unreachable!() }"
                             else "(" <> mkFallbackStr unit <> ").as_str()"
                        Just UnboxedMaybeRef | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                          "match " <> nm <> " { std::option::Option::Some(__f) => __f.unwrap_string_ref(), _ => unreachable!() }"
                        Just UnboxedMaybeStrRef | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                          "match " <> nm <> " { std::option::Option::Some(__f) => __f, _ => unreachable!() }"
                        Just (UnboxedMaybeAdtRef _) -> "(" <> mkFallbackStr unit <> ").as_str()"
                        Just _ -> "(" <> mkFallbackStr unit <> ").as_str()"
                        Nothing ->
                          let effEnum = arenaEnumForVar reuseContext.activeArena nm enumName
                              isArBorrow = isArenaLocalVar reuseContext.activeArena nm || isArenaRcInVar reuseContext.activeArena nm
                              baseRef = if Set.member nm reuseContext.borrowedAdtVars || isArBorrow then nm
                                        else if operandType base == "crate::UnknownType" then "(" <> nm <> ").unwrap_class::<" <> enumName <> ">()"
                                        else "(" <> nm <> ").as_ref()"
                          in "match " <> baseRef <> " { " <> effEnum <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() }"
          _ -> case (case stripCodegenWrappers operand of
              NeutralExpr (App cFn cArgs)
                | [ nArg, sArg ] <- NonEmptyArray.toArray cArgs -> case directCallName currentMod cFn of
                    Just "Data_String_CodeUnits_take" -> Just { isTake: true, nArg, sArg }
                    Just "Data_String_CodeUnits_drop" -> Just { isTake: false, nArg, sArg }
                    _ -> Nothing
              NeutralExpr (UncurriedApp cFn cArgs)
                | [ nArg, sArg ] <- cArgs -> case directCallName currentMod cFn of
                    Just "Data_String_CodeUnits_take" -> Just { isTake: true, nArg, sArg }
                    Just "Data_String_CodeUnits_drop" -> Just { isTake: false, nArg, sArg }
                    _ -> Nothing
              _ -> Nothing) of
            Just td ->
              let mbSRef = case stripCodegenWrappers td.sArg of
                    NeutralExpr (Lit (LitString s)) -> Just (rustStrLiteral s)
                    _ -> case localVarName td.sArg of
                      Just nm | Set.member nm reuseContext.borrowedStrVars -> Just nm
                      Just nm | map unwrapType (Map.lookup nm bound) == Just String && (canBorrow || Set.member nm alive || not (Set.member nm (freeVariables b))) -> Just (nm <> ".as_str()")
                      Just nm | map unwrapType (Map.lookup nm bound) == Just Any && (canBorrow || Set.member nm alive || not (Set.member nm (freeVariables b))) -> Just (nm <> ".unwrap_string_ref()")
                      _ -> Nothing
              in case mbSRef of
                Just sRef ->
                  let nAlive = Set.unions [ alive, freeVariables td.sArg, if canBorrow then Set.empty else freeVariables b ]
                      nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound nAlive false td.nArg
                      nCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound td.nArg) nRaw
                      fnBase = if td.isTake then "purust_core::str_cu_take_slice" else "purust_core::purust_str_cu_drop_ref"
                      fnAscii = if td.isTake then "purust_core::str_cu_take_slice_ascii_unchecked" else "purust_core::str_cu_drop_slice_ascii_unchecked"
                  in case localVarName td.sArg >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                    Just av -> "(if " <> av <> " { unsafe { " <> fnAscii <> "(" <> nCode <> ", " <> sRef <> ") } } else { " <> fnBase <> "(" <> nCode <> ", " <> sRef <> ") })"
                    Nothing -> fnBase <> "(" <> nCode <> ", " <> sRef <> ")"
                Nothing -> "(" <> mkFallbackStr unit <> ").as_str()"
            Nothing -> case (case stripCodegenWrappers operand of
              NeutralExpr (App cFn cArgs)
                | directCallName currentMod cFn == Just "Data_String_CodeUnits_singleton"
                , [ cArg ] <- NonEmptyArray.toArray cArgs -> Just cArg
              NeutralExpr (UncurriedApp cFn cArgs)
                | directCallName currentMod cFn == Just "Data_String_CodeUnits_singleton"
                , [ cArg ] <- cArgs -> Just cArg
              _ -> Nothing) of
              Just cArg ->
                let cAlive = if canBorrow then alive else aliveForA
                    cTy = inferTypeExpr currentMod aritiesMap globalClassFields bound cArg
                    mkCRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound cAlive false cArg
                    cCode = (if canBorrow then scalarOperandB else scalarOperandA) cAlive Char cArg cTy mkCRaw
                in "(&*(" <> cCode <> ").encode_utf8(&mut [0u8; 4]))"
              Nothing -> case localVarName operand of
                Just nm | Set.member nm reuseContext.borrowedStrVars -> nm
                Just nm | Set.member nm reuseContext.borrowedPursStrVars -> nm <> ".as_str()"
                Just nm | canBorrow -> case map unwrapType (Map.lookup nm bound) of
                  Just String -> nm <> ".as_str()"
                  Just Any -> nm <> ".unwrap_string_ref()"
                  _ -> "(" <> mkFallbackStr unit <> ").as_str()"
                _ -> "(" <> mkFallbackStr unit <> ").as_str()"
        aCanBorrowStr = case localVarName a of
          Just nm -> Set.member nm alive || not (Set.member nm (freeVariables b))
          Nothing -> false
        isPureIdenticalExpr e1 e2 = case stripCodegenWrappers e1, stripCodegenWrappers e2 of
          NeutralExpr (Local (Just (Ident n1)) l1), NeutralExpr (Local (Just (Ident n2)) l2) ->
            n1 == n2 && l1 == l2
          NeutralExpr (Local Nothing l1), NeutralExpr (Local Nothing l2) ->
            l1 == l2
          NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
          NeutralExpr (Lit (LitString x)), NeutralExpr (Lit (LitString y)) -> x == y
          NeutralExpr (Lit (LitChar x)), NeutralExpr (Lit (LitChar y)) -> x == y
          NeutralExpr (Lit (LitBoolean x)), NeutralExpr (Lit (LitBoolean y)) -> x == y
          NeutralExpr (PrimOp (Op1 OpArrayLength x1)), NeutralExpr (PrimOp (Op1 OpArrayLength x2)) ->
            isPureIdenticalExpr x1 x2
          NeutralExpr (App f1 as1), NeutralExpr (App f2 as2) ->
            case directCallName currentMod f1, directCallName currentMod f2, NonEmptyArray.toArray as1, NonEmptyArray.toArray as2 of
              Just fn1, Just fn2, [ x1 ], [ x2 ]
                | fn1 == fn2
                , fn1 == "Data_String_CodeUnits_length" || fn1 == "Data_String_CodePoints_length" || fn1 == "Data_Array_length" ->
                    isPureIdenticalExpr x1 x2
              _, _, _, _ -> false
          NeutralExpr (UncurriedApp f1 as1), NeutralExpr (UncurriedApp f2 as2) ->
            case directCallName currentMod f1, directCallName currentMod f2, as1, as2 of
              Just fn1, Just fn2, [ x1 ], [ x2 ]
                | fn1 == fn2
                , fn1 == "Data_String_CodeUnits_length" || fn1 == "Data_String_CodePoints_length" || fn1 == "Data_Array_length" ->
                    isPureIdenticalExpr x1 x2
              _, _, _, _ -> false
          _, _ -> false
        reflexiveOrdResult ordOp = case ordOp of
          OpEq -> "true"
          OpLte -> "true"
          OpGte -> "true"
          OpNotEq -> "false"
          OpLt -> "false"
          OpGt -> "false"
        int32s = activeInt32Vars reuseContext mbLoop
        hasInt32 = not (Set.isEmpty int32s)
        isNative32 = isNativeInt32ExprWith reuseContext.smallMulIntVars reuseContext.smallMulMaybeIntVars int32s
        isExactMul = isExactInt32MulWith reuseContext.smallMulIntVars reuseContext.smallMulMaybeIntVars
        emitI32 aAlive expr32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aAlive expr32
        intOrdCode sym =
          if hasInt32 && isNative32 a && isNative32 b then
            "(" <> emitI32 aliveForA a <> " " <> sym <> " " <> emitI32 alive b <> ")"
          else
            "(" <> aStrInt unit <> " " <> sym <> " " <> bStrInt unit <> ")"
        idxExprCodeWith idxAlive =
          if hasInt32 && isNative32 b then emitI32 idxAlive b
          else (mkExprHelpers (ctx { alive = idxAlive })).scalarOperand idxAlive Int b bTy (\_ -> emitExpr renames valueEnums currentMod allZeroArity reuseContext bLoop aritiesMap globalClassFields bound idxAlive false b)
        idxExprCode _ = idxExprCodeWith alive
    in case op of
      OpIntNum OpAdd ->
        case tryEmitSplit16MulAdd ctx int32s a b of
          Just mulFold -> mulFold
          Nothing -> case reuseContext.sliceBce >>= \bce -> matchBceNoOverflowAdd int32s bce a b of
            Just fastAdd -> fastAdd
            Nothing ->
              if hasInt32 && (isNative32 a || isNative32 b)
              then "((" <> emitI32 aliveForA a <> ").wrapping_add(" <> emitI32 alive b <> ") as i64)"
              else "(((" <> aStrInt unit <> ") as i32).wrapping_add((" <> bStrInt unit <> ") as i32) as i64)"
      OpIntNum OpSubtract ->
        if hasInt32 && (isNative32 a || isNative32 b)
        then "((" <> emitI32 aliveForA a <> ").wrapping_sub(" <> emitI32 alive b <> ") as i64)"
        else "(((" <> aStrInt unit <> ") as i32).wrapping_sub((" <> bStrInt unit <> ") as i32) as i64)"
      OpIntNum OpMultiply ->
        if isExactMul a b then
          if hasInt32 && (isNative32 a || isNative32 b)
          then "((" <> emitI32 aliveForA a <> ").wrapping_mul(" <> emitI32 alive b <> ") as i64)"
          else "(((" <> aStrInt unit <> ") as i32).wrapping_mul((" <> bStrInt unit <> ") as i32) as i64)"
        else if isLargeIntMulLiteral a || isLargeIntMulLiteral b then
          "(((((" <> aStrInt unit <> ") as i32 as f64) * ((" <> bStrInt unit <> ") as i32 as f64)) as i64) as i32 as i64)"
        else "purust_core::int_mul(" <> aStrInt unit <> ", " <> bStrInt unit <> ")"
      -- Prelude's Int division is Euclidean and returns zero for a zero
      -- divisor. For positive powers of two (2^k), arithmetic right shift is
      -- exact two's-complement Euclidean division for every i32 value.
      OpIntNum OpDivide -> case literalPowerOfTwoMask b >>= shiftFromPowerOfTwoMask of
        Just 0 -> "(((" <> aStrInt unit <> ") as i32) as i64)"
        Just k | k > 0 && k < 31 ->
          if hasInt32 && isNative32 a
          then "((" <> emitI32 alive a <> " >> " <> show k <> ") as i64)"
          else "((((" <> aStrInt unit <> ") as i32) >> " <> show k <> ") as i64)"
        _ -> "{ let _div_l: i64 = " <> aStrInt unit <> "; let _div_r: i64 = " <> bStrInt unit <> "; _div_l.checked_div_euclid(_div_r).unwrap_or(0_i64) }"
      OpIntNum OpMod -> case literalPowerOfTwoMask b of
        -- Euclidean remainder of a positive power of two is the low-bit mask,
        -- which keeps the surrounding loops vectorizable.
        Just mask -> "((" <> aStrInt unit <> ") & " <> show mask <> ")"
        Nothing -> case literalPositiveInt32 b of
          Just k ->
            let xI32 =
                  if hasInt32 && isNative32 a
                  then emitI32 aliveForA a
                  else "((" <> aStrInt unit <> ") as i32)"
            in "(" <> emitFastRemEuclidI32 a k xI32 <> " as i64)"
          Nothing -> "{ let _mod_l: i64 = " <> aStrInt unit <> "; let _mod_r: i64 = " <> bStrInt unit <> "; if (_mod_l as u64) <= u32::MAX as u64 && (_mod_r.wrapping_sub(1) as u64) < u32::MAX as u64 { ((_mod_l as u32) % (_mod_r as u32)) as i64 } else { _mod_l.checked_rem_euclid(_mod_r).unwrap_or(0_i64) } }"
      OpIntBitAnd ->
        if hasInt32 && (isNative32 a || isNative32 b)
        then "(((" <> emitI32 aliveForA a <> ") & (" <> emitI32 alive b <> ")) as i64)"
        else "((((" <> aStrInt unit <> ") as i32) & ((" <> bStrInt unit <> ") as i32)) as i64)"
      OpIntBitOr ->
        case tryEmitBceU32LeLoad ctx int32s a b of
          Just u32Load -> u32Load
          Nothing ->
            if hasInt32 && (isNative32 a || isNative32 b)
            then "(((" <> emitI32 aliveForA a <> ") | (" <> emitI32 alive b <> ")) as i64)"
            else "((((" <> aStrInt unit <> ") as i32) | ((" <> bStrInt unit <> ") as i32)) as i64)"
      OpIntBitXor ->
        if hasInt32 && (isNative32 a || isNative32 b)
        then "(((" <> emitI32 aliveForA a <> ") ^ (" <> emitI32 alive b <> ")) as i64)"
        else "((((" <> aStrInt unit <> ") as i32) ^ ((" <> bStrInt unit <> ") as i32)) as i64)"
      OpIntBitShiftLeft ->
        if hasInt32 && (isNative32 a || isNative32 b)
        then "((" <> emitI32 aliveForA a <> ").wrapping_shl(((" <> emitI32 alive b <> ") as u32) & 31) as i64)"
        else "(((" <> aStrInt unit <> ") as i32).wrapping_shl((((" <> bStrInt unit <> ") as i32) as u32) & 31) as i64)"
      OpIntBitShiftRight ->
        if hasInt32 && (isNative32 a || isNative32 b)
        then "((" <> emitI32 aliveForA a <> ").wrapping_shr(((" <> emitI32 alive b <> ") as u32) & 31) as i64)"
        else "(((" <> aStrInt unit <> ") as i32).wrapping_shr((((" <> bStrInt unit <> ") as i32) as u32) & 31) as i64)"
      OpIntBitZeroFillShiftRight ->
        if hasInt32 && (isNative32 a || isNative32 b)
        then "(((" <> emitI32 aliveForA a <> ") as u32).wrapping_shr(((" <> emitI32 alive b <> ") as u32) & 31) as i32 as i64)"
        else "((((" <> aStrInt unit <> ") as i32) as u32).wrapping_shr((((" <> bStrInt unit <> ") as i32) as u32) & 31) as i32 as i64)"
      OpIntOrd ordOp ->
        let strLenArg e = case stripCodegenWrappers e of
              NeutralExpr (App lFn lArgs)
                | directCallName currentMod lFn == Just "Data_String_CodeUnits_length"
                , [ sArg ] <- NonEmptyArray.toArray lArgs -> Just sArg
              NeutralExpr (UncurriedApp lFn lArgs)
                | directCallName currentMod lFn == Just "Data_String_CodeUnits_length"
                , [ sArg ] <- lArgs -> Just sArg
              _ -> Nothing
            isZeroInt e = case stripCodegenWrappers e of
              NeutralExpr (Lit (LitInt 0)) -> true
              _ -> false
            modZeroArg e = case stripCodegenWrappers e of
              NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) lhs rhs))
                | NeutralExpr (Lit (LitInt k)) <- stripCodegenWrappers rhs
                , (k >= 2 && k <= top) || (k <= -2 && k >= bottom)
                , isNothing (literalPowerOfTwoMask rhs) -> Just { lhs, k }
              _ -> Nothing
            emitModZeroCheck eqOp lhs k =
              let lhsI32 =
                    if hasInt32 && isNative32 lhs then emitI32 alive lhs
                    else
                      let lhsTy = inferTypeExpr currentMod aritiesMap globalClassFields bound lhs
                          mkLhsRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false lhs
                      in "((" <> scalarOperandB alive Int lhs lhsTy mkLhsRaw <> ") as i32)"
                  kLit = if k == bottom then "i32::MIN" else show k <> "_i32"
              in "((" <> lhsI32 <> ").wrapping_rem(" <> kLit <> ") " <> eqOp <> " 0_i32)"
            emitEmptyCheck neg sArg =
              let pfx = if neg then "!" else ""
              in case localVarName sArg of
                Just nm | Set.member nm reuseContext.borrowedStrVars -> pfx <> "(" <> nm <> ").is_empty()"
                Just nm -> case map unwrapType (Map.lookup nm bound) of
                  Just String -> pfx <> "(" <> nm <> ").is_empty()"
                  Just Any -> pfx <> "(" <> nm <> ").unwrap_string_ref().is_empty()"
                  _ ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false sArg
                        ty = inferTypeExpr currentMod aritiesMap globalClassFields bound sArg
                    in pfx <> "(" <> boxUnbox renames valueEnums globalClassFields currentMod String ty raw <> ").is_empty()"
                Nothing ->
                  let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false sArg
                      ty = inferTypeExpr currentMod aritiesMap globalClassFields bound sArg
                  in pfx <> "(" <> boxUnbox renames valueEnums globalClassFields currentMod String ty raw <> ").is_empty()"
            swarMb = tryEmitBceAll8GeCmp ctx int32s ordOp a b
        in case swarMb of
          Just swarCmp -> swarCmp
          Nothing | isPureIdenticalExpr a b -> reflexiveOrdResult ordOp
          Nothing -> case ordOp, strLenArg a, isZeroInt b, isZeroInt a, strLenArg b of
            OpEq, Just sArg, true, _, _ -> emitEmptyCheck false sArg
            OpEq, _, _, true, Just sArg -> emitEmptyCheck false sArg
            OpLte, Just sArg, true, _, _ -> emitEmptyCheck false sArg
            OpGte, _, _, true, Just sArg -> emitEmptyCheck false sArg
            OpNotEq, Just sArg, true, _, _ -> emitEmptyCheck true sArg
            OpNotEq, _, _, true, Just sArg -> emitEmptyCheck true sArg
            OpGt, Just sArg, true, _, _ -> emitEmptyCheck true sArg
            OpLt, _, _, true, Just sArg -> emitEmptyCheck true sArg
            OpEq, _, _, _, _ -> case modZeroArg a, isZeroInt b, isZeroInt a, modZeroArg b of
              Just m, true, _, _ -> emitModZeroCheck "==" m.lhs m.k
              _, _, true, Just m -> emitModZeroCheck "==" m.lhs m.k
              _, _, _, _ -> intOrdCode "=="
            OpNotEq, _, _, _, _ -> case modZeroArg a, isZeroInt b, isZeroInt a, modZeroArg b of
              Just m, true, _, _ -> emitModZeroCheck "!=" m.lhs m.k
              _, _, true, Just m -> emitModZeroCheck "!=" m.lhs m.k
              _, _, _, _ -> intOrdCode "!="
            OpGt, _, _, _, _ -> intOrdCode ">"
            OpGte, _, _, _, _ -> intOrdCode ">="
            OpLt, _, _, _, _ -> intOrdCode "<"
            OpLte, _, _, _, _ -> intOrdCode "<="
      OpNumberOrd OpEq -> "(" <> aStrNum unit <> " == " <> bStrNum unit <> ")"
      OpNumberOrd OpNotEq -> "(" <> aStrNum unit <> " != " <> bStrNum unit <> ")"
      OpNumberOrd OpGt -> "(" <> aStrNum unit <> " > " <> bStrNum unit <> ")"
      OpNumberOrd OpGte -> "(" <> aStrNum unit <> " >= " <> bStrNum unit <> ")"
      OpNumberOrd OpLt -> "(" <> aStrNum unit <> " < " <> bStrNum unit <> ")"
      OpNumberOrd OpLte -> "(" <> aStrNum unit <> " <= " <> bStrNum unit <> ")"
      OpStringOrd OpEq | isPureIdenticalExpr a b -> "true"
      OpStringOrd OpNotEq | isPureIdenticalExpr a b -> "false"
      OpStringOrd OpEq ->
        let matchSlice e = case stripCodegenWrappers e of
              NeutralExpr (App sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice"
                , [ bArg, eArg, sArg ] <- NonEmptyArray.toArray sArgs -> Just { bArg, eArg, sArg }
              NeutralExpr (UncurriedApp sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice"
                , [ bArg, eArg, sArg ] <- sArgs -> Just { bArg, eArg, sArg }
              _ -> Nothing
            emitSliceEq sl other otherTy mkOther =
              let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
                  bAlive = Set.unions [ alive, freeVariables sl.eArg, freeVariables sl.sArg, freeVariables other ]
                  eAlive = Set.unions [ alive, freeVariables sl.sArg, freeVariables other ]
                  sAlive = Set.union alive (freeVariables other)
                  bRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound bAlive false sl.bArg
                  bCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.bArg) bRaw
                  eRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound eAlive false sl.eArg
                  eCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.eArg) eRaw
                  Tuple sBind sRef = case stripCodegenWrappers sl.sArg of
                    NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                    _ -> case localVarName sl.sArg of
                      Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                      Just nm | map unwrapType (Map.lookup nm bound) == Just String && (Set.member nm alive || not (Set.member nm (freeVariables other))) -> Tuple "" (nm <> ".as_str()")
                      _ ->
                        let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound sAlive false sl.sArg
                            sStr = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.sArg) sRaw
                        in Tuple ("let __sl_s: purust_core::PursString = " <> sStr <> "; ") "__sl_s.as_str()"
                  nRef = strOrdOperand true other otherTy mkOther
              in case localVarName sl.sArg >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                Just av -> "{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_eq_ascii(__sl_b, __sl_e, " <> sRef <> ", " <> nRef <> ", " <> av <> ") }"
                Nothing -> "{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_eq(__sl_b, __sl_e, " <> sRef <> ", " <> nRef <> ") }"
            matchArrIdxStrLit x y = case stripCodegenWrappers x, stripCodegenWrappers y of
              NeutralExpr (Accessor arrBase (GetIndex idx)), NeutralExpr (Lit (LitString lit)) | idx >= 0 -> Just { arrBase, idx, lit }
              NeutralExpr (PrimOp (Op2 OpArrayIndex arrBase idxE)), NeutralExpr (Lit (LitString lit))
                | NeutralExpr (Lit (LitInt idx)) <- stripCodegenWrappers idxE, idx >= 0 -> Just { arrBase, idx, lit }
              _, _ -> Nothing
            emitBorrowedArrStrEq { arrBase, idx, lit } =
              let callSuffix = ".array_get_str_eq(" <> show idx <> ", " <> rustStrLiteral lit <> ")"
                  boxedSliceEq fExpr = "(" <> fExpr <> ".as_deref().and_then(|v| v.get(" <> show idx <> ")).is_some_and(|el| el.as_str() == std::option::Option::Some(" <> rustStrLiteral lit <> ")))"
              in case stripCodegenWrappers arrBase of
                NeutralExpr (Accessor recBase (GetProp k))
                  | Just bNm <- localVarName recBase
                  , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                  , Set.member k dr.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                  , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldBoxedArray ->
                      Just (boxedSliceEq (dr.ptrVar <> "." <> recordFieldIdent renames k))
                NeutralExpr (Accessor recBase (GetProp k))
                  | Just bNm <- localVarName recBase
                  , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                  , Set.member k dr.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                  , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                      Just ("(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap()" <> callSuffix <> ")")
                NeutralExpr (Accessor recBase (GetProp k))
                  | Just bNm <- localVarName recBase
                  , isDirectValueLocal reuseContext bNm
                  , recBaseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                  , codegenExprTypeWithValueEnums valueEnums currentMod false recBaseTy == "crate::UnknownType"
                  , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
                  , Set.member k rec.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                  , lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k == Just FieldBoxedArray ->
                      let refE = borrowValueLocalExpr reuseContext bNm
                      in Just ("({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> boxedSliceEq ("__rr." <> recordFieldIdent renames k) <> " } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ")" <> callSuffix <> " } })")
                NeutralExpr (Accessor recBase (GetProp k))
                  | Just bNm <- localVarName recBase
                  , isDirectValueLocal reuseContext bNm
                  , recBaseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                  , codegenExprTypeWithValueEnums valueEnums currentMod false recBaseTy == "crate::UnknownType"
                  , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
                  , Set.member k rec.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                  , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                      let refE = borrowValueLocalExpr reuseContext bNm
                      in Just ("({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()" <> callSuffix <> " } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ")" <> callSuffix <> " } })")
                _ -> case localVarName arrBase of
                  Just aNm
                    | isDirectValueLocal reuseContext aNm
                    , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arrBase) == "crate::UnknownType" ->
                        Just ("((" <> aNm <> ")" <> callSuffix <> ")")
                  _ -> Nothing
            mbArrStrEq = case matchArrIdxStrLit a b of
              Just m -> emitBorrowedArrStrEq m
              Nothing -> matchArrIdxStrLit b a >>= emitBorrowedArrStrEq
        in case mbArrStrEq of
          Just eqCode -> eqCode
          Nothing -> case matchSlice a, matchSlice b of
            Just sl, Nothing -> emitSliceEq sl b bTy bStrStr
            Nothing, Just sl -> emitSliceEq sl a aTy aStrStr
            _, _ -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " == " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpNotEq ->
        let matchSlice e = case stripCodegenWrappers e of
              NeutralExpr (App sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice"
                , [ bArg, eArg, sArg ] <- NonEmptyArray.toArray sArgs -> Just { bArg, eArg, sArg }
              NeutralExpr (UncurriedApp sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice"
                , [ bArg, eArg, sArg ] <- sArgs -> Just { bArg, eArg, sArg }
              _ -> Nothing
            emitSliceNeq sl other otherTy mkOther =
              let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
                  bAlive = Set.unions [ alive, freeVariables sl.eArg, freeVariables sl.sArg, freeVariables other ]
                  eAlive = Set.unions [ alive, freeVariables sl.sArg, freeVariables other ]
                  sAlive = Set.union alive (freeVariables other)
                  bRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound bAlive false sl.bArg
                  bCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.bArg) bRaw
                  eRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound eAlive false sl.eArg
                  eCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.eArg) eRaw
                  Tuple sBind sRef = case stripCodegenWrappers sl.sArg of
                    NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                    _ -> case localVarName sl.sArg of
                      Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                      Just nm | map unwrapType (Map.lookup nm bound) == Just String && (Set.member nm alive || not (Set.member nm (freeVariables other))) -> Tuple "" (nm <> ".as_str()")
                      _ ->
                        let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound sAlive false sl.sArg
                            sStr = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.sArg) sRaw
                        in Tuple ("let __sl_s: purust_core::PursString = " <> sStr <> "; ") "__sl_s.as_str()"
                  nRef = strOrdOperand true other otherTy mkOther
              in case localVarName sl.sArg >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                Just av -> "(!{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_eq_ascii(__sl_b, __sl_e, " <> sRef <> ", " <> nRef <> ", " <> av <> ") })"
                Nothing -> "(!{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_eq(__sl_b, __sl_e, " <> sRef <> ", " <> nRef <> ") })"
        in case matchSlice a, matchSlice b of
          Just sl, Nothing -> emitSliceNeq sl b bTy bStrStr
          Nothing, Just sl -> emitSliceNeq sl a aTy aStrStr
          _, _ -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " != " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpGt -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " > " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpGte -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " >= " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpLt -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " < " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpLte -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " <= " <> strOrdOperand true b bTy bStrStr <> ")"
      OpCharOrd OpEq -> "(" <> aStrChar unit <> " == " <> bStrChar unit <> ")"
      OpCharOrd OpNotEq -> "(" <> aStrChar unit <> " != " <> bStrChar unit <> ")"
      OpCharOrd OpGt -> "(" <> aStrChar unit <> " > " <> bStrChar unit <> ")"
      OpCharOrd OpGte -> "(" <> aStrChar unit <> " >= " <> bStrChar unit <> ")"
      OpCharOrd OpLt -> "(" <> aStrChar unit <> " < " <> bStrChar unit <> ")"
      OpCharOrd OpLte -> "(" <> aStrChar unit <> " <= " <> bStrChar unit <> ")"
      OpBooleanOrd OpEq -> "(" <> aStrBool unit <> " == " <> bStrBool unit <> ")"
      OpBooleanOrd OpNotEq -> "(" <> aStrBool unit <> " != " <> bStrBool unit <> ")"
      OpBooleanOrd OpGt -> "(" <> aStrBool unit <> " > " <> bStrBool unit <> ")"
      OpBooleanOrd OpGte -> "(" <> aStrBool unit <> " >= " <> bStrBool unit <> ")"
      OpBooleanOrd OpLt -> "(" <> aStrBool unit <> " < " <> bStrBool unit <> ")"
      OpBooleanOrd OpLte -> "(" <> aStrBool unit <> " <= " <> bStrBool unit <> ")"
      OpBooleanAnd ->
        case reuseContext.sliceBce of
          Nothing -> "(" <> aStrBool unit <> " && " <> bStrBool unit <> ")"
          Just bce ->
            let bCtx = reuseContext { sliceBce = Just (refineSliceBceForCond false a bce) }
                bRefined = (mkExprHelpers (ctx { reuseContext = bCtx })).scalarOperand alive Boolean b bTy (\_ -> emitExpr renames valueEnums currentMod allZeroArity bCtx bLoop aritiesMap globalClassFields bound alive false b)
            in "(" <> aStrBool unit <> " && " <> bRefined <> ")"
      OpBooleanOr ->
        case reuseContext.sliceBce of
          Nothing -> "(" <> aStrBool unit <> " || " <> bStrBool unit <> ")"
          Just bce ->
            let bCtx = reuseContext { sliceBce = Just (refineSliceBceForCond true a bce) }
                bRefined = (mkExprHelpers (ctx { reuseContext = bCtx })).scalarOperand alive Boolean b bTy (\_ -> emitExpr renames valueEnums currentMod allZeroArity bCtx bLoop aritiesMap globalClassFields bound alive false b)
            in "(" <> aStrBool unit <> " || " <> bRefined <> ")"
      OpArrayIndex ->
        let idxCode = idxExprCode unit
            bceIdx nm = reuseContext.sliceBce >>= \bce -> emitBceUsizeIndex int32s bce nm b
            sliceGet nm sv = case bceIdx nm of
              Just "__BCE_STATIC__" -> "unsafe { *" <> sv <> ".get_unchecked((" <> idxCode <> ") as usize) }"
              Just uExpr -> "unsafe { *" <> sv <> ".get_unchecked(" <> uExpr <> ") }"
              Nothing -> sv <> "[(" <> idxCode <> ") as usize]"
            sliceRef nm sv = case bceIdx nm of
              Just "__BCE_STATIC__" -> "unsafe { " <> sv <> ".get_unchecked((" <> idxCode <> ") as usize) }"
              Just uExpr -> "unsafe { " <> sv <> ".get_unchecked(" <> uExpr <> ") }"
              Nothing -> "&" <> sv <> "[(" <> idxCode <> ") as usize]"
        in case viewSliceOf mbLoop a of
          Just view -> case view.elemVar of
            Just ev | localVarName b == Just ev.idxVar ->
              if view.int32 then "(*" <> ev.elVar <> " as i64)"
              else if not view.boxed then "*" <> ev.elVar
              else case unwrapType aTy of
                Array Int -> "match " <> ev.elVar <> " { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
                Array Number -> "match " <> ev.elVar <> " { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() }"
                Array elT | isFloat32Type elT -> "match " <> ev.elVar <> " { purust_core::Value::Float32(__n) => *__n, __v => __v.unwrap_float32() }"
                _ -> ev.elVar <> ".clone()"
            _ ->
              let idxUsize = "(" <> idxCode <> ") as usize"
              in if view.int32 then "(" <> view.arg <> "[" <> idxUsize <> "] as i64)"
              else if not view.boxed then view.arg <> "[" <> idxUsize <> "]"
              else case unwrapType aTy of
                Array Int -> "match &" <> view.arg <> "[" <> idxUsize <> "] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
                Array Number -> "match &" <> view.arg <> "[" <> idxUsize <> "] { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() }"
                Array elT | isFloat32Type elT -> "match &" <> view.arg <> "[" <> idxUsize <> "] { purust_core::Value::Float32(__n) => *__n, __v => __v.unwrap_float32() }"
                _ -> view.arg <> "[" <> idxUsize <> "].clone()"
          Nothing -> case localVarName a >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars) of
            Just (Tuple nm sliceVar) -> case bceIdx nm of
              Just "__BCE_STATIC__" -> intSliceGetUncheckedExpr reuseContext nm sliceVar ("(" <> idxCode <> ") as usize")
              Just uExpr -> intSliceGetUncheckedExpr reuseContext nm sliceVar uExpr
              Nothing -> intSliceGetExpr reuseContext nm sliceVar ("(" <> idxCode <> ") as usize")
            Nothing -> case localVarName a >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.numArraySliceVars) of
              Just (Tuple nm sliceVar) -> sliceGet nm sliceVar
              Nothing -> case localVarName a >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.f32ArraySliceVars) of
                Just (Tuple nm sliceVar) -> sliceGet nm sliceVar
                Nothing -> case Tuple (localVarName a >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatRecSliceVars)) (localVarName a >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.boxedArraySliceVars)) of
                  Tuple (Just (Tuple nm fr)) _ -> "purust_core::" <> fr.structName <> "::into_value((" <> sliceRef nm fr.sliceVar <> ").clone())"
                  Tuple Nothing (Just (Tuple nm sliceVar)) ->
                    let elRef = sliceRef nm sliceVar
                    in case unwrapType aTy of
                      Array Int -> "match " <> elRef <> " { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
                      Array Number -> "match " <> elRef <> " { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() }"
                      Array elT | isFloat32Type elT -> "match " <> elRef <> " { purust_core::Value::Float32(__n) => *__n, __v => __v.unwrap_float32() }"
                      _ -> "(" <> elRef <> ").clone()"
                  Tuple Nothing Nothing -> case localVarName a >>= flip Map.lookup reuseContext.borrowedFrozenSTArrs of
                    Just fz ->
                      let idxUsize = "(" <> idxCode <> ") as usize"
                          expectedOutTy = case unwrapType aTy of
                            Array Int -> Int
                            Array Number -> Number
                            Array elT | isFloat32Type elT -> elT
                            _ -> Any
                          rawElem = case fz.elemKind of
                            STArrInt -> "(" <> fz.vecVar <> "[" <> idxUsize <> "] as i64)"
                            STArrByte -> "(" <> fz.vecVar <> "[" <> idxUsize <> "] as i64)"
                            STArrByteGuard -> fz.vecVar <> ".peek_partial(" <> idxUsize <> ")"
                            STArrNumber -> fz.vecVar <> "[" <> idxUsize <> "]"
                            STArrBool -> fz.vecVar <> "[" <> idxUsize <> "]"
                            STArrAdt _ _ _ -> fz.vecVar <> "[" <> idxUsize <> "].clone()"
                            STArrBoxed -> case unwrapType aTy of
                              Array Int -> "match &" <> fz.vecVar <> "[" <> idxUsize <> "] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
                              Array Number -> "match &" <> fz.vecVar <> "[" <> idxUsize <> "] { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() }"
                              Array elT | isFloat32Type elT -> "match &" <> fz.vecVar <> "[" <> idxUsize <> "] { purust_core::Value::Float32(__n) => *__n, __v => __v.unwrap_float32() }"
                              _ -> fz.vecVar <> "[" <> idxUsize <> "].clone()"
                      in case fz.elemKind of
                        STArrBoxed -> rawElem
                        _ -> boxUnbox renames valueEnums globalClassFields currentMod expectedOutTy (stArrElemType fz.elemKind) rawElem
                    Nothing ->
                      let getMethod = case unwrapType aTy of
                            Array Int -> "array_get_int"
                            Array Number -> "array_get_number"
                            Array elT | isFloat32Type elT -> "array_get_float32"
                            _ -> "array_get"
                      in case stripCodegenWrappers a of
                        NeutralExpr (Accessor recBase (GetProp k))
                          | Just bNm <- localVarName recBase
                          , Just (UnboxedRecord fs) <- Map.lookup bNm reuseContext.unboxedVars
                          , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                          , Just (Tuple _ Any) <- Array.index fs fIdx ->
                              "((" <> bNm <> "." <> show fIdx <> ")." <> getMethod <> "((" <> idxExprCodeWith (Set.insert bNm alive) <> ") as usize))"
                        NeutralExpr (Accessor recBase (GetProp k))
                          | Just bNm <- localVarName recBase
                          , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                          , Set.member k dr.fieldSet
                          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                          , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                              "(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap()." <> getMethod <> "((" <> idxExprCodeWith (Set.insert bNm alive) <> ") as usize))"
                        NeutralExpr (Accessor recBase (GetProp k))
                          | Just bNm <- localVarName recBase
                          , isDirectValueLocal reuseContext bNm
                          , recBaseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                          , codegenExprTypeWithValueEnums valueEnums currentMod false recBaseTy == "crate::UnknownType"
                          , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
                          , Set.member k rec.fieldSet
                          , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                          , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                              let refE = borrowValueLocalExpr reuseContext bNm
                              in "({ let __arr_idx = (" <> idxExprCodeWith (Set.insert bNm alive) <> ") as usize; let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()." <> getMethod <> "(__arr_idx) } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ")." <> getMethod <> "(__arr_idx) } })"
                        _ -> case emitCtorFieldArrayBorrow ctx a (\arrRef -> "(" <> arrRef <> ")." <> getMethod <> "(__arr_idx)") of
                          Just borrowed -> "({ let __arr_idx = (" <> idxExprCodeWith (Set.union alive (freeVariables a)) <> ") as usize; " <> borrowed <> " })"
                          Nothing -> case localVarName a of
                            Just aNm
                              | isDirectValueLocal reuseContext aNm
                              , codegenExprTypeWithValueEnums valueEnums currentMod false aTy == "crate::UnknownType" ->
                                  "(" <> aNm <> ")." <> getMethod <> "((" <> idxExprCodeWith (Set.insert aNm alive) <> ") as usize)"
                            _ ->
                              let aAliveBorrow = if canBorrowLocalExpr reuseContext a then Set.difference aliveForA (borrowedReadVars a) else aliveForA
                                  aStrRawBorrowed = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aAliveBorrow false a
                                  aStr = boxUnbox renames valueEnums globalClassFields currentMod Any aTy aStrRawBorrowed
                              in "(" <> aStr <> ")." <> getMethod <> "((" <> idxCode <> ") as usize)"
      OpNumberNum OpAdd -> "(" <> aStrNum unit <> " + " <> bStrNum unit <> ")"
      OpNumberNum OpSubtract -> "(" <> aStrNum unit <> " - " <> bStrNum unit <> ")"
      OpNumberNum OpMultiply -> "(" <> aStrNum unit <> " * " <> bStrNum unit <> ")"
      OpNumberNum OpDivide -> "(" <> aStrNum unit <> " / " <> bStrNum unit <> ")"
      -- EuclideanRing Number has a zero remainder, including in PBO's evaluator.
      OpNumberNum OpMod -> "{ let _ = " <> aStrNum unit <> "; let _ = " <> bStrNum unit <> "; 0.0_f64 }"
      OpStringAppend -> emitStringAppendChain emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive a b
