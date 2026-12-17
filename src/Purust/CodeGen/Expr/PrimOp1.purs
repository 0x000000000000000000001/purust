-- | Unary primitive operator emission (numeric, boolean, tag, and string checks).
module Purust.CodeGen.Expr.PrimOp1
  ( emitPrimOp1Arm
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator1(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), lookupRecordFieldKind)
import Purust.DataLayout (isValueEnum)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, extractFinalRetType, fieldBase, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (flattenLambda, inferTypeExpr, isNativeInt32Expr, rangeApplication, replaceIdentifier, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext)
import Purust.CodeGen.List.Analysis (matchStackListTagTest)
import Purust.CodeGen.Loop.Analysis (isBorrowableLocal, matchUnboxedVarTagTest)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.Opt.ArenaRegion.Analysis (isArenaValueExpr)
import Purust.Opt.MapCowHelpers (isStandardMapAdtIn)

emitPrimOp1Arm :: ExprCtx -> BackendOperator1 -> NeutralExpr -> String
emitPrimOp1Arm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } op a =
  let { emitBorrowedAdt, emitBorrowedAdtRaw, scalarOperand } = mkExprHelpers ctx
  in
    let aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
        operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
          (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
        aliveForA = case op, unwrapType aTy of
          OpIsTag _, ADT _ _ _
            | isBorrowableLocal operandType a -> Set.difference alive (freeVariables a)
          _, _ -> alive
        mkAStrRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForA false a
        -- `length (filter p xs)` counts matches without building the array.
        mkFilterCount _ = case stripCodegenWrappers a of
          NeutralExpr (UncurriedApp producer filterArgs)
            | Just "Data_Array_filterImpl" <- directCallName currentMod producer
            , [ predArg, innerXs ] <- filterArgs ->
                let
                  elementTy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound innerXs) of
                    Array el -> Just el
                    _ -> Nothing
                  predAt ty = case stripCodegenWrappers predArg of
                    NeutralExpr (Abs _ _) -> case flattenLambda predArg of
                      Just (Tuple [ name ] body) | not (String.null name) ->
                        let bound' = Map.insert name ty bound
                            capturedSet = Set.difference
                              (Set.intersection (freeVariables body) (Set.fromFoldable (Map.keys bound)))
                              (Set.singleton name)
                            captured = Array.fromFoldable capturedSet
                            predReuse = (shadowReuseVars [ name ] reuseContext)
                              { borrowedRefValVars = Set.empty
                              , borrowedRcAdtVars = Set.empty
                              , borrowedStrVars = Set.empty
                              , linearLoopMaps = Map.empty
                              , activeScopedEnv = Nothing
                              }
                            bodyCode = emitExpr renames valueEnums currentMod allZeroArity predReuse Nothing aritiesMap globalClassFields bound' (Set.union alive capturedSet) false body
                            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields bound' body
                            captureName capturedName = "__purust_cap_" <> capturedName
                            cloneCapture capturedName =
                              if Set.member capturedName reuseContext.borrowedRefValVars then "(*" <> capturedName <> ").clone()"
                              else if Set.member capturedName reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> capturedName <> ")"
                              else if Set.member capturedName reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> capturedName <> ")"
                              else capturedName <> ".clone()"
                            capturePrelude = Array.foldl (\acc capturedName ->
                              acc <> "let mut " <> captureName capturedName <> " = " <> cloneCapture capturedName <> "; ")
                              "" captured
                            substitutedBody = Array.foldl (\acc capturedName ->
                              replaceIdentifier capturedName (captureName capturedName) acc) bodyCode captured
                        in if bodyTy == Boolean
                             then Just ("{ " <> capturePrelude <> "move |" <> name <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty <> "| " <> boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy substitutedBody <> " }")
                             else Nothing
                      _ -> Nothing
                    _ -> Nothing
                in case rangeApplication currentMod innerXs of
                  Just (Tuple startArg endArg) -> case predAt Int of
                    Just predC ->
                      let startCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables endArg)) false startArg
                          endCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false endArg
                      in Just ("purust_core::typed::count_filter_range::<i64, _>(" <> startCode <> ", " <> endCode <> ", " <> predC <> ")")
                    Nothing -> Nothing
                  Nothing -> case elementTy of
                    Just elTy ->
                      let rustEl = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
                          -- Only the primitive representations have a Repr impl;
                          -- anything else counts through the boxed Value.
                          representable = Array.elem rustEl [ "i64", "f64", "bool", "char", "crate::UnknownType" ]
                          argTy = if representable then elTy else Any
                          argRust = if representable then rustEl else "crate::UnknownType"
                      in case predAt argTy of
                        Just predC ->
                          let xsCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false innerXs
                          in Just ("purust_core::typed::count_filter_array::<" <> argRust <> ", _>(" <> xsCode <> ", " <> predC <> ")")
                        Nothing -> Nothing
                    Nothing -> Nothing
          _ -> Nothing
    in case op of
      OpBooleanNot -> "!(" <> scalarOperand Boolean a aTy mkAStrRaw <> ")"
      OpIntBitNot ->
        let int32s = activeInt32Vars reuseContext mbLoop
        in if not (Set.isEmpty int32s) && isNativeInt32Expr int32s a
           then "((!(" <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive a <> ")) as i64)"
           else "((!(" <> scalarOperand Int a aTy mkAStrRaw <> " as i32)) as i64)"
      OpIntNegate ->
        let int32s = activeInt32Vars reuseContext mbLoop
        in if not (Set.isEmpty int32s) && isNativeInt32Expr int32s a
           then "((" <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive a <> ").wrapping_neg() as i64)"
           else "((" <> scalarOperand Int a aTy mkAStrRaw <> " as i32).wrapping_neg() as i64)"
      OpNumberNegate -> "-(" <> scalarOperand Number a aTy mkAStrRaw <> ")"
      OpArrayLength -> case rangeApplication currentMod a of
        Just (Tuple startArg endArg) ->
          let startCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables endArg)) false startArg
              endCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false endArg
          in "purust_core::typed::length_range(" <> startCode <> ", " <> endCode <> ")"
        Nothing -> case mkFilterCount unit of
          Just code -> code
          Nothing -> case stripCodegenWrappers a of
            NeutralExpr (UncurriedApp producer args)
              | Just "Data_Array_replicateImpl" <- directCallName currentMod producer
              , [ countArg, valueArg ] <- args ->
                  let countCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valueArg)) false countArg
                      valueCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false valueArg
                  in "{ let _purust_replicated = " <> valueCode <> "; (" <> countCode <> ").max(0) }"
            _ ->
              let emitLenStrFn fnName pursMethod valMethod sExpr =
                    case stripCodegenWrappers sExpr of
                      NeutralExpr (Lit (LitString lit)) -> fnName <> "(" <> rustStrLiteral lit <> ")"
                      _ -> case localVarName sExpr of
                        Just nm | Set.member nm reuseContext.borrowedStrVars -> fnName <> "(" <> nm <> ")"
                        Just nm -> case map unwrapType (Map.lookup nm bound) of
                          Just String -> "(" <> nm <> ")." <> pursMethod <> "()"
                          Just Any -> "(" <> nm <> ")." <> valMethod <> "()"
                          _ ->
                            let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false sExpr
                                sTy = inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr
                            in "{ let __len_s = " <> boxUnbox renames valueEnums globalClassFields currentMod String sTy sRaw <> "; __len_s." <> pursMethod <> "() }"
                        Nothing ->
                          let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false sExpr
                              sTy = inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr
                          in if unwrapType sTy == String then "{ let __len_s = " <> sRaw <> "; __len_s." <> pursMethod <> "() }"
                             else "{ let __len_s = " <> boxUnbox renames valueEnums globalClassFields currentMod Any sTy sRaw <> "; __len_s." <> valMethod <> "() }"
                  strArrLenFn e = case stripCodegenWrappers e of
                    NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
                      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just { fnName: "purust_core::str_cp_length", pursMethod: "cp_len", valMethod: "str_cp_length", sExpr: s }
                      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just { fnName: "purust_core::str_cp_length", pursMethod: "cp_len", valMethod: "str_cp_length", sExpr: s }
                      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just { fnName: "purust_core::str_cu_length", pursMethod: "cu_len", valMethod: "str_cu_length", sExpr: s }
                      _, _ -> Nothing
                    NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
                      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just { fnName: "purust_core::str_cp_length", pursMethod: "cp_len", valMethod: "str_cp_length", sExpr: s }
                      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just { fnName: "purust_core::str_cp_length", pursMethod: "cp_len", valMethod: "str_cp_length", sExpr: s }
                      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just { fnName: "purust_core::str_cu_length", pursMethod: "cu_len", valMethod: "str_cu_length", sExpr: s }
                      _, _ -> Nothing
                    _ -> Nothing
              in case strArrLenFn a of
                Just info -> emitLenStrFn info.fnName info.pursMethod info.valMethod info.sExpr
                Nothing -> case stripCodegenWrappers a of
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , Just (UnboxedRecord fs) <- Map.lookup bNm reuseContext.unboxedVars
                    , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                    , Just (Tuple _ Any) <- Array.index fs fIdx ->
                        "((" <> bNm <> "." <> show fIdx <> ").array_len() as i64)"
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                    , Set.member k dr.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                        "(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().array_len() as i64)"
                  NeutralExpr (Accessor recBase (GetProp k))
                    | Just bNm <- localVarName recBase
                    , not (Map.member bNm reuseContext.unboxedVars)
                    , not (Map.member bNm reuseContext.unboxedRecStateVars)
                    , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                    , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                    , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                    , Set.member k rec.fieldSet
                    , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                        let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                        in "({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().array_len() } else { __rb.__purust_borrow_" <> fieldBase renames k <> "().array_len() } } as i64)"
                  _ -> case localVarName a >>= \nm -> Map.lookup nm reuseContext.worklistTupleParams of
                    Just wl -> "(" <> wl.curVar <> ".len() as i64)"
                    Nothing -> case localVarName a >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
                      Just (Tuple aNm UnboxedStrArray) -> "(" <> aNm <> ".len() as i64)"
                      _ -> case localVarName a >>= \nm -> Array.head (Array.catMaybes [ Map.lookup nm reuseContext.intArraySliceVars, Map.lookup nm reuseContext.boxedArraySliceVars, Map.lookup nm reuseContext.numArraySliceVars ]) of
                        Just sv -> "(" <> sv <> ".len() as i64)"
                        Nothing -> case localVarName a of
                          Just aNm
                            | not (Map.member aNm reuseContext.unboxedVars)
                            , not (Map.member aNm reuseContext.snocVecParams)
                            , not (Map.member aNm reuseContext.snocStrParams)
                            , not (Map.member aNm reuseContext.stackListParams)
                            , not (Map.member aNm reuseContext.twoListQueues)
                            , codegenExprTypeWithValueEnums valueEnums currentMod false aTy == "crate::UnknownType" ->
                                "((" <> aNm <> ").array_len() as i64)"
                          _ -> "((" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy (mkAStrRaw unit) <> ").array_len() as i64)"
      OpIsTag (Qualified mbMod (Ident ctorName)) ->
        let ctorModule = case mbMod of
              Just (ModuleName name) -> String.replaceAll (Pattern ".") (Replacement "_") name
              Nothing -> currentMod
            -- An opaque FFI result still has the constructor's declared layout.
            tagTy = fromMaybe aTy (map extractFinalRetType
              (Map.lookup (ctorModule <> "_" <> sanitizeIdent ctorName) aritiesMap))
        in case matchStackListTagTest currentMod reuseContext.stackListParams ctorModule (sanitizeIdent ctorName) a, matchUnboxedVarTagTest reuseContext.unboxedVars ctorModule (sanitizeIdent ctorName) a of
          Just stkTagCode, _ -> stkTagCode
          Nothing, Just uTagCode -> uTagCode
          Nothing, Nothing -> case unwrapType tagTy of
            ADT className fqn _ -> 
               let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                   actualClassName = fromMaybe className (Array.last fqn)
                   enumName = if modName == currentMod then "crate::" <> sanitizeIdent actualClassName else "Purs_" <> modName <> "::" <> sanitizeIdent actualClassName
                   cName = sanitizeIdent ctorName
                   prefixedKey = modName <> "_" <> cName
                   lookupRes = Map.lookup prefixedKey aritiesMap
                   hasArgs = case map unwrapType lookupRes of
                     Just (Func _ _) -> true
                     _ -> false
                   suffix = if hasArgs then "(..)" else ""
               in if isValueEnum valueEnums modName actualClassName then
                    case stripCodegenWrappers a of
                      NeutralExpr (Accessor recBase (GetProp k))
                        | Just bNm <- localVarName recBase
                        , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                        , Set.member k dr.fieldSet
                        , Just (FieldValueEnum fMod fEnum _) <- lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k
                        , fMod == modName && fEnum == actualClassName && not hasArgs ->
                            "(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> " == (" <> enumName <> "::" <> cName <> " as u8))"
                      NeutralExpr (Accessor recBase (GetProp k))
                        | Just bNm <- localVarName recBase
                        , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                        , Set.member k dr.fieldSet
                        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                            "matches!(" <> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> suffix <> ")"
                      NeutralExpr (Accessor recBase (GetProp k))
                        | Just bNm <- localVarName recBase
                        , not (Map.member bNm reuseContext.unboxedVars)
                        , not (Map.member bNm reuseContext.unboxedRecStateVars)
                        , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                        , Set.member k rec.fieldSet
                        , Just (FieldValueEnum fMod fEnum _) <- lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k
                        , fMod == modName && fEnum == actualClassName && not hasArgs ->
                            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                            in "{ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> " == (" <> enumName <> "::" <> cName <> " as u8) } else { matches!(__rb.__purust_borrow_" <> fieldBase renames k <> "().unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> ") } }"
                      NeutralExpr (Accessor recBase (GetProp k))
                        | Just bNm <- localVarName recBase
                        , not (Map.member bNm reuseContext.unboxedVars)
                        , not (Map.member bNm reuseContext.unboxedRecStateVars)
                        , bTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                        , Set.member k rec.fieldSet
                        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                            in "{ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { matches!(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> suffix <> ") } else { matches!(__rb.__purust_borrow_" <> fieldBase renames k <> "().unwrap_class::<" <> enumName <> ">(), " <> enumName <> "::" <> cName <> suffix <> ") } }"
                      _ ->
                        let boxedA = boxUnbox renames valueEnums globalClassFields currentMod (ADT className fqn []) aTy (mkAStrRaw unit)
                        in "matches!((" <> boxedA <> "), " <> enumName <> "::" <> cName <> suffix <> ")"
                  else
                    let matchEnumName = case reuseContext.activeArena of
                          Just ar | modName == currentMod && sanitizeIdent actualClassName == ar.adt.rustEnumName && isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound a ->
                            "crate::" <> ar.adt.arenaEnumName
                          _ -> enumName
                    in if isStandardMapAdtIn aritiesMap modName actualClassName && (cName == "Leaf" || cName == "Node") then
                         let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                         in emitBorrowedAdtRaw a modName actualClassName matchEnumName alive (\refExpr ->
                              (if cName == "Node" then "!" else "") <> mapPfx <> "__purust_map_is_empty(" <> refExpr <> ")")
                       else
                         emitBorrowedAdt a modName actualClassName matchEnumName alive (\refExpr ->
                           "matches!(" <> refExpr <> ", " <> matchEnumName <> "::" <> cName <> suffix <> ")")
            _ -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy (mkAStrRaw unit) <> ".__purust_ctor_tag() == \"" <> ctorName <> "\")"
