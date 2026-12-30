-- | Shared borrowed-field, borrowed-ADT, and scalar-operand helpers for expression emission.
module Purust.CodeGen.Expr.Helpers
  ( ExprHelpers
  , mkExprHelpers
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordBorrows (recordFieldProjection, recordProjection)
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), fieldKindBoxExpr, fieldKindMatchesType, fieldKindReadExpr, fieldKindUnwrapFromValue, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldBoxExpr)
import Purust.DataLayout (isValueEnum)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx, WorklistSlotKind(..))
import Purust.Opt.LoopVecOpt (worklistSlotExprType)
import Purust.CodeGen.TypeRepr (closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, stripCodegenWrappers, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent, sharedAdtUnboxInner)
import Purust.CodeGen.Ir.Core (isUnconvertedLocal, inferTypeExpr)
import Purust.Opt.MapCowHelpers (isStandardMapAdtIn)
import Purust.CodeGen.Ir.Analysis (argLoopContext, matchUnboxedVarAccess, unboxedVarRefValExpr)
import Purust.CodeGen.List.Analysis (matchStackListHeadAccess)
import Purust.CodeGen.Loop.Analysis (isBorrowableLocal, emitUnboxedVarAs, matchUnboxedVarBorrowedAdt)
import Purust.CodeGen.ReuseContextOps (canBorrowLocalExpr, isSpecialLocalVar)
import Purust.Opt.ArenaRegion.Analysis (isArenaValueExpr, isRcInExpr)
import Purust.Opt.ArenaRegion.Emit (emitArenaRcInRef)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

type ExprHelpers =
  { borrowedRecordScalar :: ExprType -> NeutralExpr -> Maybe String
  , borrowedLocalScalar :: Set.Set String -> ExprType -> NeutralExpr -> Maybe String
  , emitBorrowedAdt :: NeutralExpr -> String -> String -> String -> Set.Set String -> (String -> String) -> String
  , emitBorrowedAdtRaw :: NeutralExpr -> String -> String -> String -> Set.Set String -> (String -> String) -> String
  , isLocalRootedCtorChain :: NeutralExpr -> Boolean
  , borrowedCtorScalar :: Set.Set String -> ExprType -> NeutralExpr -> Maybe String
  , scalarOperand :: Set.Set String -> ExprType -> NeutralExpr -> ExprType -> (Unit -> String) -> String
  }

mkExprHelpers :: ExprCtx -> ExprHelpers
mkExprHelpers { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive } =
  let
    borrowedRecordScalar :: ExprType -> NeutralExpr -> Maybe String
    borrowedRecordScalar expected value = if reuseContext.devMode then Nothing else case stripCodegenWrappers value of
      NeutralExpr (Accessor ctorFieldExpr (GetProp field))
        | NeutralExpr (Accessor ctorBase (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx)) <- stripCodegenWrappers ctorFieldExpr
        , Just method <- case expected of
            Int -> Just "unwrap_int"
            Number -> Just "unwrap_number"
            Boolean -> Just "unwrap_bool"
            Char -> Just "unwrap_char"
            _ -> Nothing
        , not (Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ])
        , modName <- case mbMod of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> currentMod
        , not (isValueEnum valueEnums modName tyNameStr)
        , cName <- sanitizeIdent ctorName
        , ctorFqn <- modName <> "_" <> cName
        , Just cTy <- Map.lookup ctorFqn aritiesMap
        , Just fTy <- Array.index (extractAllArgTypes cTy) fieldIdx
        , fieldKind <- lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx
        , codegenExprTypeWithValueEnums valueEnums currentMod false fTy == "crate::UnknownType"
        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes fTy
        , Set.member field rec.fieldSet
        , fieldKind == EnumFieldDefault || fieldKind == EnumFieldBoxedRecord rec.structName || fieldKind == EnumFieldInlineRecord rec.structName ->
            let enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                matchEnumName = case reuseContext.activeArena of
                  Just ar | modName == currentMod && sanitizeIdent tyNameStr == ar.adt.rustEnumName && isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound ctorBase ->
                    "crate::" <> ar.adt.arenaEnumName
                  _ -> enumName
                matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __rf" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
                directValOn ptr = case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName field of
                  Just fk ->
                    if fieldKindMatchesType fk expected then fieldKindReadExpr currentMod fk (ptr <> "." <> recordFieldIdent renames field)
                    else fieldKindBoxExpr fk (ptr <> "." <> recordFieldIdent renames field) <> "." <> method <> "()"
                  Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName field of
                    Just rk -> refFieldBoxExpr rk (ptr <> "." <> recordFieldIdent renames field) <> "." <> method <> "()"
                    Nothing -> ptr <> "." <> recordFieldIdent renames field <> ".as_ref().unwrap()." <> method <> "()"
                innerMatch =
                  if fieldKind == EnumFieldBoxedRecord rec.structName || fieldKind == EnumFieldInlineRecord rec.structName then directValOn "__rf"
                  else "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rf) { " <> directValOn "__rr" <> " } else { (__rf.__purust_borrow_" <> fieldBase renames field <> "_slow())." <> method <> "() }"
            in Just (emitBorrowedAdt ctorBase modName tyNameStr matchEnumName alive (\refExpr ->
                 "/* purust record: ctor direct scalar */{ match " <> refExpr <> " { " <> matchEnumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> innerMatch <> ", _ => unreachable!() } }"))
      NeutralExpr (Accessor recBase (GetProp k))
        | ADT _ _ _ <- unwrapType expected
        , Just name <- localName recBase
        , not (Map.member name reuseContext.unboxedVars)
        , not (Map.member name reuseContext.unboxedRecStateVars)
        , not (Array.elem k [ "", "unwrap", "clone", "as_ref", "vals", "call" ]) ->
            case Map.lookup name reuseContext.directRecPtrVars of
              Just dr | Set.member k dr.fieldSet -> case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k of
                Just fk | fieldKindMatchesType fk expected ->
                  Just ("/* purust record: direct slot enum */(" <> fieldKindReadExpr currentMod fk (dr.ptrVar <> "." <> recordFieldIdent renames k) <> ")")
                _ -> Nothing
              _ ->
                let rootTy = inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
                in case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes rootTy of
                  Just rec | Set.member k rec.fieldSet -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                    Just fk | fieldKindMatchesType fk expected ->
                      let refE = if Set.member name reuseContext.borrowedRefValVars then name else "&(" <> name <> ")"
                      in Just ("/* purust record: direct enum */({ let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { " <> fieldKindReadExpr currentMod fk ("__rr." <> recordFieldIdent renames k) <> " } else { " <> fieldKindUnwrapFromValue currentMod fk ("__rb.__purust_borrow_" <> fieldBase renames k <> "_slow()") <> " } })")
                    _ -> Nothing
                  _ -> Nothing
      NeutralExpr (Accessor _ (GetProp _)) -> do
        method <- case expected of
          Int -> Just "unwrap_int"
          Number -> Just "unwrap_number"
          Boolean -> Just "unwrap_bool"
          Char -> Just "unwrap_char"
          _ -> Nothing
        let
          untypedPropChain e = case stripCodegenWrappers e of
            NeutralExpr (Accessor base (GetProp f)) -> do
              r <- untypedPropChain base
              pure (r { fields = Array.snoc r.fields f })
            NeutralExpr (Local _ _) -> do
              nm <- localName e
              let rTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              if codegenExprTypeWithValueEnums valueEnums currentMod false rTy == "crate::UnknownType"
                 && not (Map.member nm reuseContext.unboxedVars)
                 && not (Map.member nm reuseContext.unboxedRecStateVars)
                 && not (Map.member nm reuseContext.borrowedTupleVars)
                 && not (Map.member nm reuseContext.stackListParams)
                 && not (Set.member nm reuseContext.borrowedAdtVars)
                 && not (Set.member nm reuseContext.borrowedStrVars)
                then Just { root: e, fields: [] }
                else Nothing
            _ -> Nothing
          emitDirectStructChain :: String -> String -> Array String -> Maybe String
          emitDirectStructChain structExpr curSn fs = case Array.uncons fs of
            Just { head: k, tail: rest } ->
              let fExpr = structExpr <> "." <> recordFieldIdent renames k
              in if Array.null rest then
                   case lookupRecordFieldKind reuseContext.typedRecordLayouts curSn k of
                     Just fk ->
                       Just (if fieldKindMatchesType fk expected then fieldKindReadExpr currentMod fk fExpr else fieldKindBoxExpr fk fExpr <> "." <> method <> "()")
                     Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts curSn k of
                       Just rk -> Just (refFieldBoxExpr rk fExpr <> "." <> method <> "()")
                       Nothing -> Just (fExpr <> ".as_ref().unwrap()." <> method <> "()")
                 else case lookupRecordFieldKind reuseContext.typedRecordLayouts curSn k of
                   Just (FieldRecord childSn _ _) -> emitDirectStructChain fExpr childSn rest
                   Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts curSn k of
                     Just (FieldBoxedRecord childSn) -> emitDirectStructChain (fExpr <> ".as_deref().unwrap()") childSn rest
                     _ -> Nothing
                   _ -> Nothing
            Nothing -> Nothing
          emitChainedDirectScalar :: String -> ExprType -> Array String -> Int -> Maybe String
          emitChainedDirectScalar refE curTy fs depth = case Array.uncons fs of
            Just { head: k, tail: rest } -> do
              rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes curTy
              guard (Set.member k rec.fieldSet)
              let fIdent = recordFieldIdent renames k
                  sf = fieldBase renames k
                  rrVar = "__rr" <> show depth
              if Array.null rest then
                let directVal = case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                      Just fk ->
                        if fieldKindMatchesType fk expected then fieldKindReadExpr currentMod fk (rrVar <> "." <> fIdent)
                        else fieldKindBoxExpr fk (rrVar <> "." <> fIdent) <> "." <> method <> "()"
                      Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                        Just rk -> refFieldBoxExpr rk (rrVar <> "." <> fIdent) <> "." <> method <> "()"
                        Nothing -> rrVar <> "." <> fIdent <> ".as_ref().unwrap()." <> method <> "()"
                in Just ("({ let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> directVal <> " } else { (__rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow())." <> method <> "() } })")
              else case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                Just (FieldRecord childSn _ _) -> do
                  innerCode <- emitDirectStructChain (rrVar <> "." <> fIdent) childSn rest
                  let slowRest = Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                  pure ("({ let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> innerCode <> " } else { (__rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow()" <> slowRest <> ")." <> method <> "() } })")
                Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                  Just (FieldBoxedRecord childSn) -> do
                    innerCode <- emitDirectStructChain (rrVar <> "." <> fIdent <> ".as_deref().unwrap()") childSn rest
                    let slowRest = Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                    pure ("({ let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> innerCode <> " } else { (__rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow()" <> slowRest <> ")." <> method <> "() } })")
                  Just _ -> Nothing
                  Nothing -> do
                    nextTy <- case unwrapType curTy of
                      Record (Row rowFs _) -> map (\(Tuple _ t) -> t) (Array.find (\(Tuple fk _) -> fk == k) rowFs)
                      _ -> Nothing
                    innerCode <- emitChainedDirectScalar (rrVar <> "." <> fIdent <> ".as_ref().unwrap()") nextTy rest (depth + 1)
                    let slowRest = Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                    pure ("({ let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> innerCode <> " } else { (__rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow()" <> slowRest <> ")." <> method <> "() } })")
                Just _ -> Nothing
            Nothing -> Nothing
          unboxedCtorChain e = case stripCodegenWrappers e of
            NeutralExpr (Accessor base (GetProp f)) -> do
              r <- unboxedCtorChain base
              pure (r { fields = Array.snoc r.fields f })
            NeutralExpr (Accessor ctorBase (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ 0)) -> do
              uNm <- localName ctorBase
              uk <- Map.lookup uNm reuseContext.unboxedVars
              let modName = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  cName = sanitizeIdent ctorName
                  payloadTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              guard (codegenExprTypeWithValueEnums valueEnums currentMod false payloadTy == "crate::UnknownType")
              pat <- case uk, modName, sanitizeIdent tyNameStr, cName of
                UnboxedEither _ rTy, "Data_Either", "Either", "Right"
                  | codegenExprTypeWithValueEnums valueEnums currentMod false rTy == "crate::UnknownType" -> Just "std::result::Result::Ok(ref __uf)"
                UnboxedEither lTy _, "Data_Either", "Either", "Left"
                  | codegenExprTypeWithValueEnums valueEnums currentMod false lTy == "crate::UnknownType" -> Just "std::result::Result::Err(ref __uf)"
                UnboxedMaybe mTy, "Data_Maybe", "Maybe", "Just"
                  | codegenExprTypeWithValueEnums valueEnums currentMod false mTy == "crate::UnknownType" -> Just "std::option::Option::Some(ref __uf)"
                _, _, _, _ -> Nothing
              pure { uNm, pat, payloadTy, fields: [] }
            _ -> Nothing
          mbProj = case recordProjection (inferTypeExpr currentMod aritiesMap globalClassFields bound) (codegenExprTypeWithValueEnums valueEnums currentMod false) expected value of
            Just p -> Just p
            Nothing -> untypedPropChain value >>= \p -> if Array.null p.fields then Nothing else Just p
        case mbProj of
          Nothing -> do
            uc <- unboxedCtorChain value
            guard (not (Array.null uc.fields))
            guard (not (Array.any (\field -> Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ]) uc.fields))
            inner <- case emitChainedDirectScalar "__uf" uc.payloadTy uc.fields 0 of
              Just directCode -> Just directCode
              Nothing -> Just ("((__uf)" <> Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") uc.fields <> ")." <> method <> "()")
            pure ("/* purust record: unboxed ctor borrowed scalar */{ match &" <> uc.uNm <> " { " <> uc.pat <> " => " <> inner <> ", _ => unreachable!() } }")
          Just projection ->
            -- These labels do not have runtime getters in codegenPrelude.
            if Array.any (\field -> Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ]) projection.fields
              then Nothing
              else localName projection.root >>= \name ->
            let rootTy0 = inferTypeExpr currentMod aritiesMap globalClassFields bound projection.root
                directRec = case Map.lookup name reuseContext.directRecPtrVars of
                  Just dr -> Just { structName: dr.structName, fieldSet: dr.fieldSet, ptrVar: dr.ptrVar }
                  Nothing -> case Map.lookup name reuseContext.unboxedVars of
                    Just (UnboxedClosedRecord sn) ->
                      case closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes rootTy0 of
                        Just rec | rec.structName == sn -> Just { structName: sn, fieldSet: rec.fieldSet, ptrVar: name }
                        _ -> Nothing
                    _ -> Nothing
                isUnboxedClosedRec = case Map.lookup name reuseContext.unboxedVars of
                  Just (UnboxedClosedRecord _) -> true
                  _ -> false
            in case projection.fields of
              [ k ]
                | Just rs <- Map.lookup name reuseContext.unboxedRecStateVars
                , Just f <- Array.find (\x -> x.prop == k) rs.fields ->
                    pure (boxUnbox renames valueEnums globalClassFields currentMod expected f.ty f.varName)
              [ k ]
                | Just (UnboxedRecord fs) <- Map.lookup name reuseContext.unboxedVars
                , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                , Just (Tuple _ fTy) <- Array.index fs fIdx ->
                    pure (boxUnbox renames valueEnums globalClassFields currentMod expected fTy ("(" <> name <> "." <> show fIdx <> ")"))
              [ k ]
                | Just dr <- directRec
                , Set.member k dr.fieldSet ->
                    let directVal = case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k of
                          Just fk ->
                            if fieldKindMatchesType fk expected then fieldKindReadExpr currentMod fk (dr.ptrVar <> "." <> recordFieldIdent renames k)
                            else fieldKindBoxExpr fk (dr.ptrVar <> "." <> recordFieldIdent renames k) <> "." <> method <> "()"
                          Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k of
                            Just rk -> refFieldBoxExpr rk (dr.ptrVar <> "." <> recordFieldIdent renames k) <> "." <> method <> "()"
                            Nothing -> dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap()." <> method <> "()"
                    in pure ("/* purust record: direct slot scalar */(" <> directVal <> ")")
              _ ->
                case Array.uncons projection.fields of
                  Just { head: f0, tail: rest }
                    | Just rs <- Map.lookup name reuseContext.unboxedRecStateVars ->
                        case Array.find (\x -> x.prop == f0) rs.fields of
                          Just f ->
                            let firstRef =
                                  if codegenExprTypeWithValueEnums valueEnums currentMod false f.ty == "crate::UnknownType"
                                    then "(&" <> f.varName <> ")"
                                    else "(&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any f.ty f.varName <> "))"
                            in case emitChainedDirectScalar firstRef f.ty rest 0 of
                              Just directCode -> pure ("/* purust record: direct urec scalar */" <> directCode)
                              Nothing ->
                                let path = firstRef <> Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                                in pure ("/* purust record: borrowed urec scalar */(" <> path <> ")." <> method <> "()")
                          Nothing -> Nothing
                    | Just (UnboxedRecord fs) <- Map.lookup name reuseContext.unboxedVars ->
                        case Array.findIndex (\(Tuple fk _) -> fk == f0) fs >>= \fIdx -> Array.index fs fIdx <#> Tuple fIdx of
                          Just (Tuple fIdx (Tuple _ fTy)) ->
                            let fieldExpr = "(" <> name <> "." <> show fIdx <> ")"
                                firstRef =
                                  if codegenExprTypeWithValueEnums valueEnums currentMod false fTy == "crate::UnknownType"
                                    then "(&" <> fieldExpr <> ")"
                                    else "(&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any fTy fieldExpr <> "))"
                            in case emitChainedDirectScalar firstRef fTy rest 0 of
                              Just directCode -> pure ("/* purust record: direct unboxed scalar */" <> directCode)
                              Nothing ->
                                let path = firstRef <> Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                                in pure ("/* purust record: borrowed unboxed scalar */(" <> path <> ")." <> method <> "()")
                          Nothing -> Nothing
                  _ ->
                    let rootRef = if Set.member name reuseContext.borrowedRefValVars then name else "&(" <> name <> ")"
                    in case directRec, Array.uncons projection.fields of
                      Just dr, Just { head: f0, tail: rest } | Set.member f0 dr.fieldSet ->
                        case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName f0 of
                          Just (FieldRecord childSn _ _) ->
                            case emitDirectStructChain (dr.ptrVar <> "." <> recordFieldIdent renames f0) childSn rest of
                              Just directCode -> pure ("/* purust record: direct embedded scalar */(" <> directCode <> ")")
                              Nothing ->
                                let firstRef = "(&(" <> fieldKindBoxExpr (FieldRecord childSn 0 0) (dr.ptrVar <> "." <> recordFieldIdent renames f0) <> "))"
                                    path = firstRef <> Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                                in pure ("/* purust record: borrowed scalar */(" <> path <> ")." <> method <> "()")
                          mbFk0 -> case mbFk0, lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName f0 of
                            Nothing, Just (FieldBoxedRecord childSn) ->
                              case emitDirectStructChain (dr.ptrVar <> "." <> recordFieldIdent renames f0 <> ".as_deref().unwrap()") childSn rest of
                                Just directCode -> pure ("/* purust record: direct boxed embedded scalar */(" <> directCode <> ")")
                                Nothing ->
                                  let firstRef = "(&(" <> refFieldBoxExpr (FieldBoxedRecord childSn) (dr.ptrVar <> "." <> recordFieldIdent renames f0) <> "))"
                                      path = firstRef <> Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                                  in pure ("/* purust record: borrowed scalar */(" <> path <> ")." <> method <> "()")
                            _, mbRk0 ->
                              let firstRef = case mbFk0 of
                                    Just fk -> "(&(" <> fieldKindBoxExpr fk (dr.ptrVar <> "." <> recordFieldIdent renames f0) <> "))"
                                    Nothing -> case mbRk0 of
                                      Just rk -> "(&(" <> refFieldBoxExpr rk (dr.ptrVar <> "." <> recordFieldIdent renames f0) <> "))"
                                      Nothing -> "(" <> dr.ptrVar <> "." <> recordFieldIdent renames f0 <> ".as_ref().unwrap())"
                                  nextTyMb = case unwrapType rootTy0 of
                                    Record (Row rowFs _) -> map (\(Tuple _ t) -> t) (Array.find (\(Tuple fk _) -> fk == f0) rowFs)
                                    _ -> Nothing
                              in case nextTyMb >>= \nt -> emitChainedDirectScalar firstRef nt rest 0 of
                                Just directCode -> pure ("/* purust record: direct slot chain scalar */" <> directCode)
                                Nothing ->
                                  let path = firstRef <> Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                                  in pure ("/* purust record: borrowed scalar */(" <> path <> ")." <> method <> "()")
                      _, _ | isUnboxedClosedRec -> Nothing
                      _, _ -> case emitChainedDirectScalar rootRef rootTy0 projection.fields 0 of
                        Just directCode -> pure ("/* purust record: direct scalar */" <> directCode)
                        Nothing ->
                          let path = rootRef <> Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") projection.fields
                          in pure ("/* purust record: borrowed scalar */(" <> path <> ")." <> method <> "()")
      _ -> Nothing
      where
      localName (NeutralExpr (Typed _ inner)) = localName inner
      localName (NeutralExpr (Syn.TypeApp inner _)) = localName inner
      localName (NeutralExpr (Local mbId lvl)) = Just case mbId of
        Just (Ident name) -> sanitizeIdent name
        Nothing -> "lvl_" <> show (unwrap lvl)
      localName _ = Nothing

    borrowedLocalScalar :: Set.Set String -> ExprType -> NeutralExpr -> Maybe String
    borrowedLocalScalar opAlive expected value = case stripCodegenWrappers value of
      NeutralExpr (Local mbId lvl) ->
        let name = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
            actual = inferTypeExpr currentMod aritiesMap globalClassFields bound value
            actStr = codegenExprTypeWithValueEnums valueEnums currentMod false actual
            isNonValSpecial =
              isSpecialLocalVar reuseContext name
                && not (Set.member name reuseContext.borrowedRefValVars)
                && not (Set.member name reuseContext.smallMulIntVars)
                && not (Set.member name reuseContext.smallMulMaybeIntVars)
                && not (Map.member name reuseContext.knownAsciiStrVars)
                && not (Set.member name reuseContext.knownAsciiCharVars)
            canConsume = not (Set.member name opAlive) && not (Set.member name reuseContext.borrowedRefValVars)
        in if not isNonValSpecial && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then
             case unwrapType expected of
               Int -> Just ("(" <> name <> ")." <> (if canConsume then "into_int" else "unwrap_int") <> "()")
               Number -> Just ("(" <> name <> ")." <> (if canConsume then "into_number" else "unwrap_number") <> "()")
               Boolean -> Just ("(" <> name <> ")." <> (if canConsume then "into_bool" else "unwrap_bool") <> "()")
               Char -> Just ("(" <> name <> ")." <> (if canConsume then "into_char" else "unwrap_char") <> "()")
               _ -> Nothing
           else Nothing
      _ -> Nothing

    emitBorrowedAdt :: NeutralExpr -> String -> String -> String -> Set.Set String -> (String -> String) -> String
    emitBorrowedAdt target modName actualClassName enumName targetAlive onRefRaw =
      emitBorrowedAdtWithAvl true target modName actualClassName enumName targetAlive onRefRaw

    emitBorrowedAdtRaw :: NeutralExpr -> String -> String -> String -> Set.Set String -> (String -> String) -> String
    emitBorrowedAdtRaw target modName actualClassName enumName targetAlive onRefRaw =
      emitBorrowedAdtWithAvl false target modName actualClassName enumName targetAlive onRefRaw

    emitBorrowedAdtWithAvl :: Boolean -> NeutralExpr -> String -> String -> String -> Set.Set String -> (String -> String) -> String
    emitBorrowedAdtWithAvl normalizeMap target modName actualClassName enumName targetAlive onRefRaw =
      let onRef =
            if normalizeMap && isStandardMapAdtIn aritiesMap modName actualClassName then
              let mapPfx = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
              in \r -> onRefRaw (mapPfx <> "__purust_map_as_avl_cow(" <> r <> ").as_ref()")
            else onRefRaw
          innerTarget = stripCodegenWrappers target
          targetTy = inferTypeExpr currentMod aritiesMap globalClassFields bound innerTarget
          targetRepr = codegenExprTypeWithValueEnums valueEnums currentMod false targetTy
          operandType op = codegenExprTypeWithValueEnums valueEnums currentMod false
            (inferTypeExpr currentMod aritiesMap globalClassFields bound (stripCodegenWrappers op))
          expectedBaseTy = ADT actualClassName [ modName, actualClassName ] []
          expectedRepr = codegenExprTypeWithValueEnums valueEnums currentMod false expectedBaseTy
          targetIsAny = targetRepr == "crate::UnknownType" || targetRepr == "purust_core::Value"
          expectedIsBoxedAdt = String.indexOf (Pattern "std::rc::Rc<") expectedRepr == Just 0
          borrowedAdtLocal = case localVarName innerTarget of
            Just v | Set.member v reuseContext.borrowedAdtVars -> Just v
            Just v | Set.member v reuseContext.borrowedRcAdtVars -> Just ("(" <> v <> ").as_ref()")
            Just v | Just d <- Map.lookup v reuseContext.downcastAdtVars, d.innerAdt == enumName -> Just d.refVar
            Just v | Set.member v reuseContext.borrowedRefValVars && expectedIsBoxedAdt ->
              Just ("(" <> v <> ").unwrap_class::<" <> enumName <> ">()")
            _ -> Nothing
          downcastMaybeRef = case matchUnboxedVarAccess currentMod reuseContext.unboxedVars innerTarget of
            Just acc | acc.path == "some" -> case Map.lookup acc.varName reuseContext.downcastMaybeAdtVars of
              Just d | d.innerAdt == enumName -> Just d.refVar
              _ -> Nothing
            _ -> Nothing
          stackHeadAccess = matchStackListHeadAccess currentMod reuseContext.stackListParams innerTarget
          unboxedAdtAccess = matchUnboxedVarBorrowedAdt valueEnums currentMod reuseContext.unboxedVars innerTarget enumName onRef
          stackHeadBorrowed = case stackHeadAccess of
            Just sh ->
              if sh.sl.spec.payloadIsValue then
                let valRef = if maybe false _.hasIntPayload sh.sl.unboxedAdt then "(" <> sh.sl.valVar <> ".as_ref())" else "(" <> sh.sl.valVar <> ")"
                in Just (onRef (valRef <> ".unwrap_class::<" <> enumName <> ">()"))
              else if sh.sl.spec.payloadRepr == "std::rc::Rc<" <> enumName <> ">" then
                Just (onRef ("(" <> sh.sl.valVar <> ".as_ref().unwrap()).as_ref()"))
              else if sh.sl.spec.payloadRepr == enumName then
                Just (onRef ("(" <> sh.sl.valVar <> ".as_ref().unwrap())"))
              else Nothing
            Nothing -> Nothing
          arenaBorrowed = case reuseContext.activeArena of
            Just ar | modName == currentMod && sanitizeIdent actualClassName == ar.adt.rustEnumName && isRcInExpr ar currentMod innerTarget ->
              Just $ case emitArenaRcInRef ar valueEnums currentMod bound innerTarget of
                Just rcRef -> onRef rcRef
                Nothing -> onRef (emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound targetAlive false innerTarget)
            Just ar | modName == currentMod && sanitizeIdent actualClassName == ar.adt.rustEnumName && isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound innerTarget ->
              Just $ case localVarName innerTarget of
                Just v | Set.member v ar.localArenaVars -> onRef v
                _ -> case innerTarget of
                  NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ (ProperName innerTyStr) (Ident innerCtor) _ innerIdx))
                    | (case innerMbMod of
                         Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                         Nothing -> currentMod) == currentMod
                    , sanitizeIdent innerTyStr == ar.adt.rustEnumName
                    , Set.member innerIdx (fromMaybe Set.empty (Map.lookup (sanitizeIdent innerCtor) ar.adt.recFieldMap)) ->
                        let innerMatchArgs = String.joinWith ", " (map (\i -> if i == innerIdx then "ref __bf" else "_") (Array.range 0 innerIdx)) <> ", .."
                            arenaEnum = "crate::" <> ar.adt.arenaEnumName
                        in emitBorrowedAdt innerBase currentMod innerTyStr arenaEnum targetAlive (\innerRef ->
                             "{ match " <> innerRef <> " { " <> arenaEnum <> "::" <> sanitizeIdent innerCtor <> "(" <> innerMatchArgs <> ") => " <> onRef "*__bf" <> ", _ => unreachable!() } }")
                  _ ->
                    let targetRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound targetAlive false innerTarget
                    in onRef targetRaw
            _ -> Nothing
          emitRecPropBorrowedAdt :: NeutralExpr -> Maybe String
          emitRecPropBorrowedAdt = case _ of
            NeutralExpr (Accessor recBase (GetProp propK))
              | Just recNm <- localVarName recBase
              , Just dr <- Map.lookup recNm reuseContext.directRecPtrVars
              , Set.member propK dr.fieldSet
              , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName propK) ->
                  case lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName propK of
                    Just FieldPerceus -> Just (onRef (dr.ptrVar <> "." <> recordFieldIdent renames propK <> ".as_ref().unwrap().downcast_ref::<" <> enumName <> ">().unwrap()"))
                    Nothing -> Just (onRef (dr.ptrVar <> "." <> recordFieldIdent renames propK <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">()"))
                    _ -> Nothing
            NeutralExpr (Accessor recBase (GetProp propK))
              | Just recNm <- localVarName recBase
              , not (Map.member recNm reuseContext.unboxedVars)
              , not (Map.member recNm reuseContext.unboxedRecStateVars)
              , not (Map.member recNm reuseContext.directRecPtrVars)
              , recBaseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
              , operandType recBase == "crate::UnknownType"
              , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
              , Set.member propK rec.fieldSet
              , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName propK) ->
                  let recRef = if Set.member recNm reuseContext.borrowedRefValVars then recNm else "&" <> recNm
                      fIdent = recordFieldIdent renames propK
                  in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName propK of
                    Just FieldPerceus ->
                      Just ("{ let __purust_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __purust_adt_ref: &" <> enumName <> " = { let __rb = " <> recRef <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().downcast_ref::<" <> enumName <> ">().unwrap() } else { __purust_fb_cow = __rb.__purust_dyn_borrow_slow(" <> show propK <> "); __purust_fb_cow.unwrap_class::<" <> enumName <> ">() } }; " <> onRef "__purust_adt_ref" <> " }")
                    Nothing ->
                      Just ("{ let __purust_rf_cow: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> recRef <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fIdent <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show propK <> ") } }; " <> onRef ("__purust_rf_cow.unwrap_class::<" <> enumName <> ">()") <> " }")
                    _ -> Nothing
            NeutralExpr (Accessor recBase (GetProp propK))
              | Just recRef <- (case unboxedVarRefValExpr valueEnums currentMod reuseContext.unboxedVars recBase of
                  Just uv -> Just uv.refExpr
                  Nothing -> case stripCodegenWrappers recBase of
                    NeutralExpr (Accessor tupBase (GetCtorField (Qualified tMbMod _) _ (ProperName "Tuple") (Ident "Tuple") _ tIdx))
                      | (tMbMod == Just (ModuleName "Data.Tuple") || (isNothing tMbMod && currentMod == "Data_Tuple"))
                      , (tIdx == 0 || tIdx == 1)
                      , Just tNm <- localVarName tupBase
                      , Just tv <- Map.lookup tNm reuseContext.borrowedTupleVars
                      , not (tIdx == 0 && tv.kIsStr) ->
                          Just (if tIdx == 0 then tv.kVar else tv.vVar)
                    _ -> Nothing)
              , recBaseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
              , operandType recBase == "crate::UnknownType"
              , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
              , Set.member propK rec.fieldSet
              , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName propK) ->
                  let fIdent = recordFieldIdent renames propK
                  in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName propK of
                    Just FieldPerceus ->
                      Just ("{ let __purust_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __purust_adt_ref: &" <> enumName <> " = { let __rb = " <> recRef <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> fIdent <> ".as_ref().unwrap().downcast_ref::<" <> enumName <> ">().unwrap() } else { __purust_fb_cow = __rb.__purust_dyn_borrow_slow(" <> show propK <> "); __purust_fb_cow.unwrap_class::<" <> enumName <> ">() } }; " <> onRef "__purust_adt_ref" <> " }")
                    Nothing ->
                      Just ("{ let __purust_rf_cow: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> recRef <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> fIdent <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show propK <> ") } }; " <> onRef ("__purust_rf_cow.unwrap_class::<" <> enumName <> ">()") <> " }")
                    _ -> Nothing
            NeutralExpr (Accessor recBase (GetProp propK))
              | NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ (ProperName innerTyStr) (Ident innerCtor) _ innerIdx)) <- stripCodegenWrappers recBase
              , innerMod <- case innerMbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> currentMod
              , not (isValueEnum valueEnums innerMod innerTyStr)
              , innerEnum <- if innerMod == currentMod then "crate::" <> sanitizeIdent innerTyStr else "Purs_" <> innerMod <> "::" <> sanitizeIdent innerTyStr
              , innerCtorFqn <- innerMod <> "_" <> sanitizeIdent innerCtor
              , innerFieldTy <- case Map.lookup innerCtorFqn aritiesMap of
                  Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) innerIdx)
                  Nothing -> Any
              , innerFieldRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false innerFieldTy
              , innerFieldRepr == "crate::UnknownType" || innerFieldRepr == "purust_core::Value"
              , innerKind <- lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields innerMod innerTyStr innerCtor innerIdx
              , recBaseTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound recBase
              , operandType recBase == "crate::UnknownType"
              , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recBaseTy
              , Set.member propK rec.fieldSet
              , innerKind == EnumFieldDefault || innerKind == EnumFieldBoxedRecord rec.structName || innerKind == EnumFieldInlineRecord rec.structName
              , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName propK) ->
                  let innerMatchArgs = String.joinWith ", " (map (\i -> if i == innerIdx then "ref __rf" else "_") (Array.range 0 innerIdx)) <> (if innerIdx >= 0 then ", .." else "")
                      fIdent = recordFieldIdent renames propK
                      isDirectRecField = innerKind == EnumFieldBoxedRecord rec.structName || innerKind == EnumFieldInlineRecord rec.structName
                      wrapMatch arm = Just (emitBorrowedAdt innerBase innerMod innerTyStr innerEnum targetAlive (\innerRef ->
                        "{ match " <> innerRef <> " { " <> innerEnum <> "::" <> sanitizeIdent innerCtor <> "(" <> innerMatchArgs <> ") => " <> arm <> ", _ => unreachable!() } }"))
                  in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName propK of
                    Just FieldPerceus -> wrapMatch $
                      if isDirectRecField then onRef ("__rf." <> fIdent <> ".as_ref().unwrap().downcast_ref::<" <> enumName <> ">().unwrap()")
                      else "{ let __purust_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __purust_adt_ref: &" <> enumName <> " = if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rf) { __rr." <> fIdent <> ".as_ref().unwrap().downcast_ref::<" <> enumName <> ">().unwrap() } else { __purust_fb_cow = __rf.__purust_dyn_borrow_slow(" <> show propK <> "); __purust_fb_cow.unwrap_class::<" <> enumName <> ">() }; " <> onRef "__purust_adt_ref" <> " }"
                    Nothing -> wrapMatch $
                      if isDirectRecField then onRef ("__rf." <> fIdent <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">()")
                      else "{ let __purust_rf_cow: std::borrow::Cow<'_, crate::UnknownType> = if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rf) { std::borrow::Cow::Borrowed(__rr." <> fIdent <> ".as_ref().unwrap()) } else { __rf.__purust_dyn_borrow_slow(" <> show propK <> ") }; " <> onRef ("__purust_rf_cow.unwrap_class::<" <> enumName <> ">()") <> " }"
                    _ -> Nothing
            NeutralExpr (Accessor _ (GetProp _))
              | not reuseContext.devMode
              , Just proj <-
                  (case recordFieldProjection
                      (inferTypeExpr currentMod aritiesMap globalClassFields bound)
                      (codegenExprTypeWithValueEnums valueEnums currentMod false)
                      target of
                    Just p -> Just p
                    Nothing ->
                      let untypedAdtChain e = case stripCodegenWrappers e of
                            NeutralExpr (Accessor b (GetProp f)) -> map (\r -> r { fields = Array.snoc r.fields f }) (untypedAdtChain b)
                            NeutralExpr (Local _ _) -> do
                              nm <- localVarName e
                              let rTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
                              if codegenExprTypeWithValueEnums valueEnums currentMod false rTy == "crate::UnknownType"
                                 && not (Map.member nm reuseContext.unboxedVars)
                                 && not (Map.member nm reuseContext.unboxedRecStateVars)
                                 && not (Map.member nm reuseContext.directRecPtrVars)
                                 && not (Map.member nm reuseContext.borrowedTupleVars)
                                 && not (Map.member nm reuseContext.stackListParams)
                                 && not (Set.member nm reuseContext.borrowedAdtVars)
                                 && not (Set.member nm reuseContext.borrowedStrVars)
                                then Just { root: e, fields: [], resultType: targetTy }
                                else Nothing
                            _ -> Nothing
                      in untypedAdtChain target >>= \p -> if Array.null p.fields then Nothing else Just p)
              , not (Array.any (\field -> Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ]) proj.fields)
              , Just recNm <- localVarName proj.root
              , not (Map.member recNm reuseContext.unboxedVars)
              , not (Map.member recNm reuseContext.unboxedRecStateVars)
              , not (Map.member recNm reuseContext.directRecPtrVars) ->
                  let
                    emitDirectAdtChain :: String -> String -> Array String -> Maybe String
                    emitDirectAdtChain structExpr curSn fs = case Array.uncons fs of
                      Just { head: k, tail: rest } ->
                        let fExpr = structExpr <> "." <> recordFieldIdent renames k
                        in if Array.null rest then
                             if isJust (lookupRecordFieldKind reuseContext.typedRecordLayouts curSn k) then Nothing
                             else case lookupRecordRefFieldKind reuseContext.typedRecordLayouts curSn k of
                               Just FieldPerceus -> Just (fExpr <> ".as_ref().unwrap().downcast_ref::<" <> enumName <> ">().unwrap()")
                               Nothing -> Just (fExpr <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">()")
                               _ -> Nothing
                           else case lookupRecordFieldKind reuseContext.typedRecordLayouts curSn k of
                             Just (FieldRecord childSn _ _) -> emitDirectAdtChain fExpr childSn rest
                             Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts curSn k of
                               Just (FieldBoxedRecord childSn) -> emitDirectAdtChain (fExpr <> ".as_deref().unwrap()") childSn rest
                               _ -> Nothing
                             _ -> Nothing
                      Nothing -> Nothing
                    emitChainedAdtRef :: String -> ExprType -> Array String -> Int -> Maybe String
                    emitChainedAdtRef refE curTy fs depth = case Array.uncons fs of
                      Just { head: k, tail: rest } -> do
                        rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes curTy
                        guard (Set.member k rec.fieldSet)
                        let fIdent = recordFieldIdent renames k
                            sf = fieldBase renames k
                            rrVar = "__rr" <> show depth
                            slowRest = Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") rest
                        if Array.null rest then do
                          guard (isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k))
                          case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                            Just FieldPerceus ->
                              Just ("{ let __purust_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __purust_adt_ref: &" <> enumName <> " = { let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> rrVar <> "." <> fIdent <> ".as_ref().unwrap().downcast_ref::<" <> enumName <> ">().unwrap() } else { __purust_fb_cow = __rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow(); __purust_fb_cow.unwrap_class::<" <> enumName <> ">() } }; " <> onRef "__purust_adt_ref" <> " }")
                            Nothing ->
                              Just ("{ let __purust_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __purust_adt_ref: &" <> enumName <> " = { let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> rrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_class::<" <> enumName <> ">() } else { __purust_fb_cow = __rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow(); __purust_fb_cow.unwrap_class::<" <> enumName <> ">() } }; " <> onRef "__purust_adt_ref" <> " }")
                            _ -> Nothing
                        else case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                          Just (FieldRecord childSn _ _) -> do
                            directRef <- emitDirectAdtChain (rrVar <> "." <> fIdent) childSn rest
                            pure ("{ let __purust_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __purust_adt_ref: &" <> enumName <> " = { let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> directRef <> " } else { __purust_fb_cow = std::borrow::Cow::Owned((__rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow()" <> slowRest <> ").into_owned()); __purust_fb_cow.unwrap_class::<" <> enumName <> ">() } }; " <> onRef "__purust_adt_ref" <> " }")
                          Nothing -> case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                            Just (FieldBoxedRecord childSn) -> do
                              directRef <- emitDirectAdtChain (rrVar <> "." <> fIdent <> ".as_deref().unwrap()") childSn rest
                              pure ("{ let __purust_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __purust_adt_ref: &" <> enumName <> " = { let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> directRef <> " } else { __purust_fb_cow = std::borrow::Cow::Owned((__rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow()" <> slowRest <> ").into_owned()); __purust_fb_cow.unwrap_class::<" <> enumName <> ">() } }; " <> onRef "__purust_adt_ref" <> " }")
                            Nothing -> do
                              nextTy <- case unwrapType curTy of
                                Record (Row rowFs _) -> map (\(Tuple _ t) -> t) (Array.find (\(Tuple fk _) -> fk == k) rowFs)
                                _ -> Nothing
                              innerCode <- emitChainedAdtRef ("(" <> rrVar <> "." <> fIdent <> ".as_ref().unwrap())") nextTy rest (depth + 1)
                              pure ("({ let __rb" <> show depth <> " = " <> refE <> "; if let std::option::Option::Some(" <> rrVar <> ") = purust_core::" <> rec.structName <> "::borrow_from_value(__rb" <> show depth <> ") { " <> innerCode <> " } else { " <> onRef ("(__rb" <> show depth <> ".__purust_borrow_" <> sf <> "_slow()" <> slowRest <> ").unwrap_class::<" <> enumName <> ">()") <> " } })")
                            _ -> Nothing
                          _ -> Nothing
                      Nothing -> Nothing
                    rootTy = inferTypeExpr currentMod aritiesMap globalClassFields bound proj.root
                    rootRef = if Set.member recNm reuseContext.borrowedRefValVars then recNm else "(&" <> recNm <> ")"
                  in case emitChainedAdtRef rootRef rootTy proj.fields 0 of
                    Just directCode -> Just directCode
                    Nothing ->
                      let p = rootRef <> Array.foldMap (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") proj.fields
                      in Just (onRef ("(" <> p <> ").unwrap_class::<" <> enumName <> ">()"))
            _ -> Nothing
      in case arenaBorrowed, borrowedAdtLocal, downcastMaybeRef, stackHeadBorrowed, unboxedAdtAccess of
        Just arCode, _, _, _, _ -> arCode
        Nothing, Just v, _, _, _ -> onRef v
        Nothing, Nothing, Just dv, _, _ -> onRef dv
        Nothing, Nothing, Nothing, Just shCode, _ -> shCode
        Nothing, Nothing, Nothing, Nothing, Just uCode -> uCode
        Nothing, Nothing, Nothing, Nothing, Nothing -> if expectedIsBoxedAdt && targetIsAny then
           case innerTarget of
             NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ (ProperName _) (Ident innerCtor) _ innerIdx))
               | innerMod <- case innerMbMod of
                   Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                   Nothing -> currentMod
               , innerMod == "Data_Tuple" && sanitizeIdent innerCtor == "Tuple" && (innerIdx == 0 || innerIdx == 1)
               , Just tv <- localVarName innerBase >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars
               , not (innerIdx == 0 && tv.kIsStr) ->
                   onRef ("(" <> (if innerIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_class::<" <> enumName <> ">()")
             NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ (ProperName innerTyStr) (Ident innerCtor) _ innerIdx))
               | innerMod <- case innerMbMod of
                   Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                   Nothing -> currentMod
               , not (isValueEnum valueEnums innerMod innerTyStr)
               , innerEnum <- if innerMod == currentMod then "crate::" <> sanitizeIdent innerTyStr else "Purs_" <> innerMod <> "::" <> sanitizeIdent innerTyStr
               , innerCtorFqn <- innerMod <> "_" <> sanitizeIdent innerCtor
               , innerFieldTy <- case Map.lookup innerCtorFqn aritiesMap of
                   Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) innerIdx)
                   Nothing -> Any
               , innerFieldRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false innerFieldTy
               , innerFieldRepr == "crate::UnknownType" || innerFieldRepr == "purust_core::Value"
               , lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields innerMod innerTyStr innerCtor innerIdx == EnumFieldDefault ->
                   let innerMatchArgs = String.joinWith ", " (map (\i -> if i == innerIdx then "ref __bf" else "_") (Array.range 0 innerIdx)) <> (if innerIdx >= 0 then ", .." else "")
                   in emitBorrowedAdt innerBase innerMod innerTyStr innerEnum targetAlive (\innerRef ->
                        "{ match " <> innerRef <> " { " <> innerEnum <> "::" <> sanitizeIdent innerCtor <> "(" <> innerMatchArgs <> ") => " <> onRef ("(__bf).unwrap_class::<" <> enumName <> ">()") <> ", _ => unreachable!() } }")
             _ | Just recPropCode <- emitRecPropBorrowedAdt innerTarget ->
                   recPropCode
             _ ->
               let aliveForTarget = if isUnconvertedLocal operandType innerTarget && canBorrowLocalExpr reuseContext innerTarget
                     then Set.difference targetAlive (freeVariables innerTarget)
                     else targetAlive
                   targetRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForTarget false innerTarget
               in onRef ("(" <> targetRaw <> ").unwrap_class::<" <> enumName <> ">()")
         else if expectedIsBoxedAdt then
           case innerTarget of
             NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ (ProperName innerTyStr) (Ident innerCtor) _ innerIdx))
               | innerMod <- case innerMbMod of
                   Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                   Nothing -> currentMod
               , not (isValueEnum valueEnums innerMod innerTyStr)
               , innerEnum <- if innerMod == currentMod then "crate::" <> sanitizeIdent innerTyStr else "Purs_" <> innerMod <> "::" <> sanitizeIdent innerTyStr
               , innerCtorFqn <- innerMod <> "_" <> sanitizeIdent innerCtor
               , innerFieldTy <- case Map.lookup innerCtorFqn aritiesMap of
                   Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) innerIdx)
                   Nothing -> Any
               , innerFieldRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false innerFieldTy
               , innerFieldRepr == expectedRepr
               , lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields innerMod innerTyStr innerCtor innerIdx == EnumFieldDefault ->
                   let innerMatchArgs = String.joinWith ", " (map (\i -> if i == innerIdx then "ref __bf" else "_") (Array.range 0 innerIdx)) <> (if innerIdx >= 0 then ", .." else "")
                   in emitBorrowedAdt innerBase innerMod innerTyStr innerEnum targetAlive (\innerRef ->
                        "{ match " <> innerRef <> " { " <> innerEnum <> "::" <> sanitizeIdent innerCtor <> "(" <> innerMatchArgs <> ") => " <> onRef "(__bf).as_ref()" <> ", _ => unreachable!() } }")
             _ | Just recPropCode <- emitRecPropBorrowedAdt innerTarget ->
                   recPropCode
             _ ->
               let aliveForTarget = if isBorrowableLocal operandType innerTarget && canBorrowLocalExpr reuseContext innerTarget
                     then Set.difference targetAlive (freeVariables innerTarget)
                     else targetAlive
                   targetRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForTarget false innerTarget
                   targetStr = boxUnbox renames valueEnums globalClassFields currentMod expectedBaseTy targetTy targetRaw
               in onRef ("(" <> targetStr <> ").as_ref()")
         else if isValueEnum valueEnums modName actualClassName then
           if targetIsAny then
             let aliveForTarget = if isUnconvertedLocal operandType innerTarget && canBorrowLocalExpr reuseContext innerTarget
                   then Set.difference targetAlive (freeVariables innerTarget)
                   else targetAlive
                 targetRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForTarget false innerTarget
             in onRef ("(" <> targetRaw <> ").unwrap_class::<" <> enumName <> ">()")
           else
             let aliveForTarget = if isBorrowableLocal operandType innerTarget && canBorrowLocalExpr reuseContext innerTarget
                   then Set.difference targetAlive (freeVariables innerTarget)
                   else targetAlive
                 targetRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForTarget false innerTarget
                 targetStr = boxUnbox renames valueEnums globalClassFields currentMod expectedBaseTy targetTy targetRaw
             in onRef ("&(" <> targetStr <> ")")
         else
           let aliveForTarget = if isBorrowableLocal operandType innerTarget && canBorrowLocalExpr reuseContext innerTarget
                 then Set.difference targetAlive (freeVariables innerTarget)
                 else targetAlive
               targetRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForTarget false innerTarget
               targetStr = boxUnbox renames valueEnums globalClassFields currentMod expectedBaseTy targetTy targetRaw
           in onRef ("(" <> targetStr <> ").as_ref()")

    isLocalRootedCtorChain :: NeutralExpr -> Boolean
    isLocalRootedCtorChain e = case stripCodegenWrappers e of
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Accessor inner (GetCtorField _ _ _ _ _ _)) -> isLocalRootedCtorChain inner
      _ -> false

    borrowedCtorScalar :: Set.Set String -> ExprType -> NeutralExpr -> Maybe String
    borrowedCtorScalar opAlive expected value = case matchStackListHeadAccess currentMod reuseContext.stackListParams value, emitUnboxedVarAs renames valueEnums currentMod globalClassFields reuseContext.unboxedVars opAlive expected value of
      Just sh, _ ->
        if sh.isInt && unwrapType expected == Int then Just sh.sl.intValVar
        else if not sh.sl.spec.payloadIsValue then
          if unwrapType expected == unwrapType sh.sl.spec.payloadTy then
            if sh.sl.spec.payloadIsCopy then Just (sh.sl.valVar <> ".unwrap()")
            else if Set.member sh.sl.paramName opAlive then Just (sh.sl.valVar <> ".as_ref().unwrap().clone()")
            else Just (sh.sl.valVar <> ".take().unwrap()")
          else Nothing
        else
          let mbMethod = case unwrapType expected of
                Int -> Just "unwrap_int"
                Number -> Just "unwrap_number"
                Boolean -> Just "unwrap_bool"
                Char -> Just "unwrap_char"
                _ -> Nothing
          in
            let valRef = if maybe false _.hasIntPayload sh.sl.unboxedAdt then "(" <> sh.sl.valVar <> ".as_ref())" else "(" <> sh.sl.valVar <> ")"
            in case mbMethod of
              Just method -> Just (valRef <> "." <> method <> "()")
              Nothing -> case sharedAdtUnboxInner valueEnums currentMod globalClassFields expected of
                Just innerTy -> Just (valRef <> ".unwrap_class_shared::<" <> innerTy <> ">()")
                Nothing -> Nothing
      Nothing, Just uCode -> Just uCode
      Nothing, Nothing -> case stripCodegenWrappers value of
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident ctorNm) _ fieldIdx))
          | Just bNm <- localVarName base
          , Just uv <- Map.lookup bNm reuseContext.unboxedTupleElemVars
          , (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && currentMod == "Data_Tuple"))
          , sanitizeIdent tyNm == "Tuple" && sanitizeIdent ctorNm == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
              let slotKind = if fieldIdx == 0 then uv.fstKind else uv.sndKind
              in if slotKind /= WlString && unwrapType expected == worklistSlotExprType slotKind
                 then Just (if fieldIdx == 0 then uv.fstVar else uv.sndVar)
                 else Nothing
        NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident ctorName) _ fieldIdx))
          | Just varNm <- localVarName base
          , Just hf <- Map.lookup (varNm <> ":" <> sanitizeIdent ctorName <> ":" <> show fieldIdx) reuseContext.hoistedCtorFields
          , hf.fieldTy == unwrapType expected ->
              Just hf.varName
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
          | isLocalRootedCtorChain base ->
              let modName = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  ctorFqn = modName <> "_" <> sanitizeIdent ctorName
                  fieldTy = case Map.lookup ctorFqn aritiesMap of
                    Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                    Nothing -> Any
                  fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                  enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                  cName = sanitizeIdent ctorName
                  matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref f" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
                  mbMethod = case unwrapType expected of
                    Int -> Just "unwrap_int()"
                    Number -> Just "unwrap_number()"
                    Boolean -> Just "unwrap_bool()"
                    Char -> Just "unwrap_char()"
                    _ -> map (\innerTy -> "unwrap_class_shared::<" <> innerTy <> ">()") (sharedAdtUnboxInner valueEnums currentMod globalClassFields expected)
              in case localVarName base >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars of
                Just tv | modName == "Data_Tuple" && cName == "Tuple" && ((fieldIdx == 0 && not tv.kIsStr) || fieldIdx == 1) ->
                  map (\method -> "(" <> (if fieldIdx == 0 then tv.kVar else tv.vVar) <> ")." <> method) mbMethod
                _ ->
                  if not (isValueEnum valueEnums modName tyNameStr) && (fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value") && lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx == EnumFieldDefault then
                    map (\method -> emitBorrowedAdt base modName tyNameStr enumName (Set.union opAlive (freeVariables base)) (\refExpr ->
                      "{ match " <> refExpr <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => f." <> method <> ", _ => unreachable!() } }")) mbMethod
                  else Nothing
        _ -> Nothing

    scalarOperand opAlive expected value actual mkRaw = case borrowedRecordScalar expected value of
      Just code -> code
      Nothing -> case borrowedCtorScalar opAlive expected value of
        Just code -> code
        Nothing -> case borrowedLocalScalar opAlive expected value of
          Just code -> code
          Nothing -> boxUnbox renames valueEnums globalClassFields currentMod expected actual (mkRaw unit)
  in
    { borrowedRecordScalar
    , borrowedLocalScalar
    , emitBorrowedAdt
    , emitBorrowedAdtRaw
    , isLocalRootedCtorChain
    , borrowedCtorScalar
    , scalarOperand
    }
