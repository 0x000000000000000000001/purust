-- | Write-only string-keyed Map.insert batch accumulation across simple and nested array folds.
module Purust.CodeGen.Map.BatchStrInsert
  ( isBatchStrInsertExpr
  , isBatchStrInsertRecField
  , emitBatchStrInsertStmt
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Map.FoldAnalysis (inlineFoldStepFn)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractFoldStep2, freeVariables, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics

matchFoldArr :: String -> NeutralExpr -> Maybe { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
matchFoldArr currentMod e = case stripCodegenWrappers e of
  NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
    Just (FoldArray r) | not r.isRight -> Just r
    _ -> Nothing
  NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
    Just (FoldArray r) | not r.isRight -> Just r
    _ -> Nothing
  _ -> Nothing

matchFoldStep
  :: String
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> NeutralExpr
  -> Maybe { accParam :: String, elParam :: String, body :: NeutralExpr }
matchFoldStep currentMod stepFns fn =
  let mb = case inlineFoldStepFn currentMod stepFns fn of
        Just r -> Just r
        Nothing -> extractFoldStep2 fn
  in case mb of
    Just (Tuple [ p0, p1 ] body) ->
      let accP = sanitizeIdent p0
          elP = sanitizeIdent p1
      in if accP /= "_" && accP /= elP then Just { accParam: accP, elParam: elP, body } else Nothing
    _ -> Nothing

isBatchStrInsertExpr
  :: String
  -> Map.Map String KeyOrd
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> String
  -> NeutralExpr
  -> Maybe Boolean
isBatchStrInsertExpr currentMod localOrdKinds stepFns targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  fromCall fn args = case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
    Just (MapInsert { keyKind: Just OrdString, key, val, map: inner })
      | not (Set.member targetVar (freeVariables key))
      , not (Set.member targetVar (freeVariables val)) ->
          map (const true) (go inner)
    _ -> case arrayIntrinsicCall currentMod false fn args of
      Just (FoldArray r) | not r.isRight -> do
        guard (not (Set.member targetVar (freeVariables r.arr)))
        initMut <- go r.init
        st <- matchFoldStep currentMod stepFns r.fn
        guard (st.accParam == targetVar || not (Set.member targetVar (freeVariables st.body)))
        inMut <- isBatchStrInsertExpr currentMod localOrdKinds stepFns st.accParam st.body
        pure (initMut || inMut)
      _ -> Nothing
  go e = case stripCodegenWrappers e of
    NeutralExpr (Fail _) -> Just false
    NeutralExpr (Local _ _) | localVarName e == Just targetVar -> Just false
    NeutralExpr (App fn args) -> fromCall fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> fromCall fn args
    NeutralExpr (Branch pairs def) -> do
      guard (Array.all (\(Pair c _) -> not (Set.member targetVar (freeVariables c))) (NonEmptyArray.toArray pairs))
      dMut <- go def
      pMuts <- traverse (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray pairs)
      pure (dMut || Array.any identity pMuts)
    NeutralExpr (Let mbId lvl v b) ->
      let nm = identOf mbId lvl
      in if nm == targetVar || Set.member targetVar (freeVariables v) then Nothing else go b
    _ -> Nothing

isBatchStrInsertRecField
  :: String
  -> Map.Map String KeyOrd
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> String
  -> String
  -> String
  -> NeutralExpr
  -> Boolean
isBatchStrInsertRecField currentMod localOrdKinds stepFns accParam fieldKey targetVar root =
  case go root of
    Just sawMut -> sawMut
    Nothing -> false
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e = case matchFoldArr currentMod e of
    Just r | localVarName r.init == Just accParam -> do
      guard (not (Set.member targetVar (freeVariables r.arr)))
      case extractFoldStep2 r.fn of
        Just (Tuple _ inBody) -> go inBody
        Nothing -> Nothing
    _ -> case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> Just false
      NeutralExpr (Local _ _) | localVarName e == Just accParam -> Just false
      NeutralExpr (Lit (LitRecord outProps)) -> do
        guard (Array.all (\(Prop k v) -> k == fieldKey || not (Set.member targetVar (freeVariables v))) outProps)
        case Array.find (\(Prop k _) -> k == fieldKey) outProps of
          Just (Prop _ fv) -> isBatchStrInsertExpr currentMod localOrdKinds stepFns targetVar fv
          Nothing -> Just false
      NeutralExpr (Branch pairs def) -> do
        guard (Array.all (\(Pair c _) -> not (Set.member targetVar (freeVariables c))) (NonEmptyArray.toArray pairs))
        dMut <- go def
        pMuts <- traverse (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray pairs)
        pure (dMut || Array.any identity pMuts)
      NeutralExpr (Let mbId lvl v b) ->
        let nm = identOf mbId lvl
        in if nm == targetVar || Set.member targetVar (freeVariables v) then Nothing else go b
      _ -> Nothing

onlyAdtBorrowUses :: String -> ReuseContext -> String -> NeutralExpr -> Boolean
onlyAdtBorrowUses currentMod ctx targetVar = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op1 (OpIsTag _) a)) | localVarName a == Just targetVar -> true
    NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) | localVarName base == Just targetVar -> true
    NeutralExpr (App f as)
      | Just fNm <- directCallName currentMod f
      , Just ab <- Map.lookup fNm ctx.adtBorrowFns
      , not ab.rcBorrow ->
          Array.all (\(Tuple idx a) -> if idx == ab.paramIdx && localVarName a == Just targetVar then true else go a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
    NeutralExpr (Local mbId lvl) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in nm /= targetVar
    _ -> Array.all go (exprChildren e)

onlyRecordPropUses :: String -> NeutralExpr -> Boolean
onlyRecordPropUses targetVar = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (Accessor base (GetProp _)) | localVarName base == Just targetVar -> true
    NeutralExpr (Local mbId lvl) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in nm /= targetVar
    _ -> Array.all go (exprChildren e)

emitBatchStrInsertStmt
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> String
  -> String
  -> NeutralExpr
  -> String
emitBatchStrInsertStmt emitExpr renames valueEnums currentMod allZeroArity initCtx aritiesMap globalClassFields = go initCtx
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  emitBoxedVal curCtx curBound curAlive e =
    let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound curAlive false e
        ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound e
    in boxUnbox renames valueEnums globalClassFields currentMod Any ty raw
  emitKeyVal curCtx curBound curAlive key = case localVarName key of
    Just nm | Set.member nm curCtx.borrowedStrVars ->
      "purust_core::Value::String((" <> nm <> ").to_owned())"
    _ -> emitBoxedVal curCtx curBound curAlive key
  emitCall curCtx curBound curAlive targetVar vecVar tag fn args =
    case MapIntrinsics.matchMapIntrinsicCall currentMod curCtx.localOrdKinds true true fn args of
      Just (MapInsert { keyKind: Just OrdString, key, val, map: inner }) ->
        let innerAlive = Set.unions [ curAlive, freeVariables key, freeVariables val ]
            preStmt = go curCtx curBound innerAlive targetVar vecVar (tag <> "m") inner
            kCode = emitKeyVal curCtx curBound (Set.union curAlive (freeVariables val)) key
            vCode = emitBoxedVal curCtx curBound curAlive val
        in preStmt <> vecVar <> ".push((" <> kCode <> ", " <> vCode <> ")); "
      _ -> case arrayIntrinsicCall currentMod false fn args of
        Just (FoldArray r) | not r.isRight, Just st <- matchFoldStep currentMod curCtx.localFoldStepFns r.fn ->
          let arrFvs = freeVariables r.arr
              fnFvs = Set.delete st.accParam (Set.delete st.elParam (freeVariables st.body))
              preStmt = go curCtx curBound (Set.unions [ curAlive, arrFvs, fnFvs ]) targetVar vecVar (tag <> "i") r.init
              arrCode = emitBoxedVal curCtx curBound (Set.union curAlive fnFvs) r.arr
              fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound r.fn)
              inElTy0 = fromMaybe Any (Array.index fnArgTys 1)
              inElTy = if unwrapType inElTy0 == Any then case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound r.arr) of
                Array inner -> inner
                _ -> Any
              else inElTy0
              inElRepr = codegenExprTypeWithValueEnums valueEnums currentMod false inElTy
              inBound = if st.elParam /= "_" then Map.insert st.elParam inElTy curBound else curBound
              inAlive = Set.delete st.accParam (Set.delete st.elParam (Set.union curAlive fnFvs))
              shCtx = shadowReuseVars [ st.accParam, st.elParam ] curCtx
              borrowStr = st.elParam /= "_" && unwrapType inElTy == String
                && strVarIsBorrowSafe currentMod aritiesMap curCtx.strBorrowFns Nothing st.elParam st.body
              borrowAdt =
                if borrowStr || st.elParam == "_" || String.indexOf (Pattern "std::rc::Rc<") inElRepr /= Just 0
                   || not (onlyAdtBorrowUses currentMod curCtx st.elParam st.body)
                then Nothing
                else
                  let inner0 = SCU.drop 12 inElRepr
                  in if SCU.takeRight 1 inner0 == ">" then Just (SCU.dropRight 1 inner0) else Nothing
              borrowRec = not borrowStr && not (isJust borrowAdt) && st.elParam /= "_"
                && inElRepr == "crate::UnknownType" && onlyRecordPropUses st.elParam st.body
              inCtx = shCtx
                { borrowedStrVars = if borrowStr then Set.insert st.elParam shCtx.borrowedStrVars else shCtx.borrowedStrVars
                , borrowedAdtVars = if isJust borrowAdt then Set.insert st.elParam shCtx.borrowedAdtVars else shCtx.borrowedAdtVars
                , borrowedRefValVars = if borrowRec then Set.insert st.elParam shCtx.borrowedRefValVars else shCtx.borrowedRefValVars
                }
              inBodyCode = go inCtx inBound inAlive st.accParam vecVar (tag <> "f") st.body
              arrVar = "__bsi_arr_" <> tag
              loopCode = case borrowAdt of
                Just adtTy ->
                  "if let std::option::Option::Some(__bsi_sl) = " <> arrVar <> ".boxed_array_slice_now() { for __bsi_el in __bsi_sl.iter() { let " <> st.elParam <> ": &" <> adtTy <> " = (__bsi_el).unwrap_class::<" <> adtTy <> ">(); " <> inBodyCode <> " } } else { for __bsi_el in " <> arrVar <> ".array_iter() { let __bsi_own = (__bsi_el).unwrap_class_shared::<" <> adtTy <> ">(); let " <> st.elParam <> ": &" <> adtTy <> " = __bsi_own.as_ref(); " <> inBodyCode <> " } } "
                Nothing -> if borrowStr then
                  "if let std::option::Option::Some(__bsi_sl) = " <> arrVar <> ".boxed_array_slice_now() { for __bsi_el in __bsi_sl.iter() { let mut " <> st.elParam <> ": &str = (__bsi_el).unwrap_string_ref(); " <> inBodyCode <> " } } else { for __bsi_el in " <> arrVar <> ".array_iter() { let __bsi_own = (__bsi_el).into_string(); let mut " <> st.elParam <> ": &str = __bsi_own.as_str(); " <> inBodyCode <> " } } "
                else if borrowRec then
                  "if let std::option::Option::Some(__bsi_sl) = " <> arrVar <> ".boxed_array_slice_now() { for __bsi_el in __bsi_sl.iter() { let " <> st.elParam <> " = __bsi_el; " <> inBodyCode <> " } } else { for __bsi_el in " <> arrVar <> ".array_iter() { let __bsi_own = __bsi_el; let " <> st.elParam <> " = &__bsi_own; " <> inBodyCode <> " } } "
                else
                  let bindEl = if st.elParam == "_" then "" else "let mut " <> st.elParam <> ": " <> inElRepr <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod inElTy Any "__bsi_el" <> "; "
                  in "for __bsi_el in " <> arrVar <> ".array_iter() { " <> bindEl <> inBodyCode <> " } "
          in "{ " <> preStmt <> "let " <> arrVar <> " = " <> arrCode <> "; " <> loopCode <> "} "
        _ -> ""
  go curCtx curBound curAlive targetVar vecVar tag e = case stripCodegenWrappers e of
    NeutralExpr (Fail _) -> "unreachable!();"
    NeutralExpr (Local _ _) | localVarName e == Just targetVar -> ""
    NeutralExpr (App fn args) -> emitCall curCtx curBound curAlive targetVar vecVar tag fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> emitCall curCtx curBound curAlive targetVar vecVar tag fn args
    NeutralExpr (Branch pairs def) ->
      let pArr = NonEmptyArray.toArray pairs
          emitB idx = case Array.index pArr idx of
            Nothing -> go curCtx curBound curAlive targetVar vecVar (tag <> "d") def
            Just (Pair cond arm) ->
              let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) pArr)))
                  cRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound (Set.union curAlive restFvs) false cond
                  cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields curBound cond) cRaw
              in "if " <> cCode <> " { " <> go curCtx curBound curAlive targetVar vecVar (tag <> "b" <> show idx) arm <> " } else { " <> emitB (idx + 1) <> " }"
      in emitB 0
    NeutralExpr (Let mbId lvl lVal lBody) ->
      let lName = identOf mbId lvl
          vAlive = Set.union curAlive (freeVariables lBody)
      in if lName == "_" then
           let vRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive false lVal
           in "{ let _ = " <> vRaw <> "; " <> go curCtx curBound curAlive targetVar vecVar (tag <> "l") lBody <> " }"
         else case localVarName lVal of
           Just srcNm | Set.member srcNm curCtx.borrowedAdtVars ->
             let nextBound = Map.insert lName (fromMaybe Any (Map.lookup srcNm curBound)) curBound
                 shCtx = shadowReuseVars [ lName ] curCtx
                 nextCtx = shCtx { borrowedAdtVars = Set.insert lName shCtx.borrowedAdtVars }
             in "{ let " <> lName <> " = " <> srcNm <> "; " <> go nextCtx nextBound curAlive targetVar vecVar (tag <> "l") lBody <> " }"
           Just srcNm | Set.member srcNm curCtx.borrowedStrVars ->
             let nextBound = Map.insert lName String curBound
                 shCtx = shadowReuseVars [ lName ] curCtx
                 nextCtx = shCtx { borrowedStrVars = Set.insert lName shCtx.borrowedStrVars }
             in "{ let mut " <> lName <> ": &str = " <> srcNm <> "; " <> go nextCtx nextBound curAlive targetVar vecVar (tag <> "l") lBody <> " }"
           Just srcNm | Set.member srcNm curCtx.borrowedRefValVars ->
             let nextBound = Map.insert lName (fromMaybe Any (Map.lookup srcNm curBound)) curBound
                 shCtx = shadowReuseVars [ lName ] curCtx
                 nextCtx = shCtx { borrowedRefValVars = Set.insert lName shCtx.borrowedRefValVars }
             in "{ let " <> lName <> " = " <> srcNm <> "; " <> go nextCtx nextBound curAlive targetVar vecVar (tag <> "l") lBody <> " }"
           _ ->
             let vRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive false lVal
                 vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                 nextBound = Map.insert lName vTy curBound
                 nextCtx = shadowReuseVars [ lName ] curCtx
             in "{ let mut " <> lName <> " = " <> vRaw <> "; " <> go nextCtx nextBound curAlive targetVar vecVar (tag <> "l") lBody <> " }"
    _ -> ""
