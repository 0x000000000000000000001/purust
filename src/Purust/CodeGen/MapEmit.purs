-- | Map/Set intrinsic emission, flat/linear/string-map chains, tuple-map batch pipelines, and scalarized fold records.
module Purust.CodeGen.MapEmit
  ( emitMapIntrinsicCall
  , emitMapIntrinsicCallMode
  , emitLinearStringMapStrKey
  , emitLinearStringMapChain
  , tryEmitFusedLetLeaf
  , emitLinearStringMapStandaloneLeaf
  , emitScalarizedFoldRecordLet
  , emitTupleMapBatchPipeline
  , emitFlatMapProducer
  , emitLinearMapUpdate
  , emitTupleMapBatchBorrowedInt
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..), MapStream(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Either (Either(..))
import Purust.CodeGen.Types (FlatMapKind(..), LinearLoopMapKind(..), LinearLoopMapInfo, UnboxedRetKind(..), ReuseContext, LoopContext, ArrayIntrinsic(..), FusedOptCall(..), LinearStrMapOp(..), TupleMapBatchStep(..), TupleMapBatchPipeline, FlatMapSource(..), LinearMapUpdate(..), EmitExprFn)
import Purust.CodeGen.TypeRepr (closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, exprChildren, boundNames, stripCodegenWrappers, directCallName, isEffectNode, extractDirectAbsParams, arrayIntrinsicCall, localVarName, extractFoldStep2, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent, strVarIsBorrowSafe)
import Purust.CodeGen.IrCore (keyOrdValueCmpBody, keyOrdTupleRefCmpBody, emitStackTupleKeyPart, inferTypeExpr, eqPureKeyExpr, shadowReuseVars)
import Purust.CodeGen.IrAnalysis (argLoopContext, extractFusedPeekBranch, extractFusedPeekLet, matchFusedOptCall, extractTupleCtorArgs)
import Purust.CodeGen.MapAnalysis (extractMapAlterOpt, inlineFoldStepFn, unrollLinearStringMapChain, isLinearStringMapRecField, matchLinearLoopMapUpdate)
import Purust.CodeGen.ListEmit (emitTwoListQueueUpdate)

emitMapIntrinsicCall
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
emitMapIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  emitMapIntrinsicCallMode emitExpr Nothing renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr

emitMapIntrinsicCallMode
  :: EmitExprFn -> Maybe FlatMapKind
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
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitMapIntrinsicCallMode emitExpr flatMode renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
    mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
    mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
    maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    ordTy = ADT "Ord" [ "Data", "Ord", "Ord" ] []
    tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    orderingTy = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
    combineTy = Func [ Any, Any ] Any
    alterFnTy = Func [ maybeTy ] maybeTy
    predTy = Func [ Any, Any ] Boolean
    cmpFnTy = Func [ Any, Any ] orderingTy
    mapRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy
    emitBoxed expectedTy argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
          useTyped = isScalarExpected && unwrapType actualTy == Any
          effExpr = if useTyped then NeutralExpr (Typed expectedTy expr) else expr
          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
          effActualTy = if useTyped then expectedTy else actualTy
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
    emitBorrowedMapTag tag argAlive expr = case stripCodegenWrappers expr of
      NeutralExpr (Local (Just (Ident n)) _) ->
        let nSan = sanitizeIdent n
            localTy = fromMaybe Any (Map.lookup nSan bound)
            localRepr = codegenExprTypeWithValueEnums valueEnums currentMod false localTy
        in if localRepr == mapRustRepr then
             Tuple "" (nSan <> ".as_ref()")
           else if localRepr == "crate::UnknownType" then
             Tuple "" (nSan <> ".unwrap_class::<" <> mapPrefix <> "Map>()")
           else
             Tuple ("let " <> tag <> " = " <> emitBoxed mapTy argAlive expr <> "; ") (tag <> ".as_ref()")
      NeutralExpr (Accessor recBase (GetProp k))
        | Just bNm <- localVarName recBase
        , Just bTy <- Map.lookup bNm bound
        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
        , Just rec <- closedRecordStruct renames reuseContext.knownRecordShapes bTy
        , Set.member k rec.fieldSet ->
            let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
            in Tuple ("let " <> tag <> "_cow: std::borrow::Cow<'_, crate::UnknownType> = match " <> refE <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()), __rb => std::borrow::Cow::Owned(__rb.get_" <> fieldBase renames k <> "()) }; ") (tag <> "_cow.unwrap_class::<" <> mapPrefix <> "Map>()")
      _ -> Tuple ("let " <> tag <> " = " <> emitBoxed mapTy argAlive expr <> "; ") (tag <> ".as_ref()")
    emitBorrowedMap argAlive expr = emitBorrowedMapTag "__mk_m" argAlive expr
    emitBorrowedStr argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      in case stripCodegenWrappers expr of
        NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
        NeutralExpr (Local (Just (Ident n)) _) ->
          let nSan = sanitizeIdent n
              localTy = fromMaybe Any (Map.lookup nSan bound)
          in if Set.member nSan reuseContext.borrowedStrVars then Tuple "" nSan
             else if unwrapType localTy == String then Tuple "" (nSan <> ".as_str()")
             else if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == "crate::UnknownType" then Tuple "" (nSan <> ".unwrap_string_ref()")
             else Tuple ("let __mk_ks = " <> emitBoxed String argAlive expr <> "; ") "__mk_ks.as_str()"
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName _) (Ident ctorName) _ fieldIdx))
          | Just bNm <- localVarName base
          , Just tv <- Map.lookup bNm reuseContext.borrowedTupleVars
          , modName <- case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
          , modName == "Data_Tuple" && sanitizeIdent ctorName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
              Tuple "" ("(" <> (if fieldIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_string_ref()")
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
          | Just bNm <- localVarName base
          , not (Map.member bNm reuseContext.unboxedVars)
          , Just bTy <- Map.lookup bNm bound ->
              let modName = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                  cName = sanitizeIdent ctorName
                  ctorFqn = modName <> "_" <> cName
                  fieldTy = case Map.lookup ctorFqn aritiesMap of
                    Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                    Nothing -> Any
                  fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                  bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
                  isRc = bRepr == ("std::rc::Rc<" <> enumName <> ">")
                  isBorrowed = Set.member bNm reuseContext.borrowedAdtVars
                  isBorrowedRc = Set.member bNm reuseContext.borrowedRcAdtVars
                  fExpr = if fieldRepr == "String" then "__f.as_str()"
                          else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "__f.unwrap_string_ref()"
                          else ""
              in if fExpr /= "" && (isRc || isBorrowed || isBorrowedRc) then
                   let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                       baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
                   in Tuple "" ("{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExpr <> ", _ => unreachable!() } }")
                 else if unwrapType actualTy == String then
                   Tuple ("let __mk_ks = " <> emitBoxed String argAlive expr <> "; ") "__mk_ks.as_str()"
                 else
                   Tuple ("let __mk_ks = " <> emitBoxed Any argAlive expr <> "; ") "__mk_ks.unwrap_string_ref()"
        _ ->
          if unwrapType actualTy == String then
            Tuple ("let __mk_ks = " <> emitBoxed String argAlive expr <> "; ") "__mk_ks.as_str()"
          else
            Tuple ("let __mk_ks = " <> emitBoxed Any argAlive expr <> "; ") "__mk_ks.unwrap_string_ref()"
    valueCmpFor :: KeyOrd -> String
    valueCmpFor OrdInt = "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int())"
    valueCmpFor OrdString = "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref())"
    valueCmpFor OrdNumber = "|__a: &crate::UnknownType, __b: &crate::UnknownType| { let __x = __a.unwrap_number(); let __y = __b.unwrap_number(); if __x < __y { std::cmp::Ordering::Less } else if __x == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }"
    valueCmpFor OrdTupleIntStr = "|__a: &crate::UnknownType, __b: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __a0, ref __a1) = *__a.unwrap_class::<" <> tupleRust <> ">(); let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__b.unwrap_class::<" <> tupleRust <> ">(); __a0.unwrap_int().cmp(&__b0.unwrap_int()).then_with(|| __a1.unwrap_string_ref().cmp(__b1.unwrap_string_ref())) }"
    valueCmpFor (OrdTuple ka kb) = "|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> keyOrdValueCmpBody tupleRust 0 (OrdTuple ka kb) "__a" "__b"
    emitOrdValueCmp :: Maybe KeyOrd -> NeutralExpr -> Set.Set String -> { bind :: String, ref :: String, keepExisting :: String }
    emitOrdValueCmp mbKind ordExpr restAlive = case mbKind of
      Just kind -> { bind: "let __mk_cmp = " <> valueCmpFor kind <> "; ", ref: "&__mk_cmp", keepExisting: "true" }
      Nothing ->
        let ordCode = emitBoxed ordTy restAlive ordExpr
        in { bind: "let __mk_ord = " <> ordCode <> "; let __mk_cmp = " <> mapPrefix <> "__purust_map_ord_cmp(&__mk_ord); ", ref: "&__mk_cmp", keepExisting: "false" }
    emitFnValueCmp :: Maybe KeyOrd -> NeutralExpr -> Set.Set String -> { bind :: String, ref :: String, keepExisting :: String }
    emitFnValueCmp mbKind cmpExpr restAlive = case mbKind of
      Just kind -> { bind: "let __mk_cmp = " <> valueCmpFor kind <> "; ", ref: "&__mk_cmp", keepExisting: "true" }
      Nothing ->
        let cmpCode = emitBoxed cmpFnTy restAlive cmpExpr
        in { bind: "let __mk_cmp = " <> mapPrefix <> "__purust_map_fn_cmp(" <> cmpCode <> "); ", ref: "&__mk_cmp", keepExisting: "false" }
    emitBorrowedKeyAndCmp :: Maybe KeyOrd -> NeutralExpr -> NeutralExpr -> Set.Set String -> { bind :: String, cmpExpr :: String, keyRef :: String }
    emitBorrowedKeyAndCmp mbKind ordExpr keyExpr afterKeyAlive = case mbKind of
      Just OrdInt ->
        let kCode = emitBoxed Int afterKeyAlive keyExpr
        in { bind: "let __mk_k: i64 = " <> kCode <> "; ", cmpExpr: "|__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int())", keyRef: "&__mk_k" }
      Just OrdString ->
        let Tuple kBind kRef = emitBorrowedStr afterKeyAlive keyExpr
        in { bind: kBind, cmpExpr: "|__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref())", keyRef: kRef }
      Just OrdNumber ->
        let kCode = emitBoxed Number afterKeyAlive keyExpr
        in { bind: "let __mk_k: f64 = " <> kCode <> "; ", cmpExpr: "|__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }", keyRef: "&__mk_k" }
      Just OrdTupleIntStr ->
        let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __a0, ref __a1) = *__k; let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __a0.unwrap_int().cmp(&__b0.unwrap_int()).then_with(|| __a1.unwrap_string_ref().cmp(__b1.unwrap_string_ref())) }"
        in case localVarName keyExpr of
          Just nm | Set.member nm reuseContext.borrowedAdtVars ->
            { bind: "", cmpExpr: cmpS, keyRef: nm }
          _ ->
            let kCode = emitBoxed tupleTy afterKeyAlive keyExpr
            in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()" }
      Just (OrdTuple ka kb) ->
        case extractTupleCtorArgs currentMod keyExpr of
          Just (Tuple e0 e1) ->
            let part0 = emitStackTupleKeyPart tupleRust emitBoxed ka "__mk_k0" "__k.0" "__b0" (Set.union afterKeyAlive (freeVariables e1)) e0
                part1 = emitStackTupleKeyPart tupleRust emitBoxed kb "__mk_k1" "__k.1" "__b1" afterKeyAlive e1
                cmpS = "|__k: &(" <> part0.tyStr <> ", " <> part1.tyStr <> "), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); (" <> part0.cmpExpr <> ").then_with(|| " <> part1.cmpExpr <> ") }"
            in { bind: part0.bind <> part1.bind <> "let __mk_kt = (__mk_k0, __mk_k1); ", cmpExpr: cmpS, keyRef: "&__mk_kt" }
          Nothing ->
            case ka, kb, localVarName keyExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
              OrdInt, OrdInt, Just (Tuple nm (UnboxedTuple Int Int)) ->
                let cmpS = "|__k: &(i64, i64), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __k.0.cmp(&__b0.unwrap_int()).then_with(|| __k.1.cmp(&__b1.unwrap_int())) }"
                in { bind: "", cmpExpr: cmpS, keyRef: "&" <> nm }
              _, _, _ ->
                let cmpS = "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| " <> keyOrdTupleRefCmpBody tupleRust ka kb "__k" "__mk"
                in case localVarName keyExpr of
                  Just nm | Set.member nm reuseContext.borrowedAdtVars ->
                    { bind: "", cmpExpr: cmpS, keyRef: nm }
                  _ ->
                    let kCode = emitBoxed tupleTy afterKeyAlive keyExpr
                    in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: cmpS, keyRef: "__mk_kt.as_ref()" }
      Nothing ->
        let ordCode = emitBoxed ordTy (Set.union afterKeyAlive (freeVariables keyExpr)) ordExpr
            kCode = emitBoxed Any afterKeyAlive keyExpr
        in { bind: "let __mk_ord = " <> ordCode <> "; let __mk_cmp = " <> mapPrefix <> "__purust_map_ord_cmp(&__mk_ord); let __mk_k = " <> kCode <> "; ", cmpExpr: "__mk_cmp", keyRef: "&__mk_k" }
    emitStackTupleInsertKey :: KeyOrd -> KeyOrd -> Set.Set String -> NeutralExpr -> Maybe { bind :: String, cmpExpr :: String, keyRef :: String, mkKeyExpr :: String }
    emitStackTupleInsertKey ka kb afterKeyAlive keyExpr =
      let boxPart kind fieldExpr = case kind of
            OrdInt -> "crate::mk_int(" <> fieldExpr <> ")"
            OrdNumber -> "purust_core::Value::Number(" <> fieldExpr <> ")"
            OrdString -> "purust_core::Value::String(" <> fieldExpr <> ".clone())"
            _ -> fieldExpr <> ".clone()"
      in case extractTupleCtorArgs currentMod keyExpr of
        Just (Tuple e0 e1) ->
          let part0 = emitStackTupleKeyPart tupleRust emitBoxed ka "__mk_k0" "__k.0" "__b0" (Set.union afterKeyAlive (freeVariables e1)) e0
              part1 = emitStackTupleKeyPart tupleRust emitBoxed kb "__mk_k1" "__k.1" "__b1" afterKeyAlive e1
              cmpS = "|__k: &(" <> part0.tyStr <> ", " <> part1.tyStr <> "), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); (" <> part0.cmpExpr <> ").then_with(|| " <> part1.cmpExpr <> ") }"
              mkKey = "&|| purust_core::Value::ClassShared(std::rc::Rc::new(" <> tupleRust <> "::Tuple(" <> boxPart ka "__mk_kt.0" <> ", " <> boxPart kb "__mk_kt.1" <> ")))"
          in Just { bind: part0.bind <> part1.bind <> "let __mk_kt = (__mk_k0, __mk_k1); ", cmpExpr: cmpS, keyRef: "&__mk_kt", mkKeyExpr: mkKey }
        Nothing -> case ka, kb, localVarName keyExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedVars) of
          OrdInt, OrdInt, Just (Tuple nm (UnboxedTuple Int Int)) ->
            let cmpS = "|__k: &(i64, i64), __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __k.0.cmp(&__b0.unwrap_int()).then_with(|| __k.1.cmp(&__b1.unwrap_int())) }"
                mkKey = "&|| purust_core::Value::ClassShared(std::rc::Rc::new(" <> tupleRust <> "::Tuple(crate::mk_int(__mk_kt.0), crate::mk_int(__mk_kt.1))))"
            in Just { bind: "let __mk_kt: (i64, i64) = " <> nm <> "; ", cmpExpr: cmpS, keyRef: "&__mk_kt", mkKeyExpr: mkKey }
          _, _, _ -> Nothing
    retMap code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy mapTy code)
    retMaybe code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy maybeTy code)
    retBool code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean code)
    emitCombine combineExpr restAlive = case directCallName currentMod combineExpr of
      Just "Data_Semiring_intAdd" ->
        { bind: "", ref: "&|__a: crate::UnknownType, __b: crate::UnknownType| crate::mk_int(((__a.unwrap_int() as i32).wrapping_add(__b.unwrap_int() as i32)) as i64)" }
      _ -> case extractDirectAbsParams 2 combineExpr of
        Just (Tuple [ p0, p1 ] cBody) ->
          let cArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound combineExpr)
              p0Ty = fromMaybe Any (Array.index cArgTys 0)
              p1Ty = fromMaybe Any (Array.index cArgTys 1)
              b0 = if p0 /= "_" then Map.insert p0 p0Ty bound else bound
              cBound = if p1 /= "_" then Map.insert p1 p1Ty b0 else b0
              outerFree = Set.delete p1 (Set.delete p0 (freeVariables cBody))
              cAlive = Set.delete p1 (Set.delete p0 (Set.union restAlive outerFree))
              bind0 = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p0Ty Any "__a" <> "; " else "drop(__a); "
              bind1 = if p1 /= "_" then "let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p1Ty Any "__b" <> "; " else "drop(__b); "
              bodyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields cBound cAlive false cBody
              bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields cBound cBody
              bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Any bodyTy bodyRaw
          in { bind: "", ref: "&|__a: crate::UnknownType, __b: crate::UnknownType| -> crate::UnknownType { " <> bind0 <> bind1 <> bodyCode <> " }" }
        _ ->
          let fCode = emitBoxed combineTy restAlive combineExpr
          in { bind: "let __mk_f = " <> fCode <> "; ", ref: "&|__a, __b| __mk_f(__a, __b)" }
    onlyStrBorrowUses targetVar = go
      where
      go e = case stripCodegenWrappers e of
        NeutralExpr (App f as)
          | directCallName currentMod f == Just "Data_String_CodeUnits_length"
          , [ a0 ] <- NonEmptyArray.toArray as
          , localVarName a0 == Just targetVar -> true
        NeutralExpr (PrimOp (Op2 (OpStringOrd _) a b)) ->
          (localVarName a == Just targetVar || go a) && (localVarName b == Just targetVar || go b)
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in nm /= targetVar
        _ -> Array.all go (exprChildren e)
    unboxValRef ty refExpr = case unwrapType ty of
      Int -> "(" <> refExpr <> ").unwrap_int()"
      Number -> "(" <> refExpr <> ").unwrap_number()"
      Boolean -> "(" <> refExpr <> ").unwrap_bool()"
      Char -> "(" <> refExpr <> ").unwrap_char()"
      _ -> boxUnbox renames valueEnums globalClassFields currentMod ty Any ("(" <> refExpr <> ").clone()")
    emitPredClosure predExpr predAlive = case extractDirectAbsParams 2 predExpr of
      Just (Tuple [ kP, vP ] pBody) ->
        let pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound predExpr)
            kTy = fromMaybe Any (Array.index pArgTys 0)
            vTy = fromMaybe Any (Array.index pArgTys 1)
            borrowKey = kP /= "_" && unwrapType kTy == String && onlyStrBorrowUses kP pBody
            kBoundTy = if borrowKey then Any else kTy
            b0 = if kP /= "_" then Map.insert kP kBoundTy bound else bound
            pBound = if vP /= "_" then Map.insert vP vTy b0 else b0
            outerFree = Set.delete vP (Set.delete kP (freeVariables pBody))
            pAlive = Set.delete vP (Set.delete kP (Set.union predAlive outerFree))
            bindK = if kP == "_" then ""
                    else if borrowKey then "let " <> kP <> " = __k; "
                    else "let mut " <> kP <> " = " <> unboxValRef kTy "__k" <> "; "
            bindV = if vP == "_" then "" else "let mut " <> vP <> " = " <> unboxValRef vTy "__v" <> "; "
            bodyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields pBound pAlive false pBody
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
            bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy bodyRaw
        in { bind: "", fn: "|__k: &crate::UnknownType, __v: &crate::UnknownType| -> bool { " <> bindK <> bindV <> bodyCode <> " }" }
      _ ->
        let pCode = emitBoxed predTy predAlive predExpr
        in { bind: "let __mk_p = " <> pCode <> "; ", fn: "|__k: &crate::UnknownType, __v: &crate::UnknownType| __mk_p(__k.clone(), __v.clone())" }
    streamFreeVars :: MapStream -> Set.Set String
    streamFreeVars = case _ of
      StreamLeaf e -> freeVariables e
      StreamFromArray r -> Set.union (freeVariables r.ord) (freeVariables r.arr)
      StreamFromArrayWith r -> Set.unions [ freeVariables r.ord, freeVariables r.combine, freeVariables r.arr ]
      StreamSetFromArray r -> Set.union (freeVariables r.ord) (freeVariables r.arr)
      StreamUnion r -> Set.unions [ freeVariables r.ord, streamFreeVars r.left, streamFreeVars r.right ]
      StreamUnionWith r -> Set.unions [ freeVariables r.ord, freeVariables r.combine, streamFreeVars r.left, streamFreeVars r.right ]
      StreamUnsafeUnionWith r -> Set.unions [ freeVariables r.cmpFn, freeVariables r.combine, streamFreeVars r.left, streamFreeVars r.right ]
      StreamIntersection r -> Set.unions [ freeVariables r.ord, streamFreeVars r.left, streamFreeVars r.right ]
      StreamIntersectionWith r -> Set.unions [ freeVariables r.ord, freeVariables r.combine, streamFreeVars r.left, streamFreeVars r.right ]
      StreamUnsafeIntersectionWith r -> Set.unions [ freeVariables r.cmpFn, freeVariables r.combine, streamFreeVars r.left, streamFreeVars r.right ]
      StreamDifference r -> Set.unions [ freeVariables r.ord, streamFreeVars r.left, streamFreeVars r.right ]
      StreamUnsafeDifference r -> Set.unions [ freeVariables r.cmpFn, streamFreeVars r.left, streamFreeVars r.right ]
      StreamFilterWithKey r -> Set.union (freeVariables r.pred) (streamFreeVars r.source)
    emitMapStreamToVec :: Set.Set String -> MapStream -> String
    emitMapStreamToVec stAlive = case _ of
      StreamLeaf mp ->
        let Tuple mBind mRef = emitBorrowedMapTag "__ms_m" stAlive mp
        in "{ " <> mBind <> mapPrefix <> "__purust_map_flatten_to_vec(" <> mRef <> ") }"
      StreamFromArray { ord, keyKind, arr } -> case keyKind of
        Just OrdInt ->
          let aCode = emitBoxed Any stAlive arr
          in "{ let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_vec_from_array_int(&__ms_arr) }"
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.union stAlive (freeVariables arr))
              aCode = emitBoxed Any stAlive arr
          in "{ " <> cmp.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_vec_from_array_by(" <> cmp.ref <> ", &__ms_arr) }"
      StreamFromArrayWith { ord, keyKind, combine, arr } -> case keyKind of
        Just OrdString ->
          let comb = emitCombine combine (Set.union stAlive (freeVariables arr))
              aCode = emitBoxed Any stAlive arr
          in "{ " <> comb.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_vec_from_array_with_str(" <> comb.ref <> ", &__ms_arr) }"
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, freeVariables combine, freeVariables arr ])
              comb = emitCombine combine (Set.union stAlive (freeVariables arr))
              aCode = emitBoxed Any stAlive arr
          in "{ " <> cmp.bind <> comb.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_vec_from_array_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", &__ms_arr) }"
      StreamSetFromArray { ord, keyKind, arr } -> case keyKind of
        Just OrdInt ->
          let aCode = emitBoxed Any stAlive arr
          in "{ let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_vec_from_array_int(&__ms_arr) }"
        _ ->
          let cmp = emitOrdValueCmp keyKind ord (Set.union stAlive (freeVariables arr))
              aCode = emitBoxed Any stAlive arr
          in "{ " <> cmp.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_vec_from_array_by(" <> cmp.ref <> ", &__ms_arr) }"
      StreamUnion { ord, keyKind, left, right } ->
        let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_union(" <> cmp.ref <> ", " <> cmp.keepExisting <> ", __ms_l, __ms_r) }"
      StreamUnionWith { ord, keyKind, combine, left, right } ->
        let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, freeVariables combine, streamFreeVars left, streamFreeVars right ])
            comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> comb.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_union_with(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", __ms_l, __ms_r) }"
      StreamUnsafeUnionWith { cmpFn, keyKind, combine, left, right } ->
        let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ stAlive, freeVariables combine, streamFreeVars left, streamFreeVars right ])
            comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> comb.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_union_with(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", __ms_l, __ms_r) }"
      StreamIntersection { ord, keyKind, left, right } ->
        let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_intersection(" <> cmp.ref <> ", __ms_l, __ms_r) }"
      StreamIntersectionWith { ord, keyKind, combine, left, right } ->
        let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, freeVariables combine, streamFreeVars left, streamFreeVars right ])
            comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> comb.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_intersection_with(" <> cmp.ref <> ", " <> comb.ref <> ", __ms_l, __ms_r) }"
      StreamUnsafeIntersectionWith { cmpFn, keyKind, combine, left, right } ->
        let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ stAlive, freeVariables combine, streamFreeVars left, streamFreeVars right ])
            comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> comb.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_intersection_with(" <> cmp.ref <> ", " <> comb.ref <> ", __ms_l, __ms_r) }"
      StreamDifference { ord, keyKind, left, right } ->
        let cmp = emitOrdValueCmp keyKind ord (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_difference(" <> cmp.ref <> ", __ms_l, __ms_r) }"
      StreamUnsafeDifference { cmpFn, keyKind, left, right } ->
        let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lVec = emitMapStreamToVec (Set.union stAlive (streamFreeVars right)) left
            rVec = emitMapStreamToVec stAlive right
        in "{ " <> cmp.bind <> "let __ms_l = " <> lVec <> "; let __ms_r = " <> rVec <> "; " <> mapPrefix <> "__purust_map_vec_difference(" <> cmp.ref <> ", __ms_l, __ms_r) }"
      StreamFilterWithKey { pred, source } ->
        let srcVec = emitMapStreamToVec (Set.union stAlive (freeVariables pred)) source
            p = emitPredClosure pred stAlive
        in "{ let mut __ms_v = " <> srcVec <> "; " <> p.bind <> "let __ms_pred = " <> p.fn <> "; __ms_v.retain(|(__k, __v)| __ms_pred(__k, __v)); __ms_v }"
    emitPredStrClosure predExpr predAlive = case extractDirectAbsParams 2 predExpr of
      Just (Tuple [ kP, vP ] pBody) ->
        let pArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound predExpr)
            kTy = fromMaybe Any (Array.index pArgTys 0)
            vTy = fromMaybe Any (Array.index pArgTys 1)
            borrowKey = kP /= "_" && (unwrapType kTy == String || unwrapType kTy == Any)
              && (onlyStrBorrowUses kP pBody || strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing kP pBody)
            b0 = if kP /= "_" then Map.insert kP (if borrowKey then String else kTy) bound else bound
            pBound = if vP /= "_" then Map.insert vP vTy b0 else b0
            pReuse = if borrowKey then reuseContext { borrowedStrVars = Set.insert kP reuseContext.borrowedStrVars } else reuseContext
            outerFree = Set.delete vP (Set.delete kP (freeVariables pBody))
            pAlive = Set.delete vP (Set.delete kP (Set.union predAlive outerFree))
            bindK = if kP == "_" then ""
                    else if borrowKey then "let " <> kP <> ": &str = __k; "
                    else if unwrapType kTy == String then "let mut " <> kP <> ": String = __k.to_owned(); "
                    else "let mut " <> kP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod kTy Any "purust_core::Value::String(__k.to_owned())" <> "; "
            bindV = if vP == "_" then "" else "let mut " <> vP <> " = " <> unboxValRef vTy "__v" <> "; "
            bodyRaw = emitExpr renames valueEnums currentMod allZeroArity pReuse Nothing aritiesMap globalClassFields pBound pAlive false pBody
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody
            bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy bodyRaw
        in { bind: "", fn: "|__k: &str, __v: &crate::UnknownType| -> bool { " <> bindK <> bindV <> bodyCode <> " }" }
      _ ->
        let pCode = emitBoxed predTy predAlive predExpr
        in { bind: "let __mk_p = " <> pCode <> "; ", fn: "|__k: &str, __v: &crate::UnknownType| __mk_p(purust_core::Value::String(__k.to_owned()), __v.clone())" }
    emitMapStreamToStrHm :: Set.Set String -> MapStream -> String
    emitMapStreamToStrHm stAlive = case _ of
      StreamFromArray { arr } ->
        let aCode = emitBoxed Any stAlive arr
        in "{ let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_strhm_from_array(&__ms_arr) }"
      StreamFromArrayWith { combine, arr } ->
        let comb = emitCombine combine (Set.union stAlive (freeVariables arr))
            aCode = emitBoxed Any stAlive arr
        in "{ " <> comb.bind <> "let __ms_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_strhm_from_array_with(" <> comb.ref <> ", &__ms_arr) }"
      StreamUnion { left, right } ->
        let lHm = emitMapStreamToStrHm (Set.union stAlive (streamFreeVars right)) left
            rHm = emitMapStreamToStrHm stAlive right
        in "{ let __ms_l = " <> lHm <> "; let __ms_r = " <> rHm <> "; " <> mapPrefix <> "__purust_strhm_union(__ms_l, __ms_r) }"
      StreamUnionWith { combine, left, right } ->
        let comb = emitCombine combine (Set.unions [ stAlive, streamFreeVars left, streamFreeVars right ])
            lHm = emitMapStreamToStrHm (Set.union stAlive (streamFreeVars right)) left
            rHm = emitMapStreamToStrHm stAlive right
        in "{ " <> comb.bind <> "let __ms_l = " <> lHm <> "; let __ms_r = " <> rHm <> "; " <> mapPrefix <> "__purust_strhm_union_with(" <> comb.ref <> ", __ms_l, __ms_r) }"
      StreamFilterWithKey { pred, source } ->
        let srcHm = emitMapStreamToStrHm (Set.union stAlive (freeVariables pred)) source
            p = emitPredStrClosure pred stAlive
        in "{ let mut __ms_m = " <> srcHm <> "; " <> p.bind <> "let __ms_pred = " <> p.fn <> "; __ms_m.retain(|__k, __v| __ms_pred(__k.as_str(), __v)); __ms_m }"
      _ -> "unreachable!()"
    emitMapFoldCall = if not hasMapAdt then Nothing else
      case stripCodegenWrappers fn, argsArr of
        NeutralExpr (Accessor foldDict (GetProp propName)), [ stepFn, initExpr, srcExpr ]
          | (propName == "foldl" && (directCallName currentMod foldDict == Just "Data_Set_foldableSet" || directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap"))
            || (propName == "foldlWithIndex" && directCallName currentMod foldDict == Just "Data_Map_Internal_foldableWithIndexMap") ->
              let isSetKey = directCallName currentMod foldDict == Just "Data_Set_foldableSet"
                  isWithIdx = propName == "foldlWithIndex"
                  extractedStep = if isWithIdx then
                    case extractDirectAbsParams 3 stepFn of
                      Just (Tuple [ kP, accP, vP ] sBody) ->
                        let tys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound stepFn)
                        in Just { accP, accTy: fromMaybe Any (Array.index tys 1), kP, kTy: fromMaybe Any (Array.index tys 0), vP, vTy: fromMaybe Any (Array.index tys 2), sBody }
                      _ -> Nothing
                  else
                    case extractDirectAbsParams 2 stepFn of
                      Just (Tuple [ accP, elP ] sBody) ->
                        let tys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound stepFn)
                            elTy = fromMaybe Any (Array.index tys 1)
                        in Just { accP, accTy: fromMaybe Any (Array.index tys 0), kP: if isSetKey then elP else "_", kTy: if isSetKey then elTy else Any, vP: if isSetKey then "_" else elP, vTy: if isSetKey then Any else elTy, sBody }
                      _ -> Nothing
              in case extractedStep of
                Nothing -> Nothing
                Just st ->
                  let accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true st.accTy
                      initCode = emitBoxed st.accTy (Set.union alive (Set.union (freeVariables stepFn) (freeVariables srcExpr))) initExpr
                      b0 = if st.accP /= "_" then Map.insert st.accP st.accTy bound else bound
                      b1 = if st.kP /= "_" then Map.insert st.kP st.kTy b0 else b0
                      sBound = if st.vP /= "_" then Map.insert st.vP st.vTy b1 else b1
                      sFree = Set.delete st.vP (Set.delete st.kP (Set.delete st.accP (freeVariables st.sBody)))
                      sAlive = Set.delete st.vP (Set.delete st.kP (Set.delete st.accP (Set.union alive sFree)))
                      accPat = if st.accP == "_" then "_mf_acc" else "mut " <> st.accP
                      bindK = if st.kP == "_" then "" else "let mut " <> st.kP <> " = " <> unboxValRef st.kTy "__k" <> "; "
                      bindV = if st.vP == "_" then "" else "let mut " <> st.vP <> " = " <> unboxValRef st.vTy "__v" <> "; "
                      bodyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields sBound sAlive false st.sBody
                      bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields sBound st.sBody
                      bodyCode = boxUnbox renames valueEnums globalClassFields currentMod st.accTy bodyTy bodyRaw
                      stepClosure = "|" <> accPat <> ": " <> accTyStr <> ", __k: &crate::UnknownType, __v: &crate::UnknownType| -> " <> accTyStr <> " { " <> bindK <> bindV <> bodyCode <> " }"
                      stream = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt srcExpr
                      srcAlive = Set.union alive (freeVariables stepFn)
                      flatIntSetVar e = case localVarName e of
                        Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatIntSet -> Just nm
                        _ -> Nothing
                      flatSortedMapVar e = case localVarName e of
                        Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatSortedMap -> Just nm
                        _ -> Nothing
                      intSetStepClosure =
                        let bindKInt = if st.kP == "_" then "" else if unwrapType st.kTy == Int then "let mut " <> st.kP <> ": i64 = __k_i; " else "let mut " <> st.kP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod st.kTy Any "crate::mk_int(__k_i)" <> "; "
                            bindVUnit = if st.vP == "_" then "" else "let mut " <> st.vP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod st.vTy Any "purust_core::Value::Unit" <> "; "
                        in "|" <> accPat <> ": " <> accTyStr <> ", __k_i: i64| -> " <> accTyStr <> " { " <> bindKInt <> bindVUnit <> bodyCode <> " }"
                      foldExpr = case stream of
                        StreamIntersection { ord, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                          case keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                            Just OrdInt, Just lNm, Just rNm ->
                              "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_intersection(&" <> lNm <> ", &" <> rNm <> ", __mf_init, " <> intSetStepClosure <> ") }"
                            _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                              Just lNm, Just rNm ->
                                let cmp = emitOrdValueCmp keyKind ord srcAlive
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_intersection_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __mf_init, " <> stepClosure <> ") }"
                              _, _ ->
                                let cmp = emitOrdValueCmp keyKind ord (Set.unions [ srcAlive, freeVariables lExpr, freeVariables rExpr ])
                                    Tuple lBind lRef = emitBorrowedMapTag "__mf_l" (Set.union srcAlive (freeVariables rExpr)) lExpr
                                    Tuple rBind rRef = emitBorrowedMapTag "__mf_r" srcAlive rExpr
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> lBind <> rBind <> mapPrefix <> "__purust_map_fold_intersection_by(" <> cmp.ref <> ", " <> lRef <> ", " <> rRef <> ", __mf_init, " <> stepClosure <> ") }"
                        StreamDifference { ord, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                          case keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                            Just OrdInt, Just lNm, Just rNm ->
                              "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_difference(&" <> lNm <> ", &" <> rNm <> ", __mf_init, " <> intSetStepClosure <> ") }"
                            _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                              Just lNm, Just rNm ->
                                let cmp = emitOrdValueCmp keyKind ord srcAlive
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_difference_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __mf_init, " <> stepClosure <> ") }"
                              _, _ ->
                                let cmp = emitOrdValueCmp keyKind ord (Set.unions [ srcAlive, freeVariables lExpr, freeVariables rExpr ])
                                    Tuple lBind lRef = emitBorrowedMapTag "__mf_l" (Set.union srcAlive (freeVariables rExpr)) lExpr
                                    Tuple rBind rRef = emitBorrowedMapTag "__mf_r" srcAlive rExpr
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> lBind <> rBind <> mapPrefix <> "__purust_map_fold_difference_by(" <> cmp.ref <> ", " <> lRef <> ", " <> rRef <> ", __mf_init, " <> stepClosure <> ") }"
                        StreamUnsafeDifference { cmpFn, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                          case keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                            Just OrdInt, Just lNm, Just rNm ->
                              "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_difference(&" <> lNm <> ", &" <> rNm <> ", __mf_init, " <> intSetStepClosure <> ") }"
                            _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                              Just lNm, Just rNm ->
                                let cmp = emitFnValueCmp keyKind cmpFn srcAlive
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_difference_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __mf_init, " <> stepClosure <> ") }"
                              _, _ ->
                                let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ srcAlive, freeVariables lExpr, freeVariables rExpr ])
                                    Tuple lBind lRef = emitBorrowedMapTag "__mf_l" (Set.union srcAlive (freeVariables rExpr)) lExpr
                                    Tuple rBind rRef = emitBorrowedMapTag "__mf_r" srcAlive rExpr
                                in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> lBind <> rBind <> mapPrefix <> "__purust_map_fold_difference_by(" <> cmp.ref <> ", " <> lRef <> ", " <> rRef <> ", __mf_init, " <> stepClosure <> ") }"
                        StreamLeaf mExpr -> case flatIntSetVar mExpr, flatSortedMapVar mExpr of
                          Just mNm, _ ->
                            "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mNm <> ".fold(__mf_init, " <> intSetStepClosure <> ") }"
                          Nothing, Just mNm ->
                            "{ let mut __mf_acc: " <> accTyStr <> " = " <> initCode <> "; let mut __mf_step = " <> stepClosure <> "; for (__k, __v) in " <> mNm <> ".iter() { __mf_acc = __mf_step(__mf_acc, __k, __v); } __mf_acc }"
                          Nothing, Nothing ->
                            let Tuple mBind mRef = emitBorrowedMapTag "__mf_m" srcAlive mExpr
                            in "{ let __mf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mBind <> mapPrefix <> "__purust_map_fold_entries(" <> mRef <> ", __mf_init, " <> stepClosure <> ") }"
                        _ ->
                          let vecCode = emitMapStreamToVec srcAlive stream
                          in "{ let mut __mf_acc: " <> accTyStr <> " = " <> initCode <> "; let __mf_vec = " <> vecCode <> "; let mut __mf_step = " <> stepClosure <> "; for (__k, __v) in &__mf_vec { __mf_acc = __mf_step(__mf_acc, __k, __v); } __mf_acc }"
                  in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy st.accTy foldExpr)
        _, _ -> Nothing
    mkStream e = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt e
    callToStream = case _ of
      MapUnion r -> Just (StreamUnion { ord: r.ord, keyKind: r.keyKind, left: mkStream r.left, right: mkStream r.right })
      MapUnionWith r -> Just (StreamUnionWith { ord: r.ord, keyKind: r.keyKind, combine: r.combine, left: mkStream r.left, right: mkStream r.right })
      MapUnsafeUnionWith r -> Just (StreamUnsafeUnionWith { cmpFn: r.cmpFn, keyKind: r.keyKind, combine: r.combine, left: mkStream r.left, right: mkStream r.right })
      MapIntersection r -> Just (StreamIntersection { ord: r.ord, keyKind: r.keyKind, left: mkStream r.left, right: mkStream r.right })
      MapIntersectionWith r -> Just (StreamIntersectionWith { ord: r.ord, keyKind: r.keyKind, combine: r.combine, left: mkStream r.left, right: mkStream r.right })
      MapUnsafeIntersectionWith r -> Just (StreamUnsafeIntersectionWith { cmpFn: r.cmpFn, keyKind: r.keyKind, combine: r.combine, left: mkStream r.left, right: mkStream r.right })
      MapDifference r -> Just (StreamDifference { ord: r.ord, keyKind: r.keyKind, left: mkStream r.left, right: mkStream r.right })
      MapUnsafeDifference r -> Just (StreamUnsafeDifference { cmpFn: r.cmpFn, keyKind: r.keyKind, left: mkStream r.left, right: mkStream r.right })
      MapFilterWithKey r -> Just (StreamFilterWithKey { pred: r.pred, source: mkStream r.map })
      _ -> Nothing
    flatSizeCall = case directCallName currentMod fn, argsArr of
      Just fnNm, [ mp ]
        | (fnNm == "Data_Map_Internal_size" || fnNm == "Data_Set_size")
        , Just nm <- localVarName mp ->
            case Map.lookup nm reuseContext.linearLoopMaps of
              Just lm -> Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> lm.varName <> ".len() as i64)"))
              Nothing -> if Map.member nm reuseContext.flatMapVars
                then Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> nm <> ".len() as i64)"))
                else Nothing
      Just fnNm, [ mp ]
        | (fnNm == "Data_Map_Internal_isEmpty" || fnNm == "Data_Set_isEmpty")
        , Just nm <- localVarName mp ->
            case Map.lookup nm reuseContext.linearLoopMaps of
              Just lm -> Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean (lm.varName <> ".is_empty()"))
              Nothing -> if Map.member nm reuseContext.flatMapVars
                then Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean (nm <> ".is_empty()"))
                else Nothing
      _, _ -> Nothing
  in case flatSizeCall, emitMapFoldCall of
    Just szCode, _ -> Just szCode
    Nothing, Just foldCode -> Just foldCode
    Nothing, Nothing -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt fn argsArr of
      Nothing -> Nothing
      Just call -> case flatMode of
        Just FlatStrHashMap ->
          case call of
            MapFromFoldableArray r -> Just (emitMapStreamToStrHm alive (StreamFromArray r))
            MapFromFoldableWithArray r -> Just (emitMapStreamToStrHm alive (StreamFromArrayWith r))
            _ -> case callToStream call of
              Just st -> Just (emitMapStreamToStrHm alive st)
              Nothing -> Nothing
        Just _ ->
          case call of
            SetFromFoldableArray { keyKind: Just OrdInt, arr } ->
              let aCode = emitBoxed Any alive arr
              in Just ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_intset_from_array(&__mk_arr) }")
            MapUnion { keyKind: Just OrdInt, left, right }
              | Just lNm <- localVarName left, Map.lookup lNm reuseContext.flatMapVars == Just FlatIntSet
              , Just rNm <- localVarName right, Map.lookup rNm reuseContext.flatMapVars == Just FlatIntSet ->
                  Just (mapPrefix <> "__purust_intset_union(&" <> lNm <> ", &" <> rNm <> ")")
            MapIntersection { keyKind: Just OrdInt, left, right }
              | Just lNm <- localVarName left, Map.lookup lNm reuseContext.flatMapVars == Just FlatIntSet
              , Just rNm <- localVarName right, Map.lookup rNm reuseContext.flatMapVars == Just FlatIntSet ->
                  Just (mapPrefix <> "__purust_intset_intersection(&" <> lNm <> ", &" <> rNm <> ")")
            MapDifference { keyKind: Just OrdInt, left, right }
              | Just lNm <- localVarName left, Map.lookup lNm reuseContext.flatMapVars == Just FlatIntSet
              , Just rNm <- localVarName right, Map.lookup rNm reuseContext.flatMapVars == Just FlatIntSet ->
                  Just (mapPrefix <> "__purust_intset_difference(&" <> lNm <> ", &" <> rNm <> ")")
            MapFromFoldableArray r ->
              Just (emitMapStreamToVec alive (StreamFromArray r))
            MapFromFoldableWithArray r ->
              Just (emitMapStreamToVec alive (StreamFromArrayWith r))
            _ -> case callToStream call of
              Just st | MapIntrinsics.mapStreamDepth st >= 2 -> Just (emitMapStreamToVec alive st)
              _ -> Nothing
        Nothing -> case callToStream call of
          Just st | MapIntrinsics.mapStreamDepth st >= 2 ->
            retMap ("{ let mut __ms_out = " <> emitMapStreamToVec alive st <> "; " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __ms_out) }")
          _ -> case call of
            MapLookup { ord, keyKind, key, map: mp } ->
              case keyKind, localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just OrdInt, Just lm | lm.kind == LinearIntMap || lm.kind == LinearRoDenseIntMap ->
                  let kCode = emitBoxed Int alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ match " <> lm.varName <> ".get(&(" <> kCode <> ")) { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.clone())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdInt, Just lm | lm.kind == LinearIntFlagMap ->
                  let kCode = emitBoxed Int alive key
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      tuplePfx = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
                  in retMaybe ("{ match " <> lm.varName <> ".get(&(" <> kCode <> ")) { std::option::Option::Some((__mf, __ms)) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(purust_core::Value::ClassShared(std::rc::Rc::new(" <> tuplePfx <> "Tuple::Tuple(crate::mk_bool(__mf), __ms.clone()))))), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdString, Just lm | lm.kind == LinearStringMap || lm.kind == LinearRoStrHashMap ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kc.bind <> "match " <> lm.varName <> ".get(" <> kc.keyRef <> ") { std::option::Option::Some(__mv) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(__mv.clone())), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat ->
                  let Tuple kBind kDeref = case localVarName key of
                        Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                        _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy alive key <> "; ") "*__mk_kt.as_ref()"
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                      valExtract = if lm.kind == LinearTupleIntStrMapFlat then "__e.clone()" else "__e.1.clone()"
                  in retMaybe ("{ " <> kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; match " <> lm.varName <> ".get(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))) { std::option::Option::Some(__e) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(" <> valExtract <> ")), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
                  let Tuple kBind kDeref = case localVarName key of
                        Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                        _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy alive key <> "; ") "*__mk_kt.as_ref()"
                      maybePfx = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  in retMaybe ("{ " <> kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; match " <> lm.varName <> ".get(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())) { std::option::Option::Some(&__e) => std::rc::Rc::new(" <> maybePfx <> "Maybe::Just(crate::mk_int(__e))), std::option::Option::None => std::rc::Rc::new(" <> maybePfx <> "Maybe::Nothing) } }")
                _, _ ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
                  in case keyKind, localVarName mp >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatMapVars) of
                    Just OrdInt, Just (Tuple fmNm FlatIntHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_inthm_lookup_by(__mk_k, &" <> fmNm <> ") }")
                    Just OrdString, Just (Tuple fmNm FlatStrHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_strhm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    Just OrdString, Just (Tuple fmNm FlatStrBorrowedHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_strref_hm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    Just OrdString, Just (Tuple fmNm FlatStrIntBorrowedHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_strref_i64hm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_tuplehm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleBorrowedIntHashMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_tupleref_i64hm_lookup_by(" <> kc.keyRef <> ", &" <> fmNm <> ") }")
                    _, Just (Tuple fmNm FlatSortedMap) ->
                      retMaybe ("{ " <> kc.bind <> mapPrefix <> "__purust_mapvec_lookup_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> fmNm <> ".as_slice()) }")
                    _, _ ->
                      let Tuple mBind mRef = emitBorrowedMap alive mp
                      in retMaybe ("{ " <> kc.bind <> mBind <> mapPrefix <> "__purust_map_lookup_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ") }")
            MapMember { ord, keyKind, key, map: mp } ->
              case keyKind, localVarName mp >>= \nm -> Map.lookup nm reuseContext.linearLoopMaps of
                Just OrdInt, Just lm ->
                  let kCode = emitBoxed Int alive key
                      mth = if lm.kind == LinearIntSet then ".contains" else ".contains_key"
                  in retBool ("(" <> lm.varName <> mth <> "(&(" <> kCode <> ")))")
                Just OrdString, Just lm | lm.kind == LinearStringMap || lm.kind == LinearRoStrHashMap ->
                  let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                  in retBool ("{ " <> kc.bind <> lm.varName <> ".contains_key(" <> kc.keyRef <> ") }")
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat ->
                  let Tuple kBind kDeref = case localVarName key of
                        Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                        _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy alive key <> "; ") "*__mk_kt.as_ref()"
                  in retBool ("{ " <> kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; " <> lm.varName <> ".contains_key(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))) }")
                Just OrdTupleIntStr, Just lm | lm.kind == LinearTupleIntStrMapBorrowedInt ->
                  let Tuple kBind kDeref = case localVarName key of
                        Just nm | Set.member nm reuseContext.borrowedAdtVars -> Tuple "" ("*" <> nm)
                        _ -> Tuple ("let __mk_kt = " <> emitBoxed tupleTy alive key <> "; ") "*__mk_kt.as_ref()"
                  in retBool ("{ " <> kBind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = " <> kDeref <> "; " <> lm.varName <> ".contains_key(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())) }")
                _, _ -> case keyKind, localVarName mp >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.flatMapVars) of
                  Just OrdInt, Just (Tuple fmNm FlatIntSet) ->
                    let kCode = emitBoxed Int alive key
                    in retBool ("(" <> fmNm <> ".contains(&(" <> kCode <> ")))")
                  Just OrdInt, Just (Tuple fmNm FlatIntHashMap) ->
                    let kCode = emitBoxed Int alive key
                    in retBool ("(" <> fmNm <> ".contains_key(&(" <> kCode <> ")))")
                  Just OrdString, Just (Tuple fmNm FlatStrHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> fmNm <> ".contains_key(" <> kc.keyRef <> ") }")
                  Just OrdString, Just (Tuple fmNm FlatStrBorrowedHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> fmNm <> ".contains_key(" <> kc.keyRef <> ") }")
                  Just OrdString, Just (Tuple fmNm FlatStrIntBorrowedHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> fmNm <> ".contains_key(" <> kc.keyRef <> ") }")
                  Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; " <> fmNm <> ".contains_key(&(__lk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__lk1.unwrap_string_ref()))) }")
                  Just OrdTupleIntStr, Just (Tuple fmNm FlatTupleBorrowedIntHashMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> "let " <> tupleRust <> "::Tuple(ref __lk0, ref __lk1) = *" <> kc.keyRef <> "; " <> fmNm <> ".contains_key(&(__lk0.unwrap_int(), __lk1.unwrap_string_ref())) }")
                  _, Just (Tuple fmNm FlatSortedMap) ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key alive
                    in retBool ("{ " <> kc.bind <> mapPrefix <> "__purust_mapvec_member_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> fmNm <> ".as_slice()) }")
                  _, _ ->
                    let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
                        Tuple mBind mRef = emitBorrowedMap alive mp
                    in retBool ("{ " <> kc.bind <> mBind <> mapPrefix <> "__purust_map_member_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ") }")
            MapDelete { ord, keyKind, key, map: mp } ->
              let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
                  mCode = emitBoxed mapTy alive mp
              in retMap ("{ " <> kc.bind <> "let __mk_cmp_del = " <> kc.cmpExpr <> "; " <> mapPrefix <> "__purust_map_delete_by(&__mk_cmp_del, " <> kc.keyRef <> ", " <> mCode <> ") }")
            MapInsert { ord, keyKind, key, val, map: mp } ->
              let restAfterKey = Set.unions [ alive, freeVariables val, freeVariables mp ]
                  -- Fuse `Map.insert k (case Map.lookup k m of { Just v -> j; Nothing -> n }) m`
                  -- into a single-traversal `__purust_map_alter_opt_key_by` call!
                  embeddedLookupAlter = case keyKind of
                    Just kKind | kKind == OrdString || kKind == OrdInt || kKind == OrdNumber ->
                      case stripCodegenWrappers val of
                        NeutralExpr (Let lkMbId lkLvl lkVal lkBody) ->
                          let lkNm = case lkMbId of
                                Just (Ident s) -> sanitizeIdent s
                                Nothing -> "lvl_" <> show (unwrap lkLvl)
                              hasMapAdt' = Map.member "Data_Map_Internal_Node" aritiesMap
                                && Map.member "Data_Tuple_Tuple" aritiesMap
                                && Map.member "Data_Maybe_Just" aritiesMap
                                && Map.member "Data_Ord_ordInt" aritiesMap
                              lkCall = case stripCodegenWrappers lkVal of
                                NeutralExpr (App lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt' true lFn (NonEmptyArray.toArray lAs)
                                NeutralExpr (UncurriedApp lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt' true lFn lAs
                                _ -> Nothing
                          in case lkCall of
                            Just (MapLookup lr)
                              | lr.keyKind == keyKind
                              , eqPureKeyExpr lr.key key
                              , eqPureKeyExpr lr.map mp ->
                                  let fVar = "__purust_emb_mlk_" <> lkNm
                                      mpFvs = freeVariables mp
                                  in case extractFusedPeekBranch lkNm fVar lkBody of
                                    Just br
                                      | Set.isEmpty (Set.intersection mpFvs (freeVariables br.justArm))
                                      , Set.isEmpty (Set.intersection mpFvs (freeVariables br.nothingArm)) ->
                                          let jBound = Map.insert fVar Any bound
                                              armFvs = Set.union (Set.delete fVar (freeVariables br.justArm)) (freeVariables br.nothingArm)
                                              jAlive = Set.delete fVar (Set.union alive armFvs)
                                              nAlive = Set.union alive armFvs
                                              jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound jAlive false br.justArm
                                              jBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields jBound br.justArm) jRaw
                                              nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound nAlive false br.nothingArm
                                              nBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound br.nothingArm) nRaw
                                              optFn = "&|__ma_opt: std::option::Option<crate::UnknownType>| -> std::option::Option<crate::UnknownType> { match __ma_opt { std::option::Option::Some(mut " <> fVar <> ") => std::option::Option::Some(" <> jBox <> "), std::option::Option::None => std::option::Option::Some(" <> nBox <> ") } }"
                                              mCode' = emitBoxed mapTy (Set.union alive armFvs) mp
                                          in case kKind of
                                            OrdString ->
                                              let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                                              in Just (retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; let __mk_cmp = |__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref()); " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), " <> mCode' <> ") }"))
                                            OrdInt ->
                                              let kInt = emitBoxed Int restAfterKey key
                                              in Just (retMap ("{ let __mk_k: i64 = " <> kInt <> "; let __mk_cmp = |__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int()); " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, &__mk_k, &|| crate::mk_int(__mk_k), " <> mCode' <> ") }"))
                                            OrdNumber ->
                                              let kNum = emitBoxed Number restAfterKey key
                                              in Just (retMap ("{ let __mk_k: f64 = " <> kNum <> "; let __mk_cmp = |__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, &__mk_k, &|| purust_core::Value::Number(__mk_k), " <> mCode' <> ") }"))
                                            _ -> Nothing
                                    _ -> Nothing
                            _ -> Nothing
                        _ -> Nothing
                    _ -> Nothing
              in case embeddedLookupAlter of
                Just fusedRes -> fusedRes
                Nothing ->
                  let vCode = emitBoxed Any (Set.union alive (freeVariables mp)) val
                      mCode = emitBoxed mapTy alive mp
                  in case keyKind of
                    Just OrdString ->
                      let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                      in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; let __mk_cmp = |__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref()); " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), true, " <> vCode <> ", " <> mCode <> ") }")
                    Just OrdInt ->
                      let kInt = emitBoxed Int restAfterKey key
                      in retMap ("{ let __mk_k: i64 = " <> kInt <> "; let __mk_cmp = |__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int()); " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, &__mk_k, &|| crate::mk_int(__mk_k), true, " <> vCode <> ", " <> mCode <> ") }")
                    Just OrdNumber ->
                      let kNum = emitBoxed Number restAfterKey key
                      in retMap ("{ let __mk_k: f64 = " <> kNum <> "; let __mk_cmp = |__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }; " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, &__mk_k, &|| purust_core::Value::Number(__mk_k), true, " <> vCode <> ", " <> mCode <> ") }")
                    Just OrdTupleIntStr | Just tk <- emitStackTupleInsertKey OrdInt OrdString restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
                    Just (OrdTuple ka kb) | Just tk <- emitStackTupleInsertKey ka kb restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_key_by(&__mk_cmp, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
                    _ ->
                      let restAfterOrd = Set.unions [ alive, freeVariables key, freeVariables val, freeVariables mp ]
                          cmp = emitOrdValueCmp keyKind ord restAfterOrd
                          kCode = emitBoxed Any restAfterKey key
                      in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_insert_by(" <> cmp.ref <> ", " <> kCode <> ", " <> vCode <> ", " <> mCode <> ") }")
            MapInsertWith { ord, keyKind, combine, key, val, map: mp } ->
              let restAfterKey = Set.unions [ alive, freeVariables val, freeVariables mp ]
                  comb = emitCombine combine (Set.unions [ alive, freeVariables key, freeVariables val, freeVariables mp ])
                  vCode = emitBoxed Any (Set.union alive (freeVariables mp)) val
                  mCode = emitBoxed mapTy alive mp
              in case keyKind of
                Just OrdString ->
                  let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                  in retMap ("{ " <> comb.bind <> kBind <> "let __mk_k: &str = " <> kRef <> "; let __mk_cmp = |__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref()); " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), true, " <> vCode <> ", " <> mCode <> ") }")
                Just OrdInt ->
                  let kInt = emitBoxed Int restAfterKey key
                  in retMap ("{ " <> comb.bind <> "let __mk_k: i64 = " <> kInt <> "; let __mk_cmp = |__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int()); " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", &__mk_k, &|| crate::mk_int(__mk_k), true, " <> vCode <> ", " <> mCode <> ") }")
                Just OrdNumber ->
                  let kNum = emitBoxed Number restAfterKey key
                  in retMap ("{ " <> comb.bind <> "let __mk_k: f64 = " <> kNum <> "; let __mk_cmp = |__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }; " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", &__mk_k, &|| purust_core::Value::Number(__mk_k), true, " <> vCode <> ", " <> mCode <> ") }")
                Just OrdTupleIntStr | Just tk <- emitStackTupleInsertKey OrdInt OrdString restAfterKey key ->
                  retMap ("{ " <> comb.bind <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
                Just (OrdTuple ka kb) | Just tk <- emitStackTupleInsertKey ka kb restAfterKey key ->
                  retMap ("{ " <> comb.bind <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_insert_with_key_by(&__mk_cmp, " <> comb.ref <> ", " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", true, " <> vCode <> ", " <> mCode <> ") }")
                _ ->
                  let restAfterOrd = Set.unions [ alive, freeVariables combine, freeVariables key, freeVariables val, freeVariables mp ]
                      cmp = emitOrdValueCmp keyKind ord restAfterOrd
                      kCode = emitBoxed Any restAfterKey key
                  in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_insert_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> kCode <> ", " <> vCode <> ", " <> mCode <> ") }")
            MapAlter { ord, keyKind, alterFn, key, map: mp } ->
              let restAfterKey = Set.union alive (freeVariables mp)
                  mCode = emitBoxed mapTy alive mp
              in case extractMapAlterOpt alterFn of
                Just optInfo ->
                  let someBound = Map.insert optInfo.fieldVar Any bound
                      emitOptArm armBound mbExpr = case mbExpr of
                        Nothing -> "std::option::Option::None"
                        Just e ->
                          let outerFree = Set.delete optInfo.fieldVar (freeVariables e)
                              armAlive = Set.delete optInfo.fieldVar (Set.union alive outerFree)
                              raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound armAlive false e
                              ty = inferTypeExpr currentMod aritiesMap globalClassFields armBound e
                          in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
                      someCode = emitOptArm someBound optInfo.someArm
                      noneCode = emitOptArm bound optInfo.noneArm
                      optFn = "&|__ma_opt: std::option::Option<crate::UnknownType>| -> std::option::Option<crate::UnknownType> { match __ma_opt { std::option::Option::Some(mut " <> optInfo.fieldVar <> ") => " <> someCode <> ", std::option::Option::None => " <> noneCode <> " } }"
                  in case keyKind of
                    Just OrdString ->
                      let Tuple kBind kRef = emitBorrowedStr restAfterKey key
                      in retMap ("{ " <> kBind <> "let __mk_k: &str = " <> kRef <> "; let __mk_cmp = |__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref()); " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, __mk_k, &|| purust_core::Value::String(__mk_k.to_owned()), " <> mCode <> ") }")
                    Just OrdInt ->
                      let kInt = emitBoxed Int restAfterKey key
                      in retMap ("{ let __mk_k: i64 = " <> kInt <> "; let __mk_cmp = |__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int()); " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, &__mk_k, &|| crate::mk_int(__mk_k), " <> mCode <> ") }")
                    Just OrdNumber ->
                      let kNum = emitBoxed Number restAfterKey key
                      in retMap ("{ let __mk_k: f64 = " <> kNum <> "; let __mk_cmp = |__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, &__mk_k, &|| purust_core::Value::Number(__mk_k), " <> mCode <> ") }")
                    Just OrdTupleIntStr | Just tk <- emitStackTupleInsertKey OrdInt OrdString restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", " <> mCode <> ") }")
                    Just (OrdTuple ka kb) | Just tk <- emitStackTupleInsertKey ka kb restAfterKey key ->
                      retMap ("{ " <> tk.bind <> "let __mk_cmp = " <> tk.cmpExpr <> "; " <> mapPrefix <> "__purust_map_alter_opt_key_by(&__mk_cmp, " <> optFn <> ", true, " <> tk.keyRef <> ", " <> tk.mkKeyExpr <> ", " <> mCode <> ") }")
                    _ ->
                      let restAfterOrd = Set.unions [ alive, freeVariables alterFn, freeVariables key, freeVariables mp ]
                          cmp = emitOrdValueCmp keyKind ord restAfterOrd
                          kCode = emitBoxed Any restAfterKey key
                      in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_alter_opt_by(" <> cmp.ref <> ", " <> optFn <> ", " <> cmp.keepExisting <> ", " <> kCode <> ", " <> mCode <> ") }")
                Nothing ->
                  let restAfterOrd = Set.unions [ alive, freeVariables alterFn, freeVariables key, freeVariables mp ]
                      cmp = emitOrdValueCmp keyKind ord restAfterOrd
                      kCode = emitBoxed Any restAfterKey key
                      fCode = emitBoxed alterFnTy (Set.unions [ alive, freeVariables key, freeVariables mp ]) alterFn
                  in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_alter_by(" <> cmp.ref <> ", &|__a| __mk_f(__a), " <> kCode <> ", " <> mCode <> ") }")
            MapUnion { ord, keyKind, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_union_by(" <> cmp.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnionWith { ord, keyKind, combine, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnsafeUnionWith { cmpFn, keyKind, combine, left, right } ->
              let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapIntersection { ord, keyKind, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_intersection_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapIntersectionWith { ord, keyKind, combine, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnsafeIntersectionWith { cmpFn, keyKind, combine, left, right } ->
              let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
                  comb = emitCombine combine (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> comb.bind <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapDifference { ord, keyKind, left, right } ->
              let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_difference_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapUnsafeDifference { cmpFn, keyKind, left, right } ->
              let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables left, freeVariables right ])
                  lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
                  rCode = emitBoxed mapTy alive right
              in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_difference_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
            MapFilterWithKey { pred, map: mp } ->
              let mCode = emitBoxed mapTy (Set.union alive (freeVariables pred)) mp
                  p = emitPredClosure pred alive
              in retMap ("{ let __mk_m = " <> mCode <> "; " <> p.bind <> mapPrefix <> "__purust_map_filter_with_key_owned_by(&" <> p.fn <> ", __mk_m) }")
            MapFromFoldableArray { ord, keyKind, arr } -> case keyKind of
              Just OrdInt ->
                let aCode = emitBoxed Any alive arr
                in retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_int(&__mk_arr) }")
              _ ->
                let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any alive arr
                in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
            MapFromFoldableWithArray { ord, keyKind, combine, arr } -> case keyKind of
              Just OrdString ->
                let comb = emitCombine combine (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any alive arr
                in retMap ("{ " <> comb.bind <> "let __mk_arr = " <> aCode <> "; let mut __mk_v = " <> mapPrefix <> "__purust_map_vec_from_array_with_str(" <> comb.ref <> ", &__mk_arr); " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __mk_v) }")
              _ ->
                let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables arr ])
                    comb = emitCombine combine (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any alive arr
                in retMap ("{ " <> cmp.bind <> comb.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_with_by(" <> cmp.ref <> ", " <> comb.ref <> ", &__mk_arr) }")
            SetFromFoldableArray { ord, keyKind, arr } -> case keyKind of
              Just OrdInt ->
                let aCode = emitBoxed Any alive arr
                in retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_int(&__mk_arr) }")
              Just OrdString ->
                let aCode = emitBoxed Any alive arr
                in retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_str(&__mk_arr) }")
              _ ->
                let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables arr))
                    aCode = emitBoxed Any alive arr
                in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
            MapToArray { map: mp } ->
              let Tuple mBind mRef = emitBorrowedMap alive mp
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any ("{ " <> mBind <> mapPrefix <> "__purust_map_to_array(" <> mRef <> ") }"))
            MapFindMin _ -> Nothing
            MapFindMax _ -> Nothing
            MapEq { eqK, eqV, left, right } ->
              let eqTy = ADT "Eq" [ "Data", "Eq", "Eq" ] []
                  emitEqClosure tag dictExpr restAlive = case directCallName currentMod dictExpr of
                    Just "Data_Eq_eqString" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref() == __b.unwrap_string_ref()" }
                    Just "Data_Eq_eqInt" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int() == __b.unwrap_int()" }
                    Just "Data_Eq_eqNumber" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_number() == __b.unwrap_number()" }
                    Just "Data_Eq_eqBoolean" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_bool() == __b.unwrap_bool()" }
                    Just "Data_Eq_eqChar" -> { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_char() == __b.unwrap_char()" }
                    Just dictFqn | Just eqW <- Map.lookup dictFqn reuseContext.localEqWorkers ->
                      let eqFn = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
                      in { bind: "", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> eqFn <> "(__a.unwrap_class::<" <> eqW.enumName <> ">(), __b.unwrap_class::<" <> eqW.enumName <> ">())" }
                    _ ->
                      let dCode = emitBoxed eqTy restAlive dictExpr
                      in { bind: "let " <> tag <> " = (" <> dCode <> ").eq.clone(); ", ref: "&|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> tag <> "(__a.clone(), __b.clone())" }
                  ek = emitEqClosure "__meq_k" eqK (Set.unions [ alive, freeVariables eqV, freeVariables left, freeVariables right ])
                  ev = emitEqClosure "__meq_v" eqV (Set.unions [ alive, freeVariables left, freeVariables right ])
                  Tuple lBind lRef = emitBorrowedMapTag "__meq_l" (Set.union alive (freeVariables right)) left
                  Tuple rBind rRef = emitBorrowedMapTag "__meq_r" alive right
              in retBool ("{ " <> ek.bind <> ev.bind <> lBind <> rBind <> mapPrefix <> "__purust_map_eq_by(" <> ek.ref <> ", " <> ev.ref <> ", " <> lRef <> ", " <> rRef <> ") }")

emitLinearStringMapStrKey
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> { bind :: String, ref :: String }
emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound argAlive tag e =
  let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
      emitBox expectedTy =
        let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound argAlive false e
        in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
  in case stripCodegenWrappers e of
    NeutralExpr (Lit (LitString s)) -> { bind: "", ref: rustStrLiteral s }
    NeutralExpr (Local (Just (Ident n)) _) ->
      let nSan = sanitizeIdent n
          localTy = fromMaybe Any (Map.lookup nSan bound)
      in if Set.member nSan reuseContext.borrowedStrVars then { bind: "", ref: nSan }
         else if unwrapType localTy == String then { bind: "", ref: nSan <> ".as_str()" }
         else if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == "crate::UnknownType" then { bind: "", ref: nSan <> ".unwrap_string_ref()" }
         else { bind: "let __lsm_ks_" <> tag <> ": String = " <> emitBox String <> "; ", ref: "__lsm_ks_" <> tag <> ".as_str()" }
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
      | Just bNm <- localVarName base
      , not (Map.member bNm reuseContext.unboxedVars)
      , Just bTy <- Map.lookup bNm bound ->
          let modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
              cName = sanitizeIdent ctorName
              ctorFqn = modName <> "_" <> cName
              fieldTy = case Map.lookup ctorFqn aritiesMap of
                Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                Nothing -> Any
              fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
              bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
              isRc = bRepr == ("std::rc::Rc<" <> enumName <> ">")
              isBorrowed = Set.member bNm reuseContext.borrowedAdtVars
              isBorrowedRc = Set.member bNm reuseContext.borrowedRcAdtVars
              fExpr = if fieldRepr == "String" then "__f.as_str()"
                      else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "__f.unwrap_string_ref()"
                      else ""
          in if fExpr /= "" && (isRc || isBorrowed || isBorrowedRc) then
               let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                   baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
               in { bind: "", ref: "{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExpr <> ", _ => unreachable!() } }" }
             else { bind: "let __lsm_ks_" <> tag <> ": String = " <> emitBox String <> "; ", ref: "__lsm_ks_" <> tag <> ".as_str()" }
    _ -> { bind: "let __lsm_ks_" <> tag <> ": String = " <> emitBox String <> "; ", ref: "__lsm_ks_" <> tag <> ".as_str()" }

emitLinearStringMapChain
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Set.Set String
  -> String
  -> String
  -> String
  -> NeutralExpr
  -> { prep :: String, apply :: String }
emitLinearStringMapChain emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive otherLmVars targetVar lmVar tag leafExpr =
  case unrollLinearStringMapChain currentMod reuseContext.localOrdKinds targetVar leafExpr of
    Nothing -> { prep: "", apply: "" }
    Just { ops: [] } -> { prep: "", apply: "" }
    Just { ops: [ LsmInsert key val ] } ->
      let embeddedAlter = case stripCodegenWrappers val of
            NeutralExpr (Let lkMbId lkLvl lkVal lkBody) ->
              let lkNm = case lkMbId of
                    Just (Ident s) -> sanitizeIdent s
                    Nothing -> "lvl_" <> show (unwrap lkLvl)
                  lkCall = case stripCodegenWrappers lkVal of
                    NeutralExpr (App lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn (NonEmptyArray.toArray lAs)
                    NeutralExpr (UncurriedApp lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn lAs
                    _ -> Nothing
              in case lkCall of
                Just (MapLookup lr)
                  | lr.keyKind == Just OrdString
                  , localVarName lr.map == Just targetVar
                  , eqPureKeyExpr lr.key key ->
                      let fVar = "__lsm_alt_" <> tag <> "_" <> lkNm
                      in case extractFusedPeekBranch lkNm fVar lkBody of
                        Just br
                          | not (Set.member targetVar (freeVariables br.justArm))
                          , not (Set.member targetVar (freeVariables br.nothingArm))
                          , Set.isEmpty (Set.intersection otherLmVars (Set.union (freeVariables br.justArm) (freeVariables br.nothingArm))) ->
                              let jBound = Map.insert fVar Any bound
                                  armFvs = Set.union (Set.delete fVar (freeVariables br.justArm)) (freeVariables br.nothingArm)
                                  kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.union alive armFvs) (tag <> "_a") key
                                  jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound (Set.delete fVar (Set.union alive armFvs)) false br.justArm
                                  jBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields jBound br.justArm) jRaw
                                  nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive armFvs) false br.nothingArm
                                  nBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound br.nothingArm) nRaw
                              in Just
                                { prep: kRes.bind
                                , apply: lmVar <> ".alter_str(" <> kRes.ref <> ", |__lsm_opt| match __lsm_opt { std::option::Option::Some(mut " <> fVar <> ") => std::option::Option::Some(" <> jBox <> "), std::option::Option::None => std::option::Option::Some(" <> nBox <> ") }); "
                                }
                        _ -> Nothing
                _ -> Nothing
            _ -> Nothing
      in case embeddedAlter of
        Just r -> r
        Nothing ->
          let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.union alive (freeVariables val)) (tag <> "_0") key
              vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables key)) false val
              vBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound val) vRaw
          in { prep: kRes.bind <> "let __lsm_v_" <> tag <> "_0: crate::UnknownType = " <> vBox <> "; "
             , apply: lmVar <> ".insert_str(" <> kRes.ref <> ", __lsm_v_" <> tag <> "_0); "
             }
    Just { ops: [ LsmAlter key alterFn ] } ->
      case extractMapAlterOpt alterFn of
        Just optInfo ->
          let someBound = Map.insert optInfo.fieldVar Any bound
              armFvs = Set.union (fromMaybe Set.empty (map (Set.delete optInfo.fieldVar <<< freeVariables) optInfo.someArm)) (fromMaybe Set.empty (map freeVariables optInfo.noneArm))
              kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.union alive armFvs) (tag <> "_al") key
              emitArm armB mbE = case mbE of
                Nothing -> "std::option::Option::None"
                Just e ->
                  let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armB (Set.delete optInfo.fieldVar (Set.union alive armFvs)) false e
                      ty = inferTypeExpr currentMod aritiesMap globalClassFields armB e
                  in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
          in { prep: kRes.bind
             , apply: lmVar <> ".alter_str(" <> kRes.ref <> ", |__lsm_opt| match __lsm_opt { std::option::Option::Some(mut " <> optInfo.fieldVar <> ") => " <> emitArm someBound optInfo.someArm <> ", std::option::Option::None => " <> emitArm bound optInfo.noneArm <> " }); "
             }
        Nothing -> { prep: "", apply: "" }
    Just { ops: [ LsmInsertWith combine key val ] } ->
      let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables val, freeVariables combine ]) (tag <> "_iw") key
          vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables key, freeVariables combine ]) false val
          vBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound val) vRaw
          cCode = case directCallName currentMod combine of
            Just "Data_Semiring_intAdd" ->
              { bind: "", body: "crate::mk_int(((__lsm_old.unwrap_int() as i32).wrapping_add(__lsm_nw.unwrap_int() as i32)) as i64)" }
            _ ->
              let fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables key, freeVariables val ]) false combine
                  fBox = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any, Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound combine) fRaw
              in { bind: "let __lsm_comb_" <> tag <> " = " <> fBox <> "; ", body: "__lsm_comb_" <> tag <> "(__lsm_old, __lsm_nw)" }
      in { prep: kRes.bind <> "let __lsm_v_" <> tag <> "_iw: crate::UnknownType = " <> vBox <> "; " <> cCode.bind
         , apply: lmVar <> ".alter_str(" <> kRes.ref <> ", |__lsm_opt| { let __lsm_nw = __lsm_v_" <> tag <> "_iw; match __lsm_opt { std::option::Option::Some(__lsm_old) => std::option::Option::Some(" <> cCode.body <> "), std::option::Option::None => std::option::Option::Some(__lsm_nw) } }); "
         }
    Just { ops } ->
      let opFrees = map (\op -> case op of
            LsmInsert k v -> Set.union (freeVariables k) (freeVariables v)
            LsmDelete k -> freeVariables k
            LsmAlter k f -> Set.union (freeVariables k) (freeVariables f)
            LsmInsertWith c k v -> Set.unions [ freeVariables c, freeVariables k, freeVariables v ]) ops
          allOpFvs = Array.foldl Set.union Set.empty opFrees
          emitted = Array.mapWithIndex (\i op ->
            let opAlive = Set.union alive allOpFvs
                t = tag <> "_" <> show i
            in case op of
              LsmInsert key val ->
                let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound opAlive t key
                    vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound opAlive false val
                    vBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound val) vRaw
                in { prep: kRes.bind <> "let __lsm_v_" <> t <> ": crate::UnknownType = " <> vBox <> "; "
                   , apply: lmVar <> ".insert_str(" <> kRes.ref <> ", __lsm_v_" <> t <> "); "
                   }
              LsmDelete key ->
                let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound opAlive t key
                in { prep: kRes.bind
                   , apply: lmVar <> ".remove(" <> kRes.ref <> "); "
                   }
              _ -> { prep: "", apply: "" }
          ) ops
      in { prep: String.joinWith "" (map _.prep emitted)
         , apply: String.joinWith "" (map _.apply emitted)
         }

tryEmitFusedLetLeaf
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> (Map.Map String ExprType -> NeutralExpr -> String)
  -> Maybe String
tryEmitFusedLetLeaf emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound vAlive lName lVal lBody emitRest =
  let
    lkCall = case stripCodegenWrappers lVal of
      NeutralExpr (App lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn (NonEmptyArray.toArray lAs)
      NeutralExpr (UncurriedApp lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn lAs
      _ -> Nothing
    emitBranchLet bindPre optExpr fVar fVarTy pl =
      let jBound = Map.insert fVar fVarTy curBound
          jAlive = Set.union vAlive (freeVariables pl.rest)
          nAlive = Set.union vAlive (freeVariables pl.rest)
          jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound jAlive false pl.justVal
          nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound nAlive false pl.nothingVal
          jTy = inferTypeExpr currentMod aritiesMap globalClassFields jBound pl.justVal
          nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
          letTy =
            if unwrapType jTy == unwrapType nTy then jTy
            else if unwrapType jTy == Any then nTy
            else if unwrapType nTy == Any then jTy
            else Any
          jCode = boxUnbox renames valueEnums globalClassFields currentMod letTy jTy jRaw
          nCode = boxUnbox renames valueEnums globalClassFields currentMod letTy nTy nRaw
          nextBound = Map.insert pl.letName letTy curBound
      in "{ " <> bindPre <> "let mut " <> pl.letName <> " = if let std::option::Option::Some(mut " <> fVar <> ") = " <> optExpr <> " { " <> jCode <> " } else { " <> nCode <> " }; " <> emitRest nextBound pl.rest <> " }"
    mapLookupCase = case lkCall of
      Just (MapLookup lr)
        | Just mNm <- localVarName lr.map
        , Just lm <- Map.lookup mNm reuseContext.linearLoopMaps ->
            let fVar = "__purust_mlookup_" <> lName
            in case extractFusedPeekLet lName fVar lBody of
              Just pl
                | lm.kind == LinearStringMap && lr.keyKind == Just OrdString ->
                    let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound vAlive lName lr.key
                    in Just (emitBranchLet kRes.bind (lm.varName <> ".get(" <> kRes.ref <> ").cloned()") fVar Any pl)
                | lm.kind == LinearIntMap && lr.keyKind == Just OrdInt ->
                    let kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound vAlive false lr.key
                        kCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound lr.key) kRaw
                    in Just (emitBranchLet "" (lm.varName <> ".get(&(" <> kCode <> ")).cloned()") fVar Any pl)
              _ -> Nothing
      _ -> Nothing
    optArrayIndexCase = case matchFusedOptCall currentMod lVal of
      Just (OptArrayIndex arrExpr idxExpr) ->
        let fVar = "__purust_opt_" <> lName
        in case extractFusedPeekLet lName fVar lBody of
          Just pl ->
            let idxRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound vAlive false idxExpr
                idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
            in case localVarName arrExpr >>= \aNm -> map (Tuple aNm) (Map.lookup aNm reuseContext.intArraySliceVars) of
              Just (Tuple aNm slVar) ->
                let getSfx = if Set.member aNm reuseContext.int32SliceVars then ".copied().map(|__x| __x as i64)" else ".copied()"
                    optE = "{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> slVar <> ".get(__ia_i as usize)" <> getSfx <> " } else { std::option::Option::None } }"
                in Just (emitBranchLet "" optE fVar Int pl)
              Nothing -> case localVarName arrExpr of
                Just aNm ->
                  let refE = if Set.member aNm reuseContext.borrowedRefValVars then aNm else "(&" <> aNm <> ")"
                  in Just (emitBranchLet "" (refE <> ".array_get_opt(" <> idxCode <> ")") fVar Any pl)
                Nothing ->
                  let arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union vAlive (freeVariables idxExpr)) false arrExpr
                  in Just (emitBranchLet "" ("(&(" <> arrRaw <> ")).array_get_opt(" <> idxCode <> ")") fVar Any pl)
          Nothing -> Nothing
      _ -> Nothing
  in case mapLookupCase of
    Just r -> Just r
    Nothing -> optArrayIndexCase

emitLinearStringMapStandaloneLeaf
  :: EmitExprFn -> Map.Map String String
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
  -> NeutralExpr
  -> String
emitLinearStringMapStandaloneLeaf emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields = go
  where
  go curBound curAlive targetVar lmVar e = case stripCodegenWrappers e of
    NeutralExpr (Fail _) -> "unreachable!();"
    NeutralExpr (Branch pairs def) ->
      let pArr = NonEmptyArray.toArray pairs
          emitB idx = case Array.index pArr idx of
            Nothing -> go curBound curAlive targetVar lmVar def
            Just (Pair cond arm) ->
              let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) pArr)))
                  cAlive = Set.insert targetVar (Set.union curAlive restFvs)
                  cRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound cAlive false cond
                  cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields curBound cond) cRaw
              in "if " <> cCode <> " { " <> go curBound curAlive targetVar lmVar arm <> " } else { " <> emitB (idx + 1) <> " }"
      in emitB 0
    NeutralExpr (Let lId lLvl lVal lBody) ->
      let lName = case lId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lLvl)
          -- Fuse `let m = Map.lookup k acc in case m of Just v -> insert k j acc / delete k acc / acc; Nothing -> insert k n acc / acc`
          -- into a single in-place `alter_str` call (zero key alloc + Perceus refcount-1 record reuse!).
          lkCall = case stripCodegenWrappers lVal of
            NeutralExpr (App lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn (NonEmptyArray.toArray lAs)
            NeutralExpr (UncurriedApp lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn lAs
            _ -> Nothing
          fusedAlter = case lkCall of
            Just (MapLookup lr)
              | lr.keyKind == Just OrdString
              , localVarName lr.map == Just targetVar ->
                  let fVar = "__purust_mlookup_" <> lName
                      matchSameKeyArm armExpr = case stripCodegenWrappers armExpr of
                        NeutralExpr (Local _ _) | localVarName armExpr == Just targetVar -> Just (Right unit)
                        _ -> case unrollLinearStringMapChain currentMod reuseContext.localOrdKinds targetVar armExpr of
                          Just { ops: [ LsmInsert k2 v2 ] }
                            | eqPureKeyExpr k2 lr.key && not (Set.member targetVar (freeVariables v2)) ->
                                Just (Left (Just v2))
                          Just { ops: [ LsmDelete k2 ] }
                            | eqPureKeyExpr k2 lr.key ->
                                Just (Left Nothing)
                          _ -> Nothing
                  in case extractFusedPeekBranch lName fVar lBody of
                    Just br -> do
                      jAct <- matchSameKeyArm br.justArm
                      nAct <- matchSameKeyArm br.nothingArm
                      let armFvs = Set.union (Set.delete fVar (freeVariables br.justArm)) (freeVariables br.nothingArm)
                          kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound (Set.union curAlive armFvs) lName lr.key
                          jValTy =
                            let stripFA (ForAll _ inner) = stripFA inner
                                stripFA t = t
                                fromMapTy mt = case stripFA mt of
                                  ADT "Map" _ [ _, vt ] -> vt
                                  CoreFn.TypeApp f [ _, vt ] -> case unwrapType f of
                                    ADT "Map" _ _ -> vt
                                    _ -> Any
                                  CoreFn.TypeApp f [ vt ] -> case stripFA f of
                                    CoreFn.TypeApp g _ -> case unwrapType g of
                                      ADT "Map" _ _ -> vt
                                      _ -> Any
                                    _ -> Any
                                  _ -> Any
                                fromMaybeTy mt = case stripFA mt of
                                  ADT "Maybe" _ [ vt ] -> vt
                                  CoreFn.TypeApp f [ vt ] -> case unwrapType f of
                                    ADT "Maybe" _ _ -> vt
                                    _ -> Any
                                  _ -> Any
                                fromFnTypeApps = case stripCodegenWrappers lVal of
                                  NeutralExpr (App lFn _) -> goTA lFn
                                  NeutralExpr (UncurriedApp lFn _) -> goTA lFn
                                  _ -> Any
                                  where
                                  goTA e0 = case e0 of
                                    NeutralExpr (Typed _ inner) -> goTA inner
                                    NeutralExpr (Syn.TypeApp _ vt) -> vt
                                    _ -> Any
                                t0 = fromMaybe Any (map fromMapTy (Map.lookup targetVar curBound))
                                t1 = if unwrapType t0 /= Any then t0 else fromMaybeTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal)
                                t2 = if unwrapType t1 /= Any then t1 else fromFnTypeApps
                                t3 = if unwrapType t2 /= Any then t2
                                     else case nAct of
                                       Left (Just nE) ->
                                         let nt = inferTypeExpr currentMod aritiesMap globalClassFields curBound nE
                                         in if isJust (closedRecordStruct renames reuseContext.knownRecordShapes nt) then nt else Any
                                       _ -> case jAct of
                                         Left (Just jE) ->
                                           let jt = inferTypeExpr currentMod aritiesMap globalClassFields curBound jE
                                           in if isJust (closedRecordStruct renames reuseContext.knownRecordShapes jt) then jt else Any
                                         _ -> Any
                            in t3
                          jBound = Map.insert fVar jValTy curBound
                          jCode = case jAct of
                            Right _ -> "std::option::Option::Some(" <> fVar <> ")"
                            Left Nothing -> "std::option::Option::None"
                            Left (Just vE) ->
                              let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound (Set.delete fVar (Set.union curAlive armFvs)) false vE
                                  box = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields jBound vE) raw
                              in "std::option::Option::Some(" <> box <> ")"
                          nCode = case nAct of
                            Right _ -> "std::option::Option::None"
                            Left Nothing -> "std::option::Option::None"
                            Left (Just vE) ->
                              let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive armFvs) false vE
                                  box = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound vE) raw
                              in "std::option::Option::Some(" <> box <> ")"
                      pure ("{ " <> kRes.bind <> lmVar <> ".alter_str(" <> kRes.ref <> ", |__lsm_opt| match __lsm_opt { std::option::Option::Some(mut " <> fVar <> ") => " <> jCode <> ", std::option::Option::None => " <> nCode <> " }); }")
                    Nothing -> Nothing
            _ -> Nothing
      in case fusedAlter of
        Just fc -> fc
        Nothing ->
          let vAlive = Set.insert targetVar (Set.union curAlive (freeVariables lBody))
          in case tryEmitFusedLetLeaf emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound vAlive lName lVal lBody (\nb b -> go nb curAlive targetVar lmVar b) of
            Just fused -> fused
            Nothing ->
              let vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound vAlive false lVal
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                  nextBound = Map.insert lName vTy curBound
              in "{ let mut " <> lName <> " = " <> vRaw <> "; " <> go nextBound curAlive targetVar lmVar lBody <> " }"
    _ ->
      let res = emitLinearStringMapChain emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound curAlive Set.empty targetVar lmVar "st" e
      in if res.prep == "" && res.apply == "" then "" else "{ " <> res.prep <> res.apply <> "}"

-- | Fuse `let r = foldl step { f1, f2, ... } arr in cont(r.f1, r.f2, ...)` so the
-- | scalarized record accumulator variables feed directly into `cont` without
-- | allocating and immediately dropping an intermediate `PerceusPtr<Record>`.
emitScalarizedFoldRecordLet
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
  -> NeutralExpr
  -> Maybe LoopContext
  -> Boolean
  -> Maybe String
emitScalarizedFoldRecordLet emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive letName fSpec contBody contMbLoop contInEff =
  let stepPair = case inlineFoldStepFn currentMod reuseContext.localFoldStepFns fSpec.fn of
        Just r | not fSpec.isRight -> Just r
        _ -> extractFoldStep2 fSpec.fn
  in case stepPair, stripCodegenWrappers fSpec.init of
    Just (Tuple params stepBody), NeutralExpr (Lit (LitRecord initProps))
      | not fSpec.isRight
      , Array.length initProps >= 1 && Array.length initProps <= 8 ->
          let
            fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fSpec.fn)
            accParam = fromMaybe "_" (Array.index params 0)
            elParam = fromMaybe "_" (Array.index params 1)
            elTy = fromMaybe Any (Array.index fnArgTys 1)
            elTyRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
            mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
            hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
              && Map.member "Data_Tuple_Tuple" aritiesMap
              && Map.member "Data_Maybe_Just" aritiesMap
              && Map.member "Data_Ord_ordString" aritiesMap
            fieldEntries = Array.mapWithIndex (\idx (Prop k v) ->
              let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                  varName = "__fl_r_" <> letName <> "_" <> sanitizeIdent k
              in { key: k, expr: v, ty: fTy, varName, lvl: Level (-920 - idx) }
            ) initProps
            fieldMap = Map.fromFoldable (map (\f -> Tuple f.key f) fieldEntries)
            uniqueKeys = Map.size fieldMap == Array.length fieldEntries
            accVarSet = Set.fromFoldable (map _.varName fieldEntries)
            noCollision = Array.all (\f ->
              not (Set.member f.varName (freeVariables stepBody))
                && not (Set.member f.varName (boundNames stepBody))
                && not (Set.member f.varName (freeVariables contBody))
                && not (Set.member f.varName (boundNames contBody))
            ) fieldEntries
            rewriteRecProps targetVar e@(NeutralExpr syn) = case syn of
              Typed ty inner -> case stripCodegenWrappers inner of
                NeutralExpr (Accessor base (GetProp k))
                  | localVarName base == Just targetVar
                  , Just f <- Map.lookup k fieldMap ->
                      Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl))))
                _ -> map (\i' -> NeutralExpr (Typed ty i')) (rewriteRecProps targetVar inner)
              Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (rewriteRecProps targetVar inner)
              Accessor base (GetProp k)
                | localVarName base == Just targetVar ->
                    map (\f -> NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))) (Map.lookup k fieldMap)
              Local mbId lvl ->
                let nm = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in if nm == targetVar then Nothing else Just e
              Var _ -> Just e
              CtorDef _ _ _ _ -> Just e
              PrimUndefined -> Just e
              Fail _ -> Just e
              Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse (rewriteRecProps targetVar) xs)
              Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteRecProps targetVar v)) ps)
              Lit _ -> Just e
              Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (rewriteRecProps targetVar base)
              Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> rewriteRecProps targetVar base <*> traverse (\(Prop k v) -> map (Prop k) (rewriteRecProps targetVar v)) ps
              App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> rewriteRecProps targetVar fn <*> traverse (rewriteRecProps targetVar) args
              UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> rewriteRecProps targetVar fn <*> traverse (rewriteRecProps targetVar) args
              PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (rewriteRecProps targetVar a)
              PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> rewriteRecProps targetVar a <*> rewriteRecProps targetVar b
              CtorSaturated q ct tn cn fields -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (rewriteRecProps targetVar v)) fields)
              Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> rewriteRecProps targetVar c <*> rewriteRecProps targetVar b) pairs <*> rewriteRecProps targetVar def
              Let lId lLvl lVal lBody ->
                let lName = case lId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lLvl)
                in if lName == targetVar then map (\v' -> NeutralExpr (Let lId lLvl v' lBody)) (rewriteRecProps targetVar lVal)
                   else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteRecProps targetVar lVal <*> rewriteRecProps targetVar lBody
              EffectPure inner -> map (NeutralExpr <<< EffectPure) (rewriteRecProps targetVar inner)
              EffectBind lId lLvl lVal lBody ->
                let lName = case lId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lLvl)
                in if lName == targetVar then map (\v' -> NeutralExpr (EffectBind lId lLvl v' lBody)) (rewriteRecProps targetVar lVal)
                   else (\v' b' -> NeutralExpr (EffectBind lId lLvl v' b')) <$> rewriteRecProps targetVar lVal <*> rewriteRecProps targetVar lBody
              _ -> if not (Set.member targetVar (freeVariables e)) then Just e else Nothing
            replaceFoldStep2Body rem fExpr newBody = case fExpr of
              NeutralExpr (Typed ty inner) -> NeutralExpr (Typed ty (replaceFoldStep2Body rem inner newBody))
              NeutralExpr (Syn.TypeApp inner t) -> NeutralExpr (Syn.TypeApp (replaceFoldStep2Body rem inner newBody) t)
              NeutralExpr (Abs ps inner) ->
                let k = NonEmptyArray.length ps
                in if k >= rem then NeutralExpr (Abs ps newBody)
                   else NeutralExpr (Abs ps (replaceFoldStep2Body (rem - k) inner newBody))
              NeutralExpr (UncurriedAbs ps inner) ->
                let k = Array.length ps
                in if k >= rem then NeutralExpr (UncurriedAbs ps newBody)
                   else NeutralExpr (UncurriedAbs ps (replaceFoldStep2Body (rem - k) inner newBody))
              _ -> fExpr
            rewriteNestedFold curAcc e = case stripCodegenWrappers e of
              NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
                Just (FoldArray r) | not r.isRight, localVarName r.init == Just curAcc -> Just { fFn, isUncurried: false, r }
                _ -> Nothing
              NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
                Just (FoldArray r) | not r.isRight, localVarName r.init == Just curAcc -> Just { fFn, isUncurried: true, r }
                _ -> Nothing
              _ -> Nothing
            rewriteBodyLeaves e = rewriteBodyLeavesFor accParam e
            rewriteBodyLeavesFor curAcc e = case rewriteNestedFold curAcc e of
              Just nf -> case extractFoldStep2 nf.r.fn of
                Just (Tuple inPs inBody)
                  | Just inAcc <- Array.index inPs 0
                  , Just inEl <- Array.index inPs 1
                  , inAcc /= "_"
                  , not (Set.member inAcc accVarSet)
                  , not (Set.member inEl accVarSet) -> do
                      rwInArr <- rewriteRecProps curAcc nf.r.arr
                      rwInBody <- rewriteBodyLeavesFor inAcc inBody
                      let rwInFn = replaceFoldStep2Body 2 nf.r.fn rwInBody
                          initSentinel = NeutralExpr (Local (Just (Ident accParam)) (Level (-924)))
                      pure $ if nf.isUncurried
                        then NeutralExpr (UncurriedApp nf.fFn [ rwInFn, initSentinel, rwInArr ])
                        else NeutralExpr (App nf.fFn (NonEmptyArray.cons' rwInFn [ initSentinel, rwInArr ]))
                _ -> Nothing
              Nothing -> case stripCodegenWrappers e of
                NeutralExpr (Fail _) -> Just e
                NeutralExpr (Local _ _) | localVarName e == Just curAcc -> Just (NeutralExpr (Local (Just (Ident accParam)) (Level (-924))))
                NeutralExpr (Lit (LitRecord outProps))
                  | Array.length outProps == Array.length fieldEntries
                  , Array.all (\(Prop k _) -> Map.member k fieldMap) outProps ->
                      map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteRecProps curAcc v)) outProps)
                NeutralExpr (Update base outProps)
                  | localVarName base == Just curAcc
                  , Array.all (\(Prop k _) -> Map.member k fieldMap) outProps ->
                      let updMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) outProps)
                      in map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\f ->
                           case Map.lookup f.key updMap of
                             Just v -> map (Prop f.key) (rewriteRecProps curAcc v)
                             Nothing -> Just (Prop f.key (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))))
                         ) fieldEntries)
                NeutralExpr (Branch pairs def) ->
                  (\ps' d' -> NeutralExpr (Branch ps' d'))
                    <$> traverse (\(Pair c b) -> Pair <$> rewriteRecProps curAcc c <*> rewriteBodyLeavesFor curAcc b) pairs
                    <*> rewriteBodyLeavesFor curAcc def
                NeutralExpr (Let lId lLvl lVal lBody) ->
                  let lName = case lId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lLvl)
                  in if lName == curAcc then Nothing
                     else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteRecProps curAcc lVal <*> rewriteBodyLeavesFor curAcc lBody
                _ -> Nothing
            onlyAdtBorrowStep targetVar = go
              where
              go e = case stripCodegenWrappers e of
                NeutralExpr (PrimOp (Op1 (OpIsTag _) a))
                  | localVarName a == Just targetVar -> true
                NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _))
                  | localVarName base == Just targetVar -> true
                NeutralExpr (App f as)
                  | Just fNm <- directCallName currentMod f
                  , Just ab <- Map.lookup fNm reuseContext.adtBorrowFns
                  , not ab.rcBorrow ->
                      Array.all (\(Tuple idx a) -> if idx == ab.paramIdx && localVarName a == Just targetVar then true else go a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
                NeutralExpr (Local mbId lvl) ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                  in nm /= targetVar
                _ -> Array.all go (exprChildren e)
            onlyRecordPropStep targetVar = go
              where
              go e = case stripCodegenWrappers e of
                NeutralExpr (Accessor base (GetProp _))
                  | localVarName base == Just targetVar -> true
                NeutralExpr (Local mbId lvl) ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                  in nm /= targetVar
                _ -> Array.all go (exprChildren e)
          in if accParam == "_" || not uniqueKeys || not noCollision then Nothing
             else do
               rwStep <- rewriteBodyLeaves stepBody
               rwCont <- rewriteRecProps letName contBody
               let
                 contOuterFree = Set.delete letName (freeVariables contBody)
                 foldAlive = Set.union alive contOuterFree
                 linearFieldMap = Map.fromFoldable $ Array.mapMaybe (\f ->
                   localVarName f.expr >>= \srcNm -> map (Tuple f.varName) (Map.lookup srcNm reuseContext.linearLoopMaps)
                 ) fieldEntries
                 queueFieldMap = Map.fromFoldable $ Array.mapMaybe (\f ->
                   localVarName f.expr >>= \srcNm -> map (Tuple f.varName) (Map.lookup srcNm reuseContext.twoListQueues)
                 ) fieldEntries
                 strMapFields =
                   if hasMapAdt then
                     Map.fromFoldable $ Array.mapMaybe (\f ->
                       if not (Map.member f.varName linearFieldMap)
                          && codegenExprTypeWithValueEnums valueEnums currentMod false f.ty == mapRustRepr
                          && isLinearStringMapRecField currentMod reuseContext.localOrdKinds accParam f.key f.varName rwStep
                       then Just (Tuple f.varName { kind: LinearStringMap, varName: "__fl_sm_" <> f.varName })
                       else Nothing
                     ) fieldEntries
                   else Map.empty
                 strMapFieldSet = Map.keys strMapFields
                 borrowStrEl = unwrapType elTy == String && elParam /= "_"
                   && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing elParam rwStep
                 borrowAdtTy =
                   if not borrowStrEl && elParam /= "_"
                      && String.indexOf (Pattern "std::rc::Rc<") elTyRepr == Just 0
                      && onlyAdtBorrowStep elParam rwStep
                   then
                     let inner0 = SCU.drop 12 elTyRepr
                     in if SCU.takeRight 1 inner0 == ">" then Just (SCU.dropRight 1 inner0) else Nothing
                   else Nothing
                 borrowRecordEl =
                   not borrowStrEl && isNothing borrowAdtTy && elParam /= "_"
                     && elTyRepr == "crate::UnknownType"
                     && onlyRecordPropStep elParam rwStep
                 cleanedReuse = reuseContext
                   { borrowedStrVars = if borrowStrEl then Set.insert elParam (Set.delete accParam reuseContext.borrowedStrVars) else Set.delete elParam (Set.delete accParam reuseContext.borrowedStrVars)
                   , borrowedAdtVars = if isJust borrowAdtTy then Set.insert elParam (Set.delete accParam reuseContext.borrowedAdtVars) else Set.delete elParam (Set.delete accParam reuseContext.borrowedAdtVars)
                   , linearLoopMaps = Map.union strMapFields (Map.union linearFieldMap reuseContext.linearLoopMaps)
                   , twoListQueues = Map.union queueFieldMap reuseContext.twoListQueues
                   }
                 contReuse = reuseContext
                   { linearLoopMaps = Map.union linearFieldMap reuseContext.linearLoopMaps
                   , twoListQueues = Map.union queueFieldMap reuseContext.twoListQueues
                   }
                 boxToFold ty curB curA e =
                   let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curA false e
                       act = inferTypeExpr currentMod aritiesMap globalClassFields curB e
                   in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
                 arrCode = boxToFold Any bound (Set.union foldAlive (freeVariables fSpec.fn)) fSpec.arr
                 initFrees = map (\f -> freeVariables f.expr) fieldEntries
                 initBinds = String.joinWith "" (Array.mapWithIndex (\i f ->
                   if Map.member f.varName linearFieldMap || Map.member f.varName queueFieldMap then ""
                   else
                     let subF = Array.drop (i + 1) initFrees
                         iAlive = Set.union foldAlive (Set.union (freeVariables fSpec.fn) (Set.union (freeVariables fSpec.arr) (Array.foldl Set.union Set.empty subF)))
                         iCode = boxToFold f.ty bound iAlive f.expr
                         tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                     in case Map.lookup f.varName strMapFields of
                       Just lm ->
                         "    let __fl_sm_init_" <> show i <> ": " <> tyStr <> " = " <> iCode <> ";\n" <>
                         "    let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearStringMap = " <> mapPrefix <> "__PurustLinearStringMap::from_map(__fl_sm_init_" <> show i <> ".as_ref());\n" <>
                         "    drop(__fl_sm_init_" <> show i <> ");\n"
                       Nothing ->
                         "    let mut " <> f.varName <> ": " <> tyStr <> " = " <> iCode <> ";\n"
                 ) fieldEntries)
                 postLoopMat = String.joinWith "" (Array.mapMaybe (\f ->
                   map (\lm ->
                     let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                     in "    let mut " <> f.varName <> ": " <> tyStr <> " = " <> lm.varName <> ".into_map();\n"
                   ) (Map.lookup f.varName strMapFields)
                 ) fieldEntries)
                 scalarBound0 = Array.foldl (\b f -> Map.insert f.varName f.ty b) bound fieldEntries
                 scalarLoopBound = if elParam /= "_" then Map.insert elParam elTy scalarBound0 else scalarBound0
                 scalarOuterFree = Set.difference (Set.delete elParam (freeVariables rwStep)) accVarSet
                 scalarLoopAlive = Set.difference (Set.delete elParam (Set.union foldAlive scalarOuterFree)) accVarSet
                 emitLeafUpdate curCtx curBound curAlive leafExpr = case rewriteNestedFold accParam leafExpr of
                   Just nf -> case extractFoldStep2 nf.r.fn of
                     Just (Tuple inPs inBody) ->
                       let inEl = fromMaybe "_" (Array.index inPs 1)
                           inFnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound nf.r.fn)
                           inElTy0 = fromMaybe Any (Array.index inFnArgTys 1)
                           inArrTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound nf.r.arr)
                           inElTy = if unwrapType inElTy0 == Any then case inArrTy of
                             Array inner -> inner
                             _ -> Any
                           else inElTy0
                           inElCapturedByClosure target = goCap
                             where
                             goCap ce =
                               if not (Set.member target (freeVariables ce)) then false
                               else if isEffectNode ce then true
                               else case stripCodegenWrappers ce of
                                 NeutralExpr (Abs _ _) -> true
                                 NeutralExpr (UncurriedAbs _ _) -> true
                                 NeutralExpr (UncurriedEffectAbs _ _) -> true
                                 NeutralExpr (LetRec _ _ _) -> true
                                 _ -> Array.any goCap (exprChildren ce)
                           inBorrowStr = unwrapType inElTy == String && inEl /= "_"
                             && not (inElCapturedByClosure inEl inBody)
                           inArrRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound (Set.union accVarSet (Set.union curAlive (freeVariables inBody))) false nf.r.arr
                           inArrAct = inferTypeExpr currentMod aritiesMap globalClassFields curBound nf.r.arr
                           inArrCode = boxUnbox renames valueEnums globalClassFields currentMod Any inArrAct inArrRaw
                           inCtx = curCtx
                             { borrowedStrVars = if inBorrowStr then Set.insert inEl curCtx.borrowedStrVars else Set.delete inEl curCtx.borrowedStrVars
                             , borrowedAdtVars = Set.delete inEl curCtx.borrowedAdtVars
                             , stackStrVars = Set.delete inEl curCtx.stackStrVars
                             }
                           inBound = if inEl /= "_" then Map.insert inEl inElTy curBound else curBound
                           inOuterFree = Set.difference (Set.delete inEl (freeVariables inBody)) accVarSet
                           inAlive = Set.difference (Set.delete inEl (Set.union curAlive inOuterFree)) accVarSet
                           inBodyCode = emitLeafUpdate inCtx inBound inAlive inBody
                           inBindBoxed = if inEl /= "_" then "let mut " <> inEl <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod inElTy Any "__fl_in_el" <> "; " else ""
                       in if inBorrowStr then
                            "{ let __fl_in_arr = " <> inArrCode <> "; if let std::option::Option::Some(__fl_in_sl) = __fl_in_arr.boxed_array_slice_now() { for __fl_in_el in __fl_in_sl.iter() { let mut " <> inEl <> ": &str = (__fl_in_el).unwrap_string_ref(); " <> inBodyCode <> " } } else { for __fl_in_el in __fl_in_arr.array_iter() { let __fl_in_own = (__fl_in_el).into_string(); let mut " <> inEl <> ": &str = __fl_in_own.as_str(); " <> inBodyCode <> " } } }"
                          else if unwrapType inElTy == Int then
                            "{ let __fl_in_arr = " <> inArrCode <> "; match purust_core::IntItems::from(&__fl_in_arr) { purust_core::IntItems::Ints32(__sl) => { for &__el32 in __sl.iter() { " <> (if inEl /= "_" then "let mut " <> inEl <> ": i64 = __el32 as i64; " else "") <> inBodyCode <> " } } purust_core::IntItems::Ints(__sl) => { for &__el64 in __sl.iter() { " <> (if inEl /= "_" then "let mut " <> inEl <> ": i64 = __el64; " else "") <> inBodyCode <> " } } _ => { for __fl_in_el in __fl_in_arr.array_iter() { " <> inBindBoxed <> inBodyCode <> " } } } }"
                          else
                            "{ let __fl_in_arr = " <> inArrCode <> "; for __fl_in_el in __fl_in_arr.array_iter() { " <> inBindBoxed <> inBodyCode <> " } }"
                     Nothing -> ""
                   Nothing -> case stripCodegenWrappers leafExpr of
                     NeutralExpr (Fail _) -> "unreachable!();"
                     NeutralExpr (Local _ _) | localVarName leafExpr == Just accParam -> ""
                     NeutralExpr (Lit (LitRecord outProps)) ->
                       let propMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) outProps)
                           orderedExprs = map (\f -> fromMaybe f.expr (Map.lookup f.key propMap)) fieldEntries
                           eFrees = map freeVariables orderedExprs
                           allLeafFvs = Array.foldl Set.union Set.empty eFrees
                           perField = Array.mapWithIndex (\i f ->
                             let exprI = fromMaybe f.expr (Array.index orderedExprs i)
                                 unchanged = localVarName exprI == Just f.varName
                                 subF = Array.drop (i + 1) eFrees
                                 aAlive = Set.union curAlive (Array.foldl Set.union Set.empty subF)
                             in if unchanged then { prep: "", apply: "" }
                                else case Map.lookup f.varName linearFieldMap of
                                  Just lm ->
                                    fromMaybe { prep: "", apply: "" } (emitLinearMapUpdate emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound aAlive lm ("fld_" <> show i) exprI)
                                  Nothing -> case Map.lookup f.varName queueFieldMap, Map.lookup f.varName strMapFields of
                                    Just ql, _ ->
                                      case emitTwoListQueueUpdate emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound aAlive ql ("fld_" <> show i) exprI of
                                        Just upd -> upd
                                        Nothing -> { prep: "", apply: "" }
                                    Nothing, Just lm ->
                                      emitLinearStringMapChain emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound (Set.union curAlive allLeafFvs) (Set.delete f.varName strMapFieldSet) f.varName lm.varName ("flr_" <> show i) exprI
                                    Nothing, Nothing ->
                                      let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound aAlive false exprI
                                          ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound exprI
                                          code = boxUnbox renames valueEnums globalClassFields currentMod f.ty ty raw
                                          tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                                      in { prep: "let __fl_nx_" <> show i <> ": " <> tyStr <> " = " <> code <> "; "
                                         , apply: f.varName <> " = __fl_nx_" <> show i <> "; "
                                         }
                           ) fieldEntries
                       in "{ " <> String.joinWith "" (map _.prep perField) <> String.joinWith "" (map _.apply perField) <> "}"
                     NeutralExpr (Branch pairs def) ->
                       let pArr = NonEmptyArray.toArray pairs
                           emitBranches idx = case Array.index pArr idx of
                             Nothing -> emitLeafUpdate curCtx curBound curAlive def
                             Just (Pair cond arm) ->
                               let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) pArr)))
                                   cAlive = Set.union accVarSet (Set.union curAlive restFvs)
                                   cRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound cAlive false cond
                                   cTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                                   cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                               in "if " <> cCode <> " { " <> emitLeafUpdate curCtx curBound curAlive arm <> " } else { " <> emitBranches (idx + 1) <> " }"
                       in emitBranches 0
                     NeutralExpr (Let lId lLvl lVal lBody) ->
                       let lName = case lId of
                             Just (Ident n) -> sanitizeIdent n
                             Nothing -> "lvl_" <> show (unwrap lLvl)
                           vAlive = Set.union accVarSet (Set.union curAlive (freeVariables lBody))
                       in case tryEmitFusedLetLeaf emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound vAlive lName lVal lBody (\nb b -> emitLeafUpdate curCtx nb curAlive b) of
                         Just fused -> fused
                         Nothing ->
                           let vRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive false lVal
                               vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                               nextBound = Map.insert lName vTy curBound
                               nextCtx = curCtx { borrowedStrVars = Set.delete lName curCtx.borrowedStrVars, stackStrVars = Set.delete lName curCtx.stackStrVars }
                           in "{ let mut " <> lName <> " = " <> vRaw <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                     _ -> ""
                 updateCode = emitLeafUpdate cleanedReuse scalarLoopBound scalarLoopAlive rwStep
                 intBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fl_el;\n" else ""
                 numBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": f64 = __fl_el;\n" else ""
                 boxedBindEl = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" else ""
                 strSliceBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": &str = (__fl_el).unwrap_string_ref();\n" else ""
                 strOwnedBindEl = if elParam /= "_" then "            let __fl_s_owned = (__fl_el).into_string();\n            let mut " <> elParam <> ": &str = __fl_s_owned.as_str();\n" else ""
                 sliceBindEl = if elParam /= "_" then "            let " <> elParam <> " = __fl_el;\n" else ""
                 loopBodyCode =
                   if unwrapType elTy == Int then
                     "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                     "        purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                     "            for &__fl_el32 in __fl_ints.iter() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                     intBindEl <>
                     "                " <> updateCode <> "\n            }\n        }\n" <>
                     "        purust_core::IntItems::Ints(__fl_ints) => {\n" <>
                     "            for &__fl_el in __fl_ints.iter() {\n" <>
                     intBindEl <>
                     "                " <> updateCode <> "\n            }\n        }\n" <>
                     "        _ => {\n" <>
                     "            for __fl_el in __fl_arr.array_iter() {\n" <>
                     boxedBindEl <>
                     "                " <> updateCode <> "\n            }\n        }\n    }\n"
                   else if unwrapType elTy == Number then
                     "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                     "        purust_core::IntItems::Numbers(__fl_nums) => {\n" <>
                     "            for &__fl_el in __fl_nums.iter() {\n" <>
                     numBindEl <>
                     "                " <> updateCode <> "\n            }\n        }\n" <>
                     "        _ => {\n" <>
                     "            for __fl_el in __fl_arr.array_iter() {\n" <>
                     boxedBindEl <>
                     "                " <> updateCode <> "\n            }\n        }\n    }\n"
                   else case borrowAdtTy of
                     Just adtTyStr ->
                       "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                       "        for __fl_el in __fl_slice.iter() {\n" <>
                       "            let " <> elParam <> ": &" <> adtTyStr <> " = (__fl_el).unwrap_class::<" <> adtTyStr <> ">();\n" <>
                       "            " <> updateCode <> "\n        }\n" <>
                       "    } else {\n" <>
                       "        for __fl_el in __fl_arr.array_iter() {\n" <>
                       "            let __fl_adt_owned = (__fl_el).unwrap_class_shared::<" <> adtTyStr <> ">();\n" <>
                       "            let " <> elParam <> ": &" <> adtTyStr <> " = __fl_adt_owned.as_ref();\n" <>
                       "            " <> updateCode <> "\n        }\n    }\n"
                     Nothing -> if borrowStrEl then
                       "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                       "        for __fl_el in __fl_slice.iter() {\n" <>
                       strSliceBindEl <>
                       "            " <> updateCode <> "\n        }\n" <>
                       "    } else {\n" <>
                       "        for __fl_el in __fl_arr.array_iter() {\n" <>
                       strOwnedBindEl <>
                       "            " <> updateCode <> "\n        }\n    }\n"
                     else if borrowRecordEl then
                       "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                       "        for __fl_el in __fl_slice.iter() {\n" <>
                       sliceBindEl <>
                       "            " <> updateCode <> "\n        }\n" <>
                       "    } else {\n" <>
                       "        for __fl_el in __fl_arr.array_iter() {\n" <>
                       boxedBindEl <>
                       "            " <> updateCode <> "\n        }\n    }\n"
                     else
                       "    for __fl_el in __fl_arr.array_iter() {\n" <>
                       boxedBindEl <>
                       "        " <> updateCode <> "\n    }\n"
                 mbBorrowedLookupArr =
                   case stripCodegenWrappers fSpec.arr of
                     NeutralExpr (Let mbId lvl lVal lBody) ->
                       let lNm = case mbId of
                             Just (Ident s) -> sanitizeIdent s
                             Nothing -> "lvl_" <> show (unwrap lvl)
                           hasMapAdt' = Map.member "Data_Map_Internal_Node" aritiesMap
                             && Map.member "Data_Tuple_Tuple" aritiesMap
                             && Map.member "Data_Maybe_Just" aritiesMap
                             && Map.member "Data_Ord_ordInt" aritiesMap
                           lCall = case stripCodegenWrappers lVal of
                             NeutralExpr (App lFn lArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt' true lFn (NonEmptyArray.toArray lArgs)
                             NeutralExpr (UncurriedApp lFn lArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt' true lFn lArgs
                             _ -> Nothing
                       in case lCall of
                         Just (MapLookup { keyKind: Just OrdInt, key: lkExpr, map: lmExpr })
                           | Just mNm <- localVarName lmExpr
                           , Just lm <- Map.lookup mNm reuseContext.linearLoopMaps
                           , lm.kind == LinearIntMap || lm.kind == LinearRoDenseIntMap
                           , Just br <- extractFusedPeekBranch lNm "__fl_lk_v" lBody
                           , localVarName br.justArm == Just "__fl_lk_v"
                           , NeutralExpr (Lit (LitArray [])) <- stripCodegenWrappers br.nothingArm ->
                               Just { lkExpr, lm }
                         _ -> Nothing
                     _ -> Nothing
                 arrLoopWrap = case mbBorrowedLookupArr of
                   Just { lkExpr, lm } ->
                     let kCode = boxToFold Int bound (Set.union foldAlive (freeVariables fSpec.fn)) lkExpr
                         refLoopBody =
                           if unwrapType elTy == Int then
                             "        match purust_core::IntItems::from(__fl_arr_ref) {\n" <>
                             "            purust_core::IntItems::Ints32(__fl_ints) => {\n" <>
                             "                for &__fl_el32 in __fl_ints.iter() {\n                    let __fl_el: i64 = __fl_el32 as i64;\n" <>
                             intBindEl <>
                             "                    " <> updateCode <> "\n                }\n            }\n" <>
                             "            purust_core::IntItems::Ints(__fl_ints) => {\n" <>
                             "                for &__fl_el in __fl_ints.iter() {\n" <>
                             intBindEl <>
                             "                    " <> updateCode <> "\n                }\n            }\n" <>
                             "            _ => {\n" <>
                             "                for __fl_el in __fl_arr_ref.array_iter() {\n" <>
                             boxedBindEl <>
                             "                    " <> updateCode <> "\n                }\n            }\n        }\n"
                           else
                             "        for __fl_el in __fl_arr_ref.array_iter() {\n" <>
                             boxedBindEl <>
                             "            " <> updateCode <> "\n        }\n"
                     in "    let __fl_lk_k: i64 = " <> kCode <> ";\n    if let std::option::Option::Some(__fl_arr_ref) = " <> lm.varName <> ".get(&__fl_lk_k) {\n" <> refLoopBody <> "    }\n"
                   Nothing ->
                     "    let __fl_arr = " <> arrCode <> ";\n" <> loopBodyCode
                 contCode = emitExpr renames valueEnums currentMod allZeroArity contReuse contMbLoop aritiesMap globalClassFields scalarBound0 alive contInEff rwCont
               pure ("{\n" <> initBinds <> arrLoopWrap <> postLoopMat <> "    " <> contCode <> "\n}")
    _, _ -> Nothing

emitTupleMapBatchPipeline
  :: EmitExprFn -> Boolean
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> TupleMapBatchPipeline
  -> String
emitTupleMapBatchPipeline emitExpr asFlatVec renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe =
  let
    mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
    tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
    mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
    tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
    boxTo ty curB curA e =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curA false e
          act = inferTypeExpr currentMod aritiesMap globalClassFields curB e
      in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
    stepFreeVars = case _ of
      BatchAlterTuple s ->
        Set.unions
          [ freeVariables s.arr
          , fromMaybe Set.empty (map (\e -> Set.delete s.fieldVar (freeVariables e)) s.someArm)
          , fromMaybe Set.empty (map freeVariables s.noneArm)
          ]
      BatchCondDeleteTuple s ->
        Set.union (freeVariables s.arr) (Set.delete s.accParam (Set.delete s.elParam (freeVariables s.cond)))
    isEmptyInit e = case stripCodegenWrappers e of
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "empty"))) -> true
      NeutralExpr (Var (Qualified Nothing (Ident "empty"))) | currentMod == "Data_Map_Internal" -> true
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Map.Internal")) _) _ _ (Ident "Leaf") []) -> true
      _ -> false
    emptyInit = isEmptyInit pipe.init
    matchArraySliceCall e = case stripCodegenWrappers e of
      NeutralExpr (UncurriedApp f [ s, en, b ]) | directCallName currentMod f == Just "Data_Array_sliceImpl" ->
        Just { start: s, end: en, base: b }
      NeutralExpr (App f as)
        | directCallName currentMod f == Just "Data_Array_sliceImpl"
        , [ s, en, b ] <- NonEmptyArray.toArray as ->
            Just { start: s, end: en, base: b }
      _ -> Nothing
    stepArrExpr = case _ of
      BatchAlterTuple r -> r.arr
      BatchCondDeleteTuple r -> r.arr
    stepSlices = map (\s -> matchArraySliceCall (stepArrExpr s)) pipe.steps
    allStepFvs = Array.foldl (\acc s -> Set.union acc (stepFreeVars s)) Set.empty pipe.steps
    initCode = boxTo mapTy bound (Set.union alive allStepFvs) pipe.init
    arrFrees = map stepFreeVars pipe.steps
    arrDecls = String.joinWith "" (Array.mapWithIndex (\i s ->
      let subF = Array.drop (i + 1) arrFrees
          aAlive = Set.union alive (Array.foldl Set.union Set.empty subF)
      in case Array.index stepSlices i of
        Just (Just sl) ->
          let sAlive = Set.unions [ aAlive, freeVariables sl.end, freeVariables sl.base ]
              eAlive = Set.union aAlive (freeVariables sl.base)
              sCode = boxTo Int bound sAlive sl.start
              eCode = boxTo Int bound eAlive sl.end
              bCode = boxTo Any bound aAlive sl.base
          in "    let __mb_s_" <> show i <> ": i64 = " <> sCode <> ";\n" <>
             "    let __mb_e_" <> show i <> ": i64 = " <> eCode <> ";\n" <>
             "    let __mb_base_" <> show i <> " = " <> bCode <> ";\n"
        _ ->
          let aCode = boxTo Any bound aAlive (stepArrExpr s)
          in "    let __mb_arr_" <> show i <> " = " <> aCode <> ";\n"
    ) pipe.steps)
    sliceCond =
      let pats = Array.mapWithIndex (\i mbSl ->
            case mbSl of
              Just _ -> "std::option::Option::Some(__mb_bslice_" <> show i <> ")"
              Nothing -> "std::option::Option::Some(__mb_slice_" <> show i <> ")"
          ) stepSlices
          exprs = Array.mapWithIndex (\i mbSl ->
            case mbSl of
              Just _ -> "__mb_base_" <> show i <> ".boxed_array_slice_now()"
              Nothing -> "__mb_arr_" <> show i <> ".boxed_array_slice_now()"
          ) stepSlices
      in "if let (" <> String.joinWith ", " pats <> ") = (" <> String.joinWith ", " exprs <> ")"
    fastSliceDecls = String.joinWith "" (Array.mapWithIndex (\i mbSl ->
      case mbSl of
        Just _ ->
          "        let __mb_slice_" <> show i <> " = { let __len = __mb_bslice_" <> show i <> ".len() as i64; let __lo = if __mb_s_" <> show i <> " < 0 { (__len + __mb_s_" <> show i <> ").max(0) } else { __mb_s_" <> show i <> ".min(__len) } as usize; let __hi = (if __mb_e_" <> show i <> " < 0 { (__len + __mb_e_" <> show i <> ").max(0) } else { __mb_e_" <> show i <> ".min(__len) } as usize).max(__lo); &__mb_bslice_" <> show i <> "[__lo..__hi] };\n"
        Nothing -> ""
    ) stepSlices)
    capExpr = case pipe.steps of
      [] -> "0"
      _ -> "__mb_slice_0.len()"
    tblValTy = if asFlatVec then "crate::UnknownType" else "(crate::UnknownType, crate::UnknownType)"
    initTblCode =
      if emptyInit then
        "        let mut __mb_tbl: std::collections::HashMap<(i64, " <> mapPrefix <> "__PurustFlatStrKey), " <> tblValTy <> ", purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(" <> capExpr <> ", Default::default());\n"
      else
        "        let mut __mb_tbl: std::collections::HashMap<(i64, " <> mapPrefix <> "__PurustFlatStrKey), " <> tblValTy <> ", purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(" <> capExpr <> ", Default::default());\n" <>
        "        " <> mapPrefix <> "__purust_map_visit_entries(__mb_init.as_ref(), &mut |__k, __v| {\n" <>
        "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__k.unwrap_class::<" <> tupleRust <> ">();\n" <>
        "            __mb_tbl.insert((__k0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__k1.unwrap_string_ref())), " <> (if asFlatVec then "__v.clone()" else "(__k.clone(), __v.clone())") <> ");\n" <>
        "        });\n"
    onlyAdtBorrowCond targetVar = go
      where
      go e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag _) a)) | localVarName a == Just targetVar -> true
        NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) | localVarName base == Just targetVar -> true
        NeutralExpr (App f as)
          | Just (MapIntrinsics.MapLookup info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
          , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
          , localVarName info.key == Just targetVar -> go info.map
        NeutralExpr (App f as)
          | Just (MapIntrinsics.MapMember info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
          , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
          , localVarName info.key == Just targetVar -> go info.map
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in nm /= targetVar
        _ -> Array.all go (exprChildren e)
    emitFastStep i = case _ of
      BatchAlterTuple s ->
        let someBound = Map.insert s.fieldVar Any bound
            emitArm armBound mbExpr = case mbExpr of
              Nothing -> "std::option::Option::None"
              Just e ->
                let aFree = Set.delete s.fieldVar (freeVariables e)
                    aAlive = Set.delete s.fieldVar (Set.union alive aFree)
                    raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound aAlive false e
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields armBound e
                in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
            someCode = emitArm someBound s.someArm
            noneCode = emitArm bound s.noneArm
            occTake = if asFlatVec then "std::mem::replace(__e.get_mut(), purust_core::Value::Unit)" else "std::mem::replace(&mut __e.get_mut().1, purust_core::Value::Unit)"
            occSet = if asFlatVec then "*__e.get_mut() = __nv;" else "__e.get_mut().1 = __nv;"
            vacIns = if asFlatVec then "__e.insert(__nv);" else "__e.insert((__fl_el.clone(), __nv));"
        in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
           "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
           "            match __mb_tbl.entry((__k0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__k1.unwrap_string_ref()))) {\n" <>
           "                std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
           "                    let mut " <> s.fieldVar <> " = " <> occTake <> ";\n" <>
           "                    match " <> someCode <> " {\n" <>
           "                        std::option::Option::Some(__nv) => { " <> occSet <> " }\n" <>
           "                        std::option::Option::None => { __e.remove(); }\n" <>
           "                    }\n" <>
           "                }\n" <>
           "                std::collections::hash_map::Entry::Vacant(__e) => {\n" <>
           "                    if let std::option::Option::Some(__nv) = " <> noneCode <> " {\n" <>
           "                        " <> vacIns <> "\n" <>
           "                    }\n" <>
           "                }\n" <>
           "            }\n" <>
           "        }\n"
      BatchCondDeleteTuple s ->
        let borrowEl = onlyAdtBorrowCond s.elParam s.cond
            lmKind = if asFlatVec then LinearTupleIntStrMapFlat else LinearTupleIntStrMap
            condReuse = reuseContext
              { linearLoopMaps = Map.insert s.accParam { kind: lmKind, varName: "__mb_tbl" } reuseContext.linearLoopMaps
              , borrowedAdtVars = if borrowEl then Set.insert s.elParam reuseContext.borrowedAdtVars else Set.delete s.elParam reuseContext.borrowedAdtVars
              }
            condBound = Map.insert s.elParam tupleTy (Map.insert s.accParam mapTy bound)
            condFree = Set.delete s.accParam (Set.delete s.elParam (freeVariables s.cond))
            condAlive = Set.delete s.accParam (Set.delete s.elParam (Set.union alive condFree))
            condRaw = emitExpr renames valueEnums currentMod allZeroArity condReuse Nothing aritiesMap globalClassFields condBound condAlive false s.cond
            condTy = inferTypeExpr currentMod aritiesMap globalClassFields condBound s.cond
            condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
            condTest = if s.deleteOnTrue then condCode else "!(" <> condCode <> ")"
            elBind = if borrowEl
              then "            let " <> s.elParam <> ": &" <> tupleRust <> " = (__fl_el).unwrap_class::<" <> tupleRust <> ">();\n"
              else "            let mut " <> s.elParam <> " = (__fl_el).unwrap_class_shared::<" <> tupleRust <> ">();\n"
        in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
           elBind <>
           "            if " <> condTest <> " {\n" <>
           "                let " <> tupleRust <> "::Tuple(ref __dk0, ref __dk1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
           "                __mb_tbl.remove(&(__dk0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__dk1.unwrap_string_ref())));\n" <>
           "            }\n" <>
           "        }\n"
    emitSlowStep i s =
      let accParam = case s of
            BatchAlterTuple r -> r.accParam
            BatchCondDeleteTuple r -> r.accParam
          elParam = case s of
            BatchAlterTuple r -> r.elParam
            BatchCondDeleteTuple r -> r.elParam
          stepBody = case s of
            BatchAlterTuple r -> r.stepBody
            BatchCondDeleteTuple r -> r.stepBody
          sBound = Map.insert elParam tupleTy (Map.insert accParam mapTy bound)
          sFree = Set.delete elParam (Set.delete accParam (freeVariables stepBody))
          sAlive = Set.delete elParam (Set.delete accParam (Set.union alive sFree))
          sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields sBound sAlive false stepBody
          sTy = inferTypeExpr currentMod aritiesMap globalClassFields sBound stepBody
          sFinal = boxUnbox renames valueEnums globalClassFields currentMod mapTy sTy sRaw
          slowArrPrep = case Array.index stepSlices i of
            Just (Just _) ->
              let arrPfx = if currentMod == "Data_Array" then "" else "Purs_Data_Array::"
              in "        let __mb_arr_" <> show i <> " = (" <> arrPfx <> "Data_Array_sliceImpl()).call_func3(crate::mk_int(__mb_s_" <> show i <> "), crate::mk_int(__mb_e_" <> show i <> "), __mb_base_" <> show i <> ");\n"
            _ -> ""
      in slowArrPrep <>
         "        for __fl_el in __mb_arr_" <> show i <> ".array_iter() {\n" <>
         "            let mut " <> accParam <> ": " <> mapRustRepr <> " = __fl_acc;\n" <>
         "            let mut " <> elParam <> " = (__fl_el).unwrap_class_shared::<" <> tupleRust <> ">();\n" <>
         "            __fl_acc = " <> sFinal <> ";\n" <>
         "        }\n"
    slowStepsCode = String.joinWith "" (Array.mapWithIndex emitSlowStep pipe.steps)
    fastReturn =
      if asFlatVec then
        "        __mb_tbl\n"
      else
        "        let mut __mb_pairs: Vec<(i64, u64, " <> mapPrefix <> "__PurustFlatStrKey, (crate::UnknownType, crate::UnknownType))> = __mb_tbl.into_iter().map(|((__k0, __k1), __kv)| { let __p8 = " <> mapPrefix <> "__purust_str_prefix8_be(__k1.as_str()); (__k0, __p8, __k1, __kv) }).collect();\n" <>
        "        __mb_pairs.sort_unstable_by(|__a, __b| __a.0.cmp(&__b.0).then_with(|| __a.1.cmp(&__b.1)).then_with(|| __a.2.as_str().cmp(__b.2.as_str())));\n" <>
        "        let mut __mb_out: Vec<(crate::UnknownType, crate::UnknownType)> = __mb_pairs.into_iter().map(|(_, _, _, __kv)| __kv).collect();\n" <>
        "        " <> mapPrefix <> "__purust_map_from_sorted_slice(&mut __mb_out)\n"
    slowReturn =
      if asFlatVec then
        "        let mut __mb_fb: std::collections::HashMap<(i64, " <> mapPrefix <> "__PurustFlatStrKey), crate::UnknownType, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(" <> mapPrefix <> "__purust_map_sz(__fl_acc.as_ref()) as usize, Default::default());\n" <>
        "        " <> mapPrefix <> "__purust_map_visit_entries(__fl_acc.as_ref(), &mut |__k, __v| {\n" <>
        "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__k.unwrap_class::<" <> tupleRust <> ">();\n" <>
        "            __mb_fb.insert((__k0.unwrap_int(), " <> mapPrefix <> "__PurustFlatStrKey::from_str(__k1.unwrap_string_ref())), __v.clone());\n" <>
        "        });\n" <>
        "        __mb_fb\n"
      else "        __fl_acc\n"
    initDecl = if emptyInit then "" else "    let __mb_init: " <> mapRustRepr <> " = " <> initCode <> ";\n"
    slowInit = if emptyInit then mapPrefix <> "Data_Map_Internal_empty()" else "__mb_init"
  in "{\n" <> initDecl <> arrDecls <>
     "    " <> sliceCond <> " {\n" <>
     fastSliceDecls <>
     initTblCode <>
     String.joinWith "" (Array.mapWithIndex emitFastStep pipe.steps) <>
     fastReturn <>
     "    } else {\n" <>
     "        let mut __fl_acc: " <> mapRustRepr <> " = " <> slowInit <> ";\n" <>
     slowStepsCode <>
     slowReturn <>
     "    }\n}"

emitFlatMapProducer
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
  -> String
  -> { kind :: FlatMapKind, source :: FlatMapSource }
  -> { decls :: String, expr :: String }
emitFlatMapProducer emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive bindName fm =
  case fm.source of
    FlatMapCall c ->
      { decls: ""
      , expr: fromMaybe "unreachable!()"
          (emitMapIntrinsicCallMode emitExpr (Just fm.kind) renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive Any c.fn c.args)
      }
    FlatMapTupleBatch pipe ->
      if fm.kind == FlatTupleBorrowedIntHashMap then
        emitTupleMapBatchBorrowedInt emitExpr bindName renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe
      else
        { decls: ""
        , expr: emitTupleMapBatchPipeline emitExpr true renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe
        }
    FlatMapIntInsertFold { elParam, arr, keyExpr, valExpr } ->
      let arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (Set.delete elParam (Set.union (freeVariables keyExpr) (freeVariables valExpr)))) false arr
          arrAct = inferTypeExpr currentMod aritiesMap globalClassFields bound arr
          arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any arrAct arrRaw
          elTy = case unwrapType arrAct of
            Array inner -> inner
            _ -> Any
          elBound = Map.insert elParam elTy bound
          stepReuse = shadowReuseVars [ elParam ] reuseContext
          valFvs = freeVariables valExpr
          kAlive = Set.delete elParam (Set.union alive valFvs)
          vAlive = Set.delete elParam alive
          elCaptured ce =
            if not (Set.member elParam (freeVariables ce)) then false
            else if isEffectNode ce then true
            else case stripCodegenWrappers ce of
              NeutralExpr (Abs _ _) -> true
              NeutralExpr (UncurriedAbs _ _) -> true
              NeutralExpr (UncurriedEffectAbs _ _) -> true
              NeutralExpr (LetRec _ _ _) -> true
              _ -> Array.any elCaptured (exprChildren ce)
          emitStep isBorrowedRef =
            let curReuse = if isBorrowedRef then stepReuse { borrowedRefValVars = Set.insert elParam stepReuse.borrowedRefValVars } else stepReuse
                kRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields elBound (Set.insert elParam kAlive) false keyExpr
                kCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields elBound keyExpr) kRaw
                vRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields elBound vAlive false valExpr
                vCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields elBound valExpr) vRaw
            in "__fmi_hm.insert(" <> kCode <> ", " <> vCode <> ");"
          canBorrowSlice = codegenExprTypeWithValueEnums valueEnums currentMod false elTy == "crate::UnknownType"
            && not (elCaptured keyExpr) && not (elCaptured valExpr)
      in { decls: ""
         , expr:
             "{\n" <>
             "        let __fmi_arr = " <> arrCode <> ";\n" <>
             "        let mut __fmi_hm: std::collections::HashMap<i64, crate::UnknownType, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(__fmi_arr.array_len(), Default::default());\n" <>
             (if canBorrowSlice then
               "        if let std::option::Option::Some(__fmi_sl) = __fmi_arr.boxed_array_slice_now() {\n" <>
               "            for __fmi_el in __fmi_sl.iter() {\n" <>
               "                let " <> elParam <> " = __fmi_el;\n" <>
               "                " <> emitStep true <> "\n" <>
               "            }\n" <>
               "        } else {\n" <>
               "            for __fmi_el in __fmi_arr.array_iter() {\n" <>
               "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fmi_el" <> ";\n" <>
               "                " <> emitStep false <> "\n" <>
               "            }\n" <>
               "        }\n"
              else
               "        for __fmi_el in __fmi_arr.array_iter() {\n" <>
               "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fmi_el" <> ";\n" <>
               "            " <> emitStep false <> "\n" <>
               "        }\n") <>
             "        __fmi_hm\n" <>
             "    }"
         }
    FlatMapForeignObjectFromArray { arr } ->
      let tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false arr
          act = inferTypeExpr currentMod aritiesMap globalClassFields bound arr
          arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any act raw
          kArr = "__fmk_" <> bindName <> "_arr"
          kSlow = "__fmk_" <> bindName <> "_slow"
      in { decls:
             "    let " <> kArr <> " = " <> arrCode <> ";\n" <>
             "    let mut " <> kSlow <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
         , expr:
             "{\n" <>
             "        let __fo_slice: &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr <> ".boxed_array_slice_now() { __s } else { " <> kSlow <> " = " <> kArr <> ".array_iter().collect(); &" <> kSlow <> " };\n" <>
             "        let mut __fo_entries: std::vec::Vec<(&str, &crate::UnknownType)> = std::vec::Vec::with_capacity(__fo_slice.len());\n" <>
             "        let mut __fo_idx: std::collections::HashMap<&str, usize, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(__fo_slice.len(), Default::default());\n" <>
             "        let mut __fo_has_ai: bool = false;\n" <>
             "        for __el in __fo_slice.iter() {\n" <>
             "            let " <> tupleRust <> "::Tuple(ref __k, ref __v) = *__el.unwrap_class::<" <> tupleRust <> ">();\n" <>
             "            let __ks = __k.unwrap_string_ref();\n" <>
             "            match __fo_idx.entry(__ks) {\n" <>
             "                std::collections::hash_map::Entry::Occupied(__e) => { __fo_entries[*__e.get()].1 = __v; }\n" <>
             "                std::collections::hash_map::Entry::Vacant(__e) => {\n" <>
             "                    if !__fo_has_ai && __ks.as_bytes().first().is_some_and(|__b| __b.is_ascii_digit()) {\n" <>
             "                        if __ks.parse::<u32>().ok().filter(|__n| *__n != u32::MAX && __n.to_string() == __ks).is_some() {\n" <>
             "                            __fo_has_ai = true;\n" <>
             "                        }\n" <>
             "                    }\n" <>
             "                    __e.insert(__fo_entries.len());\n" <>
             "                    __fo_entries.push((__ks, __v));\n" <>
             "                }\n" <>
             "            }\n" <>
             "        }\n" <>
             "        (__fo_entries, __fo_idx, __fo_has_ai)\n" <>
             "    }"
         }
    FlatMapStrUnionFold { init, arr, combine } ->
      let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
          mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
          mapRustRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
          boxTo ty curB curA e =
            let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curA false e
                act = inferTypeExpr currentMod aritiesMap globalClassFields curB e
            in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
          isEmptyInit e = case stripCodegenWrappers e of
            NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "empty"))) -> true
            NeutralExpr (Var (Qualified Nothing (Ident "empty"))) | currentMod == "Data_Map_Internal" -> true
            NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Map.Internal")) _) _ _ (Ident "Leaf") []) -> true
            _ -> false
          emptyInit = isEmptyInit init
          initCode = boxTo mapTy bound (Set.unions [ alive, freeVariables arr, freeVariables combine ]) init
          arrCode = boxTo Any bound (Set.union alive (freeVariables combine)) arr
          isIntVal = fm.kind == FlatStrIntBorrowedHashMap
          combCode =
            if isIntVal then case directCallName currentMod combine of
              Just "Data_Semiring_intAdd" ->
                { bind: "", ref: "|__a: i64, __b: i64| ((__a as i32).wrapping_add(__b as i32)) as i64" }
              Just "Data_Ring_intSub" ->
                { bind: "", ref: "|__a: i64, __b: i64| ((__a as i32).wrapping_sub(__b as i32)) as i64" }
              Just "Data_Semiring_intMul" ->
                { bind: "", ref: "|__a: i64, __b: i64| purust_core::int_mul(__a, __b)" }
              _ -> case extractDirectAbsParams 2 combine of
                Just (Tuple [ p0, p1 ] cBody) ->
                  let cb0 = if p0 /= "_" then Map.insert p0 Int bound else bound
                      cBound = if p1 /= "_" then Map.insert p1 Int cb0 else cb0
                      cFree = Set.delete p1 (Set.delete p0 (freeVariables cBody))
                      cAlive = Set.delete p1 (Set.delete p0 (Set.union alive cFree))
                      b0c = if p0 /= "_" then "let mut " <> p0 <> ": i64 = __a; " else ""
                      b1c = if p1 /= "_" then "let mut " <> p1 <> ": i64 = __b; " else ""
                      cRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields cBound cAlive false cBody
                      cTy = inferTypeExpr currentMod aritiesMap globalClassFields cBound cBody
                      cFinal = boxUnbox renames valueEnums globalClassFields currentMod Int cTy cRaw
                  in { bind: "", ref: "|__a: i64, __b: i64| -> i64 { " <> b0c <> b1c <> cFinal <> " }" }
                _ -> { bind: "", ref: "|__a: i64, __b: i64| ((__a as i32).wrapping_add(__b as i32)) as i64" }
            else case directCallName currentMod combine of
              Just "Data_Semiring_intAdd" ->
                { bind: "", ref: "|__a: crate::UnknownType, __b: crate::UnknownType| crate::mk_int(((__a.unwrap_int() as i32).wrapping_add(__b.unwrap_int() as i32)) as i64)" }
              _ -> case extractDirectAbsParams 2 combine of
                Just (Tuple [ p0, p1 ] cBody) ->
                  let cArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound combine)
                      p0Ty = fromMaybe Any (Array.index cArgTys 0)
                      p1Ty = fromMaybe Any (Array.index cArgTys 1)
                      cb0 = if p0 /= "_" then Map.insert p0 p0Ty bound else bound
                      cBound = if p1 /= "_" then Map.insert p1 p1Ty cb0 else cb0
                      cFree = Set.delete p1 (Set.delete p0 (freeVariables cBody))
                      cAlive = Set.delete p1 (Set.delete p0 (Set.union alive cFree))
                      b0c = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p0Ty Any "__a" <> "; " else "drop(__a); "
                      b1c = if p1 /= "_" then "let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p1Ty Any "__b" <> "; " else "drop(__b); "
                      cRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields cBound cAlive false cBody
                      cTy = inferTypeExpr currentMod aritiesMap globalClassFields cBound cBody
                      cFinal = boxUnbox renames valueEnums globalClassFields currentMod Any cTy cRaw
                  in { bind: "", ref: "|__a: crate::UnknownType, __b: crate::UnknownType| -> crate::UnknownType { " <> b0c <> b1c <> cFinal <> " }" }
                _ ->
                  let fC = boxTo (Func [ Any, Any ] Any) bound alive combine
                  in { bind: "let __mb_f = " <> fC <> "; ", ref: "|__a, __b| __mb_f(__a, __b)" }
          kInit = "__fmk_" <> bindName <> "_init"
          kArr = "__fmk_" <> bindName <> "_arr"
          kSlow = "__fmk_" <> bindName <> "_slow"
          initDecl = if emptyInit then "" else "    let " <> kInit <> ": " <> mapRustRepr <> " = " <> initCode <> ";\n"
          initCapExpr = if emptyInit then "0usize" else mapPrefix <> "__purust_map_sz(" <> kInit <> ".as_ref()) as usize"
          initFill = if emptyInit then "" else
            if isIntVal then
              "        " <> mapPrefix <> "__purust_map_visit_entries(" <> kInit <> ".as_ref(), &mut |__k, __v| { __mb_tbl.insert(__k.unwrap_string_ref(), __v.unwrap_int()); });\n"
            else
              "        " <> mapPrefix <> "__purust_map_visit_entries(" <> kInit <> ".as_ref(), &mut |__k, __v| { __mb_tbl.insert(__k.unwrap_string_ref(), __v.clone()); });\n"
          tblValType = if isIntVal then "i64" else "crate::UnknownType"
          entryCode =
            if isIntVal then
              "                match __mb_tbl.entry(__k.unwrap_string_ref()) {\n" <>
              "                    std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
              "                        *__e.get_mut() = __mb_comb(*__e.get(), __v.unwrap_int());\n" <>
              "                    }\n" <>
              "                    std::collections::hash_map::Entry::Vacant(__e) => { __e.insert(__v.unwrap_int()); }\n" <>
              "                }\n"
            else
              "                match __mb_tbl.entry(__k.unwrap_string_ref()) {\n" <>
              "                    std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
              "                        let __old = std::mem::replace(__e.get_mut(), purust_core::Value::Unit);\n" <>
              "                        *__e.get_mut() = __mb_comb(__old, __v.clone());\n" <>
              "                    }\n" <>
              "                    std::collections::hash_map::Entry::Vacant(__e) => { __e.insert(__v.clone()); }\n" <>
              "                }\n"
      in { decls:
             initDecl <>
             "    let " <> kArr <> " = " <> arrCode <> ";\n" <>
             "    let mut " <> kSlow <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
         , expr:
             "{\n" <>
             "        " <> combCode.bind <>
             "        let __mb_comb = " <> combCode.ref <> ";\n" <>
             "        let __fl_slice: &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr <> ".boxed_array_slice_now() { __s } else { " <> kSlow <> " = " <> kArr <> ".array_iter().collect(); &" <> kSlow <> " };\n" <>
             "        let __mb_cap = (" <> initCapExpr <> ").max(__fl_slice.len() / 2).min(512).max(64);\n" <>
             "        let mut __mb_tbl: std::collections::HashMap<&str, " <> tblValType <> ", purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(__mb_cap, Default::default());\n" <>
             initFill <>
             "        for __fl_el in __fl_slice.iter() {\n" <>
             "            let __mb_m = __fl_el.unwrap_class::<" <> mapPrefix <> "Map>();\n" <>
             "            " <> mapPrefix <> "__purust_map_visit_entries(__mb_m, &mut |__k, __v| {\n" <>
             entryCode <>
             "            });\n" <>
             "        }\n" <>
             "        __mb_tbl\n" <>
             "    }"
         }

emitLinearMapUpdate
  :: EmitExprFn -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> LinearLoopMapInfo
  -> String
  -> NeutralExpr
  -> Maybe { prep :: String, apply :: String }
emitLinearMapUpdate emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive lm tag expr =
  case matchLinearLoopMapUpdate currentMod reuseContext.localOrdKinds reuseContext.linearLoopMaps lm expr of
    Nothing -> Nothing
    Just LinearUpdSame -> Just { prep: "", apply: "" }
    Just (LinearUpdInsert key val) ->
      let kAlive = Set.union alive (freeVariables val)
          kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound kAlive false key
          kTy = inferTypeExpr currentMod aritiesMap globalClassFields bound key
          kCode = boxUnbox renames valueEnums globalClassFields currentMod Int kTy kRaw
      in case lm.kind of
        LinearIntSet ->
          Just
            { prep: "let __lm_k_" <> tag <> ": i64 = " <> kCode <> "; "
            , apply: lm.varName <> ".insert(__lm_k_" <> tag <> "); "
            }
        LinearIntMap ->
          let vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false val
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              vCode = boxUnbox renames valueEnums globalClassFields currentMod Any vTy vRaw
          in Just
            { prep: "let __lm_k_" <> tag <> ": i64 = " <> kCode <> "; let __lm_v_" <> tag <> " = " <> vCode <> "; "
            , apply: lm.varName <> ".insert(__lm_k_" <> tag <> ", __lm_v_" <> tag <> "); "
            }
        LinearIntFlagMap ->
          let mbFlagExpr = case stripCodegenWrappers val of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Tuple") [ Tuple _ bExpr, _ ]) -> Just bExpr
                NeutralExpr (App fn args) | directCallName currentMod fn == Just "Data_Tuple_Tuple", [ bExpr, _ ] <- NonEmptyArray.toArray args -> Just bExpr
                NeutralExpr (UncurriedApp fn [ bExpr, _ ]) | directCallName currentMod fn == Just "Data_Tuple_Tuple" -> Just bExpr
                _ -> Nothing
          in case mbFlagExpr of
            Just bExpr ->
              let fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false bExpr
                  fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound bExpr
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean fTy fRaw
              in Just
                { prep: "let __lm_k_" <> tag <> ": i64 = " <> kCode <> "; let __lm_f_" <> tag <> ": bool = " <> fCode <> "; "
                , apply: lm.varName <> ".set_flag(__lm_k_" <> tag <> ", __lm_f_" <> tag <> "); "
                }
            Nothing -> Nothing
        LinearStringMap ->
          let vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false val
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              vCode = boxUnbox renames valueEnums globalClassFields currentMod Any vTy vRaw
          in case localVarName key of
            Just kn | Set.member kn reuseContext.borrowedStrVars ->
              Just
                { prep: "let __lm_v_" <> tag <> " = " <> vCode <> "; "
                , apply: lm.varName <> ".insert_str(" <> kn <> ", __lm_v_" <> tag <> "); "
                }
            _ ->
              let ksCode = boxUnbox renames valueEnums globalClassFields currentMod String kTy kRaw
              in Just
                { prep: "let __lm_k_" <> tag <> ": String = " <> ksCode <> "; let __lm_v_" <> tag <> " = " <> vCode <> "; "
                , apply: lm.varName <> ".insert_owned(__lm_k_" <> tag <> ", __lm_v_" <> tag <> "); "
                }
        LinearTupleIntStrMap -> Nothing
        LinearTupleIntStrMapFlat -> Nothing
        LinearTupleIntStrMapBorrowedInt -> Nothing
        LinearRoDenseIntMap -> Nothing
        LinearRoStrHashMap -> Nothing
    Just (LinearUpdDelete key) ->
      if lm.kind == LinearRoDenseIntMap || lm.kind == LinearRoStrHashMap || lm.kind == LinearTupleIntStrMap || lm.kind == LinearTupleIntStrMapFlat || lm.kind == LinearTupleIntStrMapBorrowedInt then Nothing
      else if lm.kind == LinearStringMap then
        case localVarName key of
          Just kn | Set.member kn reuseContext.borrowedStrVars ->
            Just { prep: "", apply: lm.varName <> ".remove(" <> kn <> "); " }
          _ ->
            let kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false key
                kTy = inferTypeExpr currentMod aritiesMap globalClassFields bound key
                ksCode = boxUnbox renames valueEnums globalClassFields currentMod String kTy kRaw
            in Just
              { prep: "let __lm_k_" <> tag <> ": String = " <> ksCode <> "; "
              , apply: lm.varName <> ".remove(__lm_k_" <> tag <> ".as_str()); "
              }
      else
        let kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false key
            kTy = inferTypeExpr currentMod aritiesMap globalClassFields bound key
            kCode = boxUnbox renames valueEnums globalClassFields currentMod Int kTy kRaw
        in Just
          { prep: "let __lm_k_" <> tag <> ": i64 = " <> kCode <> "; "
          , apply: lm.varName <> ".remove(&__lm_k_" <> tag <> "); "
          }

-- | Emit a borrowed-key (`(i64, &str)`) unboxed-`i64`-value `HashMap` for a
-- | non-escaping `Map (Tuple Int String) Int` batch pipeline. Pinned slice
-- | keepers live outside the `let` binding so `&str` keys borrow directly from
-- | the source arrays with zero string copies, zero `Value` drops, and
-- | single-hash `entry()` conditional deletes.
emitTupleMapBatchBorrowedInt
  :: EmitExprFn -> String
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> TupleMapBatchPipeline
  -> { decls :: String, expr :: String }
emitTupleMapBatchBorrowedInt emitExpr bindName renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive pipe =
  let
    tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
    mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
    tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    boxTo ty curB curA e =
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curA false e
          act = inferTypeExpr currentMod aritiesMap globalClassFields curB e
      in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
    stepFreeVars = case _ of
      BatchAlterTuple s ->
        Set.unions
          [ freeVariables s.arr
          , fromMaybe Set.empty (map (\e -> Set.delete s.fieldVar (freeVariables e)) s.someArm)
          , fromMaybe Set.empty (map freeVariables s.noneArm)
          ]
      BatchCondDeleteTuple s ->
        Set.union (freeVariables s.arr) (Set.delete s.accParam (Set.delete s.elParam (freeVariables s.cond)))
    matchArraySliceCall e = case stripCodegenWrappers e of
      NeutralExpr (UncurriedApp f [ s, en, b ]) | directCallName currentMod f == Just "Data_Array_sliceImpl" ->
        Just { start: s, end: en, base: b }
      NeutralExpr (App f as)
        | directCallName currentMod f == Just "Data_Array_sliceImpl"
        , [ s, en, b ] <- NonEmptyArray.toArray as ->
            Just { start: s, end: en, base: b }
      _ -> Nothing
    stepArrExpr = case _ of
      BatchAlterTuple r -> r.arr
      BatchCondDeleteTuple r -> r.arr
    stepSlices = map (\s -> matchArraySliceCall (stepArrExpr s)) pipe.steps
    arrFrees = map stepFreeVars pipe.steps
    kArr i = "__fmk_" <> bindName <> "_arr_" <> show i
    kSlow i = "__fmk_" <> bindName <> "_slow_" <> show i
    kStart i = "__fmk_" <> bindName <> "_s_" <> show i
    kEnd i = "__fmk_" <> bindName <> "_e_" <> show i
    decls = String.joinWith "" (Array.mapWithIndex (\i s ->
      let subF = Array.drop (i + 1) arrFrees
          aAlive = Set.union alive (Array.foldl Set.union Set.empty subF)
      in case Array.index stepSlices i of
        Just (Just sl) ->
          let sAlive = Set.unions [ aAlive, freeVariables sl.end, freeVariables sl.base ]
              eAlive = Set.union aAlive (freeVariables sl.base)
              sCode = boxTo Int bound sAlive sl.start
              eCode = boxTo Int bound eAlive sl.end
              bCode = boxTo Any bound aAlive sl.base
          in "    let " <> kStart i <> ": i64 = " <> sCode <> ";\n" <>
             "    let " <> kEnd i <> ": i64 = " <> eCode <> ";\n" <>
             "    let " <> kArr i <> " = " <> bCode <> ";\n" <>
             "    let mut " <> kSlow i <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
        _ ->
          let aCode = boxTo Any bound aAlive (stepArrExpr s)
          in "    let " <> kArr i <> " = " <> aCode <> ";\n" <>
             "    let mut " <> kSlow i <> ": std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n"
    ) pipe.steps)
    sliceBind i = case Array.index stepSlices i of
      Just (Just _) ->
        "        let __mb_bslice_" <> show i <> ": &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr i <> ".boxed_array_slice_now() { __s } else { " <> kSlow i <> " = " <> kArr i <> ".array_iter().collect(); &" <> kSlow i <> " };\n" <>
        "        let __mb_slice_" <> show i <> ": &[crate::UnknownType] = { let __len = __mb_bslice_" <> show i <> ".len() as i64; let __lo = if " <> kStart i <> " < 0 { (__len + " <> kStart i <> ").max(0) } else { " <> kStart i <> ".min(__len) } as usize; let __hi = (if " <> kEnd i <> " < 0 { (__len + " <> kEnd i <> ").max(0) } else { " <> kEnd i <> ".min(__len) } as usize).max(__lo); &__mb_bslice_" <> show i <> "[__lo..__hi] };\n"
      _ ->
        "        let __mb_slice_" <> show i <> ": &[crate::UnknownType] = if let std::option::Option::Some(__s) = " <> kArr i <> ".boxed_array_slice_now() { __s } else { " <> kSlow i <> " = " <> kArr i <> ".array_iter().collect(); &" <> kSlow i <> " };\n"
    sliceBinds = String.joinWith "" (Array.mapWithIndex (\i _ -> sliceBind i) pipe.steps)
    capExpr = case pipe.steps of
      [] -> "0"
      _ -> "__mb_slice_0.len()"
    matchSingleLookupCond s = case stripCodegenWrappers s.cond of
      NeutralExpr (Let mbId lvl lVal lBody) ->
        let lNm = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
            lCall = case stripCodegenWrappers lVal of
              NeutralExpr (App lFn lArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn (NonEmptyArray.toArray lArgs)
              NeutralExpr (UncurriedApp lFn lArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn lArgs
              _ -> Nothing
        in case lCall of
          Just (MapLookup { keyKind: Just OrdTupleIntStr, key, map: mp })
            | localVarName key == Just s.elParam && localVarName mp == Just s.accParam ->
                let fv = "__purust_mlookup_" <> lNm
                in case extractFusedPeekBranch lNm fv lBody of
                  Just br | not (Set.member s.accParam (freeVariables br.justArm)) ->
                    Just { fieldVar: fv, justArm: br.justArm }
                  _ -> Nothing
          _ -> Nothing
      _ -> Nothing
    onlyAdtBorrowCond targetVar = go
      where
      go e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag _) a)) | localVarName a == Just targetVar -> true
        NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) | localVarName base == Just targetVar -> true
        NeutralExpr (App f as)
          | Just (MapIntrinsics.MapLookup info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
          , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
          , localVarName info.key == Just targetVar -> go info.map
        NeutralExpr (App f as)
          | Just (MapIntrinsics.MapMember info) <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true f (NonEmptyArray.toArray as)
          , info.keyKind == Just MapIntrinsics.OrdTupleIntStr
          , localVarName info.key == Just targetVar -> go info.map
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in nm /= targetVar
        _ -> Array.all go (exprChildren e)
    emitStep i = case _ of
      BatchAlterTuple s ->
        let someBound = Map.insert s.fieldVar Int bound
            emitArm armBound mbExpr = case mbExpr of
              Nothing -> "std::option::Option::None"
              Just e ->
                let aFree = Set.delete s.fieldVar (freeVariables e)
                    aAlive = Set.delete s.fieldVar (Set.union alive aFree)
                    raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound aAlive false e
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields armBound e
                in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod Int ty raw <> ")"
            someCode = emitArm someBound s.someArm
            noneCode = emitArm bound s.noneArm
        in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
           "            let " <> tupleRust <> "::Tuple(ref __k0, ref __k1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
           "            match __mb_tbl.entry((__k0.unwrap_int(), __k1.unwrap_string_ref())) {\n" <>
           "                std::collections::hash_map::Entry::Occupied(mut __e) => {\n" <>
           "                    let mut " <> s.fieldVar <> ": i64 = *__e.get();\n" <>
           "                    match " <> someCode <> " {\n" <>
           "                        std::option::Option::Some(__nv) => { *__e.get_mut() = __nv; }\n" <>
           "                        std::option::Option::None => { __e.remove(); }\n" <>
           "                    }\n" <>
           "                }\n" <>
           "                std::collections::hash_map::Entry::Vacant(__e) => {\n" <>
           "                    if let std::option::Option::Some(__nv) = " <> noneCode <> " {\n" <>
           "                        __e.insert(__nv);\n" <>
           "                    }\n" <>
           "                }\n" <>
           "            }\n" <>
           "        }\n"
      BatchCondDeleteTuple s -> case matchSingleLookupCond s of
        Just sl | not (Set.member s.elParam (freeVariables sl.justArm)) ->
          let jBound = Map.insert sl.fieldVar Int bound
              jFree = Set.delete sl.fieldVar (freeVariables sl.justArm)
              jAlive = Set.delete sl.fieldVar (Set.union alive jFree)
              jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound jAlive false sl.justArm
              jTy = inferTypeExpr currentMod aritiesMap globalClassFields jBound sl.justArm
              jCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean jTy jRaw
              jTest = if s.deleteOnTrue then jCode else "!(" <> jCode <> ")"
          in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
             "            let " <> tupleRust <> "::Tuple(ref __dk0, ref __dk1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
             "            if let std::collections::hash_map::Entry::Occupied(__e) = __mb_tbl.entry((__dk0.unwrap_int(), __dk1.unwrap_string_ref())) {\n" <>
             "                let mut " <> sl.fieldVar <> ": i64 = *__e.get();\n" <>
             "                if " <> jTest <> " { __e.remove(); }\n" <>
             "            }\n" <>
             "        }\n"
        _ ->
          let borrowEl = onlyAdtBorrowCond s.elParam s.cond
              condReuse = reuseContext
                { linearLoopMaps = Map.insert s.accParam { kind: LinearTupleIntStrMapBorrowedInt, varName: "__mb_tbl" } reuseContext.linearLoopMaps
                , borrowedAdtVars = if borrowEl then Set.insert s.elParam reuseContext.borrowedAdtVars else Set.delete s.elParam reuseContext.borrowedAdtVars
                }
              condBound = Map.insert s.elParam tupleTy (Map.insert s.accParam mapTy bound)
              condFree = Set.delete s.accParam (Set.delete s.elParam (freeVariables s.cond))
              condAlive = Set.delete s.accParam (Set.delete s.elParam (Set.union alive condFree))
              condRaw = emitExpr renames valueEnums currentMod allZeroArity condReuse Nothing aritiesMap globalClassFields condBound condAlive false s.cond
              condTy = inferTypeExpr currentMod aritiesMap globalClassFields condBound s.cond
              condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
              condTest = if s.deleteOnTrue then condCode else "!(" <> condCode <> ")"
              elBind = if borrowEl
                then "            let " <> s.elParam <> ": &" <> tupleRust <> " = (__fl_el).unwrap_class::<" <> tupleRust <> ">();\n"
                else "            let mut " <> s.elParam <> " = (__fl_el).unwrap_class_shared::<" <> tupleRust <> ">();\n"
          in "        for __fl_el in __mb_slice_" <> show i <> ".iter() {\n" <>
             elBind <>
             "            if " <> condTest <> " {\n" <>
             "                let " <> tupleRust <> "::Tuple(ref __dk0, ref __dk1) = *__fl_el.unwrap_class::<" <> tupleRust <> ">();\n" <>
             "                __mb_tbl.remove(&(__dk0.unwrap_int(), __dk1.unwrap_string_ref()));\n" <>
             "            }\n" <>
             "        }\n"
  in { decls
     , expr:
         "{\n" <>
         sliceBinds <>
         "        let mut __mb_tbl: std::collections::HashMap<(i64, &str), i64, purust_core::PurustFxBuildHasher> = std::collections::HashMap::with_capacity_and_hasher(" <> capExpr <> ", Default::default());\n" <>
         String.joinWith "" (Array.mapWithIndex emitStep pipe.steps) <>
         "        __mb_tbl\n" <>
         "    }"
     }
