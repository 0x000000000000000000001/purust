-- | Unboxed Maybe/Either/Tuple/Record return function analysis and unboxed-variable access matchers.
module Purust.CodeGen.Loop.UnboxedRet
  ( convertUnboxedRet
  , computeUnboxedRetFns
  , computeCowStrTupleFns
  , detectUnboxedLetKind
  , detectCompoundUnboxedLetKind
  , matchUnboxedVarTagTest
  , emitUnboxedVarAs
  , matchUnboxedVarBorrowedAdt
  , matchUnboxedVarField
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), TypedRecordLayouts, fieldKindExprType, fieldKindStoreExpr, lookupRecordFieldKind, lookupRecordRefFieldKind, matchesTargetRecordStruct, refFieldStoreFromValue)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Int as Int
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
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayMonadKind(..), FusedOptCall(..), ReuseContext, UnboxedRetKind(..))
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, boxUnboxedRet, classifyExprTypeUnboxed, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, leadingAbsArity, localVarName, normalizeUnboxedFieldTy, recordFieldIdent, recordStructName, sanitizeIdent, sharedAdtUnboxInner, stripCodegenWrappers, unboxedRetRustType, unboxedVarRustIdent, unwrapType)
import Purust.CodeGen.TypeRepr.Render (float32ExprType)
import Purust.CodeGen.Loop.UnboxedRecRet (refineUnboxedRecordFns)
import Purust.CodeGen.Ir.Core (alwaysDiverges, dedupArgs, inferTypeExpr, isStateIdAppExpr, unboxRet)
import Purust.CodeGen.Ir.Analysis (copyScalarType, matchFusedOptCall, matchUnboxedVarAccess, unboxedAccessFieldTy)
import Purust.CodeGen.Ir.Simplify (tryBranchEtaLift, tryCurriedEffectWorker)
import Purust.Opt.LoopVecOpt (extractArrayElemTy, isSnocStrRetBody)
import Purust.CodeGen.Expr.ChurchDispatchEmit (matchParametricChurchDispatch)
import Purust.CodeGen.Loop.ScalarRec (betaApplyTopLetRec)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), enumFieldMaybeInnerUnboxedTy, lookupEnumFieldKindCtx)

convertUnboxedRet :: TypedRecordLayouts -> Map String String -> ValueEnums -> Map String (Array (Tuple String ExprType)) -> String -> UnboxedRetKind -> UnboxedRetKind -> String -> String
convertUnboxedRet typedLayouts renames valueEnums globalClassFields currentMod srcUk dstUk code =
  let isRightUnpacked = case _ of
        UnboxedRightTupleUnpacked _ _ _ -> true
        _ -> false
  in if not (isRightUnpacked srcUk) && unboxedRetRustType valueEnums currentMod srcUk == unboxedRetRustType valueEnums currentMod dstUk then code
  else
    let conv dst src v = boxUnbox renames valueEnums globalClassFields currentMod dst src v
    in case srcUk, dstUk of
      UnboxedTuple s0 s1, UnboxedTuple d0 d1 ->
        "{ let (__uc_0, __uc_1) = " <> code <> "; (" <> conv d0 s0 "__uc_0" <> ", " <> conv d1 s1 "__uc_1" <> ") }"
      UnboxedEither sl sr, UnboxedEither dl dr ->
        let lConv = if unwrapType dl == Unit then "()" else conv dl sl "__uc_l"
        in "{ match " <> code <> " { std::result::Result::Ok(__uc_r) => std::result::Result::Ok(" <> conv dr sr "__uc_r" <> "), std::result::Result::Err(__uc_l) => std::result::Result::Err(" <> lConv <> ") } }"
      UnboxedEitherTuple sl s0 s1, UnboxedEitherTuple dl d0 d1 ->
        let lConv = if unwrapType dl == Unit then "()" else conv dl sl "__uc_l"
        in "{ match " <> code <> " { std::result::Result::Ok((__uc_0, __uc_1)) => std::result::Result::Ok((" <> conv d0 s0 "__uc_0" <> ", " <> conv d1 s1 "__uc_1" <> ")), std::result::Result::Err(__uc_l) => std::result::Result::Err(" <> lConv <> ") } }"
      UnboxedRightTupleUnpacked _ s0 s1, UnboxedEitherTuple _ d0 d1 ->
        "{ let (__uc_0, __uc_1) = " <> code <> "; std::result::Result::Ok((" <> conv d0 s0 "__uc_0" <> ", " <> conv d1 s1 "__uc_1" <> ")) }"
      UnboxedMaybe s, UnboxedMaybe d ->
        "{ match " <> code <> " { std::option::Option::Some(__uc_v) => std::option::Option::Some(" <> conv d s "__uc_v" <> "), std::option::Option::None => std::option::Option::None } }"
      UnboxedMaybeRef, UnboxedMaybe d ->
        "{ match " <> code <> " { std::option::Option::Some(__uc_v) => std::option::Option::Some(" <> conv d Any "(*__uc_v).clone()" <> "), std::option::Option::None => std::option::Option::None } }"
      UnboxedMaybeStrRef, UnboxedMaybe d ->
        "{ match " <> code <> " { std::option::Option::Some(__uc_v) => std::option::Option::Some(" <> conv d Any "purust_core::mk_shared_string(__uc_v.to_owned())" <> "), std::option::Option::None => std::option::Option::None } }"
      UnboxedMaybeAdtRef _, UnboxedMaybe d ->
        "{ match " <> code <> " { std::option::Option::Some(__uc_v) => std::option::Option::Some(" <> conv d Any "purust_core::Value::box_shared(std::rc::Rc::new((*__uc_v).clone()))" <> "), std::option::Option::None => std::option::Option::None } }"
      UnboxedRecord sfs, UnboxedRecord dfs
        | Array.length sfs == Array.length dfs
        , Array.all (\(Tuple (Tuple sk _) (Tuple dk _)) -> sk == dk) (Array.zip sfs dfs) ->
            let binds = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__uc_" <> show i) sfs)
                pat = if Array.length sfs == 1 then "(" <> binds <> ",)" else "(" <> binds <> ")"
                convs = Array.mapWithIndex (\i (Tuple (Tuple _ st) (Tuple _ dt)) -> conv dt st ("__uc_" <> show i)) (Array.zip sfs dfs)
            in "{ let " <> pat <> " = " <> code <> "; (" <> String.joinWith ", " convs <> (if Array.length convs == 1 then ",)" else ")") <> " }"
      UnboxedRecord sfs, UnboxedClosedRecord targetSn
        | matchesTargetRecordStruct (recordStructName renames) typedLayouts targetSn (map (\(Tuple k _) -> k) sfs) ->
            let binds = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__uc_" <> show i) sfs)
                pat = if Array.length sfs == 1 then "(" <> binds <> ",)" else "(" <> binds <> ")"
                inits = Array.mapWithIndex (\i (Tuple k st) ->
                  case lookupRecordFieldKind typedLayouts targetSn k of
                    Just fk -> recordFieldIdent renames k <> ": " <> fieldKindStoreExpr fk (conv (fieldKindExprType fk) st ("__uc_" <> show i))
                    Nothing -> case lookupRecordRefFieldKind typedLayouts targetSn k of
                      Just FieldString -> recordFieldIdent renames k <> ": " <> conv String st ("__uc_" <> show i)
                      Just rk -> recordFieldIdent renames k <> ": " <> refFieldStoreFromValue rk (conv Any st ("__uc_" <> show i))
                      Nothing -> recordFieldIdent renames k <> ": Some(" <> conv Any st ("__uc_" <> show i) <> ")"
                ) sfs
            in "{ let " <> pat <> " = " <> code <> "; purust_core::" <> targetSn <> " { " <> String.joinWith ", " inits <> ", ..Default::default() } }"
      _, _ -> unboxRet renames valueEnums globalClassFields currentMod dstUk (boxUnboxedRet typedLayouts renames valueEnums globalClassFields currentMod srcUk code)

computeUnboxedRetFns
  :: Map String String
  -> ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> Set String
  -> Set String
  -> Map String UnboxedRetKind
  -> Map String UnboxedRetKind
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String UnboxedRetKind
computeUnboxedRetFns renames valueEnums modNameStr aritiesMap globalClassFields adtBorrowFns privateWorkers functionIterators localUnboxedAdts externalUnboxedRetFns groups =
  if modNameStr == "Data_Tuple" || modNameStr == "Data_Either" || modNameStr == "Data_Maybe" then Map.empty
  else
    let
      calledFns = Array.foldl (\acc g -> Array.foldl (\s (Tuple _ e) -> Set.union s (collectDirectCalls e)) acc g.bindings) Set.empty groups
      collectDirectCalls e@(NeutralExpr syn) = case syn of
        App fn args ->
          let s0 = case directCallName modNameStr fn of
                Just nm -> Set.singleton nm
                Nothing -> Set.empty
          in Set.union s0 (Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (collectDirectCalls fn) (NonEmptyArray.toArray args))
        UncurriedApp fn args ->
          let s0 = case directCallName modNameStr fn of
                Just nm -> Set.singleton nm
                Nothing -> Set.empty
          in Set.union s0 (Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (collectDirectCalls fn) args)
        _ -> Array.foldl (\a x -> Set.union a (collectDirectCalls x)) Set.empty (exprChildren e)

      isCtorDefExpr e = case stripCodegenWrappers e of
        NeutralExpr (CtorDef _ _ _ _) -> true
        _ -> false

      analyzeGroup g = Array.mapMaybe (\(Tuple (Ident rawName) expr) ->
        let rawIdentName = sanitizeIdent rawName
            identName = modNameStr <> "_" <> rawIdentName
            inferredType = fromMaybe Any (Map.lookup identName aritiesMap)
            argTypes = extractAllArgTypes inferredType
            arity = Array.length argTypes
            retType = extractFinalRetType inferredType
            innerExpr = case expr of
              NeutralExpr (Typed _ i) -> i
              _ -> expr
            isSelfRec = g.recursive && Array.length g.bindings == 1
            extracted = case extractAbsParams arity innerExpr of
              Just res -> Just res
              Nothing | isSelfRec ->
                tryBranchEtaLift modNameStr identName rawIdentName aritiesMap globalClassFields argTypes innerExpr
              Nothing -> Nothing
            paramsArr = case extracted of
              Just (Tuple p _) -> p
              Nothing -> Array.mapWithIndex (\i _ -> "a" <> show i) argTypes
            deduped = dedupArgs paramsArr
            prefixArity = leadingAbsArity expr
            betaBody = case extracted of
              Just (Tuple _ body) ->
                let bound = Map.fromFoldable (Array.zip deduped argTypes)
                in if isSelfRec && isJust (tryCurriedEffectWorker modNameStr identName rawIdentName aritiesMap globalClassFields bound deduped argTypes retType body)
                   then Nothing
                   else Just body
              Nothing ->
                if isSelfRec then Nothing
                else if prefixArity > 0 && prefixArity < arity then
                  case extractAbsParams prefixArity expr of
                    Just (Tuple prefixParams body) ->
                      let prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams (Array.take prefixArity argTypes)))
                          remTypes = Array.drop prefixArity argTypes
                          argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                      in betaApplyTopLetRec modNameStr aritiesMap globalClassFields prefixBound retType argNames remTypes body
                    Nothing -> Nothing
                else
                  let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) argTypes
                  in betaApplyTopLetRec modNameStr aritiesMap globalClassFields Map.empty retType argNames argTypes expr
            supportedShape = isJust betaBody
        in if rawIdentName /= "main"
              && arity >= 1
              && not (isCtorDefExpr expr)
              && not (Set.member identName privateWorkers)
              && not (Set.member identName functionIterators)
              && maybe true (\ab -> (not ab.rcBorrow || codegenExprTypeWithValueEnums valueEnums modNameStr true retType /= ab.adtRepr) && isJust extracted) (Map.lookup identName adtBorrowFns)
              && Array.all (_ /= "_") deduped
              && supportedShape
              && (g.recursive || Set.member identName calledFns)
           then
             let mbDirect = case classifyExprTypeUnboxed valueEnums modNameStr aritiesMap globalClassFields retType of
                   Just uk -> Just uk
                   Nothing -> Map.lookup (codegenExprTypeWithValueEnums valueEnums modNameStr true retType) localUnboxedAdts
             in case mbDirect, betaBody, unwrapType retType of
               Nothing, Just body, Record (Row ps Nothing)
                 | Array.length ps >= 1 && (Array.length ps <= 4 || (Array.length ps <= 8 && Array.all (\(Tuple _ t) -> copyScalarType valueEnums modNameStr t) ps)) ->
                     let sortedPs = Array.sortWith (\(Tuple k _) -> k) ps
                         keys = map (\(Tuple k _) -> k) sortedPs
                         keySet = Set.fromFoldable keys
                         norm = normalizeUnboxedFieldTy valueEnums modNameStr globalClassFields
                     in if Set.size keySet == Array.length keys && recordStructName renames keys /= "Record_a" then
                          Just { identName, direct: Nothing, recCand: Just { keys, keySet, uk: UnboxedRecord (map (\(Tuple k t) -> Tuple k (norm t)) sortedPs), body, arity } }
                        else Nothing
               Nothing, Just body, _
                 | isJust extracted
                 , extractArrayElemTy retType == Just String
                 , isSnocStrRetBody valueEnums modNameStr body ->
                     Just { identName, direct: Just UnboxedStrArray, recCand: Nothing }
               Just uk, _, _ ->
                 Just { identName, direct: Just uk, recCand: Nothing }
               _, _, _ -> Nothing
           else Nothing
      ) g.bindings
      allAnalyzed = Array.concatMap analyzeGroup groups
      directMap = Map.fromFoldable (Array.mapMaybe (\x -> map (Tuple x.identName) x.direct) allAnalyzed)
      initRecCands = Map.fromFoldable (Array.mapMaybe (\x -> map (Tuple x.identName) x.recCand) allAnalyzed)
    in Map.union directMap (refineUnboxedRecordFns modNameStr externalUnboxedRetFns aritiesMap initRecCands)

detectUnboxedLetKind
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> NeutralExpr
  -> Maybe UnboxedRetKind
detectUnboxedLetKind valueEnums currentMod reuseContext aritiesMap globalClassFields bound expr =
  let
    norm = normalizeUnboxedFieldTy valueEnums currentMod globalClassFields
    mergeTy a b =
      if codegenExprTypeWithValueEnums valueEnums currentMod true a == codegenExprTypeWithValueEnums valueEnums currentMod true b
        then a
        else Any
    stateTraverseKind fn args =
      if not (Map.member "Data_Tuple_Tuple" aritiesMap) then Nothing
      else case stripCodegenWrappers fn, args of
        NeutralExpr (Accessor dictBase (GetProp "traverse")), [ appDict, _, _, stArg ]
          | Just dictName <- directCallName currentMod dictBase
          , isStateIdAppExpr currentMod reuseContext appDict ->
              let stTy = norm (inferTypeExpr currentMod aritiesMap globalClassFields bound stArg)
              in case Map.lookup dictName reuseContext.localTraversables of
                Just trav -> Just (UnboxedTuple (norm trav.xTy) stTy)
                Nothing -> if dictName == "Data_Traversable_traversableArray" then Just (UnboxedTuple Any stTy) else Nothing
        NeutralExpr (App innerFn innerArgs), [ stArg ]
          | NeutralExpr (Accessor dictBase (GetProp "traverse")) <- stripCodegenWrappers innerFn
          , Just dictName <- directCallName currentMod dictBase
          , [ appDict, _, _ ] <- NonEmptyArray.toArray innerArgs
          , isStateIdAppExpr currentMod reuseContext appDict ->
              let stTy = norm (inferTypeExpr currentMod aritiesMap globalClassFields bound stArg)
              in case Map.lookup dictName reuseContext.localTraversables of
                Just trav -> Just (UnboxedTuple (norm trav.xTy) stTy)
                Nothing -> if dictName == "Data_Traversable_traversableArray" then Just (UnboxedTuple Any stTy) else Nothing
        _, _ -> Nothing
    callKind fn args = case directCallName currentMod fn >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unboxedRetFns) of
      Just (Tuple fnNm uk) ->
        case Map.lookup fnNm aritiesMap of
          Just fnTy | Array.length args == Array.length (extractAllArgTypes fnTy) -> Just uk
          _ -> Nothing
      Nothing -> case localVarName fn >>= \nm -> Map.lookup nm reuseContext.unboxedLocalRecs of
        Just uk -> Just uk
        Nothing -> case localVarName fn >>= \nm -> Map.lookup nm reuseContext.localDirectFns of
          Just lf | not lf.isEffect && Array.length args == Array.length lf.paramTypes -> lf.unboxedRet
          _ -> case stateTraverseKind fn args of
            Just uk -> Just uk
            Nothing -> case arrayIntrinsicCall currentMod false fn args of
              Just (TraverseArray { kind: ArrayMonadMaybe }) | Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap ->
                Just (UnboxedMaybe Any)
              Just (TraverseArray { kind: ArrayMonadEither }) | Map.member "Data_Either_Right" aritiesMap && Map.member "Data_Either_Left" aritiesMap ->
                Just (UnboxedEither Any Any)
              _ ->
                let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
                      && Map.member "Data_Tuple_Tuple" aritiesMap
                      && Map.member "Data_Maybe_Just" aritiesMap
                      && Map.member "Data_Maybe_Nothing" aritiesMap
                      && Map.member "Data_Ord_ordInt" aritiesMap
                in case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt (Map.member "Data_Tuple_Tuple" aritiesMap) fn args of
                  Just (MapLookup { keyKind })
                    | keyKind == Just OrdInt || keyKind == Just OrdString || keyKind == Just (OrdTuple OrdInt OrdInt) ->
                        Just (UnboxedMaybe Any)
                  _ -> Nothing
    ctorKind curBound curUnboxed e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) fields) ->
        let m = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
            c = sanitizeIdent cn
            tyOf ex =
              case matchUnboxedVarAccess currentMod curUnboxed ex >>= unboxedAccessFieldTy of
                Just uTy | unwrapType uTy /= Any -> norm uTy
                _ -> norm (inferTypeExpr currentMod aritiesMap globalClassFields curBound ex)
        in if m == "Data_Tuple" && c == "Tuple" && Array.length fields == 2 then
             case fields of
               [ Tuple _ f0, Tuple _ f1 ] -> Just { uk: UnboxedTuple (tyOf f0) (tyOf f1), hasLeft: true, hasRight: true }
               _ -> Nothing
           else if m == "Data_Either" && c == "Left" && Array.length fields == 1 then
             case fields of
               [ Tuple _ f0 ] -> Just { uk: UnboxedEither (tyOf f0) Any, hasLeft: true, hasRight: false }
               _ -> Nothing
           else if m == "Data_Either" && c == "Right" && Array.length fields == 1 then
             case Array.index fields 0 of
               Just (Tuple _ rExpr) -> case stripCodegenWrappers rExpr of
                 NeutralExpr (CtorSaturated (Qualified rMbMod _) _ _ (Ident rCn) rFields)
                   | (rMbMod == Just (ModuleName "Data.Tuple") || (isNothing rMbMod && currentMod == "Data_Tuple"))
                   , sanitizeIdent rCn == "Tuple"
                   , [ Tuple _ t0e, Tuple _ t1e ] <- rFields ->
                       Just { uk: UnboxedEitherTuple Any (tyOf t0e) (tyOf t1e), hasLeft: false, hasRight: true }
                 _ -> Just { uk: UnboxedEither Any (tyOf rExpr), hasLeft: false, hasRight: true }
               Nothing -> Nothing
           else if m == "Data_Maybe" && c == "Nothing" && Array.null fields
                && Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap then
             Just { uk: UnboxedMaybe Any, hasLeft: true, hasRight: false }
           else if m == "Data_Maybe" && c == "Just" && Array.length fields == 1
                && Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap then
             case fields of
               [ Tuple _ f0 ] -> Just { uk: UnboxedMaybe (tyOf f0), hasLeft: false, hasRight: true }
               _ -> Nothing
           else Nothing
      _ -> Nothing

    mergeSide ha hb ta tb =
      if not ha then tb
      else if not hb then ta
      else mergeTy ta tb

    mergeK a b = case a.hasRight, b.hasRight, a.uk, b.uk of
      false, false, UnboxedEither l1 _, UnboxedEither l2 _ ->
        Just { uk: UnboxedEither (mergeSide a.hasLeft b.hasLeft l1 l2) Any, hasLeft: a.hasLeft || b.hasLeft, hasRight: false }
      false, true, UnboxedEither l1 _, UnboxedEither l2 r2 ->
        Just { uk: UnboxedEither (mergeSide a.hasLeft b.hasLeft l1 l2) r2, hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      false, true, UnboxedEither l1 _, UnboxedEitherTuple l2 t0 t1 ->
        Just { uk: UnboxedEitherTuple (mergeSide a.hasLeft b.hasLeft l1 l2) t0 t1, hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      true, false, UnboxedEither l1 r1, UnboxedEither l2 _ ->
        Just { uk: UnboxedEither (mergeSide a.hasLeft b.hasLeft l1 l2) r1, hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      true, false, UnboxedEitherTuple l1 t0 t1, UnboxedEither l2 _ ->
        Just { uk: UnboxedEitherTuple (mergeSide a.hasLeft b.hasLeft l1 l2) t0 t1, hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      true, true, UnboxedTuple a0 a1, UnboxedTuple b0 b1 ->
        Just { uk: UnboxedTuple (mergeTy a0 b0) (mergeTy a1 b1), hasLeft: true, hasRight: true }
      true, true, UnboxedEither l1 r1, UnboxedEither l2 r2 ->
        Just { uk: UnboxedEither (mergeSide a.hasLeft b.hasLeft l1 l2) (mergeTy r1 r2), hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      true, true, UnboxedEitherTuple l1 a0 a1, UnboxedEitherTuple l2 b0 b1 ->
        Just { uk: UnboxedEitherTuple (mergeSide a.hasLeft b.hasLeft l1 l2) (mergeTy a0 b0) (mergeTy a1 b1), hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      false, false, UnboxedMaybe _, UnboxedMaybe _ ->
        Just { uk: UnboxedMaybe Any, hasLeft: true, hasRight: false }
      false, true, UnboxedMaybe _, UnboxedMaybe t2 ->
        Just { uk: UnboxedMaybe t2, hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      true, false, UnboxedMaybe t1, UnboxedMaybe _ ->
        Just { uk: UnboxedMaybe t1, hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      true, true, UnboxedMaybe t1, UnboxedMaybe t2 ->
        Just { uk: UnboxedMaybe (mergeTy t1 t2), hasLeft: a.hasLeft || b.hasLeft, hasRight: true }
      true, true, UnboxedAdt u1, UnboxedAdt u2 | u1.tyName == u2.tyName && u1.modName == u2.modName ->
        Just { uk: UnboxedAdt u1, hasLeft: true, hasRight: true }
      _, _, _, _ -> Nothing
    isBorrowedMaybeUk = case _ of
      UnboxedMaybeRef -> true
      UnboxedMaybeStrRef -> true
      UnboxedMaybeAdtRef _ -> true
      _ -> false
    optCallKindWith shadowed e = case matchFusedOptCall currentMod e of
      Just optCall | Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap ->
        case optCall of
          OptFromString _ -> Just (UnboxedMaybe Number)
          OptIntFromString _ _ -> Just (UnboxedMaybe Int)
          OptStrIndexOf _ _ -> Just (UnboxedMaybe Int)
          OptStrIndexOfStartingAt _ _ _ -> Just (UnboxedMaybe Int)
          OptStrLastIndexOf _ _ -> Just (UnboxedMaybe Int)
          OptStrLastIndexOfStartingAt _ _ _ -> Just (UnboxedMaybe Int)
          OptArrayFindIndex _ _ -> Just (UnboxedMaybe Int)
          OptCharToEnum _ -> Just (UnboxedMaybe Char)
          OptCharAt _ _ -> Just (UnboxedMaybe Char)
          OptArrayIndex arrExpr _ -> case localVarName arrExpr of
            Just nm | not (Set.member nm shadowed) ->
              if Map.member nm reuseContext.intArraySliceVars then Just (UnboxedMaybe Int)
              else if Map.member nm reuseContext.numArraySliceVars then Just (UnboxedMaybe Number)
              else if Map.member nm reuseContext.f32ArraySliceVars then Just (UnboxedMaybe float32ExprType)
              else case Map.lookup nm reuseContext.adtArraySliceVars of
                Just ai -> Just (UnboxedMaybeAdtRef ai.innerAdt)
                Nothing ->
                  if Map.member nm reuseContext.boxedArraySliceVars then Just UnboxedMaybeRef
                  else if Map.lookup nm reuseContext.unboxedVars == Just UnboxedStrArray then Just UnboxedMaybeStrRef
                  else Just (UnboxedMaybe Any)
            _ -> Just (UnboxedMaybe Any)
          OptArrayUpdateAt _ _ _ -> Just (UnboxedMaybe Any)
          OptForeignObjectLookup _ _ -> Just (UnboxedMaybe Any)
      _ -> Nothing
    optCallKind = optCallKindWith Set.empty
    inferTree depth shadowed curBound curUnboxed e
      | depth <= 0 = Nothing
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (App fn args) ->
            let mbUk = case callKind fn (NonEmptyArray.toArray args) of
                  Just uk -> Just uk
                  Nothing -> optCallKindWith shadowed e
            in map (\uk -> { uk, hasLeft: true, hasRight: true }) mbUk
          NeutralExpr (UncurriedApp fn args) ->
            let mbUk = case callKind fn args of
                  Just uk -> Just uk
                  Nothing -> optCallKindWith shadowed e
            in map (\uk -> { uk, hasLeft: true, hasRight: true }) mbUk
          NeutralExpr (Local _ _) -> localVarName e >>= \nm -> Map.lookup nm curUnboxed <#> \uk -> { uk, hasLeft: true, hasRight: true }
          NeutralExpr (CtorSaturated _ _ _ _ _) -> ctorKind curBound curUnboxed e
          NeutralExpr (Branch pairs def) -> do
            let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray pairs)) def
                nonDiv = Array.filter (\a -> not (alwaysDiverges a)) arms
            ks <- traverse (inferTree (depth - 1) shadowed curBound curUnboxed) nonDiv
            case Array.uncons ks of
              Nothing -> Nothing
              Just { head: h, tail: t } -> Array.foldl (\acc x -> acc >>= \a -> mergeK a x) (Just h) t
          NeutralExpr (Let mbId lvl v b) ->
            let nm = case mbId of
                  Just (Ident s) -> sanitizeIdent s
                  Nothing -> "lvl_" <> show (unwrap lvl)
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                vUk = case optCallKindWith shadowed v of
                  Just uk ->
                    -- Only propagate borrowed-ref Option kinds through a trivial `let x = opt in x`,
                    -- which `emitLetArm` collapses directly into `opt` under `targetUnboxedRet`.
                    if isBorrowedMaybeUk uk && localVarName b /= Just nm then Nothing else Just uk
                  Nothing -> case stripCodegenWrappers v of
                    NeutralExpr (App fn args) -> callKind fn (NonEmptyArray.toArray args)
                    NeutralExpr (UncurriedApp fn args) -> callKind fn args
                    _ -> Nothing
                curUnboxed' = case vUk of
                  Just uk -> Map.insert nm uk curUnboxed
                  Nothing -> Map.delete nm curUnboxed
            in inferTree (depth - 1) (Set.insert nm shadowed) (Map.insert nm vTy curBound) curUnboxed' b
          _ -> Nothing
    finalizeTree r =
      if not r.hasRight then
        classifyExprTypeUnboxed valueEnums currentMod aritiesMap globalClassFields (inferTypeExpr currentMod aritiesMap globalClassFields bound expr)
      else if not r.hasLeft then
        case classifyExprTypeUnboxed valueEnums currentMod aritiesMap globalClassFields (inferTypeExpr currentMod aritiesMap globalClassFields bound expr), r.uk of
          Just (UnboxedEitherTuple lTy _ _), UnboxedEitherTuple _ t0 t1 -> Just (UnboxedEitherTuple lTy t0 t1)
          Just (UnboxedEither lTy _), UnboxedEither _ rTy -> Just (UnboxedEither lTy rTy)
          _, uk -> Just uk
      else Just r.uk
  in case optCallKind expr of
    Just uk -> Just uk
    Nothing -> case stripCodegenWrappers expr of
      NeutralExpr (App fn args) -> callKind fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) -> callKind fn args
      NeutralExpr (Branch _ _) -> inferTree 8 Set.empty bound reuseContext.unboxedVars expr >>= finalizeTree
      NeutralExpr (Let _ _ _ _) -> inferTree 8 Set.empty bound reuseContext.unboxedVars expr >>= finalizeTree
      _ -> Nothing

-- | Detect `UnboxedRecord` produced by a `Branch`, `Let`, or rank-2 parametric
-- | Church record-eliminator application (e.g. flattened product-loop tuples),
-- | as well as `UnboxedTuple`/`UnboxedMaybe`/`UnboxedEither` from rank-2 Church calls.
detectCompoundUnboxedLetKind
  :: Map String String
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> NeutralExpr
  -> Maybe UnboxedRetKind
detectCompoundUnboxedLetKind renames valueEnums currentMod reuseContext aritiesMap globalClassFields bound expr =
  let
    norm = normalizeUnboxedFieldTy valueEnums currentMod globalClassFields
    mergeTy a b =
      if codegenExprTypeWithValueEnums valueEnums currentMod true a == codegenExprTypeWithValueEnums valueEnums currentMod true b
        then a
        else Any
    tyOf curBound curUnboxed ex =
      case matchUnboxedVarAccess currentMod curUnboxed ex >>= unboxedAccessFieldTy of
        Just uTy | unwrapType uTy /= Any -> norm uTy
        _ -> norm (inferTypeExpr currentMod aritiesMap globalClassFields curBound ex)
    mergeUk a b = case a, b of
      UnboxedRecord fs1, UnboxedRecord fs2
        | Array.length fs1 == Array.length fs2
        , Array.all (\(Tuple (Tuple k1 _) (Tuple k2 _)) -> k1 == k2) (Array.zip fs1 fs2) ->
            Just (UnboxedRecord (Array.zipWith (\(Tuple k t1) (Tuple _ t2) -> Tuple k (mergeTy t1 t2)) fs1 fs2))
      UnboxedTuple a0 a1, UnboxedTuple b0 b1 ->
        Just (UnboxedTuple (mergeTy a0 b0) (mergeTy a1 b1))
      _, _ -> Nothing
    mergeList ks = case Array.uncons ks of
      Nothing -> Nothing
      Just { head, tail } -> Array.foldl (\acc x -> acc >>= \a -> mergeUk a x) (Just head) tail
    inferCompound depth curBound curUnboxed e
      | depth <= 0 = Nothing
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (Lit (LitRecord props))
            | Array.length props >= 1 && Array.length props <= 8
            , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields curBound e) == "crate::UnknownType" ->
                let sorted = Array.sortWith (\(Prop k _) -> k) props
                    keys = map (\(Prop k _) -> k) sorted
                in if Array.length (Array.nub keys) == Array.length keys
                     then Just (UnboxedRecord (map (\(Prop k v) -> Tuple k (tyOf curBound curUnboxed v)) sorted))
                     else Nothing
          NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) [ Tuple _ f0, Tuple _ f1 ])
            | (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && currentMod == "Data_Tuple"))
            , sanitizeIdent cn == "Tuple"
            , Map.member "Data_Tuple_Tuple" aritiesMap ->
                Just (UnboxedTuple (tyOf curBound curUnboxed f0) (tyOf curBound curUnboxed f1))
          NeutralExpr (Branch pairs def) ->
            let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray pairs)) def
                nonDiv = Array.filter (\a -> not (alwaysDiverges a)) arms
            in traverse (inferCompound (depth - 1) curBound curUnboxed) nonDiv >>= mergeList
          NeutralExpr (Let mbId lvl v b) ->
            let nm = case mbId of
                  Just (Ident s) -> sanitizeIdent s
                  Nothing -> "lvl_" <> show (unwrap lvl)
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
            in inferCompound (depth - 1) (Map.insert nm vTy curBound) (Map.delete nm curUnboxed) b
          NeutralExpr (App fn args) ->
            case matchParametricChurchDispatch renames currentMod reuseContext aritiesMap curBound fn (NonEmptyArray.toArray args) of
              Just plan ->
                let nonDiv = Array.filter (\h -> not (alwaysDiverges h.body)) plan.handlers
                in traverse (\h ->
                     let hBound = if h.pNm == "_" then curBound else Map.insert h.pNm h.argTy curBound
                         hUnboxed = if h.pNm == "_" then curUnboxed else Map.delete h.pNm curUnboxed
                     in inferCompound (depth - 1) hBound hUnboxed h.body
                   ) nonDiv >>= mergeList
              Nothing -> Nothing
          _ -> Nothing
  in case stripCodegenWrappers expr of
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident ctorNm) _ fIdx))
      | isNothing reuseContext.activeArena && isNothing (localVarName base >>= \nm -> if Map.member nm reuseContext.stackListParams || Map.member nm reuseContext.unboxedVars || Map.member nm reuseContext.borrowedTupleVars then Just nm else Nothing)
      , EnumFieldMaybe inner <- lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields (maybe currentMod (\(ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn) mbMod) tyNm ctorNm fIdx -> Just (UnboxedMaybe (enumFieldMaybeInnerUnboxedTy inner))
    NeutralExpr (Branch _ _) -> inferCompound 8 bound reuseContext.unboxedVars expr
    NeutralExpr (Let _ _ _ _) -> inferCompound 8 bound reuseContext.unboxedVars expr
    NeutralExpr (App _ _) -> inferCompound 8 bound reuseContext.unboxedVars expr
    _ -> Nothing

matchUnboxedVarTagTest :: Map String UnboxedRetKind -> String -> String -> NeutralExpr -> Maybe String
matchUnboxedVarTagTest unboxedVars ctorModule ctorName target =
  case localVarName target >>= \nm -> map (Tuple nm) (Map.lookup nm unboxedVars) of
    Just (Tuple _ (UnboxedTuple _ _))
      | ctorModule == "Data_Tuple" && ctorName == "Tuple" -> Just "true"
    Just (Tuple nm (UnboxedMaybe _)) | ctorModule == "Data_Maybe" ->
      if ctorName == "Just" then Just ("(" <> nm <> ").is_some()")
      else if ctorName == "Nothing" then Just ("(" <> nm <> ").is_none()")
      else Nothing
    Just (Tuple nm UnboxedMaybeRef) | ctorModule == "Data_Maybe" ->
      if ctorName == "Just" then Just ("(" <> nm <> ").is_some()")
      else if ctorName == "Nothing" then Just ("(" <> nm <> ").is_none()")
      else Nothing
    Just (Tuple nm UnboxedMaybeStrRef) | ctorModule == "Data_Maybe" ->
      if ctorName == "Just" then Just ("(" <> nm <> ").is_some()")
      else if ctorName == "Nothing" then Just ("(" <> nm <> ").is_none()")
      else Nothing
    Just (Tuple nm (UnboxedMaybeAdtRef _)) | ctorModule == "Data_Maybe" ->
      if ctorName == "Just" then Just ("(" <> nm <> ").is_some()")
      else if ctorName == "Nothing" then Just ("(" <> nm <> ").is_none()")
      else Nothing
    Just (Tuple nm uk)
      | (case uk of
          UnboxedEither _ _ -> true
          UnboxedEitherTuple _ _ _ -> true
          _ -> false) && ctorModule == "Data_Either" ->
          if ctorName == "Right" then Just ("matches!(" <> nm <> ", std::result::Result::Ok(..))")
          else if ctorName == "Left" then Just ("matches!(" <> nm <> ", std::result::Result::Err(..))")
          else Nothing
    Just (Tuple _ (UnboxedRightTupleUnpacked _ _ _)) | ctorModule == "Data_Either" ->
      if ctorName == "Right" then Just "true" else if ctorName == "Left" then Just "false" else Nothing
    Just (Tuple nm (UnboxedAdt u)) | ctorModule == u.modName, Just fs <- Map.lookup ctorName u.ctors ->
      Just ("matches!(" <> nm <> ", crate::" <> u.tyName <> "::" <> ctorName <> (if Array.null fs then "" else "(..)") <> ")")
    _ -> Nothing

adtMatchArm :: { modName :: String, tyName :: String, origTy :: ExprType, ctors :: Map String (Array ExprType) } -> String -> String -> Boolean -> String -> Maybe String
adtMatchArm u path varName byRef bodyExpr = case String.split (Pattern ":") path of
  [ "adt", c, idxStr ] -> do
    idx <- Int.fromString idxStr
    fs <- Map.lookup c u.ctors
    let pat = String.joinWith ", " (Array.mapWithIndex (\i _ -> if i == idx then (if byRef then "ref __uf" else "__uf") else "_") fs)
        fb = if Map.size u.ctors == 1 then "" else ", _ => unreachable!()"
    pure ("{ match " <> varName <> " { crate::" <> u.tyName <> "::" <> c <> "(" <> pat <> ") => " <> bodyExpr <> fb <> " } }")
  _ -> Nothing

emitUnboxedVarAs
  :: Map String String
  -> ValueEnums
  -> String
  -> Map String (Array (Tuple String ExprType))
  -> Map String UnboxedRetKind
  -> Set String
  -> ExprType
  -> NeutralExpr
  -> Maybe String
emitUnboxedVarAs renames valueEnums currentMod globalClassFields unboxedVars alive expected expr = do
  acc <- matchUnboxedVarAccess currentMod unboxedVars expr
  fTy <- unboxedAccessFieldTy acc
  let isAlive = Set.member acc.varName alive
      isCopy = copyScalarType valueEnums currentMod fTy
      tupExpr = unboxedVarRustIdent acc.varName acc.kind
      canMoveAny = not isAlive && acc.kind /= UnboxedMaybeRef
      anyUnboxMethod = case unwrapType expected of
        Int -> Just "unwrap_int()"
        Number -> Just "unwrap_number()"
        Boolean -> Just "unwrap_bool()"
        Char -> Just "unwrap_char()"
        String -> Just (if canMoveAny then "into_purs_string()" else "unwrap_purs_string()")
        _ -> map (\innerTy -> (if canMoveAny then "into_class_shared" else "unwrap_class_shared") <> "::<" <> innerTy <> ">()") (sharedAdtUnboxInner valueEnums currentMod globalClassFields expected)
      conv = boxUnbox renames valueEnums globalClassFields currentMod expected fTy
  if unwrapType fTy == Any then do
    method <- anyUnboxMethod
    case acc.path of
      "t0" -> Just ("(" <> tupExpr <> ".0)." <> method)
      "t1" -> Just ("(" <> tupExpr <> ".1)." <> method)
      "some" ->
        if acc.kind == UnboxedMaybeRef || canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::option::Option::Some(ref __uf) => __uf." <> method <> ", _ => unreachable!() } }")
      "left" ->
        if canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::result::Result::Err(__uf) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::result::Result::Err(ref __uf) => __uf." <> method <> ", _ => unreachable!() } }")
      "right" ->
        if canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(__uf) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(ref __uf) => __uf." <> method <> ", _ => unreachable!() } }")
      "rt0" ->
        if canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((__uf, _)) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => __uf." <> method <> ", _ => unreachable!() } }")
      "rt1" ->
        if canMoveAny then
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, __uf)) => __uf." <> method <> ", _ => unreachable!() } }")
        else
          Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => __uf." <> method <> ", _ => unreachable!() } }")
      _ -> case acc.kind of
        UnboxedAdt u -> adtMatchArm u acc.path acc.varName (not canMoveAny) ("__uf." <> method)
        _ -> Nothing
  else
    let refExtract = if isCopy then "*__uf" else "__uf.clone()"
        raw = case acc.path of
          "t0" -> if isCopy || not isAlive then tupExpr <> ".0" else tupExpr <> ".0.clone()"
          "t1" -> if isCopy || not isAlive then tupExpr <> ".1" else tupExpr <> ".1.clone()"
          "some" ->
            if acc.kind == UnboxedMaybeStrRef then "{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => __uf.to_owned(), _ => unreachable!() } }"
            else if not isAlive then "{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::option::Option::Some(ref __uf) => " <> refExtract <> ", _ => unreachable!() } }"
          "left" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::result::Result::Err(__uf) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::result::Result::Err(ref __uf) => " <> refExtract <> ", _ => unreachable!() } }"
          "right" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::result::Result::Ok(__uf) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::result::Result::Ok(ref __uf) => " <> refExtract <> ", _ => unreachable!() } }"
          "rt0" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::result::Result::Ok((__uf, _)) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => " <> refExtract <> ", _ => unreachable!() } }"
          "rt1" ->
            if not isAlive then "{ match " <> acc.varName <> " { std::result::Result::Ok((_, __uf)) => __uf, _ => unreachable!() } }"
            else "{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => " <> refExtract <> ", _ => unreachable!() } }"
          _ -> case acc.kind of
            UnboxedAdt u -> fromMaybe "" (adtMatchArm u acc.path acc.varName isAlive (if not isAlive then "__uf" else refExtract))
            _ -> ""
    in if raw == "" then Nothing else Just (conv raw)

matchUnboxedVarBorrowedAdt :: ValueEnums -> String -> Map String UnboxedRetKind -> NeutralExpr -> String -> (String -> String) -> Maybe String
matchUnboxedVarBorrowedAdt valueEnums currentMod unboxedVars target enumName onRef =
  case localVarName target >>= \v -> map (Tuple v) (Map.lookup v unboxedVars) of
    Just (Tuple v (UnboxedAdt u))
      | (if u.modName == currentMod then "crate::" <> u.tyName else "Purs_" <> u.modName <> "::" <> u.tyName) == enumName ->
          Just (onRef ("(&" <> v <> ")"))
    _ -> do
      acc <- matchUnboxedVarAccess currentMod unboxedVars target
      case acc.kind, acc.path of
        UnboxedMaybeAdtRef inner, "some" | inner == enumName ->
          Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => " <> onRef "__uf" <> ", _ => unreachable!() } }")
        _, _ -> do
          fTy <- unboxedAccessFieldTy acc
          let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod true fTy
              tupExpr = unboxedVarRustIdent acc.varName acc.kind
              borrowRef vExpr =
                if fRepr == "std::rc::Rc<" <> enumName <> ">" then Just (vExpr <> ".as_ref()")
                else if unwrapType fTy == Any then Just (vExpr <> ".unwrap_class::<" <> enumName <> ">()")
                else Nothing
          case acc.path of
            "t0" -> map onRef (borrowRef ("(" <> tupExpr <> ".0)"))
            "t1" -> map onRef (borrowRef ("(" <> tupExpr <> ".1)"))
            "some" ->
              if acc.kind == UnboxedMaybeRef then
                map (\b -> "{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
              else
                map (\b -> "{ match " <> acc.varName <> " { std::option::Option::Some(ref __uf) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
            "left" -> map (\b -> "{ match " <> acc.varName <> " { std::result::Result::Err(ref __uf) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
            "right" -> map (\b -> "{ match " <> acc.varName <> " { std::result::Result::Ok(ref __uf) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
            "rt0" -> map (\b -> "{ match " <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
            "rt1" -> map (\b -> "{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => " <> onRef b <> ", _ => unreachable!() } }") (borrowRef "(__uf)")
            _ -> case acc.kind of
              UnboxedAdt u -> borrowRef "(__uf)" >>= \b -> adtMatchArm u acc.path acc.varName true (onRef b)
              _ -> Nothing

matchUnboxedVarField :: Map String String -> ValueEnums -> String -> Map String (Array (Tuple String ExprType)) -> Map String UnboxedRetKind -> Set String -> NeutralExpr -> Maybe String
matchUnboxedVarField renames valueEnums currentMod globalClassFields unboxedVars alive expr = do
  acc <- matchUnboxedVarAccess currentMod unboxedVars expr
  let tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      toAny t v = boxUnbox renames valueEnums globalClassFields currentMod Any t v
      isAlive = Set.member acc.varName alive
  case acc.kind, acc.path of
    UnboxedEitherTuple _ t0 t1, "right" ->
      if not isAlive then
        Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((__u0, __u1)) => purust_core::Value::box_shared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__u0" <> ", " <> toAny t1 "__u1" <> "))), _ => unreachable!() } }")
      else
        let v0 = if copyScalarType valueEnums currentMod t0 then "*__u0" else "__u0.clone()"
            v1 = if copyScalarType valueEnums currentMod t1 then "*__u1" else "__u1.clone()"
        in Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((ref __u0, ref __u1)) => purust_core::Value::box_shared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 v0 <> ", " <> toAny t1 v1 <> "))), _ => unreachable!() } }")
    UnboxedRightTupleUnpacked tv t0 t1, "right" ->
      if not isAlive then Just ("{ let (__u0, __u1) = " <> tv <> "; purust_core::Value::box_shared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 "__u0" <> ", " <> toAny t1 "__u1" <> "))) }")
      else Just ("purust_core::Value::box_shared(std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(" <> toAny t0 (if copyScalarType valueEnums currentMod t0 then tv <> ".0" else tv <> ".0.clone()") <> ", " <> toAny t1 (if copyScalarType valueEnums currentMod t1 then tv <> ".1" else tv <> ".1.clone()") <> ")))")
    UnboxedMaybeRef, "some" ->
      Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => (*__uf).clone(), _ => unreachable!() } }")
    UnboxedMaybeStrRef, "some" ->
      Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => purust_core::mk_shared_string(__uf.to_owned()), _ => unreachable!() } }")
    UnboxedMaybeAdtRef _, "some" ->
      Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => purust_core::Value::box_shared(std::rc::Rc::new((*__uf).clone())), _ => unreachable!() } }")
    UnboxedAdt u, path -> do
      fTy <- unboxedAccessFieldTy acc
      let isCopy = copyScalarType valueEnums currentMod fTy
          refExtract = if isCopy then "*__uf" else "__uf.clone()"
      adtMatchArm u path acc.varName isAlive (if not isAlive then "__uf" else refExtract)
    _, _ -> do
      fTy <- unboxedAccessFieldTy acc
      let isCopy = copyScalarType valueEnums currentMod fTy
          tupExpr = unboxedVarRustIdent acc.varName acc.kind
          refExtract = if isCopy then "*__uf" else "__uf.clone()"
      case acc.path of
        "t0" -> Just (toAny fTy (if isCopy || not isAlive then tupExpr <> ".0" else tupExpr <> ".0.clone()"))
        "t1" -> Just (toAny fTy (if isCopy || not isAlive then tupExpr <> ".1" else tupExpr <> ".1.clone()"))
        "some" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::option::Option::Some(__uf) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::option::Option::Some(ref __uf) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        "left" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::result::Result::Err(__uf) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::result::Result::Err(ref __uf) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        "right" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(__uf) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::result::Result::Ok(ref __uf) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        "rt0" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((__uf, _)) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((ref __uf, _)) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        "rt1" ->
          if not isAlive then Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, __uf)) => " <> toAny fTy "__uf" <> ", _ => unreachable!() } }")
          else Just ("{ match " <> acc.varName <> " { std::result::Result::Ok((_, ref __uf)) => " <> toAny fTy refExtract <> ", _ => unreachable!() } }")
        _ -> Nothing

computeCowStrTupleFns
  :: String
  -> Map String ExprType
  -> Map String UnboxedRetKind
  -> Map String (Set Int)
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String { strSlot :: Int, strParamIdx :: Int }
computeCowStrTupleFns modNameStr aritiesMap unboxedRetFns strBorrowFns groups =
  if Map.isEmpty unboxedRetFns || Map.isEmpty strBorrowFns then Map.empty
  else Map.fromFoldable (Array.concatMap (\g -> Array.mapMaybe analyze g.bindings) groups)
  where
  analyze (Tuple (Ident rawName) expr) =
    let identName = modNameStr <> "_" <> sanitizeIdent rawName
    in case Map.lookup identName unboxedRetFns, Map.lookup identName strBorrowFns, Map.lookup identName aritiesMap of
      Just (UnboxedTuple t0 t1), Just sIdxs, Just fnTy ->
        let strSlot =
              if unwrapType t0 == String && unwrapType t1 /= String then 0
              else if unwrapType t1 == String && unwrapType t0 /= String then 1
              else -1
            sArr = Array.fromFoldable sIdxs
            arity = Array.length (extractAllArgTypes fnTy)
            innerE = case expr of
              NeutralExpr (Typed _ i) -> i
              _ -> expr
        in case sArr, extractAbsParams arity innerE of
          [ sIdx ], Just (Tuple rawPs body) | strSlot >= 0 ->
            let deduped = dedupArgs rawPs
                sParam = sanitizeIdent (fromMaybe "_" (Array.index deduped sIdx))
                isSliceOnS e = case stripCodegenWrappers e of
                  NeutralExpr (App f as) | directCallName modNameStr f == Just "Data_String_CodeUnits_slice", [ _, _, sA ] <- NonEmptyArray.toArray as -> localVarName sA == Just sParam
                  NeutralExpr (UncurriedApp f as) | directCallName modNameStr f == Just "Data_String_CodeUnits_slice", [ _, _, sA ] <- as -> localVarName sA == Just sParam
                  _ -> false
                checkStrSlot e =
                  if isSliceOnS e then { ok: true, hasSlice: true }
                  else case stripCodegenWrappers e of
                    NeutralExpr (Lit (LitString _)) -> { ok: true, hasSlice: false }
                    _ -> if localVarName e == Just sParam then { ok: true, hasSlice: false } else { ok: false, hasSlice: false }
                merge a b = { ok: a.ok && b.ok, hasSlice: a.hasSlice || b.hasSlice }
                walkTail e = case stripCodegenWrappers e of
                  NeutralExpr (Fail _) -> { ok: true, hasSlice: false }
                  NeutralExpr (Branch brs def) ->
                    let brRes = Array.foldl (\acc (Pair _ arm) -> if acc.ok then merge acc (walkTail arm) else acc) { ok: true, hasSlice: false } (NonEmptyArray.toArray brs)
                    in if brRes.ok then merge brRes (walkTail def) else brRes
                  NeutralExpr (Let mbId lvl _ b) ->
                    let nm = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                    in if nm == sParam then { ok: false, hasSlice: false } else walkTail b
                  NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ e0, Tuple _ e1 ])
                    | (mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && modNameStr == "Data_Tuple"))
                    , sanitizeIdent cn == "Tuple" ->
                        checkStrSlot (if strSlot == 0 then e0 else e1)
                  NeutralExpr (App f as)
                    | directCallName modNameStr f == Just identName
                    , arr <- NonEmptyArray.toArray as
                    , Array.length arr == arity
                    , (Array.index arr sIdx >>= localVarName) == Just sParam ->
                        { ok: true, hasSlice: false }
                  _ -> { ok: false, hasSlice: false }
                res = walkTail body
            in if sParam /= "_" && res.ok && res.hasSlice then Just (Tuple identName { strSlot, strParamIdx: sIdx }) else Nothing
          _, _ -> Nothing
      _, _, _ -> Nothing
