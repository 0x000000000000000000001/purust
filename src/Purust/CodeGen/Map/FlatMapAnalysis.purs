-- | Recognizes read-only flat HashMap/HashSet let bindings eligible for direct flat-table lowering.
module Purust.CodeGen.Map.FlatMapAnalysis
  ( matchFlatMapLet
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.ListIntrinsics (ListCall(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..), MapStream(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (ArrayIntrinsic(..), FlatMapKind(..), FlatMapSource(..), FusedOptCall(..), ReuseContext, TupleMapBatchStep(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boundNames, directCallName, exprChildren, exprMentionsVar, extractAllArgTypes, extractDirectAbsParams, extractFoldStep2, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.Expr.ForeignObjEmit (matchForeignObjectFromArrayST)
import Purust.CodeGen.Map.FoldAnalysis (extractInOrderMapFoldLetRec, extractMapKeysOrValsExpr, matchInlinedMapSizeOrEmptyBranch, matchStrMapUnionFold, matchTupleMapBatchPipeline)

matchFlatMapLet
  :: String
  -> ReuseContext
  -> Map.Map String ExprType
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { kind :: FlatMapKind, source :: FlatMapSource }
matchFlatMapLet currentMod reuseContext aritiesMap name val body =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    matchCallOf e = case stripCodegenWrappers e of
      NeutralExpr (App f as) -> Just (Tuple f (NonEmptyArray.toArray as))
      NeutralExpr (UncurriedApp f as) -> Just (Tuple f as)
      _ -> Nothing
    isStrHashStream = case _ of
      StreamFromArray { keyKind: Just OrdString } -> true
      StreamFromArrayWith { keyKind: Just OrdString } -> true
      StreamUnion { keyKind: Just OrdString, left, right } -> isStrHashStream left && isStrHashStream right
      StreamUnionWith { keyKind: Just OrdString, left, right } -> isStrHashStream left && isStrHashStream right
      StreamFilterWithKey { source } -> isStrHashStream source
      _ -> false
    hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
    matchForeignObjectFromArray e =
      if not hasTupleAdt then Nothing
      else case matchCallOf e of
        Just (Tuple f [ foldDict, arr ])
          | directCallName currentMod f == Just "Foreign_Object_fromFoldable"
          , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray" ->
              Just { kind: FlatForeignObject, source: FlatMapForeignObjectFromArray { arr } }
        Just (Tuple f [ action ])
          | directCallName currentMod f == Just "Foreign_Object_runST"
          , Just arr <- matchForeignObjectFromArrayST currentMod action ->
              Just { kind: FlatForeignObject, source: FlatMapForeignObjectFromArray { arr } }
        _ -> Nothing
    isEmptyMapInit e = case stripCodegenWrappers e of
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "empty"))) -> true
      NeutralExpr (Var (Qualified Nothing (Ident "empty"))) | currentMod == "Data_Map_Internal" -> true
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Map.Internal")) _) _ _ (Ident "Leaf") []) -> true
      _ -> false
    isIntTuplePipe pipe =
      isEmptyMapInit pipe.init && Array.all (\s -> case s of
        BatchAlterTuple r ->
          let okSome = case r.someArm of
                Nothing -> true
                Just e -> unwrapType (inferTypeExpr currentMod aritiesMap Map.empty (Map.singleton r.fieldVar Int) e) == Int
              okNone = case r.noneArm of
                Nothing -> true
                Just e -> unwrapType (inferTypeExpr currentMod aritiesMap Map.empty Map.empty e) == Int
          in okSome && okNone
        BatchCondDeleteTuple _ -> true
      ) pipe.steps
    isIntCombineFn combine = case directCallName currentMod combine of
      Just "Data_Semiring_intAdd" -> true
      Just "Data_Ring_intSub" -> true
      Just "Data_Semiring_intMul" -> true
      _ -> case extractDirectAbsParams 2 combine of
        Just (Tuple [ p0, p1 ] cBody) ->
          let cTy = inferTypeExpr currentMod aritiesMap Map.empty Map.empty combine
              cArgTys = extractAllArgTypes cTy
              p0Ty = fromMaybe Any (Array.index cArgTys 0)
              p1Ty = fromMaybe Any (Array.index cArgTys 1)
              cBound = Map.insert p1 Int (Map.insert p0 Int Map.empty)
              retTy = unwrapType (inferTypeExpr currentMod aritiesMap Map.empty cBound cBody)
          in unwrapType p0Ty == Int && unwrapType p1Ty == Int && retTy == Int
        _ -> false
    matchIntMapInsertFold e =
      let foldMb = case stripCodegenWrappers e of
            NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
              Just (FoldArray r) | not r.isRight && isEmptyMapInit r.init -> Just r
              _ -> Nothing
            NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
              Just (FoldArray r) | not r.isRight && isEmptyMapInit r.init -> Just r
              _ -> Nothing
            _ -> Nothing
      in case foldMb of
        Just r -> case extractFoldStep2 r.fn of
          Just (Tuple [ accParam, elParam ] stepBody) | accParam /= "_" && elParam /= "_" ->
            let callMb = case stripCodegenWrappers stepBody of
                  NeutralExpr (App bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true bFn (NonEmptyArray.toArray bArgs)
                  NeutralExpr (UncurriedApp bFn bArgs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true bFn bArgs
                  _ -> Nothing
            in case callMb of
              Just (MapInsert { keyKind: Just OrdInt, key, val: vExpr, map: mp })
                | localVarName mp == Just accParam
                , not (exprMentionsVar accParam key)
                , not (exprMentionsVar accParam vExpr) ->
                    Just { kind: FlatIntHashMap, source: FlatMapIntInsertFold { accParam, elParam, arr: r.arr, keyExpr: key, valExpr: vExpr } }
              _ -> Nothing
          _ -> Nothing
        Nothing -> Nothing
    producerKind knownFlat e =
      case matchForeignObjectFromArray e of
        Just fo -> Just fo
        Nothing -> if not hasMapAdt then Nothing else
          case matchTupleMapBatchPipeline currentMod reuseContext.localOrdKinds hasMapAdt e of
            Just pipe ->
              let k = if isIntTuplePipe pipe then FlatTupleBorrowedIntHashMap else FlatTupleHashMap
              in Just { kind: k, source: FlatMapTupleBatch pipe }
            Nothing -> case matchStrMapUnionFold currentMod reuseContext.localOrdKinds hasMapAdt e of
              Just ufold ->
                let k = if isIntCombineFn ufold.combine then FlatStrIntBorrowedHashMap else FlatStrBorrowedHashMap
                in Just { kind: k, source: FlatMapStrUnionFold ufold }
              Nothing -> case matchIntMapInsertFold e of
                Just imf -> Just imf
                Nothing -> do
                  Tuple f as <- matchCallOf e
                  call <- MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true f as
                  let isFlatIntSet x = case localVarName x of
                        Just nm -> Map.lookup nm knownFlat == Just FlatIntSet
                        Nothing -> false
                      st = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt true e
                  if isStrHashStream st then
                    Just { kind: FlatStrHashMap, source: FlatMapCall { fn: f, args: as } }
                  else case call of
                    SetFromFoldableArray { keyKind: Just OrdInt } ->
                      Just { kind: FlatIntSet, source: FlatMapCall { fn: f, args: as } }
                    MapUnion { keyKind: Just OrdInt, left, right } | isFlatIntSet left && isFlatIntSet right ->
                      Just { kind: FlatIntSet, source: FlatMapCall { fn: f, args: as } }
                    MapIntersection { keyKind: Just OrdInt, left, right } | isFlatIntSet left && isFlatIntSet right ->
                      Just { kind: FlatIntSet, source: FlatMapCall { fn: f, args: as } }
                    MapDifference { keyKind: Just OrdInt, left, right } | isFlatIntSet left && isFlatIntSet right ->
                      Just { kind: FlatIntSet, source: FlatMapCall { fn: f, args: as } }
                    MapFromFoldableArray _ ->
                      Just { kind: FlatSortedMap, source: FlatMapCall { fn: f, args: as } }
                    MapFromFoldableWithArray _ ->
                      Just { kind: FlatSortedMap, source: FlatMapCall { fn: f, args: as } }
                    _ ->
                      if MapIntrinsics.mapStreamDepth st >= 2 then Just { kind: FlatSortedMap, source: FlatMapCall { fn: f, args: as } }
                      else Nothing

    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    isSafeIn knownFlat flatFoldLoops targetName targetKind = go knownFlat flatFoldLoops
      where
      go kf ffl e@(NeutralExpr syn) = case syn of
            Typed _ inner -> go kf ffl inner
            Syn.TypeApp inner _ -> go kf ffl inner
            EffectPure inner -> go kf ffl inner
            Local _ _ -> localVarName e /= Just targetName
            Let mId l v b ->
              let lNm = identOf mId l
              in if lNm == targetName then go kf ffl v
                 else case producerKind kf v of
                   Just prod
                     | not (Set.member lNm (boundNames b))
                     , isSafeIn (Map.insert lNm prod.kind kf) ffl lNm prod.kind b ->
                         let kf' = Map.insert lNm prod.kind kf
                             vOk = if exprMentionsVar targetName v
                                   then prod.kind == FlatIntSet && targetKind == FlatIntSet
                                   else true
                         in vOk && go kf' ffl b
                   _ -> go kf ffl v && go kf ffl b
            LetRec _ bs b -> case NonEmptyArray.toArray bs of
              [ Tuple (Ident rRaw) rVal ]
                | rNm <- sanitizeIdent rRaw
                , not (exprMentionsVar targetName rVal)
                , Just (Tuple rPs rBody) <- case stripCodegenWrappers rVal of
                    NeutralExpr (Abs ps ib) -> Just (Tuple (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)) ib)
                    NeutralExpr (UncurriedAbs ps ib) -> Just (Tuple (map (\(Tuple m l) -> identOf m l) ps) ib)
                    _ -> Nothing
                , Just fmSpec <- extractInOrderMapFoldLetRec rNm rPs rBody
                , targetKind == FlatSortedMap || targetKind == FlatStrHashMap || targetKind == FlatStrBorrowedHashMap || targetKind == FlatStrIntBorrowedHashMap || targetKind == FlatTupleHashMap || targetKind == FlatTupleBorrowedIntHashMap ->
                    let allCallsFlat = checkCalls b
                          where
                          checkCalls ce = case matchCallOf ce of
                            Just (Tuple cf cas) | localVarName cf == Just rNm && Array.length cas == 2 ->
                              let okArg = case Array.index cas fmSpec.mapIdx >>= localVarName of
                                    Just nm -> Map.lookup nm kf == Just targetKind
                                    Nothing -> false
                              in okArg && Array.all checkCalls cas
                            _ -> Array.all checkCalls (exprChildren ce)
                    in allCallsFlat && go kf (Map.insert rNm { mapIdx: fmSpec.mapIdx, flatKind: targetKind } ffl) b
              _ -> not (exprMentionsVar targetName e)
            Abs _ _ -> not (exprMentionsVar targetName e)
            UncurriedAbs _ _ -> not (exprMentionsVar targetName e)
            UncurriedEffectAbs _ _ -> not (exprMentionsVar targetName e)
            Branch _ _ | targetKind /= FlatForeignObject, Just br <- matchInlinedMapSizeOrEmptyBranch currentMod e, br.mapVar == targetName -> true
            _ -> case matchCallOf e of
              Just (Tuple f as) ->
                let checkFoOp = if targetKind /= FlatForeignObject then false else
                      case matchFusedOptCall currentMod e of
                        Just (OptForeignObjectLookup kExpr oExpr) | localVarName oExpr == Just targetName -> go kf ffl kExpr
                        _ -> case directCallName currentMod f, as of
                          Just "Foreign_Object_size", [ obj ] | localVarName obj == Just targetName -> true
                          Just "Foreign_Object_isEmpty", [ obj ] | localVarName obj == Just targetName -> true
                          Just "Foreign_Object_member", [ k, obj ] | localVarName obj == Just targetName -> go kf ffl k
                          Just "Foreign_Object_lookup", [ k, obj ] | localVarName obj == Just targetName -> go kf ffl k
                          Just "Foreign_Object_fold", [ cb, initE, obj ] | localVarName obj == Just targetName ->
                            case extractDirectAbsParams 3 cb of
                              Just (Tuple ps fBody) | not (Array.elem targetName ps) -> go kf ffl initE && go kf ffl fBody
                              _ -> false
                          _, _ -> false
                    checkSize = if targetKind == FlatForeignObject then false else case directCallName currentMod f, as of
                      Just fnNm, [ mp ] | (fnNm == "Data_Map_Internal_size" || fnNm == "Data_Set_size" || fnNm == "Data_Map_Internal_isEmpty" || fnNm == "Data_Set_isEmpty") && localVarName mp == Just targetName -> true
                      _, _ -> false
                    checkFlatLoopCall = case localVarName f >>= \fnNm -> Map.lookup fnNm ffl of
                      Just fm | Array.length as == 2 ->
                        Array.all (\(Tuple idx a) -> if idx == fm.mapIdx && localVarName a == Just targetName then true else go kf ffl a) (Array.mapWithIndex Tuple as)
                      _ -> false
                    checkFoldArray = case arrayIntrinsicCall currentMod false f as of
                      Just (FoldArray { fn: fExpr, init, arr }) -> case extractFoldStep2 fExpr of
                        Just (Tuple ps sBody) | not (Array.elem targetName ps) ->
                          go kf ffl init && go kf ffl arr && go kf ffl sBody
                        _ -> false
                      _ -> false
                    isFlatHashFoldKind =
                      targetKind == FlatStrHashMap
                        || targetKind == FlatStrBorrowedHashMap
                        || targetKind == FlatStrIntBorrowedHashMap
                        || targetKind == FlatTupleHashMap
                        || targetKind == FlatTupleBorrowedIntHashMap
                    checkMapFold = if targetKind == FlatIntHashMap || targetKind == FlatForeignObject then false else
                      let checkMapFoldParts isWithIdx stepFn initExpr srcExpr =
                            let stOk = case if isWithIdx then extractDirectAbsParams 3 stepFn else extractDirectAbsParams 2 stepFn of
                                  Just (Tuple ps sBody) | not (Array.elem targetName ps) -> go kf ffl sBody
                                  _ -> not (exprMentionsVar targetName stepFn) && go kf ffl stepFn
                                stream = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt true srcExpr
                                sameFlat x = case localVarName x of
                                  Just nm -> Map.lookup nm kf == Just targetKind
                                  Nothing -> false
                                srcOk = case stream of
                                  StreamLeaf mExpr -> localVarName mExpr == Just targetName
                                  StreamIntersection { keyKind, left: StreamLeaf l, right: StreamLeaf r } ->
                                    not isFlatHashFoldKind && sameFlat l && sameFlat r && (targetKind == FlatSortedMap || keyKind == Just OrdInt)
                                  StreamDifference { keyKind, left: StreamLeaf l, right: StreamLeaf r } ->
                                    not isFlatHashFoldKind && sameFlat l && sameFlat r && (targetKind == FlatSortedMap || keyKind == Just OrdInt)
                                  StreamUnsafeDifference { keyKind, left: StreamLeaf l, right: StreamLeaf r } ->
                                    not isFlatHashFoldKind && sameFlat l && sameFlat r && (targetKind == FlatSortedMap || keyKind == Just OrdInt)
                                  _ -> false
                            in stOk && srcOk && go kf ffl initExpr
                      in case stripCodegenWrappers f, as of
                        NeutralExpr (Accessor foldDict (GetProp propName)), [ stepFn, initExpr, srcExpr ]
                          | (propName == "foldl" && (directCallName currentMod foldDict == Just "Data_Set_foldableSet" || directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap"))
                            || (propName == "foldlWithIndex" && directCallName currentMod foldDict == Just "Data_Map_Internal_foldableWithIndexMap") ->
                              checkMapFoldParts (propName == "foldlWithIndex") stepFn initExpr srcExpr
                        _, [ foldDict, stepFn, initExpr, srcExpr ]
                          | (directCallName currentMod f == Just "Data_Foldable_foldl" && (directCallName currentMod foldDict == Just "Data_Set_foldableSet" || directCallName currentMod foldDict == Just "Data_Map_Internal_foldableMap"))
                            || (directCallName currentMod f == Just "Data_FoldableWithIndex_foldlWithIndex" && directCallName currentMod foldDict == Just "Data_Map_Internal_foldableWithIndexMap") ->
                              checkMapFoldParts (directCallName currentMod f == Just "Data_FoldableWithIndex_foldlWithIndex") stepFn initExpr srcExpr
                        _, _ -> if isFlatHashFoldKind then false else case ListIntrinsics.matchListIntrinsicCall currentMod true true f as of
                          Just (ListFoldl { foldFn: stepFn, init: initExpr, list })
                            | Just { mapExpr: srcExpr, fieldIdx } <- extractMapKeysOrValsExpr hasMapAdt list
                            , (fieldIdx == 2 || targetKind == FlatSortedMap) ->
                                checkMapFoldParts false stepFn initExpr srcExpr
                          _ -> false
                    checkMapOp = if targetKind == FlatForeignObject then false else case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true f as of
                      Just (MapMember { keyKind, key, map: mp })
                        | localVarName mp == Just targetName ->
                            (((targetKind == FlatIntSet || targetKind == FlatIntHashMap) && keyKind == Just OrdInt)
                              || ((targetKind == FlatStrHashMap || targetKind == FlatStrBorrowedHashMap || targetKind == FlatStrIntBorrowedHashMap) && keyKind == Just OrdString)
                              || ((targetKind == FlatTupleHashMap || targetKind == FlatTupleBorrowedIntHashMap) && keyKind == Just (OrdTuple OrdInt OrdString))
                              || targetKind == FlatSortedMap) && go kf ffl key
                      Just (MapLookup { keyKind, key, map: mp })
                        | localVarName mp == Just targetName ->
                            ((targetKind == FlatIntHashMap && keyKind == Just OrdInt)
                              || ((targetKind == FlatStrHashMap || targetKind == FlatStrBorrowedHashMap || targetKind == FlatStrIntBorrowedHashMap) && keyKind == Just OrdString)
                              || ((targetKind == FlatTupleHashMap || targetKind == FlatTupleBorrowedIntHashMap) && keyKind == Just (OrdTuple OrdInt OrdString))
                              || targetKind == FlatSortedMap) && go kf ffl key
                      _ -> false
                in checkFoOp || checkSize || checkFlatLoopCall || checkFoldArray || checkMapFold || checkMapOp
                     || (go kf ffl f && Array.all (go kf ffl) as)
              Nothing -> Array.all (go kf ffl) (exprChildren e)
  in case producerKind reuseContext.flatMapVars val of
       Just prod
         | not (Set.member name (boundNames body))
         , isSafeIn (Map.insert name prod.kind reuseContext.flatMapVars) reuseContext.flatMapFoldLoops name prod.kind body ->
             Just prod
       _ -> Nothing
