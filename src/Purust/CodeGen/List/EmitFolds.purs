-- | Fused Data.List call-with-transforms pipeline emission.
module Purust.CodeGen.List.EmitFolds
  ( emitListCallWithTransforms
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics (ListCall(..), ListEqKind(..), ListOrdKind(..), ListTransform(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics (KeyOrd(..), MapStream(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (EmitExprFn, FlatMapKind(..), LoopContext, ReuseContext)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, isTrivialPureArg, localIdentOf, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, keyOrdValueCmpBody, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Map.Analysis (extractMapKeysOrValsExpr)
import Purust.CodeGen.List.EmitProducer (emitProducerToVec, emitProducerToVecWith)
import Purust.CodeGen.List.EmitSpecialFolds (tryEmitEndoListFold, tryEmitRevAccListFold)

emitListCallWithTransforms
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
  -> Array ListTransform
  -> ListCall
  -> Maybe String
emitListCallWithTransforms emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy transforms call =
      let
        listTypesPrefix = if currentMod == "Data_List_Types" then "crate::" else "Purs_Data_List_Types::"
        listModPrefix = if currentMod == "Data_List" then "crate::" else "Purs_Data_List::"
        ordPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        listTy = ADT "List" [ "Data", "List", "Types", "List" ] []
        orderingTy = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
        listRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false listTy
        emitBoxed expectedTy argAlive expr =
          let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
        emitBorrowedList tag argAlive expr = case stripCodegenWrappers expr of
          NeutralExpr (Local (Just (Ident n)) _) ->
            let nSan = sanitizeIdent n
                localTy = fromMaybe Any (Map.lookup nSan bound)
            in if Set.member nSan reuseContext.borrowedAdtVars && codegenExprTypeWithValueEnums valueEnums currentMod false localTy == listRustRepr then
                 Tuple "" nSan
               else if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == listRustRepr then
                 Tuple "" (nSan <> ".as_ref()")
               else
                 Tuple ("let __lk_" <> tag <> " = " <> emitBoxed listTy argAlive expr <> "; ") ("__lk_" <> tag <> ".as_ref()")
          _ -> Tuple ("let __lk_" <> tag <> " = " <> emitBoxed listTy argAlive expr <> "; ") ("__lk_" <> tag <> ".as_ref()")
        unboxBorrowedVal ty refExpr = case unwrapType ty of
          Int -> "(" <> refExpr <> ").unwrap_int()"
          Number -> "(" <> refExpr <> ").unwrap_number()"
          Boolean -> "(" <> refExpr <> ").unwrap_bool()"
          Char -> "(" <> refExpr <> ").unwrap_char()"
          _ -> boxUnbox renames valueEnums globalClassFields currentMod ty Any ("(" <> refExpr <> ").clone()")
        isCopyScalarTy ty = case unwrapType ty of
          Int -> true
          Number -> true
          Boolean -> true
          Char -> true
          _ -> false
        transformFreeVars = Array.foldl (\acc t -> case t of
          ListTransformMap f -> Set.union acc (freeVariables f)
          ListTransformFilter p -> Set.union acc (freeVariables p)) Set.empty transforms
        -- Emit inline filter/map stages operating directly on the streamed element.
        buildTransformPipelineWith :: ReuseContext -> String -> ExprType -> Boolean -> Set.Set String -> Maybe { code :: String, curVar :: String, curTy :: ExprType, curIsRef :: Boolean }
        buildTransformPipelineWith pipeCtx skipStmt initTy initIsRef stepAlive =
          Array.foldl (\mbSt (Tuple idx tr) -> do
            st <- mbSt
            case tr of
              ListTransformFilter pred -> case extractAbsParams 1 pred of
                Just (Tuple [ p0 ] pBody) ->
                  let pTy = fromMaybe Any (Array.head (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)))
                      pBound = if p0 /= "_" then Map.insert p0 pTy bound else bound
                      pOuterFree = Set.delete p0 (freeVariables pBody)
                      pAlive = Set.delete p0 (Set.union stepAlive pOuterFree)
                      valExpr = if st.curIsRef then unboxBorrowedVal pTy st.curVar
                                else boxUnbox renames valueEnums globalClassFields currentMod pTy st.curTy
                                  (if isCopyScalarTy st.curTy then st.curVar else st.curVar <> ".clone()")
                      bindP = if p0 /= "_" then "let mut " <> p0 <> " = " <> valExpr <> "; " else ""
                      pRaw = emitExpr renames valueEnums currentMod allZeroArity pipeCtx (argLoopContext mbLoop) aritiesMap globalClassFields pBound pAlive false pBody
                      pCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields pBound pBody) pRaw
                  in Just (st { code = st.code <> "        if !({ " <> bindP <> pCode <> " }) { " <> skipStmt <> " }\n" })
                _ -> Nothing
              ListTransformMap fn -> case extractAbsParams 1 fn of
                Just (Tuple [ p0 ] mBody) ->
                  let pTy = fromMaybe Any (Array.head (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fn)))
                      mBound = if p0 /= "_" then Map.insert p0 pTy bound else bound
                      mOuterFree = Set.delete p0 (freeVariables mBody)
                      mAlive = Set.delete p0 (Set.union stepAlive mOuterFree)
                      mOutRawTy = inferTypeExpr currentMod aritiesMap globalClassFields mBound mBody
                      mOutTy = if isCopyScalarTy mOutRawTy then unwrapType mOutRawTy else Any
                      mOutTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true mOutTy
                      valExpr = if st.curIsRef then unboxBorrowedVal pTy st.curVar
                                else boxUnbox renames valueEnums globalClassFields currentMod pTy st.curTy st.curVar
                      bindP = if p0 /= "_" then "let mut " <> p0 <> " = " <> valExpr <> "; " else ""
                      mRaw = emitExpr renames valueEnums currentMod allZeroArity pipeCtx (argLoopContext mbLoop) aritiesMap globalClassFields mBound mAlive false mBody
                      mCode = boxUnbox renames valueEnums globalClassFields currentMod mOutTy mOutRawTy mRaw
                      nextVar = "__lf_s" <> show idx
                  in Just { code: st.code <> "        let " <> nextVar <> ": " <> mOutTyStr <> " = { " <> bindP <> mCode <> " };\n", curVar: nextVar, curTy: mOutTy, curIsRef: false }
                _ -> Nothing
          ) (Just { code: "", curVar: "__lf_h", curTy: initTy, curIsRef: initIsRef }) (Array.mapWithIndex Tuple transforms)
        buildTransformPipelineFrom = buildTransformPipelineWith reuseContext "continue;"
        buildTransformPipeline = buildTransformPipelineFrom Any true
        retList code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy listTy code)
      in case call of
        ListLength { list } ->
          let Tuple lBind lRef = emitBorrowedList "len" alive list
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("{ " <> lBind <> listModPrefix <> "__purust_list_length(" <> lRef <> ") }"))
        ListToArray { list, reversed } ->
          let revStmt = if reversed then "    __lf_out.reverse();\n" else ""
          in if Array.null transforms then
               let Tuple lBind lRef = emitBorrowedList "ta" alive list
                   loopCode = "{\n    " <> lBind <> "let mut __lf_out: Vec<crate::UnknownType> = Vec::new();\n" <>
                     "    let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                     "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                     "        __lf_out.push(__lf_h.clone());\n        __lf_cur = __lf_t.as_ref();\n    }\n" <> revStmt <>
                     "    crate::mk_array(__lf_out)\n}"
               in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any loopCode)
             else case buildTransformPipeline (Set.union alive transformFreeVars) of
               Nothing -> Nothing
               Just pipe ->
                 let Tuple lBind lRef = emitBorrowedList "ta" (Set.union alive transformFreeVars) list
                     pushExpr = if pipe.curIsRef then "(" <> pipe.curVar <> ").clone()"
                                else boxUnbox renames valueEnums globalClassFields currentMod Any pipe.curTy pipe.curVar
                     loopCode = "{\n    " <> lBind <> "let mut __lf_out: Vec<crate::UnknownType> = Vec::new();\n" <>
                       "    let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                       "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                       "        __lf_cur = __lf_t.as_ref();\n" <> pipe.code <>
                       "        __lf_out.push(" <> pushExpr <> ");\n    }\n" <> revStmt <>
                       "    crate::mk_array(__lf_out)\n}"
                 in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any loopCode)
        ListSortBy { cmpKind, cmp, list } ->
          let lCode = emitBoxed listTy alive list
          in case cmpKind of
            Just ListOrdInt ->
              retList (listModPrefix <> "__purust_list_sort_int(" <> lCode <> ")")
            Just ListOrdString ->
              retList (listModPrefix <> "__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref()), " <> lCode <> ")")
            Nothing ->
              let cmpCode = emitBoxed (Func [ Any, Any ] orderingTy) (Set.union alive (freeVariables list)) cmp
              in retList ("{ let __lc = " <> cmpCode <> "; " <> listModPrefix <> "__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| match __lc(__a.clone(), __b.clone()) { " <> ordPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> ordPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> ordPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }, " <> lCode <> ") }")
        ListSortGroupBy { cmpKind, cmp, eqKind, eq, list } ->
          case cmpKind, eqKind of
            Just ListOrdInt, Just ListEqInt ->
              let Tuple lBind lRef = emitBorrowedList "sg" alive list
              in retList ("{ " <> lBind <> listModPrefix <> "__purust_list_sort_group_int(" <> lRef <> ") }")
            _, _ ->
              let lCode = emitBoxed listTy alive list
                  Tuple cmpBind cmpExpr = case cmpKind of
                    Just ListOrdInt -> Tuple "" "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int())"
                    Just ListOrdString -> Tuple "" "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref())"
                    Nothing ->
                      let cmpCode = emitBoxed (Func [ Any, Any ] orderingTy) (Set.unions [ alive, freeVariables eq, freeVariables list ]) cmp
                      in Tuple ("let __lc = " <> cmpCode <> "; ") ("|__a: &crate::UnknownType, __b: &crate::UnknownType| match __lc(__a.clone(), __b.clone()) { " <> ordPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> ordPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> ordPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }")
                  Tuple eqBind eqExpr = case eqKind of
                    Just ListEqInt -> Tuple "" "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int() == __b.unwrap_int()"
                    Just ListEqString -> Tuple "" "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref() == __b.unwrap_string_ref()"
                    Nothing ->
                      let eqCode = emitBoxed (Func [ Any, Any ] Boolean) (Set.union alive (freeVariables list)) eq
                      in Tuple ("let __le = " <> eqCode <> "; ") "|__a: &crate::UnknownType, __b: &crate::UnknownType| __le(__a.clone(), __b.clone())"
              in retList ("{ " <> cmpBind <> eqBind <> listModPrefix <> "__purust_list_sort_group_by(" <> cmpExpr <> ", " <> eqExpr <> ", " <> lCode <> ") }")
        ListGroupBy { eqKind, eq, list } ->
          let Tuple lBind lRef = emitBorrowedList "grp" alive list
          in case eqKind of
            Just ListEqInt ->
              retList ("{ " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int() == __b.unwrap_int(), " <> lRef <> ") }")
            Just ListEqString ->
              retList ("{ " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref() == __b.unwrap_string_ref(), " <> lRef <> ") }")
            Nothing ->
              let eqCode = emitBoxed (Func [ Any, Any ] Boolean) (Set.union alive (freeVariables list)) eq
              in retList ("{ let __le = " <> eqCode <> "; " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __le(__a.clone(), __b.clone()), " <> lRef <> ") }")
        ListAnyAll { isAll, pred, list } ->
          let baseReuse = reuseContext { targetUnboxedRet = Nothing, targetArrayPush = Nothing }
              initVal = if isAll then "true" else "false"
              stopVal = if isAll then "false" else "true"
              listAliveKeep = case localVarName list of
                Just nm -> Set.singleton nm
                Nothing -> Set.empty
              aliveWithList = Set.union alive listAliveKeep
              Tuple lBind lRef = emitBorrowedList "la" (Set.unions [ alive, freeVariables pred, transformFreeVars ]) list
              peelLetsToAbs outerElTy curBound curReuse stmts e =
                let curElTy = case unwrapType outerElTy of
                      Any -> fromMaybe Any (Array.head (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)))
                      _ -> outerElTy
                in case extractDirectAbsParams 1 e of
                  Just (Tuple params body) ->
                    let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)
                        elParam = fromMaybe "_" (Array.index params 0)
                        inferredArgTy = fromMaybe Any (Array.index argTys 0)
                        elTy = if unwrapType inferredArgTy == Any then curElTy else inferredArgTy
                    in Just { setupStmts: stmts, curBound, curReuse, elParam, elTy, body }
                  Nothing -> case stripCodegenWrappers e of
                    NeutralExpr (Let mbId lvl val inner)
                      | nm <- localIdentOf mbId lvl
                      , not (Set.member nm transformFreeVars) ->
                      let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                          valAlive = Set.unions [ aliveWithList, transformFreeVars, freeVariables inner ]
                          valCode = emitExpr renames valueEnums currentMod allZeroArity curReuse (argLoopContext mbLoop) aritiesMap globalClassFields curBound valAlive false val
                          stmt = if nm == "_" then "    let _ = " <> valCode <> ";\n" else "    let mut " <> nm <> " = " <> valCode <> ";\n"
                          nextBound = if nm == "_" then curBound else Map.insert nm valTy curBound
                          nextReuse = if nm == "_" then curReuse else shadowReuseVars [ nm ] curReuse
                      in peelLetsToAbs curElTy nextBound nextReuse (stmts <> stmt) inner
                    _ -> Nothing
              tryDirectCallEta = case stripCodegenWrappers pred of
                _ | Just fullName <- directCallName currentMod pred
                  , not (Set.member fullName allZeroArity)
                  , Just fnTy <- Map.lookup fullName aritiesMap
                  , [ elArgTy ] <- extractAllArgTypes fnTy ->
                      let elIdent = Just (Ident "__purust_la_el")
                          elLvl = Level (-1)
                          body = NeutralExpr (App pred (NonEmptyArray.singleton (NeutralExpr (Local elIdent elLvl))))
                      in Just { elParam: "__purust_la_el", elTy: elArgTy, body }
                NeutralExpr (App g partialArgs)
                  | pArr <- NonEmptyArray.toArray partialArgs
                  , Just fullName <- directCallName currentMod g
                  , not (Set.member fullName allZeroArity)
                  , Just fnTy <- Map.lookup fullName aritiesMap
                  , argTys <- extractAllArgTypes fnTy
                  , Array.length argTys == Array.length pArr + 1
                  , Array.all (\a -> isJust (localVarName a) || isTrivialPureArg a) pArr
                  , not (Set.member "__purust_la_el" (freeVariables pred)) ->
                      let elIdent = Just (Ident "__purust_la_el")
                          elLvl = Level (-1)
                          elArgTy = fromMaybe Any (Array.last argTys)
                          body = NeutralExpr (App g (NonEmptyArray.snoc partialArgs (NeutralExpr (Local elIdent elLvl))))
                      in Just { elParam: "__purust_la_el", elTy: elArgTy, body }
                _ -> Nothing
              emitListAnyAllLoop setupStmts pipeCode bindEl predCode =
                let stopCond = if isAll then "!(" <> predCode <> ")" else predCode
                    loopCode = "{\n    " <> lBind <> "\n" <> setupStmts <>
                      "    let mut __la_res = " <> initVal <> ";\n" <>
                      "    let mut __la_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                      "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__la_cur {\n" <>
                      "        __la_cur = __lf_t.as_ref();\n" <>
                      pipeCode <>
                      "        if { " <> bindEl <> stopCond <> " } { __la_res = " <> stopVal <> "; break; }\n" <>
                      "    }\n    __la_res\n}"
                in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean loopCode)
              emitInlined setupStmts curBound curReuse elP elTy body =
                let outerFree = Set.delete elP (freeVariables body)
                    loopBound = if elP /= "_" then Map.insert elP elTy curBound else curBound
                    loopAlive = Set.delete elP (Set.unions [ aliveWithList, outerFree, transformFreeVars ])
                    shadowedReuse = if elP /= "_" then shadowReuseVars [ elP ] curReuse else curReuse
                in if Array.null transforms then
                     let noShadow = not (Set.member elP (boundNames body))
                         canBorrowStr = elP /= "_" && unwrapType elTy == String && noShadow
                           && strVarIsBorrowSafe currentMod aritiesMap curReuse.strBorrowFns Nothing elP body
                         canBorrowEl = not canBorrowStr && elP /= "_"
                           && codegenExprTypeWithValueEnums valueEnums currentMod false elTy == "crate::UnknownType"
                           && noShadow
                         predReuse =
                           if canBorrowStr then shadowedReuse { borrowedStrVars = Set.insert elP shadowedReuse.borrowedStrVars }
                           else if canBorrowEl then shadowedReuse { borrowedRefValVars = Set.insert elP shadowedReuse.borrowedRefValVars }
                           else shadowedReuse
                         bindEl = if elP == "_" then ""
                           else if canBorrowStr then "let " <> elP <> ": &str = (__lf_h).unwrap_string_ref(); "
                           else if canBorrowEl then "let " <> elP <> ": &crate::UnknownType = __lf_h; "
                           else "let mut " <> elP <> " = " <> unboxBorrowedVal elTy "__lf_h" <> "; "
                         predRaw = emitExpr renames valueEnums currentMod allZeroArity predReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound loopAlive false body
                         predCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) predRaw
                     in emitListAnyAllLoop setupStmts "" bindEl predCode
                   else case buildTransformPipeline (Set.unions [ aliveWithList, outerFree, transformFreeVars ]) of
                     Nothing -> Nothing
                     Just pipe ->
                       let elExpr = if pipe.curIsRef then unboxBorrowedVal elTy pipe.curVar
                                    else boxUnbox renames valueEnums globalClassFields currentMod elTy pipe.curTy pipe.curVar
                           bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> elExpr <> "; " else ""
                           predRaw = emitExpr renames valueEnums currentMod allZeroArity shadowedReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound loopAlive false body
                           predCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) predRaw
                       in emitListAnyAllLoop setupStmts pipe.code bindEl predCode
          in case peelLetsToAbs Any bound baseReuse "" pred of
            Just r -> emitInlined r.setupStmts r.curBound r.curReuse r.elParam r.elTy r.body
            Nothing -> case tryDirectCallEta of
              Just r -> emitInlined "" bound baseReuse r.elParam r.elTy r.body
              Nothing ->
                let predTy = inferTypeExpr currentMod aritiesMap globalClassFields bound pred
                    pArgTy = fromMaybe Any (Array.head (extractAllArgTypes predTy))
                    pRetTy = extractFinalRetType predTy
                    retIsBool = unwrapType pRetTy == Boolean
                    targetPredTy = Func [ pArgTy ] (if retIsBool then Boolean else Any)
                    predFnCode = emitBoxed targetPredTy (Set.unions [ aliveWithList, transformFreeVars ]) pred
                    setupStmts = "    let __la_pred = " <> predFnCode <> ";\n"
                    invokeRaw = "(__la_pred).invoke(__la_v_el)"
                    predCode = if retIsBool then invokeRaw else boxUnbox renames valueEnums globalClassFields currentMod Boolean Any invokeRaw
                in if Array.null transforms then
                     let bindEl = "let __la_v_el = " <> unboxBorrowedVal pArgTy "__lf_h" <> "; "
                     in emitListAnyAllLoop setupStmts "" bindEl predCode
                   else case buildTransformPipeline (Set.unions [ aliveWithList, freeVariables pred, transformFreeVars ]) of
                     Nothing -> Nothing
                     Just pipe ->
                       let elExpr = if pipe.curIsRef then unboxBorrowedVal pArgTy pipe.curVar
                                    else boxUnbox renames valueEnums globalClassFields currentMod pArgTy pipe.curTy pipe.curVar
                           bindEl = "let __la_v_el = " <> elExpr <> "; "
                       in emitListAnyAllLoop setupStmts pipe.code bindEl predCode
        ListFoldl { foldFn, init, list } -> case extractAbsParams 2 foldFn of
          Just (Tuple [ accP, elP ] body) ->
            let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn
                argTys = extractAllArgTypes fTy
                accTy = fromMaybe Any (Array.index argTys 0)
                elTy = fromMaybe Any (Array.index argTys 1)
                accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables list ]) init
                b0 = if accP /= "_" then Map.insert accP accTy bound else bound
                loopBound = if elP /= "_" then Map.insert elP elTy b0 else b0
                outerFree = Set.delete elP (Set.delete accP (freeVariables body))
                loopAlive = Set.delete elP (Set.delete accP (Set.union alive outerFree))
                bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> unboxBorrowedVal elTy "__lf_h" <> "; " else ""
                mkStepCodeWith curReuse =
                  let sRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound loopAlive false body
                      sTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
                  in boxUnbox renames valueEnums globalClassFields currentMod accTy sTy sRaw
                stepCode = mkStepCodeWith reuseContext
                -- Deforest `List.foldl f z (Data.Map.Internal.keys/values m)` (including
                -- `Data.Set`'s Foldable instance `foldl f x <<< toList`) into an iterative
                -- in-order walk over `&Map` (or flat `Vec<i64>` / `Vec<(Value, Value)>` for
                -- `FlatIntSet` / `FlatSortedMap` bindings), avoiding all intermediate `List::Cons` nodes.
            in case (if Array.null transforms then extractMapKeysOrValsExpr (Map.member "Data_Map_Internal_Node" aritiesMap) list else Nothing) of
              Just { mapExpr, fieldIdx } ->
                let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap && Map.member "Data_Ord_ordInt" aritiesMap
                    hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
                    flatIntSetVar e = case localVarName e of
                      Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatIntSet -> Just nm
                      _ -> Nothing
                    flatSortedMapVar e = case localVarName e of
                      Just nm | Map.lookup nm reuseContext.flatMapVars == Just FlatSortedMap -> Just nm
                      _ -> Nothing
                    accPat = if accP == "_" then "_lf_acc" else "mut " <> accP
                    bindElInt = if elP == "_" then "" else if unwrapType elTy == Int then "let mut " <> elP <> ": i64 = __k_i; " else "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__k_i)" <> "; "
                    intSetStepClosure = "|" <> accPat <> ": " <> accTyStr <> ", __k_i: i64| -> " <> accTyStr <> " { " <> bindElInt <> stepCode <> " }"
                    kvElRef = if fieldIdx == 2 then "__k" else "__v"
                    bindElKv = if elP == "_" then "" else "let mut " <> elP <> " = " <> unboxBorrowedVal elTy kvElRef <> "; "
                    kvStepClosure = "|" <> accPat <> ": " <> accTyStr <> ", __k: &crate::UnknownType, __v: &crate::UnknownType| -> " <> accTyStr <> " { " <> bindElKv <> stepCode <> " }"
                    tupleRustLf = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
                    emitOrdValCmp keyKind ordExpr cmpAlive = case keyKind of
                      Just OrdInt -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int())" }
                      Just OrdString -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref())" }
                      Just OrdNumber -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_number().total_cmp(&__b.unwrap_number())" }
                      Just k -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> keyOrdValueCmpBody tupleRustLf 0 k "__a" "__b" }
                      _ ->
                        let ordTy = ADT "Ord" [ "Data", "Ord", "Ord" ] []
                            ordCode = emitBoxed ordTy cmpAlive ordExpr
                        in { bind: "let __lf_ord = " <> ordCode <> "; let __lf_cmp = |__a: &crate::UnknownType, __b: &crate::UnknownType| match (__lf_ord.compare)(__a.clone(), __b.clone()).unwrap_ordering() { Purs_Data_Ordering::Ordering::LT => std::cmp::Ordering::Less, Purs_Data_Ordering::Ordering::GT => std::cmp::Ordering::Greater, Purs_Data_Ordering::Ordering::EQ => std::cmp::Ordering::Equal }; ", ref: "&__lf_cmp" }
                    emitFnValCmp keyKind cmpFnExpr cmpAlive = case keyKind of
                      Just OrdInt -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int())" }
                      Just OrdString -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref())" }
                      Just OrdNumber -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_number().total_cmp(&__b.unwrap_number())" }
                      Just k -> { bind: "", ref: "|__a: &crate::UnknownType, __b: &crate::UnknownType| " <> keyOrdValueCmpBody tupleRustLf 0 k "__a" "__b" }
                      _ ->
                        let cmpCode = emitBoxed (Func [ Any, Any ] Any) cmpAlive cmpFnExpr
                        in { bind: "let __lf_cf = " <> cmpCode <> "; let __lf_cmp = |__a: &crate::UnknownType, __b: &crate::UnknownType| match (__lf_cf)(__a.clone(), __b.clone()).unwrap_ordering() { Purs_Data_Ordering::Ordering::LT => std::cmp::Ordering::Less, Purs_Data_Ordering::Ordering::GT => std::cmp::Ordering::Greater, Purs_Data_Ordering::Ordering::EQ => std::cmp::Ordering::Equal }; ", ref: "&__lf_cmp" }
                    srcAlive = Set.union alive (freeVariables foldFn)
                    stream = MapIntrinsics.matchMapStream currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt mapExpr
                    flatLoop = case stream of
                      StreamIntersection { ord, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                        case fieldIdx, keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                          2, Just OrdInt, Just lNm, Just rNm ->
                            Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_intersection(&" <> lNm <> ", &" <> rNm <> ", __lf_init, " <> intSetStepClosure <> ") }")
                          _, _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                            Just lNm, Just rNm ->
                              let cmp = emitOrdValCmp keyKind ord srcAlive
                              in Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_intersection_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __lf_init, " <> kvStepClosure <> ") }")
                            _, _ -> Nothing
                      StreamDifference { ord, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                        case fieldIdx, keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                          2, Just OrdInt, Just lNm, Just rNm ->
                            Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_difference(&" <> lNm <> ", &" <> rNm <> ", __lf_init, " <> intSetStepClosure <> ") }")
                          _, _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                            Just lNm, Just rNm ->
                              let cmp = emitOrdValCmp keyKind ord srcAlive
                              in Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_difference_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __lf_init, " <> kvStepClosure <> ") }")
                            _, _ -> Nothing
                      StreamUnsafeDifference { cmpFn, keyKind, left: StreamLeaf lExpr, right: StreamLeaf rExpr } ->
                        case fieldIdx, keyKind, flatIntSetVar lExpr, flatIntSetVar rExpr of
                          2, Just OrdInt, Just lNm, Just rNm ->
                            Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mapPrefix <> "__purust_intset_fold_difference(&" <> lNm <> ", &" <> rNm <> ", __lf_init, " <> intSetStepClosure <> ") }")
                          _, _, _, _ -> case flatSortedMapVar lExpr, flatSortedMapVar rExpr of
                            Just lNm, Just rNm ->
                              let cmp = emitFnValCmp keyKind cmpFn srcAlive
                              in Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> cmp.bind <> mapPrefix <> "__purust_mapvec_fold_difference_by(" <> cmp.ref <> ", " <> lNm <> ".as_slice(), " <> rNm <> ".as_slice(), __lf_init, " <> kvStepClosure <> ") }")
                            _, _ -> Nothing
                      StreamLeaf mExpr -> case fieldIdx, flatIntSetVar mExpr, flatSortedMapVar mExpr of
                        2, Just mNm, _ ->
                          Just ("{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; " <> mNm <> ".fold(__lf_init, " <> intSetStepClosure <> ") }")
                        _, _, Just mNm ->
                          Just ("{ let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> "; let mut __lf_step = " <> kvStepClosure <> "; for (__k, __v) in " <> mNm <> ".iter() { __lf_acc = __lf_step(__lf_acc, __k, __v); } __lf_acc }")
                        _, _, _ -> Nothing
                      _ -> Nothing
                    loopCode = case flatLoop of
                      Just fc -> fc
                      Nothing ->
                        let mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
                            mapCode = emitBoxed mapTy (Set.union alive (freeVariables foldFn)) mapExpr
                        in "{ let __lf_init: " <> accTyStr <> " = " <> initCode <> "; let __lf_map = " <> mapCode <> "; " <> mapPrefix <> "__purust_map_fold_entries(__lf_map.as_ref(), __lf_init, " <> kvStepClosure <> ") }"
                in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
              Nothing ->
                -- Deforest `foldl f z (groupBy eq (sortBy cmp xs))` and `foldl f z (groupBy eq xs)`
                -- directly over contiguous runs in a Vec without allocating intermediate sorted or
                -- grouped `List::Cons` cells (and without `NonEmpty` cells when only head + tail length are read).
                let
                  endoFusedFold =
                    if not (Array.null transforms) then Nothing
                    else tryEmitEndoListFold emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy accTy elTy accP elP initCode mkStepCodeWith list
                  revAccFusedFold =
                    if not (Array.null transforms) || isJust reuseContext.targetUnboxedRet then Nothing
                    else tryEmitRevAccListFold emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive appTy accTy elTy accP elP init body list
                  hasListMod' = Map.member "Data_NonEmpty_NonEmpty" aritiesMap && Map.member "Data_List_length" aritiesMap
                  matchedGroupSource = if not (Array.null transforms) || not hasListMod' then Nothing
                    else case stripCodegenWrappers list of
                      NeutralExpr (App lfn largs) -> case ListIntrinsics.matchListIntrinsicCall currentMod true true lfn (NonEmptyArray.toArray largs) of
                        Just (ListSortGroupBy sgb) -> Just { sorted: Just { cmpKind: sgb.cmpKind, cmp: sgb.cmp }, eqKind: sgb.eqKind, eq: sgb.eq, srcList: sgb.list }
                        Just (ListGroupBy gb) -> Just { sorted: Nothing, eqKind: gb.eqKind, eq: gb.eq, srcList: gb.list }
                        _ -> Nothing
                      _ -> Nothing
                  rewriteNonEmptyHeadLen :: String -> ExprType -> NeutralExpr -> Maybe NeutralExpr
                  rewriteNonEmptyHeadLen targetVar headValTy expr0 =
                    let
                      isNonEmptyField fi ex = case stripCodegenWrappers ex of
                        NeutralExpr (Accessor base (GetCtorField (Qualified (Just (ModuleName "Data.NonEmpty")) _) _ (ProperName "NonEmpty") (Ident "NonEmpty") _ idx)) ->
                          idx == fi && localVarName base == Just targetVar
                        _ -> false
                      rw e@(NeutralExpr syn) = case syn of
                        Typed ty inner ->
                          let inner' = rw inner
                          in if isNonEmptyField 0 inner then NeutralExpr (Typed ty (NeutralExpr (Typed headValTy (NeutralExpr (Local (Just (Ident "__lg_head")) (Level (-1)))))))
                             else NeutralExpr (Typed ty inner')
                        Syn.TypeApp inner ty -> NeutralExpr (Syn.TypeApp (rw inner) ty)
                        Accessor _ (GetCtorField _ _ _ _ _ _) | isNonEmptyField 0 e ->
                          NeutralExpr (Typed headValTy (NeutralExpr (Local (Just (Ident "__lg_head")) (Level (-1)))))
                        App fn' args' ->
                          let argsA = NonEmptyArray.toArray args'
                          in case directCallName currentMod fn', argsA of
                            Just "Data_List_length", [ arg0 ] | isNonEmptyField 1 arg0 ->
                              NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident "__lg_tlen")) (Level (-1)))))
                            _, _ -> NeutralExpr (App (rw fn') (map rw args'))
                        UncurriedApp fn' args' -> NeutralExpr (UncurriedApp (rw fn') (map rw args'))
                        PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (rw a)))
                        PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (rw a) (rw b)))
                        Branch brs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (rw c) (rw b)) brs) (rw def))
                        Let mbId lvl v b ->
                          let bName = fromMaybe "" (map (\(Ident n) -> sanitizeIdent n) mbId)
                          in if bName == targetVar then NeutralExpr (Let mbId lvl (rw v) b)
                             else NeutralExpr (Let mbId lvl (rw v) (rw b))
                        CtorSaturated q t p c fs -> NeutralExpr (CtorSaturated q t p c (map (\(Tuple k v) -> Tuple k (rw v)) fs))
                        Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map rw xs)))
                        Lit (LitRecord fs) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (rw v)) fs)))
                        Accessor base acc -> NeutralExpr (Accessor (rw base) acc)
                        _ -> e
                      rewritten = rw expr0
                    in if Set.member targetVar (freeVariables rewritten) then Nothing else Just rewritten
                in if isJust endoFusedFold then endoFusedFold else if isJust revAccFusedFold then revAccFusedFold else case matchedGroupSource of
                  Just { sorted: Just { cmpKind: Just ListOrdInt }, eqKind: Just ListEqInt, srcList } ->
                    let
                      Tuple srcBind srcRef = emitBorrowedList "sgf" (Set.union alive (freeVariables foldFn)) srcList
                      initCodeG = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables srcList ]) init
                      nonEmptyPrefix = if currentMod == "Data_NonEmpty" then "crate::" else "Purs_Data_NonEmpty::"
                      runStepCode = case if elP /= "_" then rewriteNonEmptyHeadLen elP Int body else Nothing of
                        Just rwBody ->
                          let rwBound = Map.insert "__lg_head" Int (Map.insert "__lg_tlen" Int b0)
                              rwRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields rwBound (Set.delete "__lg_head" (Set.delete "__lg_tlen" loopAlive)) false rwBody
                              rwTy = inferTypeExpr currentMod aritiesMap globalClassFields rwBound rwBody
                              rwStep = boxUnbox renames valueEnums globalClassFields currentMod accTy rwTy rwRaw
                          in "        let __lg_head: i64 = __lg_h;\n" <>
                             "        let __lg_tlen: i64 = (__lg_j - __lg_i - 1) as i64;\n" <>
                             "        " <> bindAcc <> "__lf_acc = " <> rwStep <> ";\n"
                        Nothing ->
                          let bindElG = if elP /= "_" then "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy (ADT "NonEmpty" [ "Data", "NonEmpty", "NonEmpty" ] []) "std::rc::Rc::new(__lg_ne)" <> "; " else ""
                          in "        let mut __lg_tail = " <> listTypesPrefix <> "__purust_list_nil();\n" <>
                             "        for __lg_k in (__lg_i + 1..__lg_j).rev() {\n" <>
                             "            __lg_tail = std::rc::Rc::new(" <> listTypesPrefix <> "List::Cons(purust_core::mk_int(__lg_items[__lg_k]), __lg_tail));\n" <>
                             "        }\n" <>
                             "        let __lg_ne = " <> nonEmptyPrefix <> "NonEmpty::NonEmpty(purust_core::mk_int(__lg_h), purust_core::Value::box_shared(__lg_tail));\n" <>
                             "        " <> bindAcc <> bindElG <> "__lf_acc = " <> stepCode <> ";\n"
                      loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCodeG <> ";\n    " <> srcBind <>
                        "let mut __lg_items = " <> listModPrefix <> "__purust_list_drain_ints(" <> srcRef <> ");\n" <>
                        "    __lg_items.sort_unstable();\n" <>
                        "    let mut __lg_i = 0usize;\n" <>
                        "    let __lg_n = __lg_items.len();\n" <>
                        "    while __lg_i < __lg_n {\n" <>
                        "        let __lg_h = __lg_items[__lg_i];\n" <>
                        "        let mut __lg_j = __lg_i + 1;\n" <>
                        "        while __lg_j < __lg_n && __lg_items[__lg_j] == __lg_h { __lg_j += 1; }\n" <>
                        runStepCode <>
                        "        __lg_i = __lg_j;\n" <>
                        "    }\n    __lf_acc\n}"
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                  _ -> case ListIntrinsics.matchListProducerExpr currentMod reuseContext.tcoListProducers list of
                    Just matchedProd | matchedProd.producer.adtMod == "Data_List_Types" && matchedProd.producer.adtType == "List" && matchedProd.producer.consCtor == "Cons" && matchedProd.nilCtor == "Nil" ->
                      let prodOut = emitProducerToVec emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables foldFn, transformFreeVars ]) matchedProd
                      in case buildTransformPipelineFrom prodOut.elemTy false (Set.unions [ alive, outerFree, transformFreeVars ]) of
                        Nothing -> Nothing
                        Just pipe ->
                          let initCodeT = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, transformFreeVars, freeVariables list ]) init
                              bindElPipe = if elP /= "_" then
                                let elExpr = if pipe.curIsRef then unboxBorrowedVal elTy pipe.curVar
                                             else boxUnbox renames valueEnums globalClassFields currentMod elTy pipe.curTy pipe.curVar
                                in "let mut " <> elP <> " = " <> elExpr <> "; "
                              else ""
                              loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCodeT <> ";\n" <>
                                prodOut.setupCode <>
                                "    for __lf_h in " <> prodOut.vecVar <> ".into_iter().rev() {\n" <>
                                pipe.code <>
                                "        " <> bindAcc <> bindElPipe <> "__lf_acc = " <> stepCode <> ";\n" <>
                                "    }\n    __lf_acc\n}"
                          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                    _ ->
                      if Array.null transforms then
                        let Tuple lBind lRef = emitBorrowedList "fl" (Set.union alive (freeVariables foldFn)) list
                            canBorrowEl = elP /= "_"
                              && codegenExprTypeWithValueEnums valueEnums currentMod false elTy == "crate::UnknownType"
                              && not (Set.member elP (boundNames body))
                            loopReuseEl = if canBorrowEl
                              then reuseContext { borrowedRefValVars = Set.insert elP reuseContext.borrowedRefValVars }
                              else reuseContext
                            stepCodeEl = if canBorrowEl
                              then mkStepCodeWith loopReuseEl
                              else stepCode
                            bindElDirect = if canBorrowEl
                              then "let " <> elP <> ": &crate::UnknownType = __lf_h; "
                              else bindEl
                            loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                              "let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                              "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                              "        " <> bindAcc <> bindElDirect <> "__lf_acc = " <> stepCodeEl <> ";\n" <>
                              "        __lf_cur = __lf_t.as_ref();\n    }\n    __lf_acc\n}"
                        in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                      else case buildTransformPipeline (Set.unions [ alive, outerFree, transformFreeVars ]) of
                        Nothing -> Nothing
                        Just pipe ->
                          let initCodeT = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, transformFreeVars, freeVariables list ]) init
                              Tuple lBind lRef = emitBorrowedList "fl" (Set.unions [ alive, freeVariables foldFn, transformFreeVars ]) list
                              bindElPipe = if elP /= "_" then
                                let elExpr = if pipe.curIsRef then unboxBorrowedVal elTy pipe.curVar
                                             else boxUnbox renames valueEnums globalClassFields currentMod elTy pipe.curTy pipe.curVar
                                in "let mut " <> elP <> " = " <> elExpr <> "; "
                              else ""
                              loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCodeT <> ";\n    " <> lBind <>
                                "let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                                "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                                "        __lf_cur = __lf_t.as_ref();\n" <>
                                pipe.code <>
                                "        " <> bindAcc <> bindElPipe <> "__lf_acc = " <> stepCode <> ";\n" <>
                                "    }\n    __lf_acc\n}"
                          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
          _ ->
            let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn
                argTys = extractAllArgTypes fTy
                rawAccTy = fromMaybe Any (Array.index argTys 0)
                rawElTy = fromMaybe Any (Array.index argTys 1)
                rawRetTy = extractFinalRetType fTy
                sameAccRet = Array.length argTys >= 2 && codegenExprTypeWithValueEnums valueEnums currentMod true rawAccTy == codegenExprTypeWithValueEnums valueEnums currentMod true rawRetTy
                accTy = if sameAccRet then rawAccTy else Any
                elTy = if sameAccRet then rawElTy else Any
                accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                fnCode = emitBoxed (Func [ accTy, elTy ] accTy) (Set.unions [ alive, freeVariables init, transformFreeVars, freeVariables list ]) foldFn
                initCode = emitBoxed accTy (Set.unions [ alive, transformFreeVars, freeVariables list ]) init
                Tuple lBind lRef = emitBorrowedList "fl" (Set.union alive transformFreeVars) list
            in if Array.null transforms then
                 let elExpr = unboxBorrowedVal elTy "__lf_h"
                     loopCode = "{\n    let __lf_fn = " <> fnCode <> ";\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                       "let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                       "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                       "        __lf_acc = (__lf_fn).invoke(__lf_acc, " <> elExpr <> ");\n        __lf_cur = __lf_t.as_ref();\n    }\n    __lf_acc\n}"
                 in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
               else Nothing
        ListFoldlZipReverseSelf { foldFn, init, zipFn, list } ->
          case extractAbsParams 2 foldFn, extractAbsParams 2 zipFn of
            Just (Tuple [ accP, elP ] fBody), Just (Tuple [ zaP, zbP ] zBody) ->
              let fArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn)
                  zTy = inferTypeExpr currentMod aritiesMap globalClassFields bound zipFn
                  zArgTys = extractAllArgTypes zTy
                  zRetTy = extractFinalRetType zTy
                  accTy = fromMaybe Any (Array.index fArgTys 0)
                  elTy = fromMaybe Any (Array.index fArgTys 1)
                  zaTy = fromMaybe Any (Array.index zArgTys 0)
                  zbTy = fromMaybe Any (Array.index zArgTys 1)
                  accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                  zRetTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true zRetTy
                  zb0 = if zaP /= "_" then Map.insert zaP zaTy bound else bound
                  zBound = if zbP /= "_" then Map.insert zbP zbTy zb0 else zb0
                  zOuterFree = Set.delete zbP (Set.delete zaP (freeVariables zBody))
                  fOuterFree = Set.delete elP (Set.delete accP (freeVariables fBody))
                  zAlive = Set.delete zbP (Set.delete zaP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  fAlive = Set.delete elP (Set.delete accP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  zRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields zBound zAlive false zBody
                  zActualTy = inferTypeExpr currentMod aritiesMap globalClassFields zBound zBody
                  zCode = boxUnbox renames valueEnums globalClassFields currentMod zRetTy zActualTy zRaw
                  fb0 = if accP /= "_" then Map.insert accP accTy bound else bound
                  fBound = if elP /= "_" then Map.insert elP elTy fb0 else fb0
                  bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                  bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy zRetTy "__lf_z" <> "; " else "drop(__lf_z); "
                  fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields fBound fAlive false fBody
                  fActualTy = inferTypeExpr currentMod aritiesMap globalClassFields fBound fBody
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod accTy fActualTy fRaw
              in case ListIntrinsics.matchListProducerExpr currentMod reuseContext.tcoListProducers list of
                Just matchedProd | matchedProd.producer.adtMod == "Data_List_Types" && matchedProd.producer.adtType == "List" && matchedProd.producer.consCtor == "Cons" && matchedProd.nilCtor == "Nil" ->
                  let prodStateSan = Set.fromFoldable (map sanitizeIdent matchedProd.producer.stateParams)
                      allTransformsDirect = Array.all (\tr -> case tr of
                        ListTransformFilter p -> isJust (extractAbsParams 1 p)
                        ListTransformMap f -> isJust (extractAbsParams 1 f)) transforms
                      canFuseIntoProd = allTransformsDirect && Set.isEmpty (Set.intersection prodStateSan transformFreeVars)
                      stepAlive = Set.unions [ alive, zOuterFree, fOuterFree, transformFreeVars ]
                      prodAlive = Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars ]
                  in if canFuseIntoProd then
                       let stepLabel = "'__lf_step_" <> show reuseContext.labelDepth
                           pipeCtx = reuseContext { labelDepth = reuseContext.labelDepth + 1 }
                           prodOut = emitProducerToVecWith emitExpr (\rawProdElTy ->
                             map (\pipe ->
                               let pushExpr = if pipe.curIsRef then "(" <> pipe.curVar <> ").clone()" else pipe.curVar
                               in { outElemTy: pipe.curTy
                                  , emitPush: \elemExpr ->
                                      stepLabel <> ": { let __lf_h = " <> elemExpr <> ";\n" <>
                                      pipe.code <>
                                      "            __defor_vec.push(" <> pushExpr <> "); }\n"
                                  }
                             ) (buildTransformPipelineWith pipeCtx ("break " <> stepLabel <> ";") rawProdElTy false stepAlive)
                           ) renames valueEnums currentMod allZeroArity pipeCtx mbLoop aritiesMap globalClassFields bound prodAlive matchedProd
                           initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars, freeVariables list ]) init
                           readVecElem ty idxExpr =
                             if isCopyScalarTy prodOut.elemTy then
                               boxUnbox renames valueEnums globalClassFields currentMod ty prodOut.elemTy (prodOut.vecVar <> "[" <> idxExpr <> "]")
                             else
                               unboxBorrowedVal ty ("(&" <> prodOut.vecVar <> "[" <> idxExpr <> "])")
                           -- Producer builds elements in reverse list order, so index (n - 1 - i) is forward order and i is reversed order.
                           bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> readVecElem zaTy "__lf_n - 1 - __lf_i" <> "; " else ""
                           bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> readVecElem zbTy "__lf_i" <> "; " else ""
                           loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                             prodOut.setupCode <>
                             "    let __lf_n = " <> prodOut.vecVar <> ".len();\n" <>
                             "    for __lf_i in 0..__lf_n {\n" <>
                             "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                             "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                             "    }\n    __lf_acc\n}"
                       in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                     else
                       let prodOut = emitProducerToVec emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound prodAlive matchedProd
                       in case buildTransformPipelineFrom prodOut.elemTy false stepAlive of
                         Nothing -> Nothing
                         Just pipe ->
                           let initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars, freeVariables list ]) init
                               vecElemTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true pipe.curTy
                               pushExpr = if pipe.curIsRef then "(" <> pipe.curVar <> ").clone()" else pipe.curVar
                               readVecElem ty idxExpr =
                                 if isCopyScalarTy pipe.curTy then
                                   boxUnbox renames valueEnums globalClassFields currentMod ty pipe.curTy ("__lf_vec[" <> idxExpr <> "]")
                                 else
                                   unboxBorrowedVal ty ("(&__lf_vec[" <> idxExpr <> "])")
                               bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> readVecElem zaTy "__lf_i" <> "; " else ""
                               bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> readVecElem zbTy "__lf_n - 1 - __lf_i" <> "; " else ""
                               loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                                 prodOut.setupCode <>
                                 "    let mut __lf_vec: Vec<" <> vecElemTyStr <> "> = Vec::with_capacity(" <> prodOut.vecVar <> ".len());\n" <>
                                 "    for __lf_h in " <> prodOut.vecVar <> ".into_iter().rev() {\n" <>
                                 pipe.code <>
                                 "        __lf_vec.push(" <> pushExpr <> ");\n" <>
                                 "    }\n" <>
                                 "    let __lf_n = __lf_vec.len();\n" <>
                                 "    for __lf_i in 0..__lf_n {\n" <>
                                 "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                                 "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                                 "    }\n    __lf_acc\n}"
                           in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                _ ->
                  if Array.null transforms then
                    let initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables list ]) init
                        Tuple lBind lRef = emitBorrowedList "flz" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn ]) list
                        bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> unboxBorrowedVal zaTy "__lf_a" <> "; " else ""
                        bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> unboxBorrowedVal zbTy "__lf_b" <> "; " else ""
                        loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                          "let mut __lf_vec: Vec<&crate::UnknownType> = Vec::new();\n" <>
                          "    let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                          "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur { __lf_vec.push(__lf_h); __lf_cur = __lf_t.as_ref(); }\n" <>
                          "    let __lf_n = __lf_vec.len();\n" <>
                          "    for __lf_i in 0..__lf_n {\n" <>
                          "        let __lf_a = __lf_vec[__lf_i];\n" <>
                          "        let __lf_b = __lf_vec[__lf_n - 1 - __lf_i];\n" <>
                          "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                          "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                          "    }\n    __lf_acc\n}"
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
                  else case buildTransformPipeline (Set.unions [ alive, zOuterFree, fOuterFree, transformFreeVars ]) of
                    Nothing -> Nothing
                    Just pipe ->
                      let initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars, freeVariables list ]) init
                          Tuple lBind lRef = emitBorrowedList "flz" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, transformFreeVars ]) list
                          vecElemTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true pipe.curTy
                          pushExpr = if pipe.curIsRef then "(" <> pipe.curVar <> ").clone()" else pipe.curVar
                          readVecElem ty idxExpr =
                            if isCopyScalarTy pipe.curTy then
                              boxUnbox renames valueEnums globalClassFields currentMod ty pipe.curTy ("__lf_vec[" <> idxExpr <> "]")
                            else
                              unboxBorrowedVal ty ("(&__lf_vec[" <> idxExpr <> "])")
                          bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> readVecElem zaTy "__lf_i" <> "; " else ""
                          bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> readVecElem zbTy "__lf_n - 1 - __lf_i" <> "; " else ""
                          loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                            "let mut __lf_vec: Vec<" <> vecElemTyStr <> "> = Vec::new();\n" <>
                            "    let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                            "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                            "        __lf_cur = __lf_t.as_ref();\n" <>
                            pipe.code <>
                            "        __lf_vec.push(" <> pushExpr <> ");\n" <>
                            "    }\n" <>
                            "    let __lf_n = __lf_vec.len();\n" <>
                            "    for __lf_i in 0..__lf_n {\n" <>
                            "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                            "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                            "    }\n    __lf_acc\n}"
                      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
            _, _ -> Nothing
        ListFoldlZip { foldFn, init, zipFn, left, right } ->
          case extractAbsParams 2 foldFn, extractAbsParams 2 zipFn of
            Just (Tuple [ accP, elP ] fBody), Just (Tuple [ zaP, zbP ] zBody) ->
              let fArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn)
                  zTy = inferTypeExpr currentMod aritiesMap globalClassFields bound zipFn
                  zArgTys = extractAllArgTypes zTy
                  zRetTy = extractFinalRetType zTy
                  accTy = fromMaybe Any (Array.index fArgTys 0)
                  elTy = fromMaybe Any (Array.index fArgTys 1)
                  zaTy = fromMaybe Any (Array.index zArgTys 0)
                  zbTy = fromMaybe Any (Array.index zArgTys 1)
                  accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                  zRetTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true zRetTy
                  initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables left, freeVariables right ]) init
                  Tuple lBind lRef = emitBorrowedList "flzl" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables right ]) left
                  Tuple rBind rRef = emitBorrowedList "flzr" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables left ]) right
                  zb0 = if zaP /= "_" then Map.insert zaP zaTy bound else bound
                  zBound = if zbP /= "_" then Map.insert zbP zbTy zb0 else zb0
                  zOuterFree = Set.delete zbP (Set.delete zaP (freeVariables zBody))
                  fOuterFree = Set.delete elP (Set.delete accP (freeVariables fBody))
                  zAlive = Set.delete zbP (Set.delete zaP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  fAlive = Set.delete elP (Set.delete accP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> unboxBorrowedVal zaTy "__lf_a" <> "; " else ""
                  bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> unboxBorrowedVal zbTy "__lf_b" <> "; " else ""
                  zRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields zBound zAlive false zBody
                  zActualTy = inferTypeExpr currentMod aritiesMap globalClassFields zBound zBody
                  zCode = boxUnbox renames valueEnums globalClassFields currentMod zRetTy zActualTy zRaw
                  fb0 = if accP /= "_" then Map.insert accP accTy bound else bound
                  fBound = if elP /= "_" then Map.insert elP elTy fb0 else fb0
                  bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                  bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy zRetTy "__lf_z" <> "; " else "drop(__lf_z); "
                  fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields fBound fAlive false fBody
                  fActualTy = inferTypeExpr currentMod aritiesMap globalClassFields fBound fBody
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod accTy fActualTy fRaw
                  loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <> rBind <>
                    "let mut __lf_cl: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                    "    let mut __lf_cr: &" <> listTypesPrefix <> "List = " <> rRef <> ";\n" <>
                    "    while let (" <> listTypesPrefix <> "List::Cons(ref __lf_a, ref __lf_ta), " <> listTypesPrefix <> "List::Cons(ref __lf_b, ref __lf_tb)) = (__lf_cl, __lf_cr) {\n" <>
                    "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                    "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                    "        __lf_cl = __lf_ta.as_ref();\n        __lf_cr = __lf_tb.as_ref();\n" <>
                    "    }\n    __lf_acc\n}"
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
            _, _ -> Nothing
