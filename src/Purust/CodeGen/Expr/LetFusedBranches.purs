-- | Fused Map findMin/findMax, split-fold, uncons, and regex-match-len Let branch emitters.
module Purust.CodeGen.Expr.LetFusedBranches
  ( matchUnconsVal
  , matchRegexMatchVal
  , matchSplitFoldLet
  , tryEmitFusedMapFindMinMax
  , tryEmitFusedUnconsBranch
  , tryEmitFusedRegexMatchLenBranch
  , tryEmitFusedSplitFold
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.MapIntrinsics (MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Types (ArrayIntrinsic(..), UnboxedRetKind(..), LoopContext, ExprCtx)
import Purust.CodeGen.TypeRepr (closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, stripCodegenWrappers, directCallName, arrayIntrinsicCall, localVarName, extractFoldStep2, freeVariables, recordFieldIdent, sanitizeIdent, strVarIsBorrowSafe, extractFusedUnconsBranch)
import Purust.CodeGen.Ir.Core (alwaysDiverges, clearBranchTargets, inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (continuesLoop, argLoopContext, extractFusedPeekBranch, evalEffectCode)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith)
import Purust.CodeGen.Loop.Analysis (FusedRegexMatchMode(..), extractFusedRegexMatchFirstBranch)
import Purust.CodeGen.Map.FindMinMax (tryEmitFusedFindMinMaxAlter, tryEmitFusedFindMinMaxPop)

matchUnconsVal :: String -> NeutralExpr -> Maybe NeutralExpr
matchUnconsVal currentMod cVal = case stripCodegenWrappers cVal of
  NeutralExpr (App uFn uArgs)
    | directCallName currentMod uFn == Just "Data_String_CodeUnits_uncons"
    , [ sArg ] <- NonEmptyArray.toArray uArgs -> Just sArg
  _ -> Nothing

matchRegexMatchVal :: String -> NeutralExpr -> Maybe { rArg :: NeutralExpr, sArg :: NeutralExpr }
matchRegexMatchVal currentMod cVal = case stripCodegenWrappers cVal of
  NeutralExpr (App mFn mArgs) -> case directCallName currentMod mFn, NonEmptyArray.toArray mArgs of
    Just "Data_String_Regex_match", [ rArg, sArg ] -> Just { rArg, sArg }
    Just "Data_String_Regex__match", [ jArg, nArg, rArg, sArg ]
      | directCallName currentMod jArg == Just "Data_Maybe_Just"
      , directCallName currentMod nArg == Just "Data_Maybe_Nothing" -> Just { rArg, sArg }
    _, _ -> Nothing
  _ -> Nothing

matchSplitFoldLet
  :: ExprCtx
  -> Map.Map String ExprType
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { sep :: NeutralExpr, text :: NeutralExpr, accTy :: ExprType, accParam :: String, elParam :: String, stepBody :: NeutralExpr, initExpr :: NeutralExpr, needsLen :: Boolean, lenVarName :: String, resTy :: ExprType, isEffPure :: Boolean }
matchSplitFoldLet { currentMod, reuseContext, aritiesMap, globalClassFields, inEffectBlock } newBound cName cVal cBody =
        let matchSplit = case stripCodegenWrappers cVal of
              NeutralExpr (App sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_Common_split"
                , [ sepE, textE ] <- NonEmptyArray.toArray sArgs -> Just { sep: sepE, text: textE }
              _ -> Nothing
            matchFoldTarget targetExpr isEffPure = case stripCodegenWrappers targetExpr of
              NeutralExpr (App fFn fArgs)
                | Just (FoldArray { isRight: false, fn: fExpr, init, arr }) <- arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs)
                , localVarName arr == Just cName
                , not (Set.member cName (freeVariables fExpr))
                , Just (Tuple params stepBody) <- extractFoldStep2 fExpr
                , fnArgTys <- extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields newBound fExpr)
                , accTy <- fromMaybe Any (Array.index fnArgTys 0)
                , elTy <- fromMaybe Any (Array.index fnArgTys 1)
                , unwrapType elTy == String
                , accParam <- fromMaybe "_" (Array.index params 0)
                , elParam <- fromMaybe "_" (Array.index params 1)
                , elParam /= "_"
                , strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing elParam stepBody ->
                    let lenVarName = "__purust_sp_len_" <> cName
                        replaceLen e@(NeutralExpr synL) = case stripCodegenWrappers e of
                          NeutralExpr (PrimOp (Op1 OpArrayLength a)) | localVarName a == Just cName ->
                            Just { used: true, expr: NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident lenVarName)) (Level (-930))))) }
                          NeutralExpr (App lFn lArgs)
                            | directCallName currentMod lFn == Just "Data_Array_length"
                            , [ a ] <- NonEmptyArray.toArray lArgs
                            , localVarName a == Just cName ->
                                Just { used: true, expr: NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident lenVarName)) (Level (-930))))) }
                          _ -> case synL of
                            Local mbL lv ->
                              let ln = case mbL of
                                    Just (Ident n) -> sanitizeIdent n
                                    Nothing -> "lvl_" <> show (unwrap lv)
                              in if ln == cName then Nothing else Just { used: false, expr: e }
                            Typed t inner -> map (\r -> { used: r.used, expr: NeutralExpr (Typed t r.expr) }) (replaceLen inner)
                            Syn.TypeApp inner t -> map (\r -> { used: r.used, expr: NeutralExpr (Syn.TypeApp r.expr t) }) (replaceLen inner)
                            PrimOp (Op1 op1 a) -> map (\r -> { used: r.used, expr: NeutralExpr (PrimOp (Op1 op1 r.expr)) }) (replaceLen a)
                            PrimOp (Op2 op2 a b) -> do
                              ra <- replaceLen a
                              rb <- replaceLen b
                              pure { used: ra.used || rb.used, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
                            App h as -> do
                              rh <- replaceLen h
                              ras <- traverse replaceLen as
                              pure { used: rh.used || Array.any _.used (NonEmptyArray.toArray ras), expr: NeutralExpr (App rh.expr (map _.expr ras)) }
                            _ -> if Set.member cName (freeVariables e) then Nothing else Just { used: false, expr: e }
                    in map (\ri -> \sep text -> { sep, text, accTy, accParam, elParam, stepBody, initExpr: ri.expr, needsLen: ri.used, lenVarName, resTy: inferTypeExpr currentMod aritiesMap globalClassFields newBound targetExpr, isEffPure }) (replaceLen init)
              _ -> Nothing
        in case matchSplit of
          Nothing -> Nothing
          Just sp -> case stripCodegenWrappers cBody of
            NeutralExpr (EffectPure inner) | inEffectBlock -> map (\f -> f sp.sep sp.text) (matchFoldTarget inner true)
            _ -> map (\f -> f sp.sep sp.text) (matchFoldTarget cBody false)

tryEmitFusedMapFindMinMax :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFusedMapFindMinMax exprCtx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop val body =
  let
      fusedMapFindMinMax =
        let hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
              && Map.member "Data_Maybe_Just" aritiesMap
            fmmCall = case stripCodegenWrappers val of
              NeutralExpr (App lFn lArgs) ->
                MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn (NonEmptyArray.toArray lArgs)
              NeutralExpr (UncurriedApp lFn lArgs) ->
                MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt true lFn lArgs
              _ -> Nothing
            rewriteKeyVal fieldVar kVar vVar = go
              where
              identOf mbId' lvl' = case mbId' of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl')
              go e@(NeutralExpr syn') = case syn' of
                Typed ty inner -> case stripCodegenWrappers inner of
                  NeutralExpr (Accessor b (GetProp "key")) | localVarName b == Just fieldVar ->
                    Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident kVar)) (Level (-1))))))
                  NeutralExpr (Accessor b (GetProp "value")) | localVarName b == Just fieldVar ->
                    Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident vVar)) (Level (-1))))))
                  _ -> map (\i' -> NeutralExpr (Typed ty i')) (go inner)
                Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (go inner)
                Accessor b (GetProp "key") | localVarName b == Just fieldVar ->
                  Just (NeutralExpr (Local (Just (Ident kVar)) (Level (-1))))
                Accessor b (GetProp "value") | localVarName b == Just fieldVar ->
                  Just (NeutralExpr (Local (Just (Ident vVar)) (Level (-1))))
                Accessor b acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (go b)
                Local mbId' lvl' -> if identOf mbId' lvl' == fieldVar then Nothing else Just e
                Var _ -> Just e
                CtorDef _ _ _ _ -> Just e
                PrimUndefined -> Just e
                Fail _ -> Just e
                Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse go xs)
                Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (go v)) ps)
                Lit _ -> Just e
                Update b ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> go b <*> traverse (\(Prop k v) -> map (Prop k) (go v)) ps
                App fn as -> (\f' as' -> NeutralExpr (App f' as')) <$> go fn <*> traverse go as
                UncurriedApp fn as -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> go fn <*> traverse go as
                PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (go a)
                PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> go a <*> go b
                CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (go v)) fs)
                Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) pairs <*> go def
                Let lId lLvl lVal lBody ->
                  if identOf lId lLvl == fieldVar then map (\v' -> NeutralExpr (Let lId lLvl v' lBody)) (go lVal)
                  else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> go lVal <*> go lBody
                _ -> if not (Set.member fieldVar (freeVariables e)) then Just e else Nothing
        in case fmmCall of
          Just (MapFindMin { map: mp }) -> do
            let fieldVar = "__purust_fmm_" <> name
                kVar = "__purust_fmm_k_" <> name
                vVar = "__purust_fmm_v_" <> name
            br <- extractFusedPeekBranch name fieldVar body
            rwJust <- rewriteKeyVal fieldVar kVar vVar br.justArm
            pure { isMax: false, mp, kVar, vVar, justArm: rwJust, nothingArm: br.nothingArm }
          Just (MapFindMax { map: mp }) -> do
            let fieldVar = "__purust_fmm_" <> name
                kVar = "__purust_fmm_k_" <> name
                vVar = "__purust_fmm_v_" <> name
            br <- extractFusedPeekBranch name fieldVar body
            rwJust <- rewriteKeyVal fieldVar kVar vVar br.justArm
            pure { isMax: true, mp, kVar, vVar, justArm: rwJust, nothingArm: br.nothingArm }
          _ -> Nothing
      emitFusedMapFindMinMax info =
        let mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
            mapRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy
            branchVars = Set.union (Set.delete info.kVar (Set.delete info.vVar (freeVariables info.justArm))) (freeVariables info.nothingArm)
            aliveAfter = Set.union alive branchVars
            emitBoxed expectedTy argAlive e =
              let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
                  actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
            Tuple mBind mRef = case stripCodegenWrappers info.mp of
              NeutralExpr (Local (Just (Ident n)) _) ->
                let nSan = sanitizeIdent n
                    localTy = fromMaybe Any (Map.lookup nSan bound)
                    localRepr = codegenExprTypeWithValueEnums valueEnums currentMod false localTy
                in if Set.member nSan reuseContext.borrowedAdtVars then Tuple "" nSan
                   else if localRepr == mapRustRepr then Tuple "" (nSan <> ".as_ref()")
                   else if localRepr == "crate::UnknownType" then Tuple "" (nSan <> ".unwrap_class::<" <> mapPrefix <> "Map>()")
                   else Tuple ("let __fmm_m = " <> emitBoxed mapTy aliveAfter info.mp <> "; ") "__fmm_m.as_ref()"
              NeutralExpr (Accessor recBase (GetProp k))
                | Just bNm <- localVarName recBase
                , Just rs <- Map.lookup bNm reuseContext.unboxedRecStateVars
                , Just f <- Array.find (\x -> x.prop == k) rs.fields
                , codegenExprTypeWithValueEnums valueEnums currentMod true f.ty == mapRustRepr ->
                    Tuple "" (f.varName <> ".as_ref()")
              NeutralExpr (Accessor recBase (GetProp k))
                | Just bNm <- localVarName recBase
                , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                , Set.member k dr.fieldSet
                , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldPerceus ->
                    Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix <> "Map>().unwrap()")
              NeutralExpr (Accessor recBase (GetProp k))
                | Just bNm <- localVarName recBase
                , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                , Set.member k dr.fieldSet
                , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                    Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> mapPrefix <> "Map>()")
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
                    in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                      Just FieldPerceus ->
                        Tuple ("let __fmm_m_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __fmm_m_ref: &" <> mapPrefix <> "Map = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix <> "Map>().unwrap() } else { __fmm_m_fb_cow = __rb.__purust_dyn_borrow_slow(" <> show k <> "); __fmm_m_fb_cow.unwrap_class::<" <> mapPrefix <> "Map>() } }; ") "__fmm_m_ref"
                      Nothing ->
                        Tuple ("let __fmm_m_cow: std::borrow::Cow<'_, crate::UnknownType> = { let __rb = " <> refE <> "; if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(__rb) { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()) } else { __rb.__purust_dyn_borrow_slow(" <> show k <> ") } }; ") ("__fmm_m_cow.unwrap_class::<" <> mapPrefix <> "Map>()")
                      _ ->
                        Tuple ("let __fmm_m = " <> emitBoxed mapTy aliveAfter info.mp <> "; ") "__fmm_m.as_ref()"
              _ -> Tuple ("let __fmm_m = " <> emitBoxed mapTy aliveAfter info.mp <> "; ") "__fmm_m.as_ref()"
            stripFA (ForAll _ inner) = stripFA inner
            stripFA t = t
            isMapAdtNm n fqn = n == "Map" || n == "Data.Map.Internal.Map" || Array.last fqn == Just "Map"
            isTupleAdtNm n fqn = n == "Tuple" || n == "Data.Tuple.Tuple" || Array.last fqn == Just "Tuple"
            extractMapKvTys ty = case stripFA ty of
              ADT n fqn [ kT, vT ] | isMapAdtNm n fqn -> Just (Tuple kT vT)
              CoreFn.TypeApp f [ kT, vT ] -> case unwrapType f of
                ADT n fqn _ | isMapAdtNm n fqn -> Just (Tuple kT vT)
                _ -> Nothing
              CoreFn.TypeApp f [ vT ] -> case stripFA f of
                CoreFn.TypeApp g [ kT ] -> case unwrapType g of
                  ADT n fqn _ | isMapAdtNm n fqn -> Just (Tuple kT vT)
                  _ -> Nothing
                ADT n fqn [ kT ] | isMapAdtNm n fqn -> Just (Tuple kT vT)
                _ -> Nothing
              _ -> Nothing
            extractFmmTypeApps e = case e of
              NeutralExpr (Typed _ inner) -> extractFmmTypeApps inner
              NeutralExpr (Syn.TypeApp inner _) -> extractFmmTypeApps inner
              NeutralExpr (App fn _) -> peel [] fn
              NeutralExpr (UncurriedApp fn _) -> peel [] fn
              _ -> Nothing
              where
              peel acc (NeutralExpr (Typed _ inner)) = peel acc inner
              peel acc (NeutralExpr (Syn.TypeApp inner t)) = peel (Array.cons t acc) inner
              peel acc _ = case acc of
                [ kT, vT ] -> Just (Tuple kT vT)
                _ -> Nothing
            extractRecPropTy mp = case stripCodegenWrappers mp of
              NeutralExpr (Accessor b (GetProp f)) -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound b) of
                Record (Row fs _) -> map (\(Tuple _ t) -> t) (Array.find (\(Tuple k _) -> k == f) fs)
                _ -> Nothing
              _ -> Nothing
            kvTys = case extractFmmTypeApps val of
              Just (Tuple kT vT) | unwrapType kT /= Any -> Just (Tuple kT vT)
              _ -> case extractMapKvTys (inferTypeExpr currentMod aritiesMap globalClassFields bound info.mp) of
                Just (Tuple kT vT) | unwrapType kT /= Any -> Just (Tuple kT vT)
                _ -> extractRecPropTy info.mp >>= extractMapKvTys
            isTupleIntIntTy ty = case stripFA ty of
              ADT n fqn [ a, b ] | isTupleAdtNm n fqn -> unwrapType a == Int && unwrapType b == Int
              CoreFn.TypeApp f [ a, b ] -> case unwrapType f of
                ADT n fqn _ | isTupleAdtNm n fqn -> unwrapType a == Int && unwrapType b == Int
                _ -> false
              CoreFn.TypeApp f [ b ] | unwrapType b == Int -> case stripFA f of
                CoreFn.TypeApp g [ a ] -> case unwrapType g of
                  ADT n fqn _ | isTupleAdtNm n fqn -> unwrapType a == Int
                  _ -> false
                ADT n fqn [ a ] | isTupleAdtNm n fqn -> unwrapType a == Int
                _ -> false
              _ -> false
            kIsInt = maybe false (\(Tuple kT _) -> unwrapType kT == Int) kvTys
            kIsPairInt = maybe false (\(Tuple kT _) -> isTupleIntIntTy kT) kvTys && Map.member "Data_Tuple_Tuple" aritiesMap
            vIsInt = maybe false (\(Tuple _ vT) -> unwrapType vT == Int) kvTys
            helperFn =
              if kIsInt then (if info.isMax then "__purust_map_find_max_int" else "__purust_map_find_min_int")
              else if kIsPairInt then (if info.isMax then "__purust_map_find_max_pair" else "__purust_map_find_min_pair")
              else (if info.isMax then "__purust_map_find_max_kv" else "__purust_map_find_min_kv")
            justFvs = freeVariables info.justArm
            usesKey = Set.member info.kVar justFvs
            usesVal = Set.member info.vVar justFvs
            kBoundTy =
              if kIsInt then Int
              else if kIsPairInt then ADT "Tuple" [ "Data", "Tuple", "Tuple" ] [ Int, Int ]
              else Any
            vBoundTy = if vIsInt then Int else Any
            justBound = Map.insert info.kVar kBoundTy (Map.insert info.vVar vBoundTy bound)
            justReuse =
              if kIsPairInt then reuseContext { unboxedVars = Map.insert info.kVar (UnboxedTuple Int Int) reuseContext.unboxedVars }
              else reuseContext
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
            genArmWith armReuse armBound armExpr =
              if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr || isJust armReuse.targetUnboxedRet then
                emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
              else if inEffectBlock then
                if executesInEffectBlockWith armReuse currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                in boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
            genArm = genArmWith reuseContext
            vExtract = if vIsInt then "__fv.unwrap_int()" else if kIsInt then "__fv.clone()" else "__fv.into_owned()"
            deferredGuardMb = do
              guard (usesKey && usesVal && not vIsInt)
              case stripCodegenWrappers info.justArm of
                NeutralExpr (Branch bs elseArm)
                  | [ Pair gCond thenArm ] <- NonEmptyArray.toArray bs -> do
                      let gFvs = freeVariables gCond
                          eFvs = freeVariables elseArm
                      guard (not (Set.member info.vVar gFvs) && not (Set.member info.vVar eFvs))
                      guard (Set.isEmpty (Set.intersection (freeVariables info.mp) gFvs))
                      pure { gCond, thenArm, elseArm, elseUsesKey: Set.member info.kVar eFvs }
                _ -> Nothing
            nothingCode = genArm bound info.nothingArm
        in case deferredGuardMb of
             Just dg ->
               case tryEmitFusedFindMinMaxAlter exprCtx justReuse justBound newMbLoop
                 { isMax: info.isMax, mp: info.mp, kVar: info.kVar, vVar: info.vVar, gCond: dg.gCond, thenArm: dg.thenArm, elseArm: dg.elseArm, nothingArm: info.nothingArm, elseUsesKey: dg.elseUsesKey, kIsInt, vIsInt, mapPrefix, genArmWith } of
                 Just fusedAlter -> fusedAlter
                 Nothing ->
                   let gAlive = Set.unions [ alive, freeVariables dg.thenArm, freeVariables dg.elseArm, Set.singleton info.kVar ]
                       gRaw = emitExpr renames valueEnums currentMod allZeroArity (clearBranchTargets justReuse) (argLoopContext newMbLoop) aritiesMap globalClassFields justBound gAlive false dg.gCond
                       gCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields justBound dg.gCond) gRaw
                       thenCode = genArmWith justReuse justBound dg.thenArm
                       elseCode = genArmWith justReuse justBound dg.elseArm
                       errVal = if dg.elseUsesKey then info.kVar else "()"
                       errPat = if dg.elseUsesKey then "mut " <> info.kVar else "()"
                   in "{\n    let __purust_fmm_opt = { " <> mBind <> "match " <> mapPrefix <> helperFn <> "(" <> mRef <> ") { std::option::Option::Some((mut " <> info.kVar <> ", __fv)) => if " <> gCode <> " { std::option::Option::Some(std::result::Result::Ok((" <> info.kVar <> ", " <> (if kIsInt then "__fv.clone()" else "__fv.into_owned()") <> "))) } else { std::option::Option::Some(std::result::Result::Err(" <> errVal <> ")) }, std::option::Option::None => std::option::Option::None } };\n    match __purust_fmm_opt {\n        std::option::Option::Some(std::result::Result::Ok((mut " <> info.kVar <> ", mut " <> info.vVar <> "))) => { " <> thenCode <> " }\n        std::option::Option::Some(std::result::Result::Err(" <> errPat <> ")) => { " <> elseCode <> " }\n        std::option::Option::None => { " <> nothingCode <> " }\n    }\n}"
             Nothing ->
               case tryEmitFusedFindMinMaxPop exprCtx justReuse justBound
                 { isMax: info.isMax, mp: info.mp, kVar: info.kVar, vVar: info.vVar, justArm: info.justArm, nothingArm: info.nothingArm, kIsInt, kIsPairInt, vIsInt, mapPrefix, genArmWith } of
                 Just fusedPop -> fusedPop
                 Nothing ->
                   let justCode = genArmWith justReuse justBound info.justArm
                   in if usesKey && usesVal then
                        "{\n    let __purust_fmm_opt = { " <> mBind <> mapPrefix <> helperFn <> "(" <> mRef <> ").map(|(__fk, __fv)| (__fk, " <> vExtract <> ")) };\n    if let std::option::Option::Some((mut " <> info.kVar <> ", mut " <> info.vVar <> ")) = __purust_fmm_opt {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
                      else if usesKey then
                        "{\n    let __purust_fmm_opt = { " <> mBind <> mapPrefix <> helperFn <> "(" <> mRef <> ").map(|(__fk, _)| __fk) };\n    if let std::option::Option::Some(mut " <> info.kVar <> ") = __purust_fmm_opt {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
                      else if usesVal then
                        "{\n    let __purust_fmm_opt = { " <> mBind <> mapPrefix <> helperFn <> "(" <> mRef <> ").map(|(_, __fv)| " <> vExtract <> ") };\n    if let std::option::Option::Some(mut " <> info.vVar <> ") = __purust_fmm_opt {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
                      else
                        "{\n    let __purust_fmm_has = { " <> mBind <> mapPrefix <> helperFn <> "(" <> mRef <> ").is_some() };\n    if __purust_fmm_has {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
  in map emitFusedMapFindMinMax fusedMapFindMinMax

tryEmitFusedSplitFold :: ExprCtx -> String -> Map.Map String ExprType -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFusedSplitFold exprCtx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } name newBound val body =
  let
      fusedSplitFold = matchSplitFoldLet exprCtx newBound name val body
      emitFusedSplitFold info =
        let emitBoxed expectedTy argAlive e =
              let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
                  actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
            emitStrRef tag argAlive e = case stripCodegenWrappers e of
              NeutralExpr (Lit (LitString s)) ->
                let lit = rustStrLiteral s
                in { bind: "", ref: lit, ascii: lit <> ".is_ascii()" }
              _ -> case localVarName e of
                Just nm | Set.member nm reuseContext.borrowedStrVars ->
                  { bind: "", ref: nm, ascii: fromMaybe (nm <> ".is_ascii()") (Map.lookup nm reuseContext.knownAsciiStrVars) }
                Just nm | Set.member nm reuseContext.stackStrVars ->
                  { bind: "", ref: nm <> ".as_str()", ascii: nm <> ".is_ascii()" }
                Just nm | not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams) ->
                  case map unwrapType (Map.lookup nm bound) of
                    Just String -> { bind: "", ref: nm <> ".as_str()", ascii: fromMaybe ("(" <> nm <> ").is_ascii_fast()") (Map.lookup nm reuseContext.knownAsciiStrVars) }
                    Just Any -> { bind: "", ref: nm <> ".unwrap_string_ref()", ascii: fromMaybe ("(" <> nm <> ").str_is_ascii_fast()") (Map.lookup nm reuseContext.knownAsciiStrVars) }
                    _ -> { bind: "let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ", ref: tag <> ".as_str()", ascii: tag <> ".is_ascii_fast()" }
                _ ->
                  let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound e
                  in if unwrapType ty == String then
                       { bind: "let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ", ref: tag <> ".as_str()", ascii: tag <> ".is_ascii_fast()" }
                     else
                       { bind: "let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ", ref: tag <> ".unwrap_string_ref()", ascii: tag <> ".str_is_ascii_fast()" }
            bodyFvs = Set.delete info.elParam (Set.delete info.accParam (freeVariables info.stepBody))
            initFvs = Set.delete info.lenVarName (freeVariables info.initExpr)
            afterSepAlive = Set.union alive (Set.union (freeVariables info.text) (Set.union initFvs bodyFvs))
            afterTextAlive = Set.union alive (Set.union initFvs bodyFvs)
            sepInfo = emitStrRef "__sp_pat_s" afterSepAlive info.sep
            textInfo = emitStrRef "__sp_txt_s" afterTextAlive info.text
            sepBind = sepInfo.bind
            sepRef = sepInfo.ref
            textBind = textInfo.bind
            textRef = textInfo.ref
            lenBind =
              if info.needsLen then
                "    let mut " <> info.lenVarName <> ": i64 = if __sp_pat.is_empty() { if __sp_txt.is_empty() { 0 } else if __sp_txt_ascii { __sp_txt.len() as i64 } else { __sp_txt.chars().count() as i64 } } else if __sp_pat.len() == 1 { let __sp_b = __sp_pat.as_bytes()[0]; __sp_txt.as_bytes().iter().filter(|&&__b| __b == __sp_b).count() as i64 + 1 } else { __sp_txt.split(__sp_pat).count() as i64 };\n"
              else ""
            initBound = if info.needsLen then Map.insert info.lenVarName Int bound else bound
            initRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields initBound (Set.union alive bodyFvs) false info.initExpr
            initTy = inferTypeExpr currentMod aritiesMap globalClassFields initBound info.initExpr
            initCode = boxUnbox renames valueEnums globalClassFields currentMod info.accTy initTy initRaw
            accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true info.accTy
            stepReuse = reuseContext
              { borrowedStrVars = Set.insert info.elParam (Set.delete info.accParam reuseContext.borrowedStrVars)
              , knownAsciiStrVars = Map.insert info.elParam "__sp_txt_ascii" (Map.delete info.accParam reuseContext.knownAsciiStrVars)
              , borrowedAdtVars = Set.delete info.elParam (Set.delete info.accParam reuseContext.borrowedAdtVars)
              }
            b0 = if info.accParam /= "_" then Map.insert info.accParam info.accTy bound else bound
            stepBound = Map.insert info.elParam String b0
            stepAlive = Set.delete info.elParam (Set.delete info.accParam (Set.union alive bodyFvs))
            stepRaw = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields stepBound stepAlive false info.stepBody
            stepActual = inferTypeExpr currentMod aritiesMap globalClassFields stepBound info.stepBody
            stepCode = boxUnbox renames valueEnums globalClassFields currentMod info.accTy stepActual stepRaw
            bindAcc = if info.accParam /= "_" then "            let mut " <> info.accParam <> ": " <> accTyStr <> " = __fl_acc;\n" else "            drop(__fl_acc);\n"
            loopRes =
              "{\n    " <> sepBind <> textBind <>
              "let __sp_pat: &str = " <> sepRef <> ";\n    let __sp_txt: &str = " <> textRef <> ";\n    let __sp_txt_ascii: bool = " <> textInfo.ascii <> ";\n" <>
              lenBind <>
              "    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
              "    if __sp_pat.is_empty() {\n" <>
              "        if !__sp_txt.is_empty() {\n" <>
              "            for (__sp_idx, __sp_ch) in __sp_txt.char_indices() {\n" <>
              bindAcc <>
              "                let mut " <> info.elParam <> ": &str = &__sp_txt[__sp_idx..__sp_idx + __sp_ch.len_utf8()];\n" <>
              "                __fl_acc = " <> stepCode <> ";\n" <>
              "            }\n        }\n" <>
              "    } else if __sp_pat.len() == 1 {\n" <>
              "        let __sp_b = __sp_pat.as_bytes()[0];\n" <>
              "        for __sp_bs in __sp_txt.as_bytes().split(|&__b| __b == __sp_b) {\n" <>
              bindAcc <>
              "            let mut " <> info.elParam <> ": &str = unsafe { std::str::from_utf8_unchecked(__sp_bs) };\n" <>
              "            __fl_acc = " <> stepCode <> ";\n" <>
              "        }\n" <>
              "    } else {\n" <>
              "        for __sp_part in __sp_txt.split(__sp_pat) {\n" <>
              bindAcc <>
              "            let mut " <> info.elParam <> ": &str = __sp_part;\n" <>
              "            __fl_acc = " <> stepCode <> ";\n" <>
              "        }\n    }\n" <>
              "    __fl_acc\n}"
            typedRes = boxUnbox renames valueEnums globalClassFields currentMod info.resTy info.accTy loopRes
        in if info.isEffPure then boxUnbox renames valueEnums globalClassFields currentMod Any info.resTy typedRes else typedRes
  in map emitFusedSplitFold fusedSplitFold

tryEmitFusedUnconsBranch :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFusedUnconsBranch { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop val body =
  let
      fusedUnconsBranch = case matchUnconsVal currentMod val of
        Nothing -> Nothing
        Just sArg ->
          let headVar = "__purust_uc_h_" <> name
              tailVar = "__purust_uc_t_" <> name
          in map (\br -> { sArg, headVar, tailVar, justArm: br.justArm, nothingArm: br.nothingArm }) (extractFusedUnconsBranch name headVar tailVar body)
      emitFusedUnconsBranch info =
        let emitBoxed expectedTy argAlive e =
              let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
                  actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
            branchVars = Set.union (freeVariables info.justArm) (freeVariables info.nothingArm)
            aliveAfter = Set.union alive (Set.delete info.headVar (Set.delete info.tailVar branchVars))
            Tuple sBind sRef = case stripCodegenWrappers info.sArg of
              NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
              _ -> case localVarName info.sArg of
                Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                Just nm -> case map unwrapType (Map.lookup nm bound) of
                  Just String -> Tuple "" (nm <> ".as_str()")
                  Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
                  _ -> Tuple ("let __purust_uc_s = " <> emitBoxed String aliveAfter info.sArg <> "; ") "__purust_uc_s.as_str()"
                Nothing ->
                  let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound info.sArg
                  in if unwrapType ty == String then
                       Tuple ("let __purust_uc_s = " <> emitBoxed String aliveAfter info.sArg <> "; ") "__purust_uc_s.as_str()"
                     else
                       Tuple ("let __purust_uc_s = " <> emitBoxed Any aliveAfter info.sArg <> "; ") "__purust_uc_s.unwrap_string_ref()"
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
            justBound = Map.insert info.headVar Char (Map.insert info.tailVar String bound)
            justReuse = reuseContext { borrowedStrVars = Set.insert info.tailVar reuseContext.borrowedStrVars }
            genArm armReuse armBound armExpr =
              if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr then
                emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
              else if inEffectBlock then
                if executesInEffectBlockWith armReuse currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                in boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
            justCode = genArm justReuse justBound info.justArm
            nothingCode = genArm reuseContext bound info.nothingArm
            tailBind = if Set.member info.tailVar (freeVariables info.justArm) then "        let mut " <> info.tailVar <> ": &str = __purust_uc_chars.as_str();\n" else ""
        in "{\n    " <> sBind <> "let mut __purust_uc_chars = (" <> sRef <> ").chars();\n" <>
           "    if let std::option::Option::Some(mut " <> info.headVar <> ") = __purust_uc_chars.next() {\n" <>
           tailBind <> "        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
  in map emitFusedUnconsBranch fusedUnconsBranch

tryEmitFusedRegexMatchLenBranch :: ExprCtx -> String -> Map.Map String ExprType -> Maybe LoopContext -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitFusedRegexMatchLenBranch { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop val body =
  let
      fusedRegexMatchBranch = case matchRegexMatchVal currentMod val of
        Nothing -> Nothing
        Just { rArg, sArg } ->
          let lenVar = "__purust_re_len_" <> name
              strVar = "__purust_re_str_" <> name
          in map (\br -> { mode: br.mode, rArg, sArg, bindVar: case br.mode of
                FusedRegexMatchLen -> lenVar
                FusedRegexMatchStr -> strVar
              , justArm: br.justArm, nothingArm: br.nothingArm })
            (extractFusedRegexMatchFirstBranch currentMod name lenVar strVar body)
      emitFusedRegexMatchBranch info =
        let rePrefix = if currentMod == "Data_String_Regex" then "crate::" else "Purs_Data_String_Regex::"
            reTy = ADT "Regex" [ "Data", "String", "Regex", "Regex" ] []
            reRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false reTy
            emitBoxed expectedTy argAlive e =
              let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
                  isScalarExpected = expectedTy == Int || expectedTy == Number || expectedTy == Boolean || expectedTy == Char
                  useTyped = isScalarExpected && unwrapType actualTy == Any
                  effExpr = if useTyped then NeutralExpr (Typed expectedTy e) else e
                  raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false effExpr
                  effActualTy = if useTyped then expectedTy else actualTy
              in boxUnbox renames valueEnums globalClassFields currentMod expectedTy effActualTy raw
            branchVars = Set.union (Set.delete info.bindVar (freeVariables info.justArm)) (freeVariables info.nothingArm)
            aliveAfter = Set.union alive branchVars
            Tuple rBind rRef = case localVarName info.rArg of
              Just nm | codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound)) == reRustRepr ->
                Tuple "" (nm <> ".as_ref()")
              _ -> Tuple ("let __purust_re_r = " <> emitBoxed reTy (Set.union aliveAfter (freeVariables info.sArg)) info.rArg <> "; ") "__purust_re_r.as_ref()"
            sIsPursLocal = case localVarName info.sArg of
              Just nm | not (Set.member nm reuseContext.borrowedStrVars), map unwrapType (Map.lookup nm bound) == Just String -> Just nm
              _ -> Nothing
            Tuple sBind sRef = case sIsPursLocal of
              Just nm -> Tuple "" ("&" <> nm)
              Nothing -> case stripCodegenWrappers info.sArg of
                NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                _ -> case localVarName info.sArg of
                  Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                  Just nm -> case map unwrapType (Map.lookup nm bound) of
                    Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
                    _ -> Tuple ("let __purust_re_s = " <> emitBoxed String aliveAfter info.sArg <> "; ") "__purust_re_s.as_str()"
                  Nothing ->
                    let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound info.sArg
                    in if unwrapType ty == String then
                         Tuple ("let __purust_re_s = " <> emitBoxed String aliveAfter info.sArg <> "; ") "__purust_re_s.as_str()"
                       else
                         Tuple ("let __purust_re_s = " <> emitBoxed Any aliveAfter info.sArg <> "; ") "__purust_re_s.unwrap_string_ref()"
            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
            bindTy = case info.mode of
              FusedRegexMatchLen -> Int
              FusedRegexMatchStr -> String
            helperFn = case info.mode, isJust sIsPursLocal of
              FusedRegexMatchLen, true -> "Data_String_Regex_match_first_len_purs"
              FusedRegexMatchLen, false -> "Data_String_Regex_match_first_len"
              FusedRegexMatchStr, true -> "Data_String_Regex_match_first_str_purs"
              FusedRegexMatchStr, false -> "Data_String_Regex_match_first_str_ref"
            justBound = Map.insert info.bindVar bindTy bound
            genArmWith armReuse armBound armExpr =
              if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr || isJust armReuse.targetUnboxedRet then
                emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
              else if inEffectBlock then
                if executesInEffectBlockWith armReuse currentMod armExpr then
                  emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive true armExpr
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
                  in evalEffectCode boxed
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
                in boxUnbox renames valueEnums globalClassFields currentMod bodyTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
            genArm = genArmWith reuseContext
            justCode = genArm justBound info.justArm
            nothingCode = genArm bound info.nothingArm
        in "{\n    " <> rBind <> sBind <>
           "if let std::option::Option::Some(mut " <> info.bindVar <> ") = " <> rePrefix <> helperFn <> "(" <> rRef <> ", " <> sRef <> ") {\n        " <>
           justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
  in map emitFusedRegexMatchBranch fusedRegexMatchBranch
