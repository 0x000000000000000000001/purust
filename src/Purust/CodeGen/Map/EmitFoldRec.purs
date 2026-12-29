-- | Emits scalarized record-accumulator folds over arrays with in-place map and collection fields.
module Purust.CodeGen.Map.EmitFoldRec
  ( emitScalarizedFoldRecordLet
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayPushTarget(..), EmitExprFn, LinearLoopMapKind(..), LoopContext, ReuseContext, WorklistSlotKind(..))
import Purust.Opt.LoopVecOpt (isSnocVecField, matchArraySnoc, matchTupleCtor, worklistSlotExprType, worklistSlotRustType)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractFoldStep2, freeVariables, isEffectNode, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (eqPureKeyExpr, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch)
import Purust.CodeGen.Map.Analysis (inlineFoldStepFnWithLimit, inlineRecHelperCall, isLinearStringMapRecField, isMapEmptyExpr)
import Purust.CodeGen.List.Emit (emitTwoListQueueUpdate)
import Purust.CodeGen.Map.ScalarRecLeaf (tryEmitScalarRecMapLeaf)
import Purust.CodeGen.Map.BatchEmit (emitLinearMapUpdate)
import Purust.CodeGen.Map.BatchStrInsert (emitBatchStrInsertStmt, isBatchStrInsertRecField)
import Purust.CodeGen.Map.EmitStringChain (emitLinearStringMapChain, emitLinearStringMapStrKey, tryEmitFusedLetLeaf)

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
  let stepPair = case inlineFoldStepFnWithLimit 1200 currentMod reuseContext.localFoldStepFns fSpec.fn of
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
              LetRec lvl bs b ->
                let bsArr = NonEmptyArray.toArray bs
                    shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) bsArr
                in if shadowed then Just e
                   else (\bs' b' -> case NonEmptyArray.fromArray bs' of
                          Just ne -> NeutralExpr (LetRec lvl ne b')
                          Nothing -> b')
                        <$> traverse (\(Tuple n v) -> map (Tuple n) (rewriteRecProps targetVar v)) bsArr
                        <*> rewriteRecProps targetVar b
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
            rewriteBodyLeaves e = rewriteBodyLeavesFor 0 "0" accParam e
            rewriteBodyLeavesFor depth tag curAcc e = case rewriteNestedFold curAcc e of
              Just nf -> case extractFoldStep2 nf.r.fn of
                Just (Tuple inPs inBody)
                  | Just inAcc <- Array.index inPs 0
                  , Just inEl <- Array.index inPs 1
                  , inAcc /= "_"
                  , not (Set.member inAcc accVarSet)
                  , not (Set.member inEl accVarSet) -> do
                      rwInArr <- rewriteRecProps curAcc nf.r.arr
                      rwInBody <- rewriteBodyLeavesFor depth (tag <> "n") inAcc inBody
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
                  let pArr = NonEmptyArray.toArray pairs
                      rwPairs = traverse (\(Tuple i (Pair c b)) -> Pair <$> rewriteRecProps curAcc c <*> rewriteBodyLeavesFor depth (tag <> "b" <> show i) curAcc b) (Array.mapWithIndex Tuple pArr)
                  in (\ps' d' -> case NonEmptyArray.fromArray ps' of
                        Just ne -> NeutralExpr (Branch ne d')
                        Nothing -> d')
                      <$> rwPairs
                      <*> rewriteBodyLeavesFor depth (tag <> "d") curAcc def
                NeutralExpr (Let lId lLvl lVal lBody) ->
                  let lName = case lId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lLvl)
                  in if lName == curAcc then Nothing
                     else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteRecProps curAcc lVal <*> rewriteBodyLeavesFor depth (tag <> "l") curAcc lBody
                _ ->
                  if depth < 2 then
                    inlineRecHelperCall currentMod reuseContext.localFoldStepFns curAcc tag e
                      >>= rewriteBodyLeavesFor (depth + 1) (tag <> "h") curAcc
                  else Nothing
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
                          && isMapEmptyExpr currentMod f.expr
                          && isLinearStringMapRecField currentMod reuseContext.localOrdKinds accParam f.key f.varName rwStep
                       then Just (Tuple f.varName { kind: LinearStringMap, varName: "__fl_sm_" <> f.varName })
                       else Nothing
                     ) fieldEntries
                   else Map.empty
                 strMapFieldSet = Map.keys strMapFields
                 batchStrMapFields =
                   if hasMapAdt then
                     Map.fromFoldable $ Array.mapMaybe (\f ->
                       if not (Map.member f.varName linearFieldMap)
                          && not (Map.member f.varName strMapFields)
                          && codegenExprTypeWithValueEnums valueEnums currentMod false f.ty == mapRustRepr
                          && isBatchStrInsertRecField currentMod reuseContext.localOrdKinds reuseContext.localFoldStepFns accParam f.key f.varName rwStep
                       then Just (Tuple f.varName ("__fl_bsi_" <> f.varName))
                       else Nothing
                     ) fieldEntries
                   else Map.empty
                 snocVecFields = Map.fromFoldable $ Array.mapMaybe (\f ->
                   if not (Map.member f.varName linearFieldMap)
                      && not (Map.member f.varName queueFieldMap)
                      && not (Map.member f.varName strMapFields)
                      && not (Map.member f.varName batchStrMapFields)
                      && codegenExprTypeWithValueEnums valueEnums currentMod false f.ty == "crate::UnknownType"
                      && (case stripCodegenWrappers f.expr of
                           NeutralExpr (Lit (LitArray [])) -> true
                           _ -> false)
                      && isSnocVecField currentMod f.key f.varName rwStep
                   then Just (Tuple f.varName ("__fl_vec_" <> f.varName))
                   else Nothing
                 ) fieldEntries
                 mbSrcWorklist = localVarName fSpec.arr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.worklistTupleParams)
                 worklistFieldVar = mbSrcWorklist >>= \(Tuple _ wl) ->
                   Array.findMap (\f -> if f.key == wl.snocFieldKey && Map.member f.varName snocVecFields then Just f.varName else Nothing) fieldEntries
                 borrowStrEl = isNothing mbSrcWorklist && unwrapType elTy == String && elParam /= "_"
                   && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing elParam rwStep
                 borrowAdtTy =
                   if isJust mbSrcWorklist || borrowStrEl || elParam == "_"
                      || String.indexOf (Pattern "std::rc::Rc<") elTyRepr /= Just 0
                      || not (onlyAdtBorrowStep elParam rwStep)
                   then Nothing
                   else
                     let inner0 = SCU.drop 12 elTyRepr
                     in if SCU.takeRight 1 inner0 == ">" then Just (SCU.dropRight 1 inner0) else Nothing
                 borrowRecordEl =
                   isNothing mbSrcWorklist && not borrowStrEl && isNothing borrowAdtTy && elParam /= "_"
                     && elTyRepr == "crate::UnknownType"
                     && onlyRecordPropStep elParam rwStep
                 baseShReuse = shadowReuseVars [ elParam, accParam ] reuseContext
                 cleanedReuse = baseShReuse
                   { borrowedStrVars = if borrowStrEl then Set.insert elParam baseShReuse.borrowedStrVars else baseShReuse.borrowedStrVars
                   , borrowedAdtVars = if isJust borrowAdtTy then Set.insert elParam baseShReuse.borrowedAdtVars else baseShReuse.borrowedAdtVars
                   , borrowedRefValVars = if borrowRecordEl then Set.insert elParam baseShReuse.borrowedRefValVars else baseShReuse.borrowedRefValVars
                   , unboxedTupleElemVars = case mbSrcWorklist of
                       Just (Tuple _ wl) | elParam /= "_" -> Map.insert elParam { fstVar: "__wl_el_0", fstKind: wl.fstKind, sndVar: "__wl_el_1", sndKind: wl.sndKind } baseShReuse.unboxedTupleElemVars
                       _ -> baseShReuse.unboxedTupleElemVars
                   , linearLoopMaps = Map.union strMapFields (Map.union linearFieldMap baseShReuse.linearLoopMaps)
                   , twoListQueues = Map.union queueFieldMap baseShReuse.twoListQueues
                   }
                 contReuse = reuseContext
                   { linearLoopMaps = Map.union linearFieldMap reuseContext.linearLoopMaps
                   , twoListQueues = Map.union queueFieldMap reuseContext.twoListQueues
                   , worklistNextVars = case mbSrcWorklist, worklistFieldVar of
                       Just (Tuple wlParam _), Just wfVar -> Map.insert wfVar wlParam reuseContext.worklistNextVars
                       _, _ -> reuseContext.worklistNextVars
                   }
                 boxToFold ty curB curA e =
                   let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB curA false e
                       act = inferTypeExpr currentMod aritiesMap globalClassFields curB e
                   in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
                 arrCode = if isJust mbSrcWorklist then "" else boxToFold Any bound (Set.union foldAlive (freeVariables fSpec.fn)) fSpec.arr
                 initFrees = map (\f -> freeVariables f.expr) fieldEntries
                 initBinds = String.joinWith "" (Array.mapWithIndex (\i f ->
                   if Map.member f.varName linearFieldMap || Map.member f.varName queueFieldMap then ""
                   else
                     let subF = Array.drop (i + 1) initFrees
                         iAlive = Set.union foldAlive (Set.union (freeVariables fSpec.fn) (Set.union (freeVariables fSpec.arr) (Array.foldl Set.union Set.empty subF)))
                         iCode = boxToFold f.ty bound iAlive f.expr
                         tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                     in case Map.lookup f.varName strMapFields, Map.lookup f.varName snocVecFields of
                       Just lm, _ ->
                         "    let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearStringMap = " <> mapPrefix <> "__PurustLinearStringMap::new();\n"
                       Nothing, Just vecNm ->
                         case mbSrcWorklist of
                           Just (Tuple _ wl) | worklistFieldVar == Just f.varName ->
                             "    " <> wl.nextVar <> ".clear();\n"
                           _ ->
                             "    let mut " <> vecNm <> ": Vec<crate::UnknownType> = Vec::new();\n"
                       Nothing, Nothing -> case Map.lookup f.varName batchStrMapFields of
                         Just bsiVec ->
                           "    let mut " <> f.varName <> ": " <> tyStr <> " = " <> iCode <> ";\n" <>
                           "    let mut " <> bsiVec <> ": std::vec::Vec<(crate::UnknownType, crate::UnknownType)> = std::vec::Vec::new();\n"
                         Nothing ->
                           "    let mut " <> f.varName <> ": " <> tyStr <> " = " <> iCode <> ";\n"
                 ) fieldEntries)
                 postLoopMat = String.joinWith "" (Array.mapMaybe (\f ->
                   case Map.lookup f.varName strMapFields, Map.lookup f.varName snocVecFields of
                     Just lm, _ ->
                       let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                       in Just ("    let mut " <> f.varName <> ": " <> tyStr <> " = " <> lm.varName <> ".into_map();\n")
                     Nothing, Just vecNm ->
                       if worklistFieldVar == Just f.varName then Nothing
                       else Just ("    let mut " <> f.varName <> ": crate::UnknownType = crate::mk_array(" <> vecNm <> ");\n")
                     Nothing, Nothing -> map (\bsiVec ->
                       "    " <> f.varName <> " = " <> mapPrefix <> "__purust_map_insert_batch_str(" <> f.varName <> ", " <> bsiVec <> ");\n"
                     ) (Map.lookup f.varName batchStrMapFields)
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
                           inCtx = curCtx
                             { borrowedStrVars = if inBorrowStr then Set.insert inEl curCtx.borrowedStrVars else Set.delete inEl curCtx.borrowedStrVars
                             , borrowedAdtVars = Set.delete inEl curCtx.borrowedAdtVars
                             , stackStrVars = Set.delete inEl curCtx.stackStrVars
                             , packedStr7Vars = Map.delete inEl curCtx.packedStr7Vars
                             }
                           inBound = if inEl /= "_" then Map.insert inEl inElTy curBound else curBound
                           inOuterFree = Set.difference (Set.delete inEl (freeVariables inBody)) accVarSet
                           inAlive = Set.difference (Set.delete inEl (Set.union curAlive inOuterFree)) accVarSet
                           inBodyCode = emitLeafUpdate inCtx inBound inAlive inBody
                           inBindBoxed = if inEl /= "_" then "let mut " <> inEl <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod inElTy Any "__fl_in_el" <> "; " else ""
                           inBodyFvs = freeVariables inBody
                           inBodyFnMutSafe = Array.all (\f ->
                             not (Set.member f.varName inBodyFvs)
                               || Map.member f.varName linearFieldMap
                               || Map.member f.varName queueFieldMap
                               || Map.member f.varName strMapFields
                               || Map.member f.varName batchStrMapFields
                               || Map.member f.varName snocVecFields
                               || (let rTy = codegenExprTypeWithValueEnums valueEnums currentMod false f.ty
                                   in rTy == "i64" || rTy == "f64" || rTy == "bool" || rTy == "char" || rTy == "()")
                           ) fieldEntries
                           mbForeachStrCall =
                             if not inBorrowStr || not inBodyFnMutSafe then Nothing
                             else case stripCodegenWrappers nf.r.arr of
                               NeutralExpr (App fFn fArgsNe)
                                 | Just fnNm <- directCallName currentMod fFn
                                 , Set.member fnNm curCtx.roStrMapForeachStrFns
                                 , Just ro <- Map.lookup fnNm curCtx.roStrMapFns
                                 , Just fnTy <- Map.lookup fnNm aritiesMap
                                 , fArgs <- NonEmptyArray.toArray fArgsNe
                                 , Array.length fArgs == Array.length (extractAllArgTypes fnTy)
                                 , Just mapArg <- Array.index fArgs ro.paramIdx
                                 , Just mNm <- localVarName mapArg
                                 , Just lm <- Map.lookup mNm curCtx.linearLoopMaps
                                 , lm.kind == LinearRoStrHashMap
                                 , Set.isEmpty (Set.intersection accVarSet (freeVariables nf.r.arr)) ->
                                     let pkNm = "__purust_pk_" <> inEl
                                         inFeCtx = inCtx { packedStr7Vars = Map.insert inEl pkNm inCtx.packedStr7Vars }
                                         inFeBodyCode = emitLeafUpdate inFeCtx inBound inAlive inBody
                                         feCtx = curCtx { targetArrayPush = Just (YieldStr ("|" <> pkNm <> ": u64, mut " <> inEl <> ": &str| { " <> inFeBodyCode <> " }")) }
                                     in Just (emitExpr renames valueEnums currentMod allZeroArity feCtx Nothing aritiesMap globalClassFields curBound (Set.union accVarSet (Set.union curAlive (freeVariables inBody))) false nf.r.arr)
                               _ -> Nothing
                       in case mbForeachStrCall of
                         Just feCode -> "{ " <> feCode <> "; }"
                         Nothing ->
                           let inArrRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound (Set.union accVarSet (Set.union curAlive (freeVariables inBody))) false nf.r.arr
                               inArrAct = inferTypeExpr currentMod aritiesMap globalClassFields curBound nf.r.arr
                               inArrCode = boxUnbox renames valueEnums globalClassFields currentMod Any inArrAct inArrRaw
                           in if inBorrowStr then
                                "{ let __fl_in_arr = " <> inArrCode <> "; if let std::option::Option::Some(__fl_in_sl) = __fl_in_arr.boxed_array_slice_now() { for __fl_in_el in __fl_in_sl.iter() { let mut " <> inEl <> ": &str = (__fl_in_el).unwrap_string_ref(); " <> inBodyCode <> " } } else { for __fl_in_el in __fl_in_arr.array_iter() { let __fl_in_own = (__fl_in_el).into_string(); let mut " <> inEl <> ": &str = __fl_in_own.as_str(); " <> inBodyCode <> " } } }"
                              else if unwrapType inElTy == Int then
                                "{ let __fl_in_arr = " <> inArrCode <> "; match purust_core::IntItemsRef::from(&__fl_in_arr) { purust_core::IntItemsRef::Ints32(__sl) => { for &__el32 in __sl.iter() { " <> (if inEl /= "_" then "let mut " <> inEl <> ": i64 = __el32 as i64; " else "") <> inBodyCode <> " } } purust_core::IntItemsRef::Ints(__sl) => { for &__el64 in __sl.iter() { " <> (if inEl /= "_" then "let mut " <> inEl <> ": i64 = __el64; " else "") <> inBodyCode <> " } } _ => { for __fl_in_el in __fl_in_arr.array_iter() { " <> inBindBoxed <> inBodyCode <> " } } } }"
                              else
                                "{ let __fl_in_arr = " <> inArrCode <> "; for __fl_in_el in __fl_in_arr.array_iter() { " <> inBindBoxed <> inBodyCode <> " } }"
                     Nothing -> ""
                   Nothing -> case stripCodegenWrappers leafExpr of
                     NeutralExpr (Fail _) -> "unreachable!();"
                     NeutralExpr (Local _ _) | localVarName leafExpr == Just accParam -> ""
                     NeutralExpr (Lit (LitRecord outProps)) ->
                       emitLitRecordFields curCtx curBound curAlive Nothing outProps
                     NeutralExpr (Branch pairs def) ->
                       let pArr = NonEmptyArray.toArray pairs
                           matchMapCallE e = case stripCodegenWrappers e of
                             NeutralExpr (App fn as) -> MapIntrinsics.matchMapIntrinsicCall currentMod curCtx.localOrdKinds true true fn (NonEmptyArray.toArray as)
                             NeutralExpr (UncurriedApp fn as) -> MapIntrinsics.matchMapIntrinsicCall currentMod curCtx.localOrdKinds true true fn as
                             _ -> Nothing
                           fusedInsertIfAbsent = case pArr, stripCodegenWrappers def of
                             [ Pair cond arm ], NeutralExpr (Lit (LitRecord outProps))
                               | localVarName arm == Just accParam
                               , Just (MapMember { keyKind: Just OrdString, key: cKey, map: cMap }) <- matchMapCallE cond
                               , Just mVar <- localVarName cMap
                               , Just lm <- Map.lookup mVar curCtx.linearLoopMaps
                               , lm.kind == LinearStringMap || lm.kind == LinearStringIntMap
                               , Just mf <- Array.find (\f -> f.varName == mVar) fieldEntries
                               , Just (Prop _ mUpd) <- Array.find (\(Prop k _) -> k == mf.key) outProps
                               , Just (MapInsert { keyKind: Just OrdString, key: iKey, val: iVal, map: iMap }) <- matchMapCallE mUpd
                               , localVarName iMap == Just mVar
                               , eqPureKeyExpr cKey iKey
                               , Array.all (\(Prop k v) -> k == mf.key || not (Set.member mVar (freeVariables v))) outProps ->
                                   let defFvs = freeVariables def
                                       iValRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound (Set.union curAlive defFvs) false iVal
                                       iValTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound iVal
                                       iTargetTy = if lm.kind == LinearStringIntMap then Int else Any
                                       iValCode = boxUnbox renames valueEnums globalClassFields currentMod iTargetTy iValTy iValRaw
                                       restCode = emitLitRecordFields curCtx curBound curAlive (Just mVar) outProps
                                       mbPk = case localVarName cKey of
                                         Just knm | Set.member knm curCtx.borrowedStrVars ->
                                           map (Tuple knm) (Map.lookup knm curCtx.packedStr7Vars)
                                         _ -> Nothing
                                   in case mbPk of
                                     Just (Tuple knm pkVar) ->
                                       Just ("{ if " <> lm.varName <> ".try_insert_if_absent_with_pk(" <> pkVar <> ", " <> knm <> ", || " <> iValCode <> ") " <> restCode <> " }")
                                     Nothing ->
                                       let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound (Set.union curAlive defFvs) "__lsm_ia_k" cKey
                                       in Just ("{ " <> kRes.bind <> "if " <> lm.varName <> ".try_insert_if_absent_str(" <> kRes.ref <> ", || " <> iValCode <> ") " <> restCode <> " }")
                             _, _ -> Nothing
                           emitBranches idx = case Array.index pArr idx of
                             Nothing -> emitLeafUpdate curCtx curBound curAlive def
                             Just (Pair cond arm) ->
                               let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) pArr)))
                                   cAlive = Set.union accVarSet (Set.union curAlive restFvs)
                                   cRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound cAlive false cond
                                   cTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                                   cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                               in "if " <> cCode <> " { " <> emitLeafUpdate curCtx curBound curAlive arm <> " } else { " <> emitBranches (idx + 1) <> " }"
                       in fromMaybe (emitBranches 0) fusedInsertIfAbsent
                     NeutralExpr (Let lId lLvl lVal lBody) ->
                       let lName = case lId of
                             Just (Ident n) -> sanitizeIdent n
                             Nothing -> "lvl_" <> show (unwrap lLvl)
                           vAlive = Set.union accVarSet (Set.union curAlive (freeVariables lBody))
                           wlFieldUnboxed = case stripCodegenWrappers lVal of
                             NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident ctorNm) _ fIdx))
                               | Just bNm <- localVarName base
                               , Just uv <- Map.lookup bNm curCtx.unboxedTupleElemVars
                               , (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && currentMod == "Data_Tuple"))
                               , sanitizeIdent tyNm == "Tuple" && sanitizeIdent ctorNm == "Tuple" && (fIdx == 0 || fIdx == 1) ->
                                   let Tuple vName kind = if fIdx == 0 then Tuple uv.fstVar uv.fstKind else Tuple uv.sndVar uv.sndKind
                                   in if kind == WlString then Nothing else Just { vName, kind }
                             _ -> Nothing
                       in case wlFieldUnboxed of
                         Just { vName, kind } ->
                           let nextBound = Map.insert lName (worklistSlotExprType kind) curBound
                               nextCtx = curCtx { borrowedStrVars = Set.delete lName curCtx.borrowedStrVars, stackStrVars = Set.delete lName curCtx.stackStrVars, unboxedTupleElemVars = Map.delete lName curCtx.unboxedTupleElemVars }
                           in "{ let mut " <> lName <> ": " <> worklistSlotRustType kind <> " = " <> vName <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                         Nothing ->
                           let specialVars = Set.unions [ Map.keys linearFieldMap, Map.keys queueFieldMap, strMapFieldSet, Map.keys batchStrMapFields, Map.keys snocVecFields ]
                           in case tryEmitScalarRecMapLeaf emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound curAlive accParam fieldEntries specialVars lName lVal lBody (\nr nb b -> emitLeafUpdate nr nb curAlive b) of
                             Just fusedMap -> fusedMap
                             Nothing -> case tryEmitFusedLetLeaf emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound vAlive lName lVal lBody true (\nr nb b -> emitLeafUpdate nr nb curAlive b) of
                               Just fused -> fused
                               Nothing -> case localVarName lVal of
                                 Just srcNm | Set.member srcNm curCtx.borrowedAdtVars ->
                                   let nextBound = Map.insert lName (fromMaybe Any (Map.lookup srcNm curBound)) curBound
                                       nextCtx = curCtx
                                         { borrowedAdtVars = Set.insert lName curCtx.borrowedAdtVars
                                         , borrowedStrVars = Set.delete lName curCtx.borrowedStrVars
                                         , borrowedRefValVars = Set.delete lName curCtx.borrowedRefValVars
                                         , stackStrVars = Set.delete lName curCtx.stackStrVars
                                         , packedStr7Vars = Map.delete lName curCtx.packedStr7Vars
                                         }
                                   in "{ let " <> lName <> " = " <> srcNm <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                                 Just srcNm | Set.member srcNm curCtx.borrowedStrVars ->
                                   let nextBound = Map.insert lName String curBound
                                       nextCtx = curCtx
                                         { borrowedStrVars = Set.insert lName curCtx.borrowedStrVars
                                         , borrowedAdtVars = Set.delete lName curCtx.borrowedAdtVars
                                         , borrowedRefValVars = Set.delete lName curCtx.borrowedRefValVars
                                         , stackStrVars = Set.delete lName curCtx.stackStrVars
                                         , packedStr7Vars = Map.delete lName curCtx.packedStr7Vars
                                         }
                                   in "{ let mut " <> lName <> ": &str = " <> srcNm <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                                 Just srcNm | Set.member srcNm curCtx.borrowedRefValVars ->
                                   let nextBound = Map.insert lName (fromMaybe Any (Map.lookup srcNm curBound)) curBound
                                       nextCtx = curCtx
                                         { borrowedRefValVars = Set.insert lName curCtx.borrowedRefValVars
                                         , borrowedAdtVars = Set.delete lName curCtx.borrowedAdtVars
                                         , borrowedStrVars = Set.delete lName curCtx.borrowedStrVars
                                         , stackStrVars = Set.delete lName curCtx.stackStrVars
                                         , packedStr7Vars = Map.delete lName curCtx.packedStr7Vars
                                         }
                                   in "{ let " <> lName <> " = " <> srcNm <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                                 _ ->
                                   let vRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive false lVal
                                       vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                                       nextBound = Map.insert lName vTy curBound
                                       nextCtx = curCtx
                                         { borrowedAdtVars = Set.delete lName curCtx.borrowedAdtVars
                                         , borrowedStrVars = Set.delete lName curCtx.borrowedStrVars
                                         , borrowedRefValVars = Set.delete lName curCtx.borrowedRefValVars
                                         , stackStrVars = Set.delete lName curCtx.stackStrVars
                                         , packedStr7Vars = Map.delete lName curCtx.packedStr7Vars
                                         }
                                   in "{ let mut " <> lName <> " = " <> vRaw <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                     _ -> ""
                 emitLitRecordFields curCtx curBound curAlive skipVar outProps =
                   let propMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) outProps)
                       orderedExprs = map (\f -> fromMaybe f.expr (Map.lookup f.key propMap)) fieldEntries
                       eFrees = map freeVariables orderedExprs
                       allLeafFvs = Array.foldl Set.union Set.empty eFrees
                       strMapFvs = Array.foldl (\acc (Tuple idx f) -> if Map.member f.varName strMapFields || Map.member f.varName batchStrMapFields then Set.union acc (fromMaybe Set.empty (Array.index eFrees idx)) else acc) Set.empty (Array.mapWithIndex Tuple fieldEntries)
                       unchangedVars = Set.fromFoldable (Array.mapMaybe (\(Tuple f e) -> if localVarName e == Just f.varName || skipVar == Just f.varName then Just f.varName else Nothing) (Array.zip fieldEntries orderedExprs))
                       perField = Array.mapWithIndex (\i f ->
                         let exprI = fromMaybe f.expr (Array.index orderedExprs i)
                             unchanged = localVarName exprI == Just f.varName || skipVar == Just f.varName
                             subF = Array.drop (i + 1) eFrees
                             aAlive = Set.unions [ curAlive, strMapFvs, unchangedVars, Array.foldl Set.union Set.empty subF ]
                         in if unchanged then { prep: "", bsi: "", mutApply: "", assign: "" }
                            else case Map.lookup f.varName linearFieldMap of
                              Just lm ->
                                let r = fromMaybe { prep: "", apply: "" } (emitLinearMapUpdate emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound aAlive lm ("fld_" <> show i) exprI)
                                in { prep: r.prep, bsi: "", mutApply: r.apply, assign: "" }
                              Nothing -> case Map.lookup f.varName queueFieldMap, Map.lookup f.varName strMapFields of
                                Just ql, _ ->
                                  case emitTwoListQueueUpdate emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound aAlive ql ("fld_" <> show i) exprI of
                                    Just upd -> { prep: upd.prep, bsi: "", mutApply: upd.apply, assign: "" }
                                    Nothing -> { prep: "", bsi: "", mutApply: "", assign: "" }
                                Nothing, Just lm ->
                                  let r = emitLinearStringMapChain emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound (Set.union curAlive allLeafFvs) (Set.delete f.varName strMapFieldSet) f.varName lm.varName ("flr_" <> show i) exprI
                                  in { prep: r.prep, bsi: "", mutApply: r.apply, assign: "" }
                                Nothing, Nothing -> case Map.lookup f.varName batchStrMapFields of
                                  Just bsiVec ->
                                    { prep: ""
                                    , bsi: emitBatchStrInsertStmt emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound (Set.union curAlive allLeafFvs) f.varName bsiVec ("bsi_" <> show i) exprI
                                    , mutApply: ""
                                    , assign: ""
                                    }
                                  Nothing -> case Map.lookup f.varName snocVecFields, matchArraySnoc currentMod f.varName exprI of
                                    Just vecNm, Just elE ->
                                      case mbSrcWorklist, matchTupleCtor currentMod elE of
                                        Just (Tuple _ wl), Just tp | worklistFieldVar == Just f.varName ->
                                          let emitPushSlot slotKind slotAlive tag slotE = case slotKind of
                                                WlString -> case localVarName slotE of
                                                  Just snm | Set.member snm curCtx.borrowedStrVars, Just pkVar <- Map.lookup snm curCtx.packedStr7Vars ->
                                                    { bind: "let " <> tag <> " = purust_core::SmallStr::from_packed7_or_str(" <> pkVar <> ", " <> snm <> "); ", var: tag }
                                                  _ ->
                                                    let sRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound slotAlive (tag <> "_ks") slotE
                                                    in { bind: sRes.bind <> "let " <> tag <> " = purust_core::SmallStr::from_str(" <> sRes.ref <> "); ", var: tag }
                                                _ ->
                                                  let expTy = worklistSlotExprType slotKind
                                                      raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound slotAlive false slotE
                                                      code = boxUnbox renames valueEnums globalClassFields currentMod expTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound slotE) raw
                                                  in { bind: "let " <> tag <> ": " <> worklistSlotRustType slotKind <> " = " <> code <> "; ", var: tag }
                                              s0 = emitPushSlot wl.fstKind (Set.union aAlive (freeVariables tp.snd)) ("__wl_sn_0_" <> show i) tp.fst
                                              s1 = emitPushSlot wl.sndKind aAlive ("__wl_sn_1_" <> show i) tp.snd
                                          in { prep: s0.bind <> s1.bind
                                             , bsi: ""
                                             , mutApply: wl.nextVar <> ".push((" <> s0.var <> ", " <> s1.var <> ")); "
                                             , assign: ""
                                             }
                                        _, _ ->
                                          let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound aAlive false elE
                                              ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound elE
                                              code = boxUnbox renames valueEnums globalClassFields currentMod Any ty raw
                                          in { prep: "let __fl_sn_" <> show i <> ": crate::UnknownType = " <> code <> "; "
                                             , bsi: ""
                                             , mutApply: vecNm <> ".push(__fl_sn_" <> show i <> "); "
                                             , assign: ""
                                             }
                                    _, _ ->
                                      let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound aAlive false exprI
                                          ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound exprI
                                          code = boxUnbox renames valueEnums globalClassFields currentMod f.ty ty raw
                                          tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                                      in { prep: "let __fl_nx_" <> show i <> ": " <> tyStr <> " = " <> code <> "; "
                                         , bsi: ""
                                         , mutApply: ""
                                         , assign: f.varName <> " = __fl_nx_" <> show i <> "; "
                                         }
                       ) fieldEntries
                   in "{ " <> String.joinWith "" (map _.prep perField) <> String.joinWith "" (map _.bsi perField) <> String.joinWith "" (map _.mutApply perField) <> String.joinWith "" (map _.assign perField) <> "}"
                 updateCode = emitLeafUpdate cleanedReuse scalarLoopBound scalarLoopAlive rwStep
                 intBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fl_el;\n" else ""
                 numBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": f64 = __fl_el;\n" else ""
                 boxedBindEl = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" else ""
                 strSliceBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": &str = (__fl_el).unwrap_string_ref();\n" else ""
                 strOwnedBindEl = if elParam /= "_" then "            let __fl_s_owned = (__fl_el).into_string();\n            let mut " <> elParam <> ": &str = __fl_s_owned.as_str();\n" else ""
                 sliceBindEl = if elParam /= "_" then "            let " <> elParam <> " = __fl_el;\n" else ""
                 refOwnedBindEl = if elParam /= "_" then "            let __fl_own = __fl_el;\n            let " <> elParam <> " = &__fl_own;\n" else ""
                 loopBodyCode =
                   if isJust mbSrcWorklist then
                     case mbSrcWorklist of
                       Just (Tuple _ wl) ->
                         let pat0 = if wl.fstKind == WlString then "ref __wl_el_0" else "__wl_el_0"
                             pat1 = if wl.sndKind == WlString then "ref __wl_el_1" else "__wl_el_1"
                         in "    for &(" <> pat0 <> ", " <> pat1 <> ") in " <> wl.curVar <> ".iter() {\n" <>
                            "        " <> updateCode <> "\n    }\n"
                       Nothing -> ""
                   else if unwrapType elTy == Int then
                     "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                     "        purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <>
                     "            for &__fl_el32 in __fl_ints.iter() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                     intBindEl <>
                     "                " <> updateCode <> "\n            }\n        }\n" <>
                     "        purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <>
                     "            for &__fl_el in __fl_ints.iter() {\n" <>
                     intBindEl <>
                     "                " <> updateCode <> "\n            }\n        }\n" <>
                     "        _ => {\n" <>
                     "            for __fl_el in __fl_arr.array_iter() {\n" <>
                     boxedBindEl <>
                     "                " <> updateCode <> "\n            }\n        }\n    }\n"
                   else if unwrapType elTy == Number then
                     "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                     "        purust_core::IntItemsRef::Numbers(__fl_nums) => {\n" <>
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
                       refOwnedBindEl <>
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
                             "        match purust_core::IntItemsRef::from(&*__fl_arr_ref) {\n" <>
                             "            purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <>
                             "                for &__fl_el32 in __fl_ints.iter() {\n                    let __fl_el: i64 = __fl_el32 as i64;\n" <>
                             intBindEl <>
                             "                    " <> updateCode <> "\n                }\n            }\n" <>
                             "            purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <>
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
                     if isJust mbSrcWorklist then loopBodyCode
                     else "    let __fl_arr = " <> arrCode <> ";\n" <> loopBodyCode
                 contCode = emitExpr renames valueEnums currentMod allZeroArity contReuse contMbLoop aritiesMap globalClassFields scalarBound0 alive contInEff rwCont
               pure ("{\n" <> initBinds <> arrLoopWrap <> postLoopMat <> "    " <> contCode <> "\n}")
    _, _ -> Nothing
