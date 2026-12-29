-- | Specialized FoldArray emitters for unboxed record accumulators, string streams, string concat, and Map.toUnfoldable folds.
module Purust.CodeGen.Array.EmitFoldRecAcc
  ( tryEmitFoldScalarRecAcc
  , tryEmitFoldStrStream
  , tryEmitFoldStrConcat
  , tryEmitFoldMapToArray
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.MapIntrinsics (MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (LinearLoopMapKind(..))
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (bodyTooLargeOrNestedForInt32, bodyUsesInt32Ops, inferTypeExpr, isNativeInt32Expr, shadowReuseVars, unsafeInt32Vars)
import Purust.CodeGen.Map.Analysis (inlineRecHelperCall, isLinearStringMapRecField, isMapEmptyExpr)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Map.Emit (emitLinearStringMapChain, tryEmitFusedLetLeaf)
import Purust.CodeGen.Map.BatchStrInsert (emitBatchStrInsertStmt, isBatchStrInsertRecField)
import Purust.CodeGen.Map.ScalarRecLeaf (tryEmitScalarRecMapLeaf)
import Purust.CodeGen.Array.EmitFoldMapBatch (tryEmitLinearStrMapFoldBuild)
import Purust.CodeGen.Array.EmitFoldTypes (FoldCtx)

-- | General unboxing of a closed record accumulator in `FoldArray`:
-- | keeps record fields in local mutable variables during the loop so Perceus
-- | `Rc::get_mut` / `make_mut` fires in place, and constructs the output record once.
tryEmitFoldScalarRecAcc :: FoldCtx -> Maybe String
tryEmitFoldScalarRecAcc fc =
  let
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, isRight, fExpr, init, arr, boxToWithAlive, accTy, elTy, arrCode, body, accParam, elParam, borrowStrEl, borrowAdtTy, borrowScalarSliceMethod, borrowRecordEl, stepReuseContext, boxedBindEl, sliceBindEl, intBindEl, numBindEl, mapPrefix, hasMapAdt, mapRustRepr } = fc
  in
    if isRight || accParam == "_" then Nothing
    else case stripCodegenWrappers init of
      NeutralExpr (Lit (LitRecord initProps))
        | Array.length initProps >= 1 && Array.length initProps <= 8 ->
            let
              fieldEntries = Array.mapWithIndex (\idx (Prop k v) ->
                let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                    varName = "__fl_acc_" <> sanitizeIdent k
                in { key: k, expr: v, ty: fTy, varName, lvl: Level (-900 - idx) }
              ) initProps
              fieldMap = Map.fromFoldable (map (\f -> Tuple f.key f) fieldEntries)
              uniqueKeys = Map.size fieldMap == Array.length fieldEntries
              accVarSet = Set.fromFoldable (map _.varName fieldEntries)
              rewriteAccReads e@(NeutralExpr syn) = case syn of
                Typed ty inner -> case stripCodegenWrappers inner of
                  NeutralExpr (Accessor base (GetProp k))
                    | localVarName base == Just accParam
                    , Just f <- Map.lookup k fieldMap ->
                        Just (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl))))
                  _ -> map (\i' -> NeutralExpr (Typed ty i')) (rewriteAccReads inner)
                Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (rewriteAccReads inner)
                Accessor base (GetProp k)
                  | localVarName base == Just accParam ->
                      map (\f -> NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))) (Map.lookup k fieldMap)
                Local mbId lvl ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                  in if nm == accParam then Nothing else Just e
                Var _ -> Just e
                CtorDef _ _ _ _ -> Just e
                PrimUndefined -> Just e
                Fail _ -> Just e
                Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse rewriteAccReads xs)
                Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteAccReads v)) ps)
                Lit _ -> Just e
                Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (rewriteAccReads base)
                Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> rewriteAccReads base <*> traverse (\(Prop k v) -> map (Prop k) (rewriteAccReads v)) ps
                App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> rewriteAccReads fn <*> traverse rewriteAccReads args
                UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> rewriteAccReads fn <*> traverse rewriteAccReads args
                PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (rewriteAccReads a)
                PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> rewriteAccReads a <*> rewriteAccReads b
                CtorSaturated q ct tn cn fields -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (rewriteAccReads v)) fields)
                Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> rewriteAccReads c <*> rewriteAccReads b) pairs <*> rewriteAccReads def
                Let lId lLvl lVal lBody ->
                  let lName = case lId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lLvl)
                  in if lName == accParam then Nothing
                     else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteAccReads lVal <*> rewriteAccReads lBody
                _ -> if not (Set.member accParam (freeVariables e)) then Just e else Nothing
              -- Rewrite leaves while allowing `Local accParam` as a no-op leaf and
              -- inlining non-recursive same-module helpers that transform `accParam`.
              rewriteBodyLeaves = rewriteBodyLeavesDepth 0 "0"
              rewriteBodyLeavesDepth depth tag e = case stripCodegenWrappers e of
                NeutralExpr (Fail _) -> Just e
                NeutralExpr (Local _ _) | localVarName e == Just accParam -> Just e
                NeutralExpr (Lit (LitRecord outProps))
                  | Array.length outProps == Array.length fieldEntries
                  , Array.all (\(Prop k _) -> Map.member k fieldMap) outProps ->
                      map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteAccReads v)) outProps)
                NeutralExpr (Update base outProps)
                  | localVarName base == Just accParam
                  , Array.all (\(Prop k _) -> Map.member k fieldMap) outProps ->
                      let updMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) outProps)
                      in map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\f ->
                           case Map.lookup f.key updMap of
                             Just v -> map (Prop f.key) (rewriteAccReads v)
                             Nothing -> Just (Prop f.key (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))))
                         ) fieldEntries)
                NeutralExpr (Branch pairs def) ->
                  let pArr = NonEmptyArray.toArray pairs
                      rwPairs = traverse (\(Tuple i (Pair c b)) -> Pair <$> rewriteAccReads c <*> rewriteBodyLeavesDepth depth (tag <> "b" <> show i) b) (Array.mapWithIndex Tuple pArr)
                  in (\ps' d' -> case NonEmptyArray.fromArray ps' of
                        Just ne -> NeutralExpr (Branch ne d')
                        Nothing -> d')
                      <$> rwPairs
                      <*> rewriteBodyLeavesDepth depth (tag <> "d") def
                NeutralExpr (Let lId lLvl lVal lBody) ->
                  let lName = case lId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lLvl)
                  in if lName == accParam then Nothing
                     else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteAccReads lVal <*> rewriteBodyLeavesDepth depth (tag <> "l") lBody
                _ ->
                  if depth < 2 then
                    inlineRecHelperCall currentMod reuseContext.localFoldStepFns accParam tag e
                      >>= rewriteBodyLeavesDepth (depth + 1) (tag <> "h")
                  else Nothing
            in if uniqueKeys then
                 case rewriteBodyLeaves body of
                   Nothing -> Nothing
                   Just rwBody ->
                     let
                       strMapFields =
                         if hasMapAdt && Map.member "Data_Ord_ordString" aritiesMap then
                           Map.fromFoldable $ Array.mapMaybe (\f ->
                             if codegenExprTypeWithValueEnums valueEnums currentMod false f.ty == mapRustRepr
                                && isMapEmptyExpr currentMod f.expr
                                && isLinearStringMapRecField currentMod reuseContext.localOrdKinds accParam f.key f.varName rwBody
                             then Just (Tuple f.varName { kind: LinearStringMap, varName: "__fl_sm_" <> f.varName })
                             else Nothing
                           ) fieldEntries
                         else Map.empty
                       strMapFieldSet = Map.keys strMapFields
                       batchStrMapFields =
                         if hasMapAdt && Map.member "Data_Ord_ordString" aritiesMap then
                           Map.fromFoldable $ Array.mapMaybe (\f ->
                             if not (Map.member f.varName strMapFields)
                                && codegenExprTypeWithValueEnums valueEnums currentMod false f.ty == mapRustRepr
                                && isBatchStrInsertRecField currentMod reuseContext.localOrdKinds reuseContext.localFoldStepFns accParam f.key f.varName rwBody
                             then Just (Tuple f.varName ("__fl_bsi_" <> f.varName))
                             else Nothing
                           ) fieldEntries
                         else Map.empty
                       scalarStepReuse = stepReuseContext { linearLoopMaps = Map.union strMapFields stepReuseContext.linearLoopMaps }
                       initFrees = map (\f -> freeVariables f.expr) fieldEntries
                       initBinds = String.joinWith "" (Array.mapWithIndex (\i f ->
                         let subF = Array.drop (i + 1) initFrees
                             iAlive = Set.union alive (Set.union (freeVariables fExpr) (Set.union (freeVariables arr) (Array.foldl Set.union Set.empty subF)))
                             iRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound iAlive false f.expr
                             iTy = inferTypeExpr currentMod aritiesMap globalClassFields bound f.expr
                             iCode = boxUnbox renames valueEnums globalClassFields currentMod f.ty iTy iRaw
                             tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                         in case Map.lookup f.varName strMapFields, Map.lookup f.varName batchStrMapFields of
                           Just lm, _ ->
                             "    let mut " <> lm.varName <> ": " <> mapPrefix <> "__PurustLinearStringMap = " <> mapPrefix <> "__PurustLinearStringMap::new();\n"
                           Nothing, Just bsiVec ->
                             "    let mut " <> f.varName <> ": " <> tyStr <> " = " <> iCode <> ";\n" <>
                             "    let mut " <> bsiVec <> ": std::vec::Vec<(crate::UnknownType, crate::UnknownType)> = std::vec::Vec::new();\n"
                           Nothing, Nothing ->
                             "    let mut " <> f.varName <> ": " <> tyStr <> " = " <> iCode <> ";\n"
                       ) fieldEntries)
                       postLoopMat = String.joinWith "" (Array.mapMaybe (\f ->
                         case Map.lookup f.varName strMapFields, Map.lookup f.varName batchStrMapFields of
                           Just lm, _ ->
                             let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                             in Just ("    let mut " <> f.varName <> ": " <> tyStr <> " = " <> lm.varName <> ".into_map();\n")
                           Nothing, Just bsiVec ->
                             Just ("    " <> f.varName <> " = " <> mapPrefix <> "__purust_map_insert_batch_str(" <> f.varName <> ", " <> bsiVec <> ");\n")
                           Nothing, Nothing -> Nothing
                       ) fieldEntries)
                       scalarBound0 = Array.foldl (\b f -> Map.insert f.varName f.ty b) bound fieldEntries
                       scalarLoopBound = if elParam /= "_" then Map.insert elParam elTy scalarBound0 else scalarBound0
                       scalarOuterFree = Set.difference (Set.delete elParam (freeVariables rwBody)) accVarSet
                       scalarLoopAlive = Set.difference (Set.delete elParam (Set.union alive scalarOuterFree)) accVarSet
                       emitLeafUpdate curCtx curBound curAlive leafExpr = case stripCodegenWrappers leafExpr of
                         NeutralExpr (Fail _) -> "unreachable!();"
                         NeutralExpr (Local _ _) | localVarName leafExpr == Just accParam -> ""
                         NeutralExpr (Lit (LitRecord outProps)) ->
                           let propMap = Map.fromFoldable (map (\(Prop k v) -> Tuple k v) outProps)
                               orderedExprs = map (\f -> fromMaybe f.expr (Map.lookup f.key propMap)) fieldEntries
                               eFrees = map freeVariables orderedExprs
                               allLeafFvs = Array.foldl Set.union Set.empty eFrees
                               strMapFvs = Array.foldl (\acc (Tuple idx f) -> if Map.member f.varName strMapFields || Map.member f.varName batchStrMapFields then Set.union acc (fromMaybe Set.empty (Array.index eFrees idx)) else acc) Set.empty (Array.mapWithIndex Tuple fieldEntries)
                               unchangedVars = Set.fromFoldable (Array.mapMaybe (\(Tuple f e) -> if localVarName e == Just f.varName then Just f.varName else Nothing) (Array.zip fieldEntries orderedExprs))
                               perField = Array.mapWithIndex (\i f ->
                                 let exprI = fromMaybe f.expr (Array.index orderedExprs i)
                                     unchanged = localVarName exprI == Just f.varName
                                     subF = Array.drop (i + 1) eFrees
                                     aAlive = Set.unions [ curAlive, strMapFvs, unchangedVars, Array.foldl Set.union Set.empty subF ]
                                 in if unchanged then { prep: "", bsi: "", mapApply: "", assign: "" }
                                    else case Map.lookup f.varName strMapFields, Map.lookup f.varName batchStrMapFields of
                                      Just lm, _ ->
                                        let r = emitLinearStringMapChain emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound (Set.union curAlive allLeafFvs) (Set.delete f.varName strMapFieldSet) f.varName lm.varName ("sr_" <> show i) exprI
                                        in { prep: r.prep, bsi: "", mapApply: r.apply, assign: "" }
                                      Nothing, Just bsiVec ->
                                        { prep: ""
                                        , bsi: emitBatchStrInsertStmt emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound (Set.union curAlive allLeafFvs) f.varName bsiVec ("srbsi_" <> show i) exprI
                                        , mapApply: ""
                                        , assign: ""
                                        }
                                      Nothing, Nothing ->
                                        let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound aAlive false exprI
                                            ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound exprI
                                            code = boxUnbox renames valueEnums globalClassFields currentMod f.ty ty raw
                                            tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                                        in { prep: "let __fl_nx_" <> show i <> ": " <> tyStr <> " = " <> code <> "; "
                                           , bsi: ""
                                           , mapApply: ""
                                           , assign: f.varName <> " = __fl_nx_" <> show i <> "; "
                                           }
                               ) fieldEntries
                           in "{ " <> String.joinWith "" (map _.prep perField) <> String.joinWith "" (map _.bsi perField) <> String.joinWith "" (map _.mapApply perField) <> String.joinWith "" (map _.assign perField) <> "}"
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
                           in case tryEmitScalarRecMapLeaf emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound curAlive accParam fieldEntries (Set.union strMapFieldSet (Map.keys batchStrMapFields)) lName lVal lBody (\nr nb b -> emitLeafUpdate nr nb curAlive b) of
                             Just fusedMap -> fusedMap
                             Nothing -> case tryEmitFusedLetLeaf emitExpr renames valueEnums currentMod allZeroArity curCtx aritiesMap globalClassFields curBound vAlive lName lVal lBody false (\nr nb b -> emitLeafUpdate nr nb curAlive b) of
                               Just fused -> fused
                               Nothing -> case localVarName lVal of
                                 Just srcNm | Set.member srcNm curCtx.borrowedAdtVars ->
                                   let nextBound = Map.insert lName (fromMaybe Any (Map.lookup srcNm curBound)) curBound
                                       shCtx = shadowReuseVars [ lName ] curCtx
                                       nextCtx = shCtx { borrowedAdtVars = Set.insert lName shCtx.borrowedAdtVars }
                                   in "{ let " <> lName <> " = " <> srcNm <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                                 Just srcNm | Set.member srcNm curCtx.borrowedStrVars ->
                                   let nextBound = Map.insert lName String curBound
                                       shCtx = shadowReuseVars [ lName ] curCtx
                                       nextCtx = shCtx { borrowedStrVars = Set.insert lName shCtx.borrowedStrVars }
                                   in "{ let mut " <> lName <> ": &str = " <> srcNm <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                                 Just srcNm | Set.member srcNm curCtx.borrowedRefValVars ->
                                   let nextBound = Map.insert lName (fromMaybe Any (Map.lookup srcNm curBound)) curBound
                                       shCtx = shadowReuseVars [ lName ] curCtx
                                       nextCtx = shCtx { borrowedRefValVars = Set.insert lName shCtx.borrowedRefValVars }
                                   in "{ let " <> lName <> " = " <> srcNm <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                                 _ ->
                                   let vRaw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive false lVal
                                       vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                                       nextBound = Map.insert lName vTy curBound
                                       nextCtx = shadowReuseVars [ lName ] curCtx
                                   in "{ let mut " <> lName <> " = " <> vRaw <> "; " <> emitLeafUpdate nextCtx nextBound curAlive lBody <> " }"
                         _ -> ""
                       updateCode = emitLeafUpdate scalarStepReuse scalarLoopBound scalarLoopAlive rwBody
                       finalRecExpr = NeutralExpr (Typed accTy (NeutralExpr (Lit (LitRecord (map (\f -> Prop f.key (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl))))) fieldEntries)))))
                       finalRecCode = boxToWithAlive accTy scalarBound0 alive finalRecExpr
                       stateVars = map (\f -> case Map.lookup f.varName strMapFields, Map.lookup f.varName batchStrMapFields of
                         Just lm, _ -> lm.varName
                         Nothing, Just bsiVec -> bsiVec
                         Nothing, Nothing -> f.varName
                       ) fieldEntries
                       stateTypes = map (\f -> case Map.lookup f.varName strMapFields, Map.lookup f.varName batchStrMapFields of
                         Just _, _ -> mapPrefix <> "__PurustLinearStringMap"
                         Nothing, Just _ -> "std::vec::Vec<(crate::UnknownType, crate::UnknownType)>"
                         Nothing, Nothing -> codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                       ) fieldEntries
                       stateTyStr = "(" <> String.joinWith ", " stateTypes <> ",)"
                       statePat = "(" <> String.joinWith ", " (map (\v -> "mut " <> v) stateVars) <> ",)"
                       stateTuple = "(" <> String.joinWith ", " stateVars <> ",)"
                       useStepClos = String.length updateCode > 200
                         && not (String.contains (Pattern "return ") updateCode)
                         && not (String.contains (Pattern "break '") updateCode)
                         && not (String.contains (Pattern "continue '") updateCode)
                       elParamMut = if elParam == "_" then "_" else "mut " <> elParam
                       mkBoxedCow bindFromRef =
                         "    let __fl_cow = purust_core::__purust_boxed_slice_cow(&__fl_arr);\n" <>
                         "    for __fl_el in __fl_cow.iter() {\n" <>
                         bindFromRef <>
                         "        " <> updateCode <> "\n    }\n"
                       mkClosStep elDecl iterBody =
                         "    let mut __fl_st: " <> stateTyStr <> " = " <> stateTuple <> ";\n" <>
                         "    let mut __fl_step = |__fl_st_in: " <> stateTyStr <> ", " <> elDecl <> "| -> " <> stateTyStr <> " {\n" <>
                         "        let " <> statePat <> " = __fl_st_in;\n" <>
                         "        " <> updateCode <> "\n        " <> stateTuple <> "\n    };\n" <>
                         iterBody <>
                         "    let " <> statePat <> " = __fl_st;\n"
                       loopBodyCode =
                         if unwrapType elTy == Int then
                           if useStepClos then
                             mkClosStep (elParamMut <> ": i64") $
                               "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                               "        purust_core::IntItemsRef::Ints32(__fl_ints) => { for &__fl_el32 in __fl_ints.iter() { __fl_st = __fl_step(__fl_st, __fl_el32 as i64); } }\n" <>
                               "        purust_core::IntItemsRef::Ints(__fl_ints) => { for &__fl_el in __fl_ints.iter() { __fl_st = __fl_step(__fl_st, __fl_el); } }\n" <>
                               "        _ => { for __fl_el in __fl_arr.array_iter() { __fl_st = __fl_step(__fl_st, __fl_el.into_int()); } }\n    }\n"
                           else
                             "    let " <> statePat <> " = match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                             "        purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <>
                             "            for &__fl_el32 in __fl_ints.iter() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                             intBindEl <>
                             "                " <> updateCode <> "\n            }\n            " <> stateTuple <> "\n        }\n" <>
                             "        purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <>
                             "            for &__fl_el in __fl_ints.iter() {\n" <>
                             intBindEl <>
                             "                " <> updateCode <> "\n            }\n            " <> stateTuple <> "\n        }\n" <>
                             "        _ => {\n" <>
                             "            for __fl_el in __fl_arr.array_iter() {\n" <>
                             boxedBindEl <>
                             "                " <> updateCode <> "\n            }\n            " <> stateTuple <> "\n        },\n    };\n"
                         else if unwrapType elTy == Number then
                           if useStepClos then
                             mkClosStep (elParamMut <> ": f64") $
                               "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                               "        purust_core::IntItemsRef::Numbers(__fl_nums) => { for &__fl_el in __fl_nums.iter() { __fl_st = __fl_step(__fl_st, __fl_el); } }\n" <>
                               "        _ => { for __fl_el in __fl_arr.array_iter() { __fl_st = __fl_step(__fl_st, __fl_el.into_number()); } }\n    }\n"
                           else
                             "    let " <> statePat <> " = match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                             "        purust_core::IntItemsRef::Numbers(__fl_nums) => {\n" <>
                             "            for &__fl_el in __fl_nums.iter() {\n" <>
                             numBindEl <>
                             "                " <> updateCode <> "\n            }\n            " <> stateTuple <> "\n        }\n" <>
                             "        _ => {\n" <>
                             "            for __fl_el in __fl_arr.array_iter() {\n" <>
                             boxedBindEl <>
                             "                " <> updateCode <> "\n            }\n            " <> stateTuple <> "\n        },\n    };\n"
                         else case borrowAdtTy of
                           Just adtTyStr ->
                             mkBoxedCow ("        let " <> elParam <> ": &" <> adtTyStr <> " = (__fl_el).unwrap_class::<" <> adtTyStr <> ">();\n")
                           Nothing -> case borrowScalarSliceMethod of
                             Just unwrapM ->
                               mkBoxedCow ("        let mut " <> elParam <> " = (__fl_el)." <> unwrapM <> "();\n")
                             Nothing -> if borrowStrEl then
                               mkBoxedCow ("        let mut " <> elParam <> ": &str = (__fl_el).unwrap_string_ref();\n")
                             else if borrowRecordEl then
                               mkBoxedCow sliceBindEl
                             else
                               "    for __fl_el in __fl_arr.array_iter() {\n" <>
                               boxedBindEl <>
                               "        " <> updateCode <> "\n    }\n"
                     in Just ("{\n" <> initBinds <> "    let __fl_arr = " <> arrCode <> ";\n" <> loopBodyCode <> postLoopMat <> "    " <> finalRecCode <> "\n}")
               else Nothing
      _ -> Nothing

tryEmitFoldStrStream :: FoldCtx -> Maybe String
tryEmitFoldStrStream fc =
  let
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, isRight, fExpr, arr, boxToWithAlive, accTy, elTy, accTyStr, initCode, body, accParam, elParam, stepReuseContext, loopBound, loopAlive, bindAcc, mkStepBody } = fc
  in
    if isRight then Nothing
    else
      let emitFoldStrRef tag argAlive e = case stripCodegenWrappers e of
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
                  _ -> { bind: "    let " <> tag <> " = " <> boxToWithAlive String bound argAlive e <> ";\n", ref: tag <> ".as_str()", ascii: tag <> ".is_ascii_fast()" }
              _ ->
                let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound e
                in if unwrapType ty == String then
                     { bind: "    let " <> tag <> " = " <> boxToWithAlive String bound argAlive e <> ";\n", ref: tag <> ".as_str()", ascii: tag <> ".is_ascii_fast()" }
                   else
                     { bind: "    let " <> tag <> " = " <> boxToWithAlive Any bound argAlive e <> ";\n", ref: tag <> ".unwrap_string_ref()", ascii: tag <> ".str_is_ascii_fast()" }
          cpArg = case stripCodegenWrappers arr of
            NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
              Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just s
              Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just s
              _, _ -> Nothing
            NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
              Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just s
              Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just s
              _, _ -> Nothing
            _ -> Nothing
          chArg = case stripCodegenWrappers arr of
            NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
              Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just s
              _, _ -> Nothing
            NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
              Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just s
              _, _ -> Nothing
            _ -> Nothing
      in case cpArg of
        Just sExpr | unwrapType elTy == Int || unwrapType elTy == Any ->
          let sInfo = emitFoldStrRef "__cp_s_owned" (Set.union alive (freeVariables fExpr)) sExpr
              sBind = sInfo.bind
              sRef = sInfo.ref
              asciiCond = sInfo.ascii
              bindAscii = if elParam /= "_" then "            let mut " <> elParam <> " = " <> (if unwrapType elTy == Int then "__cp_b as i64" else "crate::mk_int(__cp_b as i64)") <> ";\n" else ""
              bindUni = if elParam /= "_" then "            let mut " <> elParam <> " = " <> (if unwrapType elTy == Int then "__cp_v" else "crate::mk_int(__cp_v)") <> ";\n" else ""
              i32CpVars =
                if unwrapType accTy == Int && unwrapType elTy == Int && accParam /= "_" && not (bodyTooLargeOrNestedForInt32 body) && bodyUsesInt32Ops currentMod body then
                  let shadowed = boundNames body
                      unsafe = unsafeInt32Vars currentMod "" body
                  in if not (Set.member accParam shadowed) && not (Set.member accParam unsafe) then
                       let s0 = Set.singleton accParam
                       in if isNativeInt32Expr s0 body then s0 else Set.empty
                     else Set.empty
                else Set.empty
              asciiLoop64 =
                "        for &__cp_b in __cp_s.as_bytes() {\n" <>
                bindAcc <> bindAscii <>
                "            __fl_acc = " <> (mkStepBody unit) <> ";\n" <>
                "        }\n"
              uniLoop64 =
                "        let __cp_bytes = __cp_s.as_bytes();\n" <>
                "        let mut __cp_pos = 0usize;\n" <>
                "        while let std::option::Option::Some(__cp_v) = purust_core::purust_decode_code_point_bytes(__cp_bytes, &mut __cp_pos) {\n" <>
                bindAcc <> bindUni <>
                "            __fl_acc = " <> (mkStepBody unit) <> ";\n" <>
                "        }\n"
              Tuple asciiLoop uniLoop =
                if Set.isEmpty i32CpVars then Tuple asciiLoop64 uniLoop64
                else
                  let i32LoopCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32CpVars }
                      stepBodyI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity stepReuseContext i32LoopCtx aritiesMap globalClassFields loopBound loopAlive body
                      bindAccI32 = "            let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
                      aLoop =
                        "        if ((__fl_acc as i32) as i64) == __fl_acc {\n" <>
                        "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                        "            for &__cp_b in __cp_s.as_bytes() {\n" <>
                        bindAccI32 <> bindAscii <>
                        "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                        "            }\n" <>
                        "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                        "        } else {\n" <> asciiLoop64 <> "        }\n"
                      uLoop =
                        "        if ((__fl_acc as i32) as i64) == __fl_acc {\n" <>
                        "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                        "            let __cp_bytes = __cp_s.as_bytes();\n" <>
                        "            let mut __cp_pos = 0usize;\n" <>
                        "            while let std::option::Option::Some(__cp_v) = purust_core::purust_decode_code_point_bytes(__cp_bytes, &mut __cp_pos) {\n" <>
                        bindAccI32 <> bindUni <>
                        "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                        "            }\n" <>
                        "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                        "        } else {\n" <> uniLoop64 <> "        }\n"
                  in Tuple aLoop uLoop
          in Just
            ( "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
              sBind <> "    let __cp_s: &str = " <> sRef <> ";\n" <>
              "    if " <> asciiCond <> " {\n" <>
              asciiLoop <>
              "    } else {\n" <>
              uniLoop <>
              "    }\n    __fl_acc\n}"
            )
        _ -> case chArg of
          Just sExpr | unwrapType elTy == Char || unwrapType elTy == Any ->
            let sInfo = emitFoldStrRef "__ch_s_owned" (Set.union alive (freeVariables fExpr)) sExpr
                sBind = sInfo.bind
                sRef = sInfo.ref
                bindCh = if elParam /= "_" then "        let mut " <> elParam <> " = " <> (if unwrapType elTy == Char then "__ch_el" else "purust_core::Value::Char(__ch_el)") <> ";\n" else ""
            in Just
              ( "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                sBind <> "    let __ch_s: &str = " <> sRef <> ";\n" <>
                "    for __ch_el in __ch_s.chars() {\n" <>
                bindAcc <> bindCh <>
                "        __fl_acc = " <> (mkStepBody unit) <> ";\n" <>
                "    }\n    __fl_acc\n}"
              )
          _ -> Nothing

tryEmitFoldStrConcat :: FoldCtx -> Maybe String
tryEmitFoldStrConcat fc =
  let
    { currentMod, isRight, accTy, initCode, arrCode, body, accParam, elParam } = fc
  in
    if isRight || unwrapType accTy /= String || accParam == "_" then Nothing
    else
      let matchAppend e = case stripCodegenWrappers e of
            NeutralExpr (PrimOp (Op2 OpStringAppend a b))
              | localVarName a == Just accParam && not (Set.member accParam (freeVariables b)) -> Just b
            NeutralExpr (App fn args)
              | directCallName currentMod fn == Just "Data_Semigroup_concatString"
              , [ a, b ] <- NonEmptyArray.toArray args
              , localVarName a == Just accParam && not (Set.member accParam (freeVariables b)) -> Just b
            NeutralExpr (UncurriedApp fn args)
              | directCallName currentMod fn == Just "Data_Semigroup_concatString"
              , [ a, b ] <- args
              , localVarName a == Just accParam && not (Set.member accParam (freeVariables b)) -> Just b
            _ -> Nothing
      in case matchAppend body of
        Just rhs | elParam /= "_" && localVarName rhs == Just elParam ->
          Just $
            "{\n    let mut __fl_acc: String = (" <> initCode <> ").into_std_string();\n" <>
            "    let __fl_arr = " <> arrCode <> ";\n" <>
            "    if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
            "        purust_core::purust_concat_string_slice(&mut __fl_acc, __fl_slice);\n" <>
            "    } else {\n" <>
            "        for __fl_el in __fl_arr.array_iter() { __fl_acc.push_str(__fl_el.unwrap_string_ref()); }\n" <>
            "    }\n" <>
            "    purust_core::PursString::from_std_string(__fl_acc)\n}"
        _ -> Nothing

tryEmitFoldMapToArray :: FoldCtx -> Maybe String
tryEmitFoldMapToArray fc =
  let
    { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, isRight, fExpr, arr, boxToWithAlive, accTy, elTy, accTyStr, initCode, body, accParam, elParam, borrowAdtTy, cleanedReuse, stepReuseContext, loopBound, loopAlive, mapPrefix, tupleRust, hasMapAdt } = fc
  in
    if isRight || not hasMapAdt then Nothing
    else
      let matchedMap = case stripCodegenWrappers arr of
            NeutralExpr (App aFn aArgs) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true aFn (NonEmptyArray.toArray aArgs) of
              Just (MapToArray { map: mp }) -> Just mp
              _ -> Nothing
            NeutralExpr (UncurriedApp aFn aArgs) -> case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true aFn aArgs of
              Just (MapToArray { map: mp }) -> Just mp
              _ -> Nothing
            _ -> Nothing
          onlyTupleFieldProj targetVar = go
            where
            go e = case stripCodegenWrappers e of
              NeutralExpr (Accessor b (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ idx))
                | localVarName b == Just targetVar
                , m <- case mbM of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                , m == "Data_Tuple" && sanitizeIdent cn == "Tuple" && (idx == 0 || idx == 1) -> true
              NeutralExpr (Local mbId lvl) ->
                let nm = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in nm /= targetVar
              _ -> Array.all go (exprChildren e)
          mapTy' = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
          tupleTy' = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
          mapRepr' = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy'
      in case matchedMap of
        Nothing -> Nothing
        Just mpExpr ->
          let srcAlive = Set.union alive (freeVariables fExpr)
              mapPrefix' = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
              Tuple mBind mRef = case stripCodegenWrappers mpExpr of
                NeutralExpr (Local (Just (Ident n)) _) ->
                  let nSan = sanitizeIdent n
                      lTy = fromMaybe Any (Map.lookup nSan bound)
                      lRepr = codegenExprTypeWithValueEnums valueEnums currentMod false lTy
                  in if lRepr == mapRepr' then
                       Tuple "" (nSan <> ".as_ref()")
                     else if lRepr == "crate::UnknownType" then
                       Tuple "" (nSan <> ".unwrap_class::<" <> mapPrefix' <> "Map>()")
                     else
                       Tuple ("    let __mta_m = " <> boxToWithAlive mapTy' bound srcAlive mpExpr <> ";\n") "__mta_m.as_ref()"
                NeutralExpr (Accessor recBase (GetProp k))
                  | Just bNm <- localVarName recBase
                  , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                  , Set.member k dr.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                  , lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k == Just FieldPerceus ->
                      Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix' <> "Map>().unwrap()")
                NeutralExpr (Accessor recBase (GetProp k))
                  | Just bNm <- localVarName recBase
                  , Just dr <- Map.lookup bNm reuseContext.directRecPtrVars
                  , Set.member k dr.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k)
                  , isNothing (lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                      Tuple "" (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> mapPrefix' <> "Map>()")
                NeutralExpr (Accessor recBase (GetProp k))
                  | Just bNm <- localVarName recBase
                  , not (Map.member bNm reuseContext.unboxedVars)
                  , not (Map.member bNm reuseContext.unboxedRecStateVars)
                  , not (Map.member bNm reuseContext.directRecPtrVars)
                  , not (Map.member bNm reuseContext.scalarizedRecExitVars)
                  , Just bTy <- Map.lookup bNm bound
                  , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == "crate::UnknownType"
                  , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes bTy
                  , Set.member k rec.fieldSet
                  , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
                      let refE = if Set.member bNm reuseContext.borrowedRefValVars then bNm else "&(" <> bNm <> ")"
                      in case lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k of
                        Just FieldPerceus ->
                          Tuple ("    let __mta_m_fb_cow: std::borrow::Cow<'_, crate::UnknownType>; let __mta_m_ref: &" <> mapPrefix' <> "Map = if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(" <> refE <> ") { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_ref::<" <> mapPrefix' <> "Map>().unwrap() } else { __mta_m_fb_cow = (" <> refE <> ").__purust_dyn_borrow_slow(" <> show k <> "); __mta_m_fb_cow.unwrap_class::<" <> mapPrefix' <> "Map>() };\n") "__mta_m_ref"
                        Nothing ->
                          Tuple ("    let __mta_m_cow: std::borrow::Cow<'_, crate::UnknownType> = if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(" <> refE <> ") { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()) } else { (" <> refE <> ").__purust_dyn_borrow_slow(" <> show k <> ") };\n") ("__mta_m_cow.unwrap_class::<" <> mapPrefix' <> "Map>()")
                        _ ->
                          Tuple ("    let __mta_m = " <> boxToWithAlive mapTy' bound srcAlive mpExpr <> ";\n") "__mta_m.as_ref()"
                _ -> Tuple ("    let __mta_m = " <> boxToWithAlive mapTy' bound srcAlive mpExpr <> ";\n") "__mta_m.as_ref()"
              accPat = if accParam == "_" then "__mta_acc" else "mut " <> accParam
              useVirtualTuple = elParam /= "_" && onlyTupleFieldProj elParam body
              mtaKeyIsStr =
                let isStrPair name t = case unwrapType t of
                      ADT nm fqn [ kTy, _ ] | nm == name || Array.last fqn == Just name -> unwrapType kTy == String
                      CoreFn.TypeApp f [ kTy, _ ] -> case unwrapType f of
                        ADT nm fqn _ | nm == name || Array.last fqn == Just name -> unwrapType kTy == String
                        _ -> false
                      CoreFn.TypeApp f _ -> case unwrapType f of
                        CoreFn.TypeApp g [ kTy ] -> case unwrapType g of
                          ADT nm fqn _ | nm == name || Array.last fqn == Just name -> unwrapType kTy == String
                          _ -> false
                        _ -> false
                      _ -> false
                in useVirtualTuple && (isStrPair "Tuple" elTy || isStrPair "Map" (inferTypeExpr currentMod aritiesMap globalClassFields bound mpExpr))
              mtaReuse =
                if useVirtualTuple then
                  cleanedReuse { borrowedTupleVars = Map.insert elParam { kVar: "__mta_k", vVar: "__mta_v", kIsStr: mtaKeyIsStr } cleanedReuse.borrowedTupleVars }
                else stepReuseContext
              mtaStepRaw = emitExpr renames valueEnums currentMod allZeroArity mtaReuse Nothing aritiesMap globalClassFields loopBound loopAlive false body
              mtaStepTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
              mtaStepCode = boxUnbox renames valueEnums globalClassFields currentMod accTy mtaStepTy mtaStepRaw
              elBind =
                if elParam == "_" || useVirtualTuple then ""
                else if borrowAdtTy == Just tupleRust then
                  "let __mta_tup = " <> tupleRust <> "::Tuple(__mta_k.clone(), __mta_v.clone()); let " <> elParam <> ": &" <> tupleRust <> " = &__mta_tup; "
                else
                  "let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy tupleTy' ("std::rc::Rc::new(" <> tupleRust <> "::Tuple(__mta_k.clone(), __mta_v.clone()))") <> "; "
              mtaFoldCall =
                if elParam == "_" || (useVirtualTuple && not (String.contains (Pattern "__mta_k") mtaStepCode)) then
                  mapPrefix <> "__purust_map_fold_values(" <> mRef <> ", __mta_init, |" <> accPat <> ": " <> accTyStr <> ", __mta_v: &crate::UnknownType| -> " <> accTyStr <> " { " <> mtaStepCode <> " })"
                else if mtaKeyIsStr then
                  mapPrefix <> "__purust_map_fold_entries_str(" <> mRef <> ", __mta_init, |" <> accPat <> ": " <> accTyStr <> ", __mta_k: &str, __mta_v: &crate::UnknownType| -> " <> accTyStr <> " { " <> mtaStepCode <> " })"
                else
                  mapPrefix <> "__purust_map_fold_entries(" <> mRef <> ", __mta_init, |" <> accPat <> ": " <> accTyStr <> ", __mta_k: &crate::UnknownType, __mta_v: &crate::UnknownType| -> " <> accTyStr <> " { " <> elBind <> mtaStepCode <> " })"
              fusedLsmFold =
                if elParam == "_" || (useVirtualTuple && not (String.contains (Pattern "__mta_k") mtaStepCode)) then
                  map (\b ->
                    let fusedStepCode = case b.mbScalarRec of
                          Just sr ->
                            let drReuse = mtaReuse { directRecPtrVars = Map.insert "__mta_v" { structName: sr.structName, fieldSet: sr.fieldSet, ptrVar: "__mta_v", isMut: false, stSlot: Nothing } mtaReuse.directRecPtrVars }
                                raw = emitExpr renames valueEnums currentMod allZeroArity drReuse Nothing aritiesMap globalClassFields loopBound loopAlive false body
                                ty = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
                            in boxUnbox renames valueEnums globalClassFields currentMod accTy ty raw
                          Nothing -> mtaStepCode
                        valRefTy = case b.mbScalarRec of
                          Just sr -> "&" <> sr.structName
                          Nothing -> "&crate::UnknownType"
                    in "{\n    let __mta_init: " <> accTyStr <> " = " <> initCode <> ";\n" <> b.initCode <> b.loopCode <> "    " <> b.lsmVar <> ".fold_values_sorted(__mta_init, |" <> accPat <> ": " <> accTyStr <> ", __mta_v: " <> valRefTy <> "| -> " <> accTyStr <> " { " <> fusedStepCode <> " })\n}"
                  ) (tryEmitLinearStrMapFoldBuild emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound srcAlive mpExpr)
                else Nothing
          in Just (fromMaybe ("{\n    let __mta_init: " <> accTyStr <> " = " <> initCode <> ";\n" <> mBind <> "    " <> mtaFoldCall <> "\n}") fusedLsmFold)
