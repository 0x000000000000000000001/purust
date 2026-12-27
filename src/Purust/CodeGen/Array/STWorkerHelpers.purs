-- | STArray worker lock wrappers, record-prop poke hoisting, call matching, and borrowed-ADT inference.
module Purust.CodeGen.Array.STWorkerHelpers
  ( wrapSTWorkerLockBlock
  , wrapSTWorkerLockBlockWithByte
  , hoistUntouchedPropsForBoxedPoke
  , matchActiveSTWorkerCall
  , inferEffectScalarLeafTyWith
  , inferSTWorkerBorrowedAdtParam
  , inferSTWorkerBorrowedRefParams
  , onlyBorrowedRefValUses
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (TypedRecordLayouts, fieldKindBoxExpr, fieldKindMatchesType, fieldKindReadExpr, lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (FusedOptCall(..), ReuseContext, STArrElemKind(..), STWorkerParam, STWorkerRetKind(..), STWorkerSpec)
import Purust.CodeGen.TypeRepr (boundNames, boxSTWorkerRet, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, fieldBase, freeVariables, isEffectNode, isUnboxedRecordScalarTy, localVarName, recordFieldIdent, sanitizeIdent, stArrElemType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (alwaysDiverges, effectResultType, extractPartialPeekCall, extractPeekImplCall, inferTypeExpr, matchScalarRefRead, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch, extractFusedPeekLet, extractSelfCallArgsEff, matchFusedOptCall, matchInlineEffectLetRec)
import Purust.CodeGen.Effect.RefBorrowEmit (refElemType)

wrapSTWorkerLockBlock
  :: TypedRecordLayouts
  -> Map.Map String String
  -> ValueEnums
  -> Map.Map String (Array (Tuple String ExprType))
  -> String
  -> String
  -> STWorkerRetKind
  -> Array String
  -> Array String
  -> Array STWorkerParam
  -> String
  -> String
wrapSTWorkerLockBlock typedLayouts renames valueEnums globalClassFields currentMod workerName retKind capNames paramNames stParams fallbackBody =
  wrapSTWorkerLockBlockWithByte typedLayouts renames valueEnums globalClassFields currentMod workerName false retKind capNames paramNames stParams fallbackBody

wrapSTWorkerLockBlockWithByte
  :: TypedRecordLayouts
  -> Map.Map String String
  -> ValueEnums
  -> Map.Map String (Array (Tuple String ExprType))
  -> String
  -> String
  -> Boolean
  -> STWorkerRetKind
  -> Array String
  -> Array String
  -> Array STWorkerParam
  -> String
  -> String
wrapSTWorkerLockBlockWithByte typedLayouts renames valueEnums globalClassFields currentMod workerName hasByteWorker retKind capNames paramNames stParams fallbackBody =
  if Array.any (\sp -> case sp.elemKind of
    STArrAdt _ _ _ -> true
    _ -> false) stParams then
    fallbackBody
  else
  let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
      stMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) stParams)
      arrSpecs = Array.mapMaybe (\sp ->
        map (\pNm -> { varName: pNm, elemKind: sp.elemKind, readOnly: sp.readOnly }) (Array.index paramNames sp.paramIdx)
      ) stParams
      n = Array.length arrSpecs
      baseBlkLabel = "'__purust_st_wblk_" <> (fromMaybe "0" (map _.varName (Array.head arrSpecs)))
      pickUniqueLbl lbl = if String.contains (Pattern lbl) fallbackBody then pickUniqueLbl (lbl <> "_n") else lbl
      blkLabel = pickUniqueLbl baseBlkLabel
      cellDecls = String.joinWith "" (Array.mapWithIndex (\i a ->
        "    let __st_c_" <> show i <> " = " <> arrStPrefix <> "purust_st_array(&" <> a.varName <> ");\n"
      ) arrSpecs)
      disjointChecks =
        if n <= 1 then []
        else Array.concatMap (\i ->
          map (\j -> "!std::ptr::eq(__st_c_" <> show i <> ", __st_c_" <> show j <> ")") (Array.range (i + 1) (n - 1))
        ) (Array.range 0 (n - 2))
      guardDecls = String.joinWith "" (Array.mapWithIndex (\i a ->
        let mutKw = if a.readOnly && (hasByteWorker || a.elemKind /= STArrInt) then "" else "mut "
        in "        let " <> mutKw <> "__st_g_" <> show i <> " = __st_c_" <> show i <> ".lock();\n"
      ) arrSpecs)
      mkOptExprs byteMode = Array.mapWithIndex (\i a ->
        let g = "(*__st_g_" <> show i <> ")"
        in case a.readOnly, a.elemKind of
          true, STArrInt -> if byteMode then g <> ".as_slice_bytes()" else if hasByteWorker then g <> ".as_slice_int32s()" else g <> ".ensure_slice_int32s()"
          true, STArrNumber -> g <> ".as_slice_numbers()"
          true, STArrBool -> g <> ".as_slice_bools()"
          true, _ -> g <> ".as_slice_boxed()"
          false, STArrInt -> if byteMode then g <> ".try_mut_bytes()" else if hasByteWorker then g <> ".try_mut_int32s_or_empty()" else g <> ".ensure_mut_int32s()"
          false, STArrNumber -> g <> ".ensure_mut_numbers()"
          false, STArrBool -> g <> ".ensure_mut_bools()"
          false, _ -> g <> ".ensure_mut_boxed()"
      ) arrSpecs
      patBinds = map (\a -> "std::option::Option::Some(__purust_starr_vec_" <> a.varName <> ")") arrSpecs
      patStr = if n == 1 then fromMaybe "_" (Array.head patBinds) else "(" <> String.joinWith ", " patBinds <> ")"
      mkValStr byteMode =
        let optExprs = mkOptExprs byteMode
        in if n == 1 then fromMaybe "std::option::Option::None" (Array.head optExprs) else "(" <> String.joinWith ", " optExprs <> ")"
      callArgs = capNames <> Array.mapWithIndex (\i pNm ->
        if Map.member i stMap then "__purust_starr_vec_" <> pNm else pNm
      ) paramNames
      mkCall wNm = boxSTWorkerRet typedLayouts renames valueEnums globalClassFields currentMod retKind (wNm <> "(" <> String.joinWith ", " callArgs <> ")")
      byteBranch =
        if not hasByteWorker then ""
        else "        if let " <> patStr <> " = " <> mkValStr true <> " {\n            break " <> blkLabel <> " " <> mkCall (workerName <> "b") <> ";\n        }\n"
      lockedInner =
        guardDecls <>
        byteBranch <>
        "        if let " <> patStr <> " = " <> mkValStr false <> " {\n" <>
        "            break " <> blkLabel <> " " <> mkCall workerName <> ";\n" <>
        "        }\n"
      disjointWrapped =
        if Array.null disjointChecks then
          "    {\n" <> lockedInner <> "    }\n"
        else
          "    if " <> String.joinWith " && " disjointChecks <> " {\n" <> lockedInner <> "    }\n"
  in blkLabel <> ": {\n" <> cellDecls <> disjointWrapped <> "    " <> fallbackBody <> "\n}"

hoistUntouchedPropsForBoxedPoke
  :: TypedRecordLayouts
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> Map.Map String { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> { decls :: String, body :: NeutralExpr, bound :: Map.Map String ExprType }
hoistUntouchedPropsForBoxedPoke typedLayouts renames valueEnums currentMod knownRecordShapes stArrVars bound alive bindName realVal body =
  let noChange = { decls: "", body, bound }
      extractPoke e = case stripCodegenWrappers e of
        NeutralExpr (EffectDefer inner) -> extractPoke inner
        NeutralExpr (EffectBind _ _ inner (NeutralExpr (EffectPure _))) -> extractPoke inner
        NeutralExpr (EffectBind _ _ inner (NeutralExpr (Typed _ (NeutralExpr (EffectPure _))))) -> extractPoke inner
        NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
          Just "Data_Array_ST_poke", [ idxE, valE, arrE ] -> Just { idxE, valE, arrE }
          _, _ -> Nothing
        NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
          Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ] -> Just { idxE, valE, arrE }
          _, _ -> Nothing
        _ -> Nothing
      identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      rewriteOnlyUntouched baseNm updatedKeys root = go root
        where
        varFor k = "__purust_up_" <> baseNm <> "_" <> fieldBase renames k
        combineList :: forall a b. (a -> Maybe { props :: Set.Set String, expr :: b }) -> Array a -> Maybe { props :: Set.Set String, exprs :: Array b }
        combineList f xs = Array.foldl (\mbAcc x -> do
            acc <- mbAcc
            r <- f x
            pure { props: Set.union acc.props r.props, exprs: Array.snoc acc.exprs r.expr }
          ) (Just { props: Set.empty, exprs: [] }) xs
        go e@(NeutralExpr syn) = case syn of
          Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (go inner)
          Syn.TypeApp inner tys -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr tys) }) (go inner)
          Accessor base (GetProp k)
            | localVarName base == Just baseNm ->
                if Set.member k updatedKeys then Nothing
                else Just { props: Set.singleton k, expr: NeutralExpr (Local (Just (Ident (varFor k))) (Level (-1))) }
          Local mbId lvl ->
            if identOf mbId lvl == baseNm then Nothing
            else Just { props: Set.empty, expr: e }
          Var _ -> Just { props: Set.empty, expr: e }
          CtorDef _ _ _ _ -> Just { props: Set.empty, expr: e }
          PrimUndefined -> Just { props: Set.empty, expr: e }
          Fail _ -> Just { props: Set.empty, expr: e }
          Lit (LitArray xs) -> map (\r -> { props: r.props, expr: NeutralExpr (Lit (LitArray r.exprs)) }) (combineList go xs)
          Lit (LitRecord ps) -> map (\r -> { props: r.props, expr: NeutralExpr (Lit (LitRecord r.exprs)) }) (combineList (\(Prop pk pv) -> map (\rv -> { props: rv.props, expr: Prop pk rv.expr }) (go pv)) ps)
          Lit _ -> Just { props: Set.empty, expr: e }
          App fn args -> do
            rf <- go fn
            ra <- combineList go (NonEmptyArray.toArray args)
            ne <- NonEmptyArray.fromArray ra.exprs
            pure { props: Set.union rf.props ra.props, expr: NeutralExpr (App rf.expr ne) }
          UncurriedApp fn args -> do
            rf <- go fn
            ra <- combineList go args
            pure { props: Set.union rf.props ra.props, expr: NeutralExpr (UncurriedApp rf.expr ra.exprs) }
          UncurriedEffectApp fn args -> do
            rf <- go fn
            ra <- combineList go args
            pure { props: Set.union rf.props ra.props, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.exprs) }
          Accessor base acc -> map (\r -> r { expr = NeutralExpr (Accessor r.expr acc) }) (go base)
          Update base ps -> do
            rb <- go base
            rp <- combineList (\(Prop pk pv) -> map (\rv -> { props: rv.props, expr: Prop pk rv.expr }) (go pv)) ps
            pure { props: Set.union rb.props rp.props, expr: NeutralExpr (Update rb.expr rp.exprs) }
          CtorSaturated q ct tn cn fs ->
            map (\r -> { props: r.props, expr: NeutralExpr (CtorSaturated q ct tn cn r.exprs) })
              (combineList (\(Tuple fk fv) -> map (\rv -> { props: rv.props, expr: Tuple fk rv.expr }) (go fv)) fs)
          PrimOp (Op1 op1 a) -> map (\r -> r { expr = NeutralExpr (PrimOp (Op1 op1 r.expr)) }) (go a)
          PrimOp (Op2 op2 a b) -> do
            ra <- go a
            rb <- go b
            pure { props: Set.union ra.props rb.props, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
          Branch bs def -> do
            rbs <- combineList (\(Pair c b) -> do
              rc <- go c
              rb <- go b
              pure { props: Set.union rc.props rb.props, expr: Pair rc.expr rb.expr }
            ) (NonEmptyArray.toArray bs)
            rd <- go def
            ne <- NonEmptyArray.fromArray rbs.exprs
            pure { props: Set.union rbs.props rd.props, expr: NeutralExpr (Branch ne rd.expr) }
          Let mbId lvl v b -> do
            rv <- go v
            if identOf mbId lvl == baseNm then pure { props: rv.props, expr: NeutralExpr (Let mbId lvl rv.expr b) }
            else do
              rb <- go b
              pure { props: Set.union rv.props rb.props, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
          EffectBind mbId lvl v b -> do
            rv <- go v
            if identOf mbId lvl == baseNm then pure { props: rv.props, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
            else do
              rb <- go b
              pure { props: Set.union rv.props rb.props, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
          EffectPure inner -> map (\r -> r { expr = NeutralExpr (EffectPure r.expr) }) (go inner)
          EffectDefer inner -> map (\r -> r { expr = NeutralExpr (EffectDefer r.expr) }) (go inner)
          _ -> if Set.member baseNm (freeVariables e) then Nothing else Just { props: Set.empty, expr: e }
  in case extractPoke realVal of
    Just pk
      | Just arrNm <- localVarName pk.arrE
      , Just stInfo <- Map.lookup arrNm stArrVars
      , stInfo.elemKind == STArrBoxed && not stInfo.readOnly
      , NeutralExpr (Update baseE props) <- stripCodegenWrappers pk.valE
      , Just baseNm <- localVarName baseE
      , baseNm /= arrNm && baseNm /= bindName
      , not (Set.member baseNm alive)
      , Set.member baseNm (freeVariables body)
      , not (Set.member baseNm (freeVariables pk.idxE))
      , not (Set.member arrNm (freeVariables pk.valE))
      , Just baseTy <- Map.lookup baseNm bound
      , codegenExprTypeWithValueEnums valueEnums currentMod false baseTy == "crate::UnknownType" ->
          let updatedKeys = Set.fromFoldable (map (\(Prop k _) -> k) props)
          in case rewriteOnlyUntouched baseNm updatedKeys body of
            Just rw | not (Set.isEmpty rw.props) ->
              let propList = Array.fromFoldable rw.props
                  varNames = map (\k -> "__purust_up_" <> baseNm <> "_" <> fieldBase renames k) propList
                  bodyBoundSet = boundNames body
                  bodyFreeSet = freeVariables body
                  hygienic = Array.all (\vn -> not (Map.member vn bound) && not (Set.member vn alive) && not (Set.member vn bodyFreeSet) && not (Set.member vn bodyBoundSet)) varNames
              in if hygienic then
                   let mbBaseRec = closedRecordStruct typedLayouts renames knownRecordShapes baseTy
                       rowFields = case unwrapType baseTy of
                         Record (Row fs _) -> fs
                         _ -> []
                       propMeta = map (\k ->
                         let fk = fieldBase renames k
                             vn = "__purust_up_" <> baseNm <> "_" <> fk
                             fieldTy = case Array.find (\(Tuple rk _) -> rk == k) rowFields of
                               Just (Tuple _ ft) | isUnboxedRecordScalarTy ft -> unwrapType ft
                               _ -> Any
                             mbUnwrapMethod = case fieldTy of
                               Int -> Just ".unwrap_int()"
                               Number -> Just ".unwrap_number()"
                               Boolean -> Just ".unwrap_bool()"
                               Char -> Just ".unwrap_char()"
                               _ -> Nothing
                             readExpr = case mbUnwrapMethod, mbBaseRec of
                               Just um, Just rec | Set.member k rec.fieldSet ->
                                 let directVal = case lookupRecordFieldKind typedLayouts rec.structName k of
                                       Just fldKind ->
                                         if fieldKindMatchesType fldKind fieldTy then fieldKindReadExpr currentMod fldKind ("__rr." <> recordFieldIdent renames k)
                                         else fieldKindBoxExpr fldKind ("__rr." <> recordFieldIdent renames k) <> um
                                       Nothing -> "__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap()" <> um
                                 in "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&(" <> baseNm <> ")) { " <> directVal <> " } else { ((&(" <> baseNm <> ")).__purust_borrow_" <> fk <> "_slow())" <> um <> " }"
                               Just um, _ -> "(&(" <> baseNm <> ")).__purust_borrow_" <> fk <> "()" <> um
                               Nothing, Just rec | Set.member k rec.fieldSet ->
                                 let directVal = case lookupRecordFieldKind typedLayouts rec.structName k of
                                       Just fldKind -> fieldKindBoxExpr fldKind ("__rr." <> recordFieldIdent renames k)
                                       Nothing -> "__rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().clone()"
                                 in "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&(" <> baseNm <> ")) { " <> directVal <> " } else { (&(" <> baseNm <> ")).__purust_dyn_get_slow(" <> show k <> ") }"
                               Nothing, _ -> "(" <> baseNm <> ").get_" <> fk <> "()"
                         in { vn, fieldTy, decl: "    let mut " <> vn <> " = " <> readExpr <> ";\n" }
                       ) propList
                       decls = String.joinWith "" (map _.decl propMeta)
                       newBound = Array.foldl (\b m -> Map.insert m.vn m.fieldTy b) bound propMeta
                   in { decls, body: rw.expr, bound: newBound }
                 else noChange
            _ -> noChange
    _ -> noChange

matchActiveSTWorkerCall :: String -> ReuseContext -> NeutralExpr -> Maybe STWorkerRetKind
matchActiveSTWorkerCall currentMod reuseContext expr =
  if Map.isEmpty reuseContext.intSTArrVars then Nothing
  else
    let checkCall fn argsArr = do
          calleeNm <- case localVarName fn of
            Just lNm -> case Map.lookup lNm reuseContext.localDirectFns of
              Just lInfo | lInfo.isEffect -> Just lNm
              _ -> Nothing
            Nothing -> directCallName currentMod fn
          stSpec <- Map.lookup calleeNm reuseContext.stWorkerSpecs
          guard (stSpec.retKind /= STRetBoxed && Array.length argsArr == stSpec.arity)
          resolved <- traverse (\sp -> do
            arg <- Array.index argsArr sp.paramIdx
            aNm <- localVarName arg
            stInfo <- Map.lookup aNm reuseContext.intSTArrVars
            guard (stInfo.elemKind == sp.elemKind && (not stInfo.readOnly || sp.readOnly))
            pure { nm: aNm, ro: sp.readOnly }
          ) stSpec.stParams
          let noAliasConflict = Array.all (\i -> case Array.index resolved i of
                Nothing -> true
                Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) resolved)
              ) (Array.range 0 (Array.length resolved - 1))
          guard noAliasConflict
          pure stSpec.retKind
    in case stripCodegenWrappers expr of
      NeutralExpr (EffectDefer inner) -> matchActiveSTWorkerCall currentMod reuseContext inner
      NeutralExpr (App fn args) -> checkCall fn (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) -> checkCall fn args
      _ -> Nothing

inferEffectScalarLeafTyWith
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Maybe ExprType
inferEffectScalarLeafTyWith valueEnums currentMod reuseContext aritiesMap globalClassFields = go reuseContext Nothing
  where
  stripEff e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> stripEff inner
    NeutralExpr (Abs _ inner) -> stripEff inner
    NeutralExpr (UncurriedEffectAbs _ inner) -> stripEff inner
    NeutralExpr (Let ident l v innerBody) -> NeutralExpr (Let ident l v (stripEff innerBody))
    NeutralExpr (LetRec l bindings innerBody) -> NeutralExpr (LetRec l bindings (stripEff innerBody))
    NeutralExpr (Typed ty inner) -> NeutralExpr (Typed ty (stripEff inner))
    other -> other
  isSelfTailRec mbSelf e = case mbSelf of
    Nothing -> false
    Just s -> case stripCodegenWrappers e of
      NeutralExpr (EffectDefer inner) -> isSelfTailRec mbSelf inner
      NeutralExpr (EffectBind _ _ _ b) -> isSelfTailRec mbSelf b
      NeutralExpr (Let _ _ _ b) -> isSelfTailRec mbSelf b
      _ -> case extractSelfCallArgsEff s.name s.arity e of
        Just _ -> true
        Nothing -> false
  go curReuse mbSelf curBound e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> go curReuse mbSelf curBound inner
    NeutralExpr (EffectPure p) ->
      let pt = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound p)
      in if pt == Boolean || pt == Int || pt == Number || pt == Char || pt == Unit then Just pt else Nothing
    NeutralExpr (Branch bs def) ->
      let arms = Array.filter (\a -> not (alwaysDiverges a) && not (isSelfTailRec mbSelf a)) (Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray bs)) def)
      in case traverse (go curReuse mbSelf curBound) arms of
        Just tys | Just firstT <- Array.head tys, Array.all (_ == firstT) tys -> Just firstT
        _ -> Nothing
    NeutralExpr (Let lId lLvl lVal lBody) ->
      let lNm = case lId of
            Just (Ident ln) -> sanitizeIdent ln
            Nothing -> "lvl_" <> show (unwrap lLvl)
          lTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
      in go (shadowReuseVars [ lNm ] curReuse) mbSelf (Map.insert lNm lTy curBound) lBody
    NeutralExpr (LetRec _ binds lBody) ->
      if curReuse.devMode then Nothing
      else
        let bindsArr = NonEmptyArray.toArray binds
        in case bindsArr of
        [ Tuple (Ident _) val ] ->
          let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
          in case matchInlineEffectLetRec currentMod valTy bindsArr lBody of
            Just info ->
              let rhsBound = Array.foldl (\b (Tuple p ty) -> if p == "_" then b else Map.insert p ty b) curBound (Array.zip info.params info.argTypes)
              in go (shadowReuseVars info.params curReuse) (Just { name: info.name, arity: Array.length info.params }) rhsBound info.rhsBody
            Nothing -> Nothing
        _ -> Nothing
    NeutralExpr (EffectBind eId eLvl eVal eBody) ->
      let eNm = case eId of
            Just (Ident en) -> sanitizeIdent en
            Nothing -> "lvl_" <> show (unwrap eLvl)
          eReal = stripEff eVal
          nextReuse = shadowReuseVars [ eNm ] curReuse
      in case extractPeekImplCall currentMod eReal of
        Just pk ->
          let fVar = "__purust_peek_" <> eNm
              fTy = case localVarName pk.arr >>= \nm -> Map.lookup nm curReuse.intSTArrVars of
                Just stI -> stArrElemType stI.elemKind
                Nothing -> Any
          in case extractFusedPeekBranch eNm fVar eBody of
            Just br ->
              let jT = go nextReuse mbSelf (Map.insert fVar fTy curBound) br.justArm
                  nT = go nextReuse mbSelf curBound br.nothingArm
              in case jT, nT of
                Just t1, Just t2 | t1 == t2 -> Just t1
                _, _ -> Nothing
            Nothing -> case extractFusedPeekLet eNm fVar eBody of
              Just pl | not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal) ->
                let jTy = inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert fVar fTy curBound) pl.justVal
                    nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
                    lTy = if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy else Any
                in go (shadowReuseVars [ pl.letName ] nextReuse) mbSelf (Map.insert pl.letName lTy curBound) pl.rest
              _ -> Nothing
        Nothing ->
          let ebTy = case matchScalarRefRead currentMod curReuse eReal of
                Just sr -> sr.scalarTy
                Nothing -> case extractPartialPeekCall currentMod eReal >>= \pk -> localVarName pk.arr >>= \nm -> Map.lookup nm curReuse.intSTArrVars of
                  Just stI -> stArrElemType stI.elemKind
                  Nothing -> case matchActiveSTWorkerCall currentMod curReuse eReal of
                    Just (STRetScalar stTy) -> stTy
                    _ -> effectResultType (inferTypeExpr currentMod aritiesMap globalClassFields curBound eVal)
          in go nextReuse mbSelf (Map.insert eNm ebTy curBound) eBody
    _ -> case matchScalarRefRead currentMod curReuse e of
      Just sr -> Just sr.scalarTy
      Nothing -> case extractPartialPeekCall currentMod e >>= \pk -> localVarName pk.arr >>= \nm -> Map.lookup nm curReuse.intSTArrVars of
        Just stI ->
          let pt = stArrElemType stI.elemKind
          in if pt == Boolean || pt == Int || pt == Number || pt == Char || pt == Unit then Just pt else Nothing
        Nothing -> case matchActiveSTWorkerCall currentMod curReuse e of
          Just (STRetScalar stTy) -> Just stTy
          _ ->
            let resolveRefRead refE =
                  let effRes = unwrapType (effectResultType (inferTypeExpr currentMod aritiesMap globalClassFields curBound e))
                  in if effRes == Boolean || effRes == Int || effRes == Number || effRes == Char then Just effRes
                     else refElemType currentMod aritiesMap globalClassFields curBound refE
            in case stripCodegenWrappers e of
              NeutralExpr (PrimEffect (EffectRefRead refE)) -> resolveRefRead refE
              NeutralExpr (App fn args)
                | Just nm <- directCallName currentMod fn
                , nm == "Control_Monad_ST_Internal_read" || nm == "Effect_Ref_read"
                , [ refE ] <- NonEmptyArray.toArray args -> resolveRefRead refE
              _ -> Nothing

inferSTWorkerBorrowedAdtParam
  :: forall r1 r2 r3
   . ValueEnums
  -> String
  -> Map String ExprType
  -> { ch :: { name :: String | r1 }
     , it :: { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr | r2 }
     , stParamIdxSet :: Set.Set Int
     | r3
     }
  -> Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String }
inferSTWorkerBorrowedAdtParam valueEnums currentMod aritiesMap b =
  let identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      calleeNameOf fn = case localVarName fn of
        Just nm -> Just nm
        Nothing -> directCallName currentMod fn
      paramPairs = Array.zip b.it.params b.it.argTypes
      arity = Array.length b.it.params
      ctorFieldRepr mbMod bCn fIdx =
        let bMod = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
            bFqn = bMod <> "_" <> sanitizeIdent bCn
            declaredFieldTy = case Map.lookup bFqn aritiesMap of
              Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
              Nothing -> Any
        in codegenExprTypeWithValueEnums valueEnums currentMod false declaredFieldTy
      isBorrowedChildOfSet targetRepr bSet a =
        case localVarName a of
          Just nm | Set.member nm bSet -> true
          _ -> case stripCodegenWrappers a of
            NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident bCn) _ fIdx))
              | Just bNm <- localVarName base
              , Set.member bNm bSet ->
                  ctorFieldRepr mbMod bCn fIdx == targetRepr
            _ -> false
      onlyBorrowed pIdx targetRepr = goB
        where
        goB bSet e@(NeutralExpr syn') = case syn' of
          Typed _ inner -> goB bSet inner
          Syn.TypeApp inner _ -> goB bSet inner
          EffectDefer inner -> goB bSet inner
          PrimOp (Op1 (OpIsTag _) a) | Just nm <- localVarName a, Set.member nm bSet -> true
          Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident bCn) _ fIdx)
            | Just bNm <- localVarName base
            , Set.member bNm bSet ->
                ctorFieldRepr mbMod bCn fIdx /= targetRepr
          App fn args
            | calleeNameOf fn == Just b.ch.name && NonEmptyArray.length args == arity ->
                Array.all (\(Tuple idx a) -> if idx == pIdx then isBorrowedChildOfSet targetRepr bSet a else goB bSet a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
          UncurriedApp fn args
            | calleeNameOf fn == Just b.ch.name && Array.length args == arity ->
                Array.all (\(Tuple idx a) -> if idx == pIdx then isBorrowedChildOfSet targetRepr bSet a else goB bSet a) (Array.mapWithIndex Tuple args)
          Local mbId lvl ->
            let nm = identOf mbId lvl
            in not (Set.member nm bSet) && nm /= b.ch.name
          Let mbId lvl val body ->
            let lNm = identOf mbId lvl
            in case stripCodegenWrappers val of
              NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident bCn) _ fIdx))
                | Just bNm <- localVarName base
                , Set.member bNm bSet
                , ctorFieldRepr mbMod bCn fIdx == targetRepr ->
                    goB (Set.insert lNm bSet) body
              _ -> goB bSet val && goB (Set.delete lNm bSet) body
          EffectBind mbId lvl val cont ->
            let lNm = identOf mbId lvl
            in goB bSet val && goB (Set.delete lNm bSet) cont
          Abs _ _ -> Set.isEmpty (Set.intersection (Set.insert b.ch.name bSet) (freeVariables e))
          UncurriedAbs _ _ -> Set.isEmpty (Set.intersection (Set.insert b.ch.name bSet) (freeVariables e))
          UncurriedEffectAbs _ _ -> Set.isEmpty (Set.intersection (Set.insert b.ch.name bSet) (freeVariables e))
          LetRec _ _ _ -> Set.isEmpty (Set.intersection (Set.insert b.ch.name bSet) (freeVariables e))
          _ -> Array.all (goB bSet) (exprChildren e)
  in Array.findMap (\(Tuple i (Tuple pSan pTy)) ->
       let repr = codegenExprTypeWithValueEnums valueEnums currentMod false pTy
           innerAdt = SCU.dropRight 1 (SCU.drop 12 repr)
       in if pSan /= "_"
             && not (Set.member i b.stParamIdxSet)
             && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
             && SCU.takeRight 1 repr == ">"
             && not (String.contains (Pattern "Data_Map_Internal::Map") innerAdt)
             && not (currentMod == "Data_Map_Internal" && innerAdt == "crate::Map")
             && onlyBorrowed i repr (Set.singleton pSan) b.it.body
          then Just { paramIdx: i, adtRepr: repr, innerAdt }
          else Nothing
     ) (Array.mapWithIndex Tuple paramPairs)

onlyBorrowedRefValUses :: String -> Map String STWorkerSpec -> String -> NeutralExpr -> Boolean
onlyBorrowedRefValUses currentMod stWorkerSpecs targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  calleeNameOf fn = case localVarName fn of
    Just nm -> Just nm
    Nothing -> directCallName currentMod fn
  checkArgs calleeNm argsArr = case calleeNm, argsArr of
    Just "Data_Array_length", [ a0 ] | localVarName a0 == Just targetVar -> true
    Just "Data_Array_unsafeIndexImpl", [ a0, idxE ] | localVarName a0 == Just targetVar -> go idxE
    Just nm, _ | Just spec <- Map.lookup nm stWorkerSpecs, spec.arity == Array.length argsArr ->
      Array.all identity (Array.mapWithIndex (\idx a ->
        if localVarName a == Just targetVar && (Set.member idx spec.borrowedRefParams || map _.paramIdx spec.borrowedAdtParam == Just idx)
        then true
        else go a
      ) argsArr)
    _, _ -> Array.all go argsArr
  stripEffDef e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> stripEffDef inner
    _ -> e
  go e@(NeutralExpr syn') = case matchFusedOptCall currentMod e of
    Just (OptArrayIndex arrE idxE) | localVarName arrE == Just targetVar -> go idxE
    _ -> case syn' of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      Accessor base (GetProp _) | localVarName base == Just targetVar -> true
      Accessor base (GetIndex idx) | idx >= 0 && localVarName base == Just targetVar -> true
      PrimOp (Op1 OpArrayLength a) | localVarName a == Just targetVar -> true
      PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just targetVar -> true
      PrimOp (Op2 OpArrayIndex arrE idxE) | localVarName arrE == Just targetVar -> go idxE
      App fn args -> checkArgs (calleeNameOf fn) (NonEmptyArray.toArray args)
      UncurriedApp fn args -> checkArgs (calleeNameOf fn) args
      Local mbId lvl -> identOf mbId lvl /= targetVar
      EffectDefer _ -> not (Set.member targetVar (freeVariables e))
      Let mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
      EffectBind mbId lvl v b -> go (stripEffDef v) && (identOf mbId lvl == targetVar || go b)
      Abs ps _ ->
        if Array.any (\(Tuple m l) -> identOf m l == targetVar) (NonEmptyArray.toArray ps) then true
        else not (Set.member targetVar (freeVariables e))
      UncurriedAbs ps _ ->
        if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
        else not (Set.member targetVar (freeVariables e))
      UncurriedEffectAbs ps _ ->
        if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
        else not (Set.member targetVar (freeVariables e))
      LetRec _ _ _ -> not (Set.member targetVar (freeVariables e))
      _ -> Array.all go (exprChildren e)

inferSTWorkerBorrowedRefParams
  :: forall r1 r2 r3
   . ValueEnums
  -> String
  -> Map String STWorkerSpec
  -> Maybe Int
  -> { ch :: { name :: String | r1 }
     , it :: { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr | r2 }
     , stParamIdxSet :: Set.Set Int
     | r3
     }
  -> Set.Set Int
inferSTWorkerBorrowedRefParams valueEnums currentMod existingSpecs mbBorrowedAdtIdx b =
  let identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      calleeNameOf fn = case localVarName fn of
        Just nm -> Just nm
        Nothing -> directCallName currentMod fn
      paramPairs = Array.zip b.it.params b.it.argTypes
      arity = Array.length b.it.params
      onlyBorrowingParam pIdx pSan = go
        where
        checkCall fn argsArr =
          let cNm = calleeNameOf fn
          in if cNm == Just b.ch.name && Array.length argsArr == arity then
               Array.all identity (Array.mapWithIndex (\idx a ->
                 if idx == pIdx then localVarName a == Just pSan else go a
               ) argsArr)
             else case cNm, argsArr of
               Just "Data_Array_length", [ a0 ] | localVarName a0 == Just pSan -> true
               Just "Data_Array_unsafeIndexImpl", [ a0, idxE ] | localVarName a0 == Just pSan -> go idxE
               Just nm, _ | Just spec <- Map.lookup nm existingSpecs, spec.arity == Array.length argsArr ->
                 Array.all identity (Array.mapWithIndex (\idx a ->
                   if localVarName a == Just pSan && (Set.member idx spec.borrowedRefParams || map _.paramIdx spec.borrowedAdtParam == Just idx)
                   then true
                   else go a
                 ) argsArr)
               _, _ -> Array.all go argsArr
        go e@(NeutralExpr syn') = case matchFusedOptCall currentMod e of
          Just (OptArrayIndex arrE idxE) | localVarName arrE == Just pSan -> go idxE
          _ -> case syn' of
            Typed _ inner -> go inner
            Syn.TypeApp inner _ -> go inner
            EffectDefer inner -> go inner
            Accessor base (GetProp _) | localVarName base == Just pSan -> true
            Accessor base (GetIndex idx) | idx >= 0 && localVarName base == Just pSan -> true
            PrimOp (Op1 OpArrayLength a) | localVarName a == Just pSan -> true
            PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pSan -> true
            PrimOp (Op2 OpArrayIndex arrE idxE) | localVarName arrE == Just pSan -> go idxE
            App fn args -> checkCall fn (NonEmptyArray.toArray args)
            UncurriedApp fn args -> checkCall fn args
            Local mbId lvl ->
              let nm = identOf mbId lvl
              in nm /= pSan && nm /= b.ch.name
            Let mbId lvl val body ->
              let lNm = identOf mbId lvl
              in go val && (lNm == pSan || go body)
            EffectBind mbId lvl val cont ->
              let lNm = identOf mbId lvl
              in go val && (lNm == pSan || go cont)
            Abs _ _ -> not (Set.member pSan (freeVariables e)) && not (Set.member b.ch.name (freeVariables e))
            UncurriedAbs _ _ -> not (Set.member pSan (freeVariables e)) && not (Set.member b.ch.name (freeVariables e))
            UncurriedEffectAbs _ _ -> not (Set.member pSan (freeVariables e)) && not (Set.member b.ch.name (freeVariables e))
            LetRec _ _ _ -> not (Set.member pSan (freeVariables e)) && not (Set.member b.ch.name (freeVariables e))
            _ -> Array.all go (exprChildren e)
      eligible = Array.catMaybes (Array.mapWithIndex (\i (Tuple pSan pTy) ->
        if pSan /= "_"
          && not (Set.member i b.stParamIdxSet)
          && mbBorrowedAdtIdx /= Just i
          && codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType"
          && Set.member pSan (freeVariables b.it.body)
          && onlyBorrowingParam i pSan b.it.body
        then Just i
        else Nothing
      ) paramPairs)
  in Set.fromFoldable eligible
