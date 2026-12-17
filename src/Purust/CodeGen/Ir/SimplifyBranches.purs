-- | Boxed ADT switch detection, branch constructor-field hoisting, and dead record-base rewriting.
module Purust.CodeGen.Ir.SimplifyBranches
  ( detectBoxedAdtSwitch
  , hoistBranchCtorFields
  , rewriteDeadRecordBaseAccesses
  , rewriteDeadRecordBaseAccessesWith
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
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Analysis (matchUnboxedVarAccess)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, exprChildren, extractAllArgTypes, extractFinalRetType, fieldBase, freeVariables, localVarName, sanitizeIdent, sharedAdtUnboxInner, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.Opt.MapCowHelpers (hasStandardMapIn, isStandardMapAdtIn)

detectBoxedAdtSwitch
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Array (Pair NeutralExpr)
  -> NeutralExpr
  -> Maybe { bindStmt :: String, nextReuse :: ReuseContext }
detectBoxedAdtSwitch valueEnums currentMod reuseContext aritiesMap globalClassFields bound branchesArr def =
  if Array.length branchesArr < 2 then Nothing
  else
    let
      identOf mbId lvl = case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)
      extractArmTag (Pair cond _) = case stripCodegenWrappers cond of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbMod (Ident ctorName))) subj)) ->
          let ctorMod = case mbMod of
                Just (ModuleName name) -> String.replaceAll (Pattern ".") (Replacement "_") name
                Nothing -> currentMod
              cName = sanitizeIdent ctorName
          in do
            guard (not (ctorMod == "Data_Map_Internal" && hasStandardMapIn aritiesMap))
            ctorTy <- Map.lookup (ctorMod <> "_" <> cName) aritiesMap
            let adtTy = extractFinalRetType ctorTy
            innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields adtTy
            case localVarName subj of
              Just x
                | not (Set.member x reuseContext.borrowedAdtVars)
                , not (Map.member x reuseContext.downcastAdtVars)
                , not (Map.member x reuseContext.unboxedVars)
                , codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup x bound)) == "crate::UnknownType" ->
                    Just { isMaybe: false, varName: x, innerAdt }
              _ -> case matchUnboxedVarAccess currentMod reuseContext.unboxedVars subj of
                Just acc
                  | acc.path == "some"
                  , not (Map.member acc.varName reuseContext.downcastMaybeAdtVars)
                  , acc.kind == UnboxedMaybeRef
                      || acc.kind == UnboxedMaybe Any
                      || acc.kind == UnboxedMaybeAdtRef innerAdt
                      || (case acc.kind of
                            UnboxedMaybe t -> sharedAdtUnboxInner valueEnums currentMod globalClassFields t == Just innerAdt
                            _ -> false) ->
                      Just { isMaybe: true, varName: acc.varName, innerAdt }
                _ -> Nothing
        _ -> Nothing
      onlyBorrowedAdtIn targetVar isMaybe root = go root
        where
        go e@(NeutralExpr syn) =
          if not (Set.member targetVar (freeVariables e)) then true
          else case syn of
            Typed _ inner -> go inner
            Syn.TypeApp inner _ -> go inner
            PrimOp (Op1 (OpIsTag _) a)
              | not isMaybe, localVarName a == Just targetVar -> true
              | isMaybe, Just acc <- matchUnboxedVarAccess currentMod reuseContext.unboxedVars a, acc.varName == targetVar, acc.path == "some" -> true
            Accessor b (GetCtorField _ _ _ _ _ _)
              | not isMaybe, localVarName b == Just targetVar -> true
              | isMaybe, Just acc <- matchUnboxedVarAccess currentMod reuseContext.unboxedVars b, acc.varName == targetVar, acc.path == "some" -> true
            Local mbId lvl -> identOf mbId lvl /= targetVar
            Let mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
            EffectBind mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
            Abs _ _ -> not (Set.member targetVar (freeVariables e))
            UncurriedAbs _ _ -> not (Set.member targetVar (freeVariables e))
            UncurriedEffectAbs _ _ -> not (Set.member targetVar (freeVariables e))
            LetRec _ bs b ->
              Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) (NonEmptyArray.toArray bs)
                || (Array.all (\(Tuple _ v) -> go v) (NonEmptyArray.toArray bs) && go b)
            _ -> Array.all go (exprChildren e)
      armTags = traverse extractArmTag branchesArr
    in case armTags of
      Just ts | Just first <- Array.head ts
              , Array.all (\t -> t.isMaybe == first.isMaybe && t.varName == first.varName && t.innerAdt == first.innerAdt) ts ->
        let allArmExprs = Array.snoc (map (\(Pair _ b) -> b) branchesArr) def
            refVar = "__purust_adt_sw_" <> first.varName
        in if first.isMaybe then
             case Map.lookup first.varName reuseContext.unboxedVars of
               Just (UnboxedMaybeAdtRef inner) | inner == first.innerAdt ->
                 Just
                   { bindStmt: "let " <> refVar <> ": &" <> first.innerAdt <> " = match " <> first.varName <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() };\n    "
                   , nextReuse: reuseContext { downcastMaybeAdtVars = Map.insert first.varName { refVar, innerAdt: first.innerAdt } reuseContext.downcastMaybeAdtVars }
                   }
               Just UnboxedMaybeRef ->
                 Just
                   { bindStmt: "let " <> refVar <> ": &" <> first.innerAdt <> " = match " <> first.varName <> " { std::option::Option::Some(__uf) => __uf.unwrap_class::<" <> first.innerAdt <> ">(), _ => unreachable!() };\n    "
                   , nextReuse: reuseContext { downcastMaybeAdtVars = Map.insert first.varName { refVar, innerAdt: first.innerAdt } reuseContext.downcastMaybeAdtVars }
                   }
               Just (UnboxedMaybe Any) | Array.all (onlyBorrowedAdtIn first.varName true) allArmExprs ->
                 Just
                   { bindStmt: "let " <> refVar <> ": &" <> first.innerAdt <> " = match " <> first.varName <> " { std::option::Option::Some(ref __uf) => __uf.unwrap_class::<" <> first.innerAdt <> ">(), _ => unreachable!() };\n    "
                   , nextReuse: reuseContext { downcastMaybeAdtVars = Map.insert first.varName { refVar, innerAdt: first.innerAdt } reuseContext.downcastMaybeAdtVars }
                   }
               Just (UnboxedMaybe t) | sharedAdtUnboxInner valueEnums currentMod globalClassFields t == Just first.innerAdt && Array.all (onlyBorrowedAdtIn first.varName true) allArmExprs ->
                 Just
                   { bindStmt: "let " <> refVar <> ": &" <> first.innerAdt <> " = match " <> first.varName <> " { std::option::Option::Some(ref __uf) => __uf.as_ref(), _ => unreachable!() };\n    "
                   , nextReuse: reuseContext { downcastMaybeAdtVars = Map.insert first.varName { refVar, innerAdt: first.innerAdt } reuseContext.downcastMaybeAdtVars }
                   }
               _ -> Nothing
           else if Set.member first.varName reuseContext.borrowedRefValVars || Array.all (onlyBorrowedAdtIn first.varName false) allArmExprs then
             let recv = if Set.member first.varName reuseContext.borrowedRefValVars then first.varName else "(&" <> first.varName <> ")"
             in Just
               { bindStmt: "let " <> refVar <> ": &" <> first.innerAdt <> " = " <> recv <> ".unwrap_class::<" <> first.innerAdt <> ">();\n    "
               , nextReuse: reuseContext { downcastAdtVars = Map.insert first.varName { refVar, innerAdt: first.innerAdt } reuseContext.downcastAdtVars }
               }
           else Nothing
      _ -> Nothing

hoistBranchCtorFields
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Boolean
  -> NeutralExpr
  -> NeutralExpr
  -> { decls :: String, nextReuse :: ReuseContext }
hoistBranchCtorFields valueEnums currentMod reuseContext aritiesMap _ bound inEffectBlock cond body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    extractTests (NeutralExpr syn) = case syn of
      Typed _ inner -> extractTests inner
      Syn.TypeApp inner _ -> extractTests inner
      PrimOp (Op2 OpBooleanAnd l r) -> extractTests l <> extractTests r
      PrimOp (Op1 (OpIsTag (Qualified mbMod (Ident ctorName))) subj) ->
        case localVarName subj of
          Just varNm
            | not (Map.member varNm reuseContext.unboxedVars)
            , not (Map.member varNm reuseContext.stackListParams)
            , not (Map.member varNm reuseContext.borrowedTupleVars) ->
                let modName = case mbMod of
                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                      Nothing -> currentMod
                    cName = sanitizeIdent ctorName
                in case Map.lookup (modName <> "_" <> cName) aritiesMap of
                  Just ctorTy -> case unwrapType (extractFinalRetType ctorTy) of
                    ADT tyName _ _ | not (isValueEnum valueEnums modName tyName) && not (isStandardMapAdtIn aritiesMap modName tyName) ->
                      let baseEnumName = if modName == currentMod then "crate::" <> sanitizeIdent tyName else "Purs_" <> modName <> "::" <> sanitizeIdent tyName
                          arenaMatch = case reuseContext.activeArena of
                            Just ar | modName == currentMod && sanitizeIdent tyName == ar.adt.rustEnumName && Set.member varNm ar.localArenaVars ->
                              Just { refExpr: varNm, enumName: "crate::" <> ar.adt.arenaEnumName }
                            Just ar | modName == currentMod && sanitizeIdent tyName == ar.adt.rustEnumName && Set.member varNm ar.rcInParams ->
                              Just { refExpr: varNm, enumName: baseEnumName }
                            _ -> Nothing
                          mbRefAndEnum = case arenaMatch of
                            Just am -> Just am
                            Nothing ->
                              let mbRef =
                                    if Set.member varNm reuseContext.borrowedAdtVars then Just varNm
                                    else if Set.member varNm reuseContext.borrowedRcAdtVars then Just ("(" <> varNm <> ").as_ref()")
                                    else case Map.lookup varNm reuseContext.downcastAdtVars of
                                      Just d | d.innerAdt == baseEnumName -> Just d.refVar
                                      _ -> case Map.lookup varNm bound of
                                        Just ty ->
                                          let repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                                          in if repr == "std::rc::Rc<" <> baseEnumName <> ">" then Just ("(" <> varNm <> ").as_ref()")
                                             else if repr == "crate::UnknownType" || repr == "purust_core::Value" then
                                               Just ((if Set.member varNm reuseContext.borrowedRefValVars then varNm else "(&" <> varNm <> ")") <> ".unwrap_class::<" <> baseEnumName <> ">()")
                                             else Nothing
                                        Nothing -> Nothing
                              in map (\r -> { refExpr: r, enumName: baseEnumName }) mbRef
                      in case mbRefAndEnum of
                        Just { refExpr, enumName } -> [ Tuple varNm { varNm, modName, ctorName: cName, enumName, fieldTys: extractAllArgTypes ctorTy, refExpr } ]
                        Nothing -> []
                    _ -> []
                  Nothing -> []
          _ -> []
      _ -> []
    testedMap = Map.fromFoldable (extractTests cond)
  in if Map.isEmpty testedMap then { decls: "", nextReuse: reuseContext }
     else
       let
         asScalarTy ty = case unwrapType ty of
           Int -> Just Int
           Number -> Just Number
           Boolean -> Just Boolean
           Char -> Just Char
           _ -> Nothing
         recordUse uncond expScalar vNm cName idx acc =
           let k = vNm <> ":" <> cName <> ":" <> show idx
           in case Map.lookup k acc of
             Nothing ->
               Map.insert k { varNm: vNm, ctorName: cName, fieldIdx: idx, count: 1, uncond, expScalar, consistent: isJust expScalar } acc
             Just prev ->
               Map.insert k
                 (prev
                   { count = prev.count + 1
                   , uncond = prev.uncond || uncond
                   , consistent = prev.consistent && prev.expScalar == expScalar
                   }) acc
         scan active uncond expScalar e@(NeutralExpr syn) acc = case syn of
           Typed ty inner ->
             let nextExp = case asScalarTy ty of
                   Just s -> Just s
                   Nothing -> expScalar
             in scan active uncond nextExp inner acc
           Syn.TypeApp inner _ -> scan active uncond expScalar inner acc
           Accessor base (GetCtorField _ _ _ (Ident cNm) _ idx)
             | Just vNm <- localVarName base
             , Just info <- Map.lookup vNm active
             , sanitizeIdent cNm == info.ctorName ->
                 recordUse uncond expScalar vNm info.ctorName idx acc
           PrimOp (Op1 op1 a) ->
             let aExp = case op1 of
                   OpBooleanNot -> Just Boolean
                   OpIntNegate -> Just Int
                   OpIntBitNot -> Just Int
                   OpNumberNegate -> Just Number
                   _ -> Nothing
             in scan active uncond aExp a acc
           PrimOp (Op2 op2 l r) -> case op2 of
             OpBooleanAnd ->
               scan active false (Just Boolean) r (scan active uncond (Just Boolean) l acc)
             OpBooleanOr ->
               scan active false (Just Boolean) r (scan active uncond (Just Boolean) l acc)
             OpIntNum _ ->
               scan active uncond (Just Int) r (scan active uncond (Just Int) l acc)
             OpIntBitAnd ->
               scan active uncond (Just Int) r (scan active uncond (Just Int) l acc)
             OpIntBitOr ->
               scan active uncond (Just Int) r (scan active uncond (Just Int) l acc)
             OpIntBitXor ->
               scan active uncond (Just Int) r (scan active uncond (Just Int) l acc)
             OpIntBitShiftLeft ->
               scan active uncond (Just Int) r (scan active uncond (Just Int) l acc)
             OpIntBitShiftRight ->
               scan active uncond (Just Int) r (scan active uncond (Just Int) l acc)
             OpIntBitZeroFillShiftRight ->
               scan active uncond (Just Int) r (scan active uncond (Just Int) l acc)
             OpIntOrd _ ->
               scan active uncond (Just Int) r (scan active uncond (Just Int) l acc)
             OpNumberNum _ ->
               scan active uncond (Just Number) r (scan active uncond (Just Number) l acc)
             OpNumberOrd _ ->
               scan active uncond (Just Number) r (scan active uncond (Just Number) l acc)
             OpCharOrd _ ->
               scan active uncond (Just Char) r (scan active uncond (Just Char) l acc)
             OpBooleanOrd _ ->
               scan active uncond (Just Boolean) r (scan active uncond (Just Boolean) l acc)
             OpArrayIndex ->
               scan active uncond (Just Int) r (scan active uncond Nothing l acc)
             _ ->
               scan active uncond Nothing r (scan active uncond Nothing l acc)
           Branch brs d ->
             let arr = NonEmptyArray.toArray brs
                 acc1 = case Array.uncons arr of
                   Just { head: Pair c0 b0, tail } ->
                     let a0 = scan active false Nothing b0 (scan active uncond (Just Boolean) c0 acc)
                     in Array.foldl (\a (Pair c b) -> scan active false Nothing b (scan active false (Just Boolean) c a)) a0 tail
                   Nothing -> acc
             in scan active false Nothing d acc1
           Let mbId lvl val rest ->
             let acc1 = scan active uncond Nothing val acc
                 nm = identOf mbId lvl
                 active' = Map.delete nm active
             in if Map.isEmpty active' then acc1 else scan active' uncond Nothing rest acc1
           EffectBind mbId lvl val rest ->
             if not inEffectBlock then acc
             else
               let acc1 = scan active uncond Nothing val acc
                   nm = identOf mbId lvl
                   active' = Map.delete nm active
               in if Map.isEmpty active' then acc1 else scan active' uncond Nothing rest acc1
           EffectPure v ->
             if not inEffectBlock then acc else scan active uncond Nothing v acc
           Abs _ _ -> acc
           UncurriedAbs _ _ -> acc
           UncurriedEffectAbs _ _ -> acc
           LetRec _ _ _ -> acc
           _ -> Array.foldl (\a ch -> scan active uncond Nothing ch a) acc (exprChildren e)
         uses = scan testedMap true Nothing body Map.empty
         rustScalarTy s = case s of
           Int -> "i64"
           Number -> "f64"
           Boolean -> "bool"
           Char -> "char"
           _ -> ""
         unwrapMethod s = case s of
           Int -> "unwrap_int()"
           Number -> "unwrap_number()"
           Boolean -> "unwrap_bool()"
           Char -> "unwrap_char()"
           _ -> ""
         step { decls, nextMap } (Tuple k u) =
           if u.count < 2 || Map.member k nextMap then { decls, nextMap }
           else case Map.lookup u.varNm testedMap of
             Nothing -> { decls, nextMap }
             Just info ->
               let fTy = fromMaybe Any (Array.index info.fieldTys u.fieldIdx)
                   fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                   isNativeScalar = isJust (asScalarTy fTy)
                   isBoxedVal = fRepr == "crate::UnknownType" || fRepr == "purust_core::Value"
                   mbHoist =
                     if isNativeScalar then
                       map (\s -> { scalarTy: s, extractExpr: "*__hf" }) (asScalarTy fTy)
                     else if isBoxedVal && u.uncond && u.consistent then
                       map (\s -> { scalarTy: s, extractExpr: "__hf." <> unwrapMethod s }) u.expScalar
                     else Nothing
               in case mbHoist of
                 Nothing -> { decls, nextMap }
                 Just { scalarTy, extractExpr } ->
                   let hVar = "__purust_cf_" <> u.varNm <> "_" <> show u.fieldIdx
                       matchArgs = String.joinWith ", " (map (\j -> if j == u.fieldIdx then "ref __hf" else "_") (Array.range 0 u.fieldIdx)) <> ", .."
                       decl = "let " <> hVar <> ": " <> rustScalarTy scalarTy <> " = match " <> info.refExpr <> " { " <> info.enumName <> "::" <> info.ctorName <> "(" <> matchArgs <> ") => " <> extractExpr <> ", _ => unreachable!() };\n        "
                   in { decls: decls <> decl
                      , nextMap: Map.insert k { baseVar: u.varNm, varName: hVar, fieldTy: scalarTy } nextMap
                      }
         res = Array.foldl step { decls: "", nextMap: reuseContext.hoistedCtorFields } (Map.toUnfoldable uses)
       in { decls: res.decls, nextReuse: reuseContext { hoistedCtorFields = res.nextMap } }

rewriteDeadRecordBaseAccesses
  :: Map.Map String String
  -> String
  -> Set.Set String
  -> NeutralExpr
  -> Maybe { expr :: NeutralExpr, detached :: Set.Set String }
rewriteDeadRecordBaseAccesses renames baseNm detachCandidates =
  let detachVarMap = Map.fromFoldable (map (\k -> Tuple k ("__purust_upd_" <> fieldBase renames k)) (Array.fromFoldable detachCandidates))
  in rewriteDeadRecordBaseAccessesWith baseNm "_base" detachVarMap

rewriteDeadRecordBaseAccessesWith
  :: String
  -> String
  -> Map.Map String String
  -> NeutralExpr
  -> Maybe { expr :: NeutralExpr, detached :: Set.Set String }
rewriteDeadRecordBaseAccessesWith baseNm newBaseVar detachVarMap = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  noChange e = Just { expr: e, detached: Set.empty }

  go e@(NeutralExpr syntax) = case syntax of
    Accessor base (GetProp k)
      | localVarName base == Just baseNm ->
          case Map.lookup k detachVarMap of
            Just detachVar ->
              Just
                { expr: NeutralExpr (Local (Just (Ident detachVar)) (Level (-1)))
                , detached: Set.singleton k
                }
            Nothing ->
              Just
                { expr: NeutralExpr (Accessor (NeutralExpr (Local (Just (Ident newBaseVar)) (Level (-1)))) (GetProp k))
                , detached: Set.empty
                }
    Local mbId lvl ->
      if identNameOf mbId lvl == baseNm then Nothing
      else noChange e
    Var _ -> noChange e
    CtorDef _ _ _ _ -> noChange e
    PrimUndefined -> noChange e
    Fail _ -> noChange e
    Lit lit -> case lit of
      LitArray xs -> do
        rs <- traverse go xs
        pure { expr: NeutralExpr (Lit (LitArray (map _.expr rs))), detached: Array.foldl (\acc r -> Set.union acc r.detached) Set.empty rs }
      LitRecord ps -> do
        rs <- traverse (\(Prop k v) -> map (\r -> { k, r }) (go v)) ps
        pure { expr: NeutralExpr (Lit (LitRecord (map (\x -> Prop x.k x.r.expr) rs))), detached: Array.foldl (\acc x -> Set.union acc x.r.detached) Set.empty rs }
      _ -> noChange e
    App fn args -> do
      rf <- go fn
      ras <- traverse go args
      pure { expr: NeutralExpr (App rf.expr (map _.expr ras)), detached: Array.foldl (\acc r -> Set.union acc r.detached) rf.detached (NonEmptyArray.toArray ras) }
    UncurriedApp fn args -> do
      rf <- go fn
      ras <- traverse go args
      pure { expr: NeutralExpr (UncurriedApp rf.expr (map _.expr ras)), detached: Array.foldl (\acc r -> Set.union acc r.detached) rf.detached ras }
    UncurriedEffectApp fn args -> do
      rf <- go fn
      ras <- traverse go args
      pure { expr: NeutralExpr (UncurriedEffectApp rf.expr (map _.expr ras)), detached: Array.foldl (\acc r -> Set.union acc r.detached) rf.detached ras }
    Accessor base acc -> do
      rb <- go base
      pure { expr: NeutralExpr (Accessor rb.expr acc), detached: rb.detached }
    Update base props -> do
      rb <- go base
      rps <- traverse (\(Prop k v) -> map (\r -> { k, r }) (go v)) props
      pure { expr: NeutralExpr (Update rb.expr (map (\x -> Prop x.k x.r.expr) rps)), detached: Array.foldl (\acc x -> Set.union acc x.r.detached) rb.detached rps }
    CtorSaturated q ct tn cn fields -> do
      rfs <- traverse (\(Tuple k v) -> map (\r -> { k, r }) (go v)) fields
      pure { expr: NeutralExpr (CtorSaturated q ct tn cn (map (\x -> Tuple x.k x.r.expr) rfs)), detached: Array.foldl (\acc x -> Set.union acc x.r.detached) Set.empty rfs }
    PrimOp op -> case op of
      Op1 op1 a -> do
        ra <- go a
        pure { expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)), detached: ra.detached }
      Op2 op2 a b -> do
        ra <- go a
        rb <- go b
        pure { expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)), detached: Set.union ra.detached rb.detached }
    PrimEffect eff -> case eff of
      EffectRefNew a -> do
        ra <- go a
        pure { expr: NeutralExpr (PrimEffect (EffectRefNew ra.expr)), detached: ra.detached }
      EffectRefRead a -> do
        ra <- go a
        pure { expr: NeutralExpr (PrimEffect (EffectRefRead ra.expr)), detached: ra.detached }
      EffectRefWrite a b -> do
        ra <- go a
        rb <- go b
        pure { expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)), detached: Set.union ra.detached rb.detached }
    Branch branches def -> do
      rbs <- traverse (\(Pair c b) -> do
        rc <- go c
        rb <- go b
        pure { pair: Pair rc.expr rb.expr, detached: Set.union rc.detached rb.detached }
      ) branches
      rd <- go def
      pure { expr: NeutralExpr (Branch (map _.pair rbs) rd.expr), detached: Array.foldl (\acc r -> Set.union acc r.detached) rd.detached (NonEmptyArray.toArray rbs) }
    Typed ty inner -> do
      ri <- go inner
      pure { expr: NeutralExpr (Typed ty ri.expr), detached: ri.detached }
    Syn.TypeApp inner tys -> do
      ri <- go inner
      pure { expr: NeutralExpr (Syn.TypeApp ri.expr tys), detached: ri.detached }
    EffectDefer inner -> do
      ri <- go inner
      pure { expr: NeutralExpr (EffectDefer ri.expr), detached: ri.detached }
    EffectPure inner -> do
      ri <- go inner
      pure { expr: NeutralExpr (EffectPure ri.expr), detached: ri.detached }
    EffectBind mbId lvl v b -> do
      rv <- go v
      let bName = identNameOf mbId lvl
      rb <- if bName == baseNm then noChange b else go b
      pure { expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr), detached: Set.union rv.detached rb.detached }
    Let mbId lvl v b -> do
      rv <- go v
      let bName = identNameOf mbId lvl
      rb <- if bName == baseNm then noChange b else go b
      pure { expr: NeutralExpr (Let mbId lvl rv.expr rb.expr), detached: Set.union rv.detached rb.detached }
    LetRec lvl bs b ->
      let bsArr = NonEmptyArray.toArray bs
          shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == baseNm) bsArr
          inBindings = Array.any (\(Tuple _ v) -> Set.member baseNm (freeVariables v)) bsArr
      in if shadowed then noChange e
         else if inBindings then Nothing
         else do
           rb <- go b
           pure { expr: NeutralExpr (LetRec lvl bs rb.expr), detached: rb.detached }
    Abs _ _ ->
      if Set.member baseNm (freeVariables e) then Nothing else noChange e
    UncurriedAbs _ _ ->
      if Set.member baseNm (freeVariables e) then Nothing else noChange e
    UncurriedEffectAbs _ _ ->
      if Set.member baseNm (freeVariables e) then Nothing else noChange e
