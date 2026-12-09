-- | Pre-emission IR simplification, inlining, beta-reduction, and eta/branch lifting passes.
module Purust.CodeGen.IrSimplify
  ( inlineEffectLoopCall
  , inlineRefModifyCall
  , hoistLoopAsciiStrs
  , detectBoxedAdtSwitch
  , hoistBranchCtorFields
  , rewriteDeadRecordBaseAccesses
  , expandLocalFnCaptures
  , bodyMayThrowWith
  , tryBranchEtaLift
  , tryCurriedEffectWorker
  , inlineVirtualRecordLet
  , inlineSingleStateTraverseLet
  , simplifyCtorLets
  , simplifySingleTagSelfLet
  , extractInlineLazyDeferBody
  , rewriteLazyDictApp
  , rewriteLazyForceApp
  , inlineSingleUseLazyLet
  , inlineLocalCtorHelperLet
  , simplifyEffectBindCtorProj
  , inlineLocalRecordHelperProp
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendEffect(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.DataLayout (ValueEnums, isValueEnum)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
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
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (UnboxedRetKind(..), ReuseContext, InlineEffectLoop(..), FusedOptCall(..), VirtualRecOp(..), VirtualField(..))
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType, extractAbsParams, leadingAbsArity, exprChildren, boundNames, stripCodegenWrappers, directCallName, isEffectNode, localVarName, freeVariables, fieldBase, sanitizeIdent, rewritePartialCalls, inlineCtorBranchLet, sharedAdtUnboxInner)
import Purust.CodeGen.IrCore (inferTypeExpr, isStateIdAppExpr, collectAppSpine)
import Purust.CodeGen.IrAnalysis (stripEffectWrappers, tailRecEffectCall, matchFusedOptCall, matchUnboxedVarAccess)

inlineEffectLoopCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe InlineEffectLoop
inlineEffectLoopCall currentMod fn args = do
  name <- directCallName currentMod fn
  case name, args of
    "Control_Monad_ST_Internal_for", [ lo, hi, body ] -> Just (InlineForLoop false lo hi body)
    "Effect_forE", [ lo, hi, body ] -> Just (InlineForLoop true lo hi body)
    "Control_Monad_ST_Internal_while", [ cond, body ] -> Just (InlineWhileLoop false cond body)
    "Effect_whileE", [ cond, body ] -> Just (InlineWhileLoop true cond body)
    "Effect_untilE", [ cond ] -> Just (InlineUntilLoop true cond)
    "Control_Monad_ST_Internal_foreach", [ arr, body ] -> Just (InlineForeachLoop false arr body)
    "Effect_foreachE", [ arr, body ] -> Just (InlineForeachLoop true arr body)
    _, _ -> Nothing

inlineRefModifyCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { kind :: String, fnPrefix :: String, cb :: NeutralExpr, ref :: NeutralExpr }
inlineRefModifyCall currentMod fn args = do
  name <- directCallName currentMod fn
  let stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::Control_Monad_ST_Internal_" else "Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_"
      refPrefix = if currentMod == "Effect_Ref" then "crate::Effect_Ref_" else "Purs_Effect_Ref::Effect_Ref_"
  case name, args of
    "Effect_Ref_modify_", [ cb, ref ] -> Just { kind: "modify_", fnPrefix: refPrefix, cb, ref }
    "Effect_Ref_modify", [ cb, ref ] -> Just { kind: "modify", fnPrefix: refPrefix, cb, ref }
    "Effect_Ref_modifyImpl", [ cb, ref ] -> Just { kind: "modifyImpl", fnPrefix: refPrefix, cb, ref }
    "Control_Monad_ST_Internal_modifyImpl", [ cb, ref ] -> Just { kind: "modifyImpl", fnPrefix: stPrefix, cb, ref }
    _, _ -> Nothing

hoistLoopAsciiStrs
  :: String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> { decls :: String, reuse :: ReuseContext }
hoistLoopAsciiStrs currentMod reuseContext loopBound varyingVars rootBody =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    collect e@(NeutralExpr syn) =
      let fromOpt = case matchFusedOptCall currentMod e of
            Just (OptCharAt _ sExpr) -> case localVarName sExpr of
              Just nm -> { strs: Set.singleton nm, shadowed: Set.empty }
              Nothing -> { strs: Set.empty, shadowed: Set.empty }
            _ -> { strs: Set.empty, shadowed: Set.empty }
          merge a b = { strs: Set.union a.strs b.strs, shadowed: Set.union a.shadowed b.shadowed }
          childRes = case syn of
            Let mbId lvl v b ->
              let r = merge (collect v) (collect b)
              in r { shadowed = Set.insert (identOf mbId lvl) r.shadowed }
            EffectBind mbId lvl v b ->
              let r = merge (collect v) (collect b)
              in r { shadowed = Set.insert (identOf mbId lvl) r.shadowed }
            LetRec _ bs b ->
              Array.foldl (\acc (Tuple (Ident n) v) ->
                let r = merge acc (collect v)
                in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (collect b) (NonEmptyArray.toArray bs)
            _ -> Array.foldl (\acc ch -> merge acc (collect ch)) { strs: Set.empty, shadowed: Set.empty } (exprChildren e)
      in merge fromOpt childRes
    info = collect rootBody
    eligible = Array.filter (\nm ->
      not (Set.member nm varyingVars)
        && not (Set.member nm info.shadowed)
        && not (Map.member nm reuseContext.knownAsciiStrVars)
        && (Set.member nm reuseContext.borrowedStrVars || map unwrapType (Map.lookup nm loopBound) == Just String)
    ) (Array.fromFoldable info.strs)
  in if Array.null eligible then { decls: "", reuse: reuseContext }
     else
       let entries = map (\nm -> Tuple nm ("__purust_ascii_" <> nm)) eligible
           decls = String.joinWith "" (map (\(Tuple nm av) -> "let " <> av <> ": bool = (" <> nm <> ").is_ascii();\n        ") entries)
       in { decls, reuse: reuseContext { knownAsciiStrVars = Map.union (Map.fromFoldable entries) reuseContext.knownAsciiStrVars } }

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
                  , acc.kind == UnboxedMaybeRef || acc.kind == UnboxedMaybe Any || acc.kind == UnboxedMaybeAdtRef innerAdt ->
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
            Abs ps b -> Array.any (\(Tuple m l) -> identOf m l == targetVar) (NonEmptyArray.toArray ps) || go b
            UncurriedAbs ps b -> Array.any (\(Tuple m l) -> identOf m l == targetVar) ps || go b
            UncurriedEffectAbs ps b -> Array.any (\(Tuple m l) -> identOf m l == targetVar) ps || go b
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
                    ADT tyName _ _ | not (isValueEnum valueEnums modName tyName) ->
                      let enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyName else "Purs_" <> modName <> "::" <> sanitizeIdent tyName
                          mbRef =
                            if Set.member varNm reuseContext.borrowedAdtVars then Just varNm
                            else if Set.member varNm reuseContext.borrowedRcAdtVars then Just ("(" <> varNm <> ").as_ref()")
                            else case Map.lookup varNm reuseContext.downcastAdtVars of
                              Just d | d.innerAdt == enumName -> Just d.refVar
                              _ -> case Map.lookup varNm bound of
                                Just ty ->
                                  let repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                                  in if repr == "std::rc::Rc<" <> enumName <> ">" then Just ("(" <> varNm <> ").as_ref()")
                                     else if repr == "crate::UnknownType" || repr == "purust_core::Value" then
                                       Just ((if Set.member varNm reuseContext.borrowedRefValVars then varNm else "(&" <> varNm <> ")") <> ".unwrap_class::<" <> enumName <> ">()")
                                     else Nothing
                                Nothing -> Nothing
                      in case mbRef of
                        Just refExpr -> [ Tuple varNm { varNm, modName, ctorName: cName, enumName, fieldTys: extractAllArgTypes ctorTy, refExpr } ]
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
rewriteDeadRecordBaseAccesses renames baseNm detachCandidates = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  noChange e = Just { expr: e, detached: Set.empty }

  go e@(NeutralExpr syntax) = case syntax of
    Accessor base (GetProp k)
      | localVarName base == Just baseNm ->
          if Set.member k detachCandidates then
            Just
              { expr: NeutralExpr (Local (Just (Ident ("__purust_upd_" <> fieldBase renames k))) (Level (-1)))
              , detached: Set.singleton k
              }
          else
            Just
              { expr: NeutralExpr (Accessor (NeutralExpr (Local (Just (Ident "_base")) (Level (-1)))) (GetProp k))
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
    LetRec _ _ _ ->
      if Set.member baseNm (freeVariables e) then Nothing else noChange e
    Abs _ _ ->
      if Set.member baseNm (freeVariables e) then Nothing else noChange e
    UncurriedAbs _ _ ->
      if Set.member baseNm (freeVariables e) then Nothing else noChange e
    UncurriedEffectAbs _ _ ->
      if Set.member baseNm (freeVariables e) then Nothing else noChange e

expandLocalFnCaptures
  :: forall r
   . Map String { captures :: Array String | r }
  -> Set String
  -> Set String
expandLocalFnCaptures localFns = go 0
  where
  go depth s
    | depth > 16 = s
    | otherwise =
        let expanded = Array.foldl (\acc v -> case Map.lookup v localFns of
              Just info -> Set.union acc (Set.fromFoldable info.captures)
              Nothing -> Set.insert v acc) Set.empty (Array.fromFoldable s)
        in if expanded == s then s else go (depth + 1) expanded

bodyMayThrowWith :: String -> Set String -> NeutralExpr -> Boolean
bodyMayThrowWith currentMod safeNames = go
  where
  isSafeName nm =
    Set.member nm safeNames
      || SCU.take 26 nm == "Control_Monad_ST_Internal_"
      || SCU.take 11 nm == "Effect_Ref_"
      || SCU.take 14 nm == "Data_Array_ST_"
      || SCU.take 18 nm == "Foreign_Object_ST_"
      || nm == "Foreign_Object__copyST"
      || nm == "Foreign_Object_thawST"
      || nm == "Foreign_Object_freezeST"
  go expr = case stripCodegenWrappers expr of
    NeutralExpr (EffectPure _) -> false
    NeutralExpr (PrimEffect _) -> false
    NeutralExpr (EffectDefer inner) -> go inner
    NeutralExpr (EffectBind _ _ v b) -> go v || go b
    NeutralExpr (Let mbId lvl v b) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in case stripEffectWrappers b of
        NeutralExpr (EffectBind _ _ ebVal ebCont)
          | localVarName (stripEffectWrappers ebVal) == Just nm
          , not (Set.member nm (freeVariables ebCont)) -> go v || go ebCont
        _ | localVarName b == Just nm -> go v
        _ -> go b
    NeutralExpr (LetRec _ _ b) -> go b
    NeutralExpr (Branch bs def) ->
      Array.any (\(Pair _ arm) -> go arm) (NonEmptyArray.toArray bs) || go def
    NeutralExpr (App fn args) ->
      let argsArr = NonEmptyArray.toArray args
          peelCbBody e = case stripCodegenWrappers e of
            NeutralExpr (Abs _ b) -> Just b
            NeutralExpr (Let _ _ _ b) -> peelCbBody b
            _ -> Nothing
      in case tailRecEffectCall currentMod fn argsArr of
        Just tr -> case peelCbBody tr.callback of
          Just cbBody -> go cbBody
          Nothing -> true
        Nothing -> case inlineEffectLoopCall currentMod fn argsArr of
          Just (InlineForLoop false _ _ b) -> case peelCbBody b of
            Just cbBody -> go cbBody
            Nothing -> true
          Just (InlineForeachLoop false _ b) -> case peelCbBody b of
            Just cbBody -> go cbBody
            Nothing -> true
          Just (InlineWhileLoop false c b) -> go c || go b
          _ -> case directCallName currentMod fn of
            Just nm -> not (isSafeName nm)
            Nothing -> case localVarName fn of
              Just nm -> not (Set.member nm safeNames)
              Nothing -> true
    NeutralExpr (UncurriedApp fn _) ->
      case localVarName fn of
        Just nm -> not (Set.member nm safeNames)
        Nothing -> true
    NeutralExpr (UncurriedEffectApp fn _) ->
      case directCallName currentMod fn of
        Just nm -> not (isSafeName nm)
        Nothing -> true
    NeutralExpr (Fail _) -> false
    _ -> true

-- Beta-apply top-level synthetic eta arguments directly into a singleton
-- `LetRec` helper (e.g. `let go = ... in go`, `let go = ... in go Nil`, or
-- `let go = ... in \x y -> ... go ...`) so `directSingletonLetRec` emits a
-- direct typed `fn` without allocating a `Thunk` or throwaway closure.
-- Branch-Eta Lifting for self-recursive top-level functions with
-- `prefixArity < totalArity` (e.g. `StateT`/`ExceptT` interpreters whose
-- branches each return a lambda `\s -> ...`). Pushes the trailing formal
-- parameters down to the branch leaves and flattens curried self-calls so
-- tail calls compile as a flat TCO `loop` with zero closure allocation.
tryBranchEtaLift
  :: String
  -> String
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Array ExprType
  -> NeutralExpr
  -> Maybe (Tuple (Array String) NeutralExpr)
tryBranchEtaLift currentMod identName rawIdentName aritiesMap globalClassFields argTypes expr =
  let
    totalN = Array.length argTypes
    prefixArity = leadingAbsArity expr
    remCount = totalN - prefixArity
  in if prefixArity <= 0 || remCount <= 0 || remCount > maxNativeFunctionArity then Nothing
     else case extractAbsParams prefixArity expr of
       Nothing -> Nothing
       Just (Tuple prefixParams body) ->
         let
           prefixTypes = Array.take prefixArity argTypes
           remTypes = Array.drop prefixArity argTypes
           remNames = Array.mapWithIndex (\i _ -> "__purust_eta_" <> show i) remTypes
           remNameSet = Set.fromFoldable remNames
           prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams prefixTypes))
           selfVar = NeutralExpr (Var (Qualified Nothing (Ident rawIdentName)))
           nameOf mbId lvl = case mbId of
             Just (Ident n) -> sanitizeIdent n
             Nothing -> "lvl_" <> show (unwrap lvl)

           peelCurried e = case stripCodegenWrappers e of
             NeutralExpr (App f as) ->
               let inner = peelCurried f
               in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
             other -> { head: other, args: [] }

           countSaturatedLocalUses targetName targetArity = go
             where
             combine xs = Array.foldl (\mbA x -> do
               a <- mbA
               b <- go x
               pure (a + b)
             ) (Just 0) xs
             go e@(NeutralExpr syn)
               | not (Set.member targetName (freeVariables e)) = Just 0
               | otherwise = case peelCurried e of
                   pa | localVarName pa.head == Just targetName && Array.length pa.args == targetArity ->
                     if Array.any (\a -> Set.member targetName (freeVariables a)) pa.args then Nothing
                     else Just 1
                   _ -> case syn of
                     Local mbId lvl | nameOf mbId lvl == targetName -> Nothing
                     Typed _ inner -> go inner
                     Syn.TypeApp inner _ -> go inner
                     App f as -> do
                       cf <- go f
                       ca <- combine (NonEmptyArray.toArray as)
                       pure (cf + ca)
                     UncurriedApp f as -> do
                       cf <- go f
                       ca <- combine as
                       pure (cf + ca)
                     UncurriedEffectApp f as -> do
                       cf <- go f
                       ca <- combine as
                       pure (cf + ca)
                     Branch bs def -> do
                       cb <- combine (Array.concatMap (\(Pair c b) -> [ c, b ]) (NonEmptyArray.toArray bs))
                       cd <- go def
                       pure (cb + cd)
                     Let mbId lvl v b -> do
                       cv <- go v
                       cb <- if nameOf mbId lvl == targetName then Just 0 else go b
                       pure (cv + cb)
                     EffectBind mbId lvl v b -> do
                       cv <- go v
                       cb <- if nameOf mbId lvl == targetName then Just 0 else go b
                       pure (cv + cb)
                     EffectPure inner -> go inner
                     EffectDefer inner -> go inner
                     Abs params b ->
                       let pNames = map (\(Tuple mbId lvl) -> nameOf mbId lvl) (NonEmptyArray.toArray params)
                       in if Array.elem targetName pNames then Just 0 else go b
                     CtorSaturated _ _ _ _ fs -> combine (map (\(Tuple _ v) -> v) fs)
                     Accessor base _ -> go base
                     Update base ps -> do
                       cb <- go base
                       cp <- combine (map (\(Prop _ v) -> v) ps)
                       pure (cb + cp)
                     PrimOp (Op1 _ a) -> go a
                     PrimOp (Op2 _ a b) -> (+) <$> go a <*> go b
                     Lit (LitArray xs) -> combine xs
                     Lit (LitRecord ps) -> combine (map (\(Prop _ v) -> v) ps)
                     _ -> Nothing

           flattenSelf :: Map.Map String (Array NeutralExpr) -> NeutralExpr -> NeutralExpr
           flattenSelf partialMap e@(NeutralExpr syn) = case peelCurried e of
             pa | directCallName currentMod pa.head == Just identName && Array.length pa.args == totalN ->
               let flatArgs = map (flattenSelf partialMap) pa.args
               in case NonEmptyArray.fromArray flatArgs of
                    Just nea -> NeutralExpr (App pa.head nea)
                    Nothing -> e
             pa | Just vName <- localVarName pa.head
                , Just pArgs <- Map.lookup vName partialMap
                , Array.length pa.args == remCount ->
               let flatArgs = map (flattenSelf partialMap) (pArgs <> pa.args)
               in case NonEmptyArray.fromArray flatArgs of
                    Just nea -> NeutralExpr (App selfVar nea)
                    Nothing -> e
             _ -> case syn of
               Typed ty inner -> NeutralExpr (Typed ty (flattenSelf partialMap inner))
               Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (flattenSelf partialMap inner) t)
               App f as -> NeutralExpr (App (flattenSelf partialMap f) (map (flattenSelf partialMap) as))
               UncurriedApp f as -> NeutralExpr (UncurriedApp (flattenSelf partialMap f) (map (flattenSelf partialMap) as))
               UncurriedEffectApp f as -> NeutralExpr (UncurriedEffectApp (flattenSelf partialMap f) (map (flattenSelf partialMap) as))
               Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (flattenSelf partialMap c) (flattenSelf partialMap b)) bs) (flattenSelf partialMap def))
               Let mbId lvl v b ->
                 let nm = nameOf mbId lvl
                 in NeutralExpr (Let mbId lvl (flattenSelf partialMap v) (flattenSelf (Map.delete nm partialMap) b))
               EffectBind mbId lvl v b ->
                 let nm = nameOf mbId lvl
                 in NeutralExpr (EffectBind mbId lvl (flattenSelf partialMap v) (flattenSelf (Map.delete nm partialMap) b))
               EffectPure inner -> NeutralExpr (EffectPure (flattenSelf partialMap inner))
               EffectDefer inner -> NeutralExpr (EffectDefer (flattenSelf partialMap inner))
               Abs params b ->
                 let nextMap = Array.foldl (\m (Tuple mbId lvl) -> Map.delete (nameOf mbId lvl) m) partialMap (NonEmptyArray.toArray params)
                 in NeutralExpr (Abs params (flattenSelf nextMap b))
               UncurriedAbs params b ->
                 let nextMap = Array.foldl (\m (Tuple mbId lvl) -> Map.delete (nameOf mbId lvl) m) partialMap params
                 in NeutralExpr (UncurriedAbs params (flattenSelf nextMap b))
               UncurriedEffectAbs params b ->
                 let nextMap = Array.foldl (\m (Tuple mbId lvl) -> Map.delete (nameOf mbId lvl) m) partialMap params
                 in NeutralExpr (UncurriedEffectAbs params (flattenSelf nextMap b))
               LetRec lvl bs b ->
                 let nextMap = Array.foldl (\m (Tuple (Ident n) _) -> Map.delete (sanitizeIdent n) m) partialMap (NonEmptyArray.toArray bs)
                 in NeutralExpr (LetRec lvl (map (\(Tuple i v) -> Tuple i (flattenSelf nextMap v)) bs) (flattenSelf nextMap b))
               CtorSaturated q t tn cn fs -> NeutralExpr (CtorSaturated q t tn cn (map (\(Tuple k v) -> Tuple k (flattenSelf partialMap v)) fs))
               Accessor base acc -> NeutralExpr (Accessor (flattenSelf partialMap base) acc)
               Update base ps -> NeutralExpr (Update (flattenSelf partialMap base) (map (\(Prop k v) -> Prop k (flattenSelf partialMap v)) ps))
               PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (flattenSelf partialMap a)))
               PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (flattenSelf partialMap a) (flattenSelf partialMap b)))
               PrimEffect pe -> NeutralExpr (PrimEffect (map (flattenSelf partialMap) pe))
               Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map (flattenSelf partialMap) xs)))
               Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (flattenSelf partialMap v)) ps)))
               _ -> e

           pushLeaves :: Map.Map String ExprType -> Map.Map String (Array NeutralExpr) -> NeutralExpr -> Maybe NeutralExpr
           pushLeaves curBound partialMap node = case stripCodegenWrappers node of
             NeutralExpr (Branch bs def) -> do
               bs' <- traverse (\(Pair c b) -> Pair (flattenSelf partialMap c) <$> pushLeaves curBound partialMap b) bs
               def' <- pushLeaves curBound partialMap def
               pure (NeutralExpr (Branch bs' def'))
             NeutralExpr (Let mbId lvl val inner) ->
               let lName = nameOf mbId lvl
               in if Set.member lName remNameSet then Nothing
                  else case peelCurried val of
                    pa | directCallName currentMod pa.head == Just identName
                       , Array.length pa.args == prefixArity
                       , countSaturatedLocalUses lName remCount inner == Just 1 ->
                         pushLeaves curBound (Map.insert lName pa.args partialMap) inner
                    _ ->
                      let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                      in map (NeutralExpr <<< Let mbId lvl (flattenSelf partialMap val))
                           (pushLeaves (Map.insert lName valTy curBound) (Map.delete lName partialMap) inner)
             NeutralExpr (Fail msg) -> Just (NeutralExpr (Fail msg))
             leaf -> case extractAbsParams remCount leaf of
               Just (Tuple leafParams leafBody)
                 | not (Array.any (\p -> Set.member p remNameSet) leafParams) ->
                     let leafTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound leaf
                         leafArgTys = extractAllArgTypes leafTy
                         innerPartial = Array.foldl (\m p -> Map.delete p m) partialMap leafParams
                         flatBody = flattenSelf innerPartial leafBody
                         typedArgs = Array.mapWithIndex (\i nm ->
                           let targetTy = fromMaybe (fromMaybe Any (Array.index remTypes i)) (Array.index leafArgTys i)
                           in NeutralExpr (Typed targetTy (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))
                         ) remNames
                         boundBody = Array.foldr (\(Tuple p argE) acc ->
                           if p == "_" then acc
                           else NeutralExpr (Let (Just (Ident p)) (Level (-1)) argE acc)
                         ) flatBody (Array.zip leafParams typedArgs)
                     in Just boundBody
               _ -> Nothing
         in map (\lifted -> Tuple (prefixParams <> remNames) lifted) (pushLeaves prefixBound Map.empty body)

-- Lift a self-recursive top-level function whose branches all return `k`
-- curried lambdas wrapping an `Effect` (e.g. `ReaderT r (StateT s Effect)`)
-- into a flat internal TCO `Effect` worker so recursive steps run in a loop
-- without allocating closures per iteration.
tryCurriedEffectWorker
  :: String
  -> String
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Array String
  -> Array ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe { extraCount :: Int, extraParams :: Array String, extraTypes :: Array ExprType, workerBody :: NeutralExpr }
tryCurriedEffectWorker currentMod identName _rawIdentName _aritiesMap _globalClassFields _bound prefixParams argTypes _retType body =
  let
    prefixArity = Array.length prefixParams
    nameOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    peelCurriedAbs acc e = case stripCodegenWrappers e of
      NeutralExpr (Abs params inner) ->
        let ps = map (\(Tuple mbId lvl) -> nameOf mbId lvl) (NonEmptyArray.toArray params)
        in peelCurriedAbs (acc <> ps) inner
      other -> { params: acc, body: other }
    peelCurriedAbsTyped acc e = case e of
      NeutralExpr (Typed ty inner) -> case stripCodegenWrappers inner of
        NeutralExpr (Abs params body') ->
          let argTys = extractAllArgTypes ty
              ps = Array.mapWithIndex (\i (Tuple mbId lvl) ->
                Tuple (nameOf mbId lvl) (fromMaybe Any (Array.index argTys i))
              ) (NonEmptyArray.toArray params)
          in peelCurriedAbsTyped (acc <> ps) body'
        _ -> peelCurriedAbsTyped acc inner
      NeutralExpr (Syn.TypeApp inner _) -> peelCurriedAbsTyped acc inner
      NeutralExpr (Abs params body') ->
        let ps = map (\(Tuple mbId lvl) -> Tuple (nameOf mbId lvl) Any) (NonEmptyArray.toArray params)
        in peelCurriedAbsTyped (acc <> ps) body'
      other -> { params: acc, body: other }
    peelCurriedApp e = case stripCodegenWrappers e of
      NeutralExpr (App f as) ->
        let inner = peelCurriedApp f
        in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
      other -> { head: other, args: [] }
    isEffectRet = case unwrapType _retType of
      Any -> true
      ADT _ [ "Effect", "Effect" ] _ -> true
      CoreFn.TypeApp (ADT _ [ "Effect", "Effect" ] _) _ -> true
      ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] _ -> true
      CoreFn.TypeApp (ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] _) _ -> true
      CoreFn.TypeApp (CoreFn.TypeApp (ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] _) _) _ -> true
      _ -> false
    leafDepth e = case stripCodegenWrappers e of
      NeutralExpr (Branch bs def) -> do
        ds <- traverse (\(Pair _ b) -> leafDepth b) (NonEmptyArray.toArray bs)
        dd <- leafDepth def
        let allDs = Array.snoc ds dd
        d0 <- Array.head allDs
        guard (Array.all (_ == d0) allDs)
        pure d0
      NeutralExpr (Let _ _ _ inner) -> leafDepth inner
      NeutralExpr (Fail _) -> Nothing
      leaf ->
        let info = peelCurriedAbs [] leaf
            k = Array.length info.params
        in if ((k >= 1 && k <= 4) || (k == 0 && isEffectRet)) && prefixArity + k <= maxNativeFunctionArity && isEffectNode info.body then Just k else Nothing
    isUnboxableScalarTy ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      _ -> false
    mergeScalarTy a b =
      if isUnboxableScalarTy a && unwrapType a == unwrapType b then unwrapType a else Any
    collectLeafExtraTypes e = case stripCodegenWrappers e of
      NeutralExpr (Branch bs def) ->
        Array.concatMap (\(Pair _ b) -> collectLeafExtraTypes b) (NonEmptyArray.toArray bs) <> collectLeafExtraTypes def
      NeutralExpr (Let _ _ _ inner) -> collectLeafExtraTypes inner
      leaf -> [ map (\(Tuple _ ty) -> ty) (peelCurriedAbsTyped [] leaf).params ]
  in case leafDepth body of
    Nothing -> Nothing
    Just extraCount ->
      let
        totalArity = prefixArity + extraCount
        extraParams = Array.mapWithIndex (\i _ -> "__purust_ew_" <> show i) (Array.replicate extraCount unit)
        extraSet = Set.fromFoldable extraParams
        allSaturated e@(NeutralExpr syn) = case peelCurriedApp e of
          pa | directCallName currentMod pa.head == Just identName ->
            Array.length pa.args == totalArity && Array.all allSaturated pa.args
          _ -> case syn of
            Var _ | directCallName currentMod e == Just identName -> false
            Abs _ _ -> not (mentionsSelf e)
            UncurriedAbs _ _ -> not (mentionsSelf e)
            UncurriedEffectAbs _ _ -> not (mentionsSelf e)
            _ -> Array.all allSaturated (exprChildren e)
        mentionsSelf e = case stripCodegenWrappers e of
          NeutralExpr (Var _) -> directCallName currentMod e == Just identName
          _ -> Array.any mentionsSelf (exprChildren e)
        flattenSelfCalls e@(NeutralExpr syn) = case peelCurriedApp e of
          pa | directCallName currentMod pa.head == Just identName && Array.length pa.args == totalArity ->
            case NonEmptyArray.fromArray (map flattenSelfCalls pa.args) of
              Just nea -> NeutralExpr (App pa.head nea)
              Nothing -> e
          _ -> case syn of
            Typed ty inner -> NeutralExpr (Typed ty (flattenSelfCalls inner))
            Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (flattenSelfCalls inner) t)
            App f as -> NeutralExpr (App (flattenSelfCalls f) (map flattenSelfCalls as))
            UncurriedApp f as -> NeutralExpr (UncurriedApp (flattenSelfCalls f) (map flattenSelfCalls as))
            UncurriedEffectApp f as -> NeutralExpr (UncurriedEffectApp (flattenSelfCalls f) (map flattenSelfCalls as))
            Branch bs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (flattenSelfCalls c) (flattenSelfCalls b)) bs) (flattenSelfCalls def))
            Let mbId lvl v b -> NeutralExpr (Let mbId lvl (flattenSelfCalls v) (flattenSelfCalls b))
            EffectBind mbId lvl v b -> NeutralExpr (EffectBind mbId lvl (flattenSelfCalls v) (flattenSelfCalls b))
            EffectPure inner -> NeutralExpr (EffectPure (flattenSelfCalls inner))
            EffectDefer inner -> NeutralExpr (EffectDefer (flattenSelfCalls inner))
            CtorSaturated q t tn cn fs -> NeutralExpr (CtorSaturated q t tn cn (map (\(Tuple k v) -> Tuple k (flattenSelfCalls v)) fs))
            Accessor base acc -> NeutralExpr (Accessor (flattenSelfCalls base) acc)
            Update base ps -> NeutralExpr (Update (flattenSelfCalls base) (map (\(Prop k v) -> Prop k (flattenSelfCalls v)) ps))
            PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (flattenSelfCalls a)))
            PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (flattenSelfCalls a) (flattenSelfCalls b)))
            PrimEffect pe -> NeutralExpr (PrimEffect (map flattenSelfCalls pe))
            Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map flattenSelfCalls xs)))
            Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (flattenSelfCalls v)) ps)))
            _ -> e
        computedExtraTypes0 =
          let allLeafTys = collectLeafExtraTypes body
          in Array.mapWithIndex (\i _ ->
               let tysAtI = Array.mapMaybe (\row -> Array.index row i) allLeafTys
               in case Array.uncons tysAtI of
                 Just { head, tail } ->
                   let merged = Array.foldl mergeScalarTy (if isUnboxableScalarTy head then unwrapType head else Any) tail
                   in merged
                 Nothing -> Any
             ) extraParams
        -- Refine `Any`-typed extra parameters to `Int` when every use of the
        -- parameter (via `Let`-aliases) is consistent with `Int` and at least
        -- one direct `Int` primop demands it (e.g. `StateT Int Effect`).
        inferIntExtraParam ep wb =
          let isIntOp1 op = case op of
                OpIntNegate -> true
                OpIntBitNot -> true
                _ -> false
              isIntOp2 op = case op of
                OpIntNum _ -> true
                OpIntOrd _ -> true
                OpIntBitAnd -> true
                OpIntBitOr -> true
                OpIntBitXor -> true
                OpIntBitShiftLeft -> true
                OpIntBitShiftRight -> true
                OpIntBitZeroFillShiftRight -> true
                _ -> false
              isIntOperand aliases e = case localVarName e of
                Just v -> Set.member v aliases
                Nothing -> false
              scan aliases e@(NeutralExpr syn) = case syn of
                Typed _ inner -> scan aliases inner
                Syn.TypeApp inner _ -> scan aliases inner
                PrimOp (Op1 op a) ->
                  let r = scan aliases a
                  in if isIntOp1 op && isIntOperand aliases a then r { sawInt = true }
                     else if not (isIntOp1 op) && isIntOperand aliases a then r { bad = true }
                     else r
                PrimOp (Op2 op a b) ->
                  let ra = scan aliases a
                      rb = scan aliases b
                      hit = isIntOperand aliases a || isIntOperand aliases b
                      base = { sawInt: ra.sawInt || rb.sawInt, bad: ra.bad || rb.bad }
                  in if isIntOp2 op && hit then base { sawInt = true }
                     else if not (isIntOp2 op) && hit then base { bad = true }
                     else base
                Accessor base _ ->
                  let r = scan aliases base
                  in if isIntOperand aliases base then r { bad = true } else r
                Update base ps ->
                  let rb = scan aliases base
                      rps = Array.foldl (\acc (Prop _ v) -> let rv = scan aliases v in { sawInt: acc.sawInt || rv.sawInt, bad: acc.bad || rv.bad }) rb ps
                  in if isIntOperand aliases base then rps { bad = true } else rps
                App fn args ->
                  let rf = scan aliases fn
                      ras = Array.foldl (\acc a -> let ra = scan aliases a in { sawInt: acc.sawInt || ra.sawInt, bad: acc.bad || ra.bad }) rf (NonEmptyArray.toArray args)
                  in if isIntOperand aliases fn then ras { bad = true } else ras
                Let mbId lvl v b ->
                  let nm = nameOf mbId lvl
                  in case localVarName v of
                    Just src | Set.member src aliases -> scan (Set.insert nm aliases) b
                    _ ->
                      let rv = scan aliases v
                          rb = scan (Set.delete nm aliases) b
                      in { sawInt: rv.sawInt || rb.sawInt, bad: rv.bad || rb.bad }
                EffectBind mbId lvl v b ->
                  let nm = nameOf mbId lvl
                      rv = scan aliases v
                      rb = scan (Set.delete nm aliases) b
                  in { sawInt: rv.sawInt || rb.sawInt, bad: rv.bad || rb.bad }
                Abs ps b ->
                  let sh = Set.fromFoldable (map (\(Tuple m l) -> nameOf m l) (NonEmptyArray.toArray ps))
                  in scan (Set.difference aliases sh) b
                UncurriedAbs ps b ->
                  let sh = Set.fromFoldable (map (\(Tuple m l) -> nameOf m l) ps)
                  in scan (Set.difference aliases sh) b
                UncurriedEffectAbs ps b ->
                  let sh = Set.fromFoldable (map (\(Tuple m l) -> nameOf m l) ps)
                  in scan (Set.difference aliases sh) b
                _ -> Array.foldl (\acc ch -> let rc = scan aliases ch in { sawInt: acc.sawInt || rc.sawInt, bad: acc.bad || rc.bad }) { sawInt: false, bad: false } (exprChildren e)
              res = scan (Set.singleton ep) wb
          in res.sawInt && not res.bad
        pushEffWith tys node = case stripCodegenWrappers node of
          NeutralExpr (Branch bs def) -> do
            bs' <- traverse (\(Pair c b) -> Pair (flattenSelfCalls c) <$> pushEffWith tys b) bs
            def' <- pushEffWith tys def
            pure (NeutralExpr (Branch bs' def'))
          NeutralExpr (Let mbId lvl v inner) ->
            let nm = nameOf mbId lvl
            in if Set.member nm extraSet then Nothing
               else map (NeutralExpr <<< Let mbId lvl (flattenSelfCalls v)) (pushEffWith tys inner)
          leaf ->
            let info = peelCurriedAbs [] leaf
            in if Array.length info.params /= extraCount || Array.any (\p -> Set.member p extraSet) info.params || not (isEffectNode info.body) then Nothing
               else
                 let flatBody = flattenSelfCalls info.body
                     argExprs = Array.zipWith (\ep ty -> NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident ep)) (Level (-1)))))) extraParams tys
                     boundBody = Array.foldr (\(Tuple p a) acc ->
                       if p == "_" then acc
                       else NeutralExpr (Let (Just (Ident p)) (Level (-1)) a acc)
                     ) flatBody (Array.zip info.params argExprs)
                 in Just boundBody
        computedExtraTypes = case pushEffWith computedExtraTypes0 body of
          Nothing -> computedExtraTypes0
          Just probeBody ->
            Array.zipWith (\ep ty ->
              if unwrapType ty == Any && inferIntExtraParam ep probeBody then Int else ty
            ) extraParams computedExtraTypes0
        pushEff = pushEffWith computedExtraTypes
        allTailSaturated hasSelf e = case stripCodegenWrappers e of
          NeutralExpr (Branch bs def) ->
            let condsOk = Array.all (\(Pair c _) -> not (mentionsSelf c)) (NonEmptyArray.toArray bs)
                arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray bs)) def
                armRes = map (allTailSaturated false) arms
            in if not condsOk || Array.any (\r -> not r.ok) armRes then { ok: false, found: false }
               else { ok: true, found: hasSelf || Array.any _.found armRes }
          NeutralExpr (Let _ _ v b) ->
            if mentionsSelf v then { ok: false, found: false } else allTailSaturated hasSelf b
          NeutralExpr (EffectBind _ _ v b) ->
            if mentionsSelf v then { ok: false, found: false } else allTailSaturated hasSelf b
          NeutralExpr (EffectDefer inner) -> allTailSaturated hasSelf inner
          _ -> case peelCurriedApp e of
            pa | directCallName currentMod pa.head == Just identName ->
              { ok: Array.length pa.args == totalArity && Array.all (not <<< mentionsSelf) pa.args, found: true }
            _ -> { ok: not (mentionsSelf e), found: hasSelf }
      in if Array.length argTypes == prefixArity then
           case pushEff body of
             Just workerBody
               | extraCount >= 1 && allSaturated workerBody ->
                   Just { extraCount, extraParams, extraTypes: computedExtraTypes, workerBody }
               | extraCount == 0
               , ts <- allTailSaturated false workerBody
               , ts.ok && ts.found ->
                   Just { extraCount, extraParams, extraTypes: computedExtraTypes, workerBody }
             _ -> Nothing
         else Nothing

inlineVirtualRecordLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineVirtualRecordLet currentMod letName letVal body =
  let
    litStr e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitString s)) -> Just s
      _ -> Nothing
    peel e = case stripCodegenWrappers e of
      NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
        Just "Record_Builder_copyRecord", [ base ] ->
          Just { base: Just base, ops: [] }
        Just "Record_Builder_unsafeInsert", [ kE, vE, inner ] | Just k <- litStr kE -> do
          p <- peel inner
          pure (p { ops = Array.snoc p.ops (VOpInsert k vE) })
        Just "Record_Builder_unsafeDelete", [ kE, inner ] | Just k <- litStr kE -> do
          p <- peel inner
          pure (p { ops = Array.snoc p.ops (VOpDelete k) })
        Just "Record_Builder_unsafeRename", [ fromE, toE, inner ] | Just fk <- litStr fromE, Just tk <- litStr toE -> do
          p <- peel inner
          pure (p { ops = Array.snoc p.ops (VOpRename fk tk) })
        Just "Record_Builder_unsafeModify", [ kE, fnE, inner ]
          | Just k <- litStr kE
          , NeutralExpr (Abs ps fBody) <- stripCodegenWrappers fnE
          , [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps -> do
              p <- peel inner
              pure (p { ops = Array.snoc p.ops (VOpModify k mbId lvl fBody) })
        _, _ -> Nothing
      NeutralExpr (UncurriedApp fn args) -> case directCallName currentMod fn, args of
        Just "Record_Unsafe_Union_unsafeUnionFn", [ firstE, secondE ]
          | NeutralExpr (Lit (LitRecord props)) <- stripCodegenWrappers firstE -> do
              p <- peel secondE
              let insOps = map (\(Prop k v) -> VOpInsert k v) props
              pure (p { ops = p.ops <> insOps })
        _, _ -> Nothing
      NeutralExpr (Update inner props) ->
        let innerP = fromMaybe { base: Just inner, ops: [] } (peel inner)
            insOps = map (\(Prop k v) -> VOpInsert k v) props
        in Just (innerP { ops = innerP.ops <> insOps })
      _ -> Nothing
  in case peel letVal of
    Just { base: Just baseExpr, ops }
      | not (Array.null ops)
      , Just baseVar <- localVarName baseExpr
      , baseVar /= letName ->
          let
            step st op = case op of
              VOpInsert k v -> Just (st { fields = Map.insert k (VFExpr v) st.fields, deleted = Set.delete k st.deleted })
              VOpDelete k -> Just (st { fields = Map.delete k st.fields, deleted = Set.insert k st.deleted })
              VOpRename fk tk ->
                case Map.lookup fk st.fields of
                  Just vf -> Just (st { fields = Map.insert tk vf (Map.delete fk st.fields), deleted = Set.insert fk (Set.delete tk st.deleted) })
                  Nothing ->
                    if Set.member fk st.deleted then Nothing
                    else Just (st { fields = Map.insert tk (VFBaseProp fk) st.fields, deleted = Set.insert fk (Set.delete tk st.deleted) })
              VOpModify k mbId lvl fBody ->
                let prevExpr = case Map.lookup k st.fields of
                      Just (VFExpr e) -> Just e
                      Just (VFBaseProp origK) -> Just (NeutralExpr (Accessor baseExpr (GetProp origK)))
                      Nothing -> if Set.member k st.deleted then Nothing else Just (NeutralExpr (Accessor baseExpr (GetProp k)))
                in map (\pe -> st { fields = Map.insert k (VFExpr (NeutralExpr (Let mbId lvl pe fBody))) st.fields }) prevExpr
          in case Array.foldl (\mbSt op -> mbSt >>= flip step op) (Just { fields: Map.empty, deleted: Set.empty }) ops of
            Nothing -> Nothing
            Just resolved ->
              let
                -- Collect all VFExpr fields into Let bindings (skipping pure literals which inline cleanly)
                exprFields = Array.mapMaybe (\(Tuple k vf) -> case vf of
                  VFExpr e -> Just { key: k, expr: e, var: "__vr_" <> sanitizeIdent letName <> "_" <> sanitizeIdent k }
                  VFBaseProp _ -> Nothing
                ) (Map.toUnfoldable resolved.fields :: Array (Tuple String VirtualField))
                isPureLit e = case stripCodegenWrappers e of
                  NeutralExpr (Lit (LitInt _)) -> true
                  NeutralExpr (Lit (LitNumber _)) -> true
                  NeutralExpr (Lit (LitBoolean _)) -> true
                  NeutralExpr (Lit (LitChar _)) -> true
                  NeutralExpr (Lit (LitString _)) -> true
                  _ -> false
                letBindings = Array.mapWithIndex (\idx ef ->
                  { key: ef.key, expr: ef.expr, var: ef.var, lvl: Level (-850 - idx), isLit: isPureLit ef.expr }
                ) exprFields
                letMap = Map.fromFoldable (map (\b -> Tuple b.key b) letBindings)
                -- Rewrite all `Accessor (Local letName) (GetProp k)` in `body`; fail if `letName` escapes or `baseVar` is shadowed
                rewriteBody e@(NeutralExpr syn) = case syn of
                  Typed ty inner -> case stripCodegenWrappers inner of
                    NeutralExpr (Accessor b (GetProp k)) | localVarName b == Just letName ->
                      map (\rep -> NeutralExpr (Typed ty rep)) (lookupField k)
                    _ -> map (\i' -> NeutralExpr (Typed ty i')) (rewriteBody inner)
                  Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (rewriteBody inner)
                  Accessor b (GetProp k) | localVarName b == Just letName -> lookupField k
                  Local mbId lvl ->
                    let nm = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                    in if nm == letName then Nothing else Just e
                  Var _ -> Just e
                  CtorDef _ _ _ _ -> Just e
                  PrimUndefined -> Just e
                  Fail _ -> Just e
                  Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse rewriteBody xs)
                  Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteBody v)) ps)
                  Lit _ -> Just e
                  Accessor b acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (rewriteBody b)
                  Update b ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> rewriteBody b <*> traverse (\(Prop k v) -> map (Prop k) (rewriteBody v)) ps
                  App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> rewriteBody fn <*> traverse rewriteBody args
                  UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> rewriteBody fn <*> traverse rewriteBody args
                  UncurriedEffectApp fn args -> (\f' as' -> NeutralExpr (UncurriedEffectApp f' as')) <$> rewriteBody fn <*> traverse rewriteBody args
                  PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (rewriteBody a)
                  PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> rewriteBody a <*> rewriteBody b
                  CtorSaturated q ct tn cn fields -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (rewriteBody v)) fields)
                  Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> rewriteBody c <*> rewriteBody b) pairs <*> rewriteBody def
                  Let lId lLvl lVal lBody ->
                    let nm = case lId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lLvl)
                    in if nm == letName then map (\v' -> NeutralExpr (Let lId lLvl v' lBody)) (rewriteBody lVal)
                       else if nm == baseVar then
                         if Set.member letName (freeVariables lBody) then Nothing
                         else map (\v' -> NeutralExpr (Let lId lLvl v' lBody)) (rewriteBody lVal)
                       else (\v' b' -> NeutralExpr (Let lId lLvl v' b')) <$> rewriteBody lVal <*> rewriteBody lBody
                  _ -> if not (Set.member letName (freeVariables e)) then Just e else Nothing
                lookupField k = case Map.lookup k letMap of
                  Just b ->
                    if b.isLit then Just b.expr
                    else Just (NeutralExpr (Local (Just (Ident b.var)) b.lvl))
                  Nothing -> case Map.lookup k resolved.fields of
                    Just (VFBaseProp origK) -> Just (NeutralExpr (Accessor baseExpr (GetProp origK)))
                    Just (VFExpr e) -> Just e
                    Nothing ->
                      if Set.member k resolved.deleted then Nothing
                      else Just (NeutralExpr (Accessor baseExpr (GetProp k)))
              in case rewriteBody body of
                Nothing -> Nothing
                Just rwBody ->
                  let nonLitBinds = Array.filter (not <<< _.isLit) letBindings
                      wrapped = Array.foldr (\b acc -> NeutralExpr (Let (Just (Ident b.var)) b.lvl b.expr acc)) rwBody nonLitBinds
                  in Just wrapped
    _ -> Nothing

inlineSingleStateTraverseLet :: String -> ReuseContext -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineSingleStateTraverseLet currentMod reuseContext letName letVal cont =
  case stripCodegenWrappers letVal of
    NeutralExpr (App head args)
      | NeutralExpr (Accessor dictBase (GetProp "traverse")) <- stripCodegenWrappers head
      , Just dictName <- directCallName currentMod dictBase
      , Map.member dictName reuseContext.localTraversables || dictName == "Data_Traversable_traversableArray"
      , [ appDict, fArg, xArg ] <- NonEmptyArray.toArray args
      , isStateIdAppExpr currentMod reuseContext appDict ->
          let pFvs = Set.unions [ freeVariables appDict, freeVariables fArg, freeVariables xArg ]
          in if Set.member letName pFvs then Nothing
             else case rewritePartialCalls 1 true letName pFvs head [ appDict, fArg, xArg ] cont of
               Just { count: 1, expr: rewritten } -> Just rewritten
               _ -> Nothing
    _ -> Nothing

-- | Bottom-up simplification of `Let` + tag-dispatch `Branch` trees before
-- | tail-call and borrow analyses on local recursive workers.
simplifyCtorLets :: Int -> NeutralExpr -> NeutralExpr
simplifyCtorLets depth e | depth <= 0 = e
simplifyCtorLets depth e@(NeutralExpr syn) = case syn of
  Typed ty inner -> NeutralExpr (Typed ty (simplifyCtorLets depth inner))
  Syn.TypeApp inner tys -> NeutralExpr (Syn.TypeApp (simplifyCtorLets depth inner) tys)
  Branch pairs def ->
    NeutralExpr (Branch (map (\(Pair c b) -> Pair c (simplifyCtorLets (depth - 1) b)) pairs) (simplifyCtorLets (depth - 1) def))
  Let mbId lvl v b ->
    let nm = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        v' = simplifyCtorLets (depth - 1) v
        b' = simplifyCtorLets (depth - 1) b
    in case inlineCtorBranchLet nm mbId lvl v' b' of
      Just fused -> simplifyCtorLets (depth - 1) fused
      Nothing -> NeutralExpr (Let mbId lvl v' b')
  _ -> e

-- | Single-constructor return-tag induction for a self-recursive worker:
-- | If every non-recursive return path of `f` constructs the same tag `T`,
-- | and every recursive call returns either directly or through an identity
-- | tag-check `let r = f(...) in if isTag T r then r else <returns T>`, then
-- | by induction `f` can never return any tag other than `T`. Rewriting the
-- | redundant check to direct `f(...)` unlocks tail-call loop optimization.
simplifySingleTagSelfLet :: String -> Int -> NeutralExpr -> NeutralExpr
simplifySingleTagSelfLet selfName arity root =
  let
    isSelfCall e = case stripCodegenWrappers e of
      NeutralExpr (App fn as) -> localVarName fn == Just selfName && NonEmptyArray.length as == arity
      NeutralExpr (UncurriedApp fn as) -> localVarName fn == Just selfName && Array.length as == arity
      _ -> false

    isIdentityCtorOf rName ctorNm e = case stripCodegenWrappers e of
      inner | localVarName inner == Just rName -> true
      NeutralExpr (CtorSaturated _ _ _ (Ident cn) fs)
        | cn == ctorNm && not (Array.null fs) ->
            Array.all (\(Tuple i (Tuple _ fVal)) -> case stripCodegenWrappers fVal of
              NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident fCn) _ fIdx)) ->
                fCn == ctorNm && fIdx == i && localVarName base == Just rName
              _ -> false
            ) (Array.mapWithIndex Tuple fs)
      _ -> false

    -- Collect all non-recursive return tags; return Nothing if any leaf has an
    -- unknown/non-constructor tag or incompatible self-call wrapper.
    collectTags :: NeutralExpr -> Maybe (Set.Set String)
    collectTags e = case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> Just Set.empty
      NeutralExpr (CtorSaturated _ _ _ (Ident cn) _) -> Just (Set.singleton cn)
      inner | isSelfCall inner -> Just Set.empty
      NeutralExpr (Branch pairs def) -> do
        pTags <- Array.foldl (\mbAcc (Pair _ arm) -> do
          acc <- mbAcc
          t <- collectTags arm
          pure (Set.union acc t)
        ) (Just Set.empty) (NonEmptyArray.toArray pairs)
        dTags <- collectTags def
        pure (Set.union pTags dTags)
      NeutralExpr (Let mbId lvl v b) ->
        let rName = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in case stripCodegenWrappers b of
          NeutralExpr (Branch pairs def) -> do
            dTags <- collectTags def
            Array.foldl (\mbAcc (Pair cond arm) -> do
              acc <- mbAcc
              case stripCodegenWrappers cond of
                NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
                  | localVarName scrut == Just rName && isIdentityCtorOf rName cn arm ->
                      pure (Set.insert cn acc)
                _ -> do
                  t <- collectTags arm
                  pure (Set.union acc t)
            ) (Just dTags) (NonEmptyArray.toArray pairs)
          _ -> if isSelfCall v then Nothing else collectTags b
      _ -> Nothing

    rewriteTag tag e@(NeutralExpr syn) = case syn of
      Typed ty inner -> NeutralExpr (Typed ty (rewriteTag tag inner))
      Syn.TypeApp inner tys -> NeutralExpr (Syn.TypeApp (rewriteTag tag inner) tys)
      Branch pairs def ->
        NeutralExpr (Branch (map (\(Pair c b) -> Pair c (rewriteTag tag b)) pairs) (rewriteTag tag def))
      Let mbId lvl v b ->
        let rName = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in if isSelfCall v then
             case stripCodegenWrappers b of
               NeutralExpr (Branch pairs _)
                 | Array.any (\(Pair cond arm) -> case stripCodegenWrappers cond of
                     NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut)) ->
                       cn == tag && localVarName scrut == Just rName && isIdentityCtorOf rName tag arm
                     _ -> false
                   ) (NonEmptyArray.toArray pairs) -> v
               _ -> NeutralExpr (Let mbId lvl v (rewriteTag tag b))
           else NeutralExpr (Let mbId lvl v (rewriteTag tag b))
      _ -> e
  in case collectTags root of
    Just tags -> case Array.fromFoldable tags of
      [ singleTag ] -> rewriteTag singleTag root
      _ -> root
    Nothing -> root

-- | Extract the body of `Data.Lazy.defer (\_ -> body)` when the Unit parameter
-- | is unused (also peeling outer `Let`s that do not capture `extraArgs`).
extractInlineLazyDeferBody :: String -> Array NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
extractInlineLazyDeferBody currentMod extraArgs expr = case stripCodegenWrappers expr of
  NeutralExpr (Let mbId lvl rhs inner) ->
    let nm = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
    in if Array.any (\a -> Set.member nm (freeVariables a)) extraArgs then Nothing
       else map (\b -> NeutralExpr (Let mbId lvl rhs b)) (extractInlineLazyDeferBody currentMod extraArgs inner)
  _ ->
    let Tuple fn args = collectAppSpine expr
    in case directCallName currentMod fn, args of
      Just "Data_Lazy_defer", [ thunk ] -> case stripCodegenWrappers thunk of
        NeutralExpr (Abs ps body)
          | [ Tuple mbP pLvl ] <- NonEmptyArray.toArray ps ->
              let pNm = case mbP of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap pLvl)
              in if Set.member pNm (freeVariables body) then Nothing else Just body
        _ -> Nothing
      _, _ -> Nothing

-- | Rewrite `Data.Lazy` dictionary operations (`bindLazy.bind`, `functorLazy.map`,
-- | `applyLazy.apply`, `applicativeLazy.pure`) into direct `Data.Lazy.defer`
-- | expressions so `force (defer ...)` and single-use lazy lets fuse without
-- | intermediate dictionary lookups, closures, or `Value::Class` boxing.
rewriteLazyDictApp
  :: String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> NeutralExpr
  -> Maybe NeutralExpr
rewriteLazyDictApp currentMod aritiesMap globalClassFields bound expr
  | currentMod == "Data_Lazy" = Nothing
  | otherwise =
      let
        Tuple fn args = collectAppSpine expr
        lazyTy = ADT "Lazy" [ "Data", "Lazy", "Lazy" ] [ Any ]
        deferVar = NeutralExpr (Var (Qualified (Just (ModuleName "Data.Lazy")) (Ident "defer")))
        forceVar = NeutralExpr (Var (Qualified (Just (ModuleName "Data.Lazy")) (Ident "force")))
        mkDefer inner =
          NeutralExpr (Typed lazyTy
            (NeutralExpr (App deferVar (NonEmptyArray.singleton
              (NeutralExpr (Typed (Func [ Unit ] Any)
                (NeutralExpr (Abs (NonEmptyArray.singleton (Tuple (Just (Ident "_")) (Level (-1)))) inner))))))))
        mkForce e = NeutralExpr (App forceVar (NonEmptyArray.singleton e))
        mkApp f xs = case NonEmptyArray.fromArray xs of
          Just nea -> NeutralExpr (App f nea)
          Nothing -> f
        isModPrefix modPrefix base e = case directCallName currentMod e of
          Just nm -> nm == (modPrefix <> base) || String.indexOf (Pattern (modPrefix <> base <> "__")) nm == Just 0
          Nothing -> false
        isLazyDict dictNm e = directCallName currentMod e == Just ("Data_Lazy_" <> dictNm)
        buildBind l f rest =
          let inner = case stripCodegenWrappers f of
                NeutralExpr (Abs ps fBody)
                  | [ Tuple mbP pLvl ] <- NonEmptyArray.toArray ps ->
                      let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields bound f
                          pTy = fromMaybe Any (Array.head (extractAllArgTypes fnTy))
                          forcedL = case pTy of
                            Any -> mkForce l
                            _ -> NeutralExpr (Typed pTy (mkForce l))
                      in NeutralExpr (Let mbP pLvl forcedL (mkForce fBody))
                _ -> mkForce (NeutralExpr (App f (NonEmptyArray.singleton (mkForce l))))
          in Just (mkApp (mkDefer inner) rest)
        buildMap f l rest =
          let inner = NeutralExpr (App f (NonEmptyArray.singleton (mkForce l)))
          in Just (mkApp (mkDefer inner) rest)
        buildApply lf la rest =
          let inner = NeutralExpr (App (mkForce lf) (NonEmptyArray.singleton (mkForce la)))
          in Just (mkApp (mkDefer inner) rest)
        buildPure x rest = Just (mkApp (mkDefer x) rest)
      in case stripCodegenWrappers fn of
        NeutralExpr (Accessor dict (GetProp "bind"))
          | isLazyDict "bindLazy" dict
          , Just l <- Array.index args 0
          , Just f <- Array.index args 1 -> buildBind l f (Array.drop 2 args)
        NeutralExpr (Accessor dict (GetProp "map"))
          | isLazyDict "functorLazy" dict
          , Just f <- Array.index args 0
          , Just l <- Array.index args 1 -> buildMap f l (Array.drop 2 args)
        NeutralExpr (Accessor dict (GetProp "apply"))
          | isLazyDict "applyLazy" dict
          , Just lf <- Array.index args 0
          , Just la <- Array.index args 1 -> buildApply lf la (Array.drop 2 args)
        NeutralExpr (Accessor dict (GetProp "pure"))
          | isLazyDict "applicativeLazy" dict
          , Just x <- Array.index args 0 -> buildPure x (Array.drop 1 args)
        _
          | isModPrefix "Control_Bind_" "bind" fn
          , Just dict <- Array.index args 0
          , isLazyDict "bindLazy" dict
          , Just l <- Array.index args 1
          , Just f <- Array.index args 2 -> buildBind l f (Array.drop 3 args)
          | isModPrefix "Data_Functor_" "map" fn
          , Just dict <- Array.index args 0
          , isLazyDict "functorLazy" dict
          , Just f <- Array.index args 1
          , Just l <- Array.index args 2 -> buildMap f l (Array.drop 3 args)
          | isModPrefix "Control_Apply_" "apply" fn
          , Just dict <- Array.index args 0
          , isLazyDict "applyLazy" dict
          , Just lf <- Array.index args 1
          , Just la <- Array.index args 2 -> buildApply lf la (Array.drop 3 args)
          | isModPrefix "Control_Applicative_" "pure" fn
          , Just dict <- Array.index args 0
          , isLazyDict "applicativeLazy" dict
          , Just x <- Array.index args 1 -> buildPure x (Array.drop 2 args)
          | otherwise -> Nothing

-- | Collapse `Data.Lazy.force (Data.Lazy.defer (\_ -> body)) extraArgs...`
-- | (including normalized `bindLazy`/`functorLazy`/`applyLazy`/`applicativeLazy`)
-- | directly to `body extraArgs...`.
rewriteLazyForceApp
  :: String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> NeutralExpr
  -> Maybe NeutralExpr
rewriteLazyForceApp currentMod aritiesMap globalClassFields bound expr =
  let Tuple fn args = collectAppSpine expr
  in case directCallName currentMod fn, Array.uncons args of
    Just "Data_Lazy_force", Just { head: lArg, tail: extraArgs } ->
      let lNorm = fromMaybe lArg (rewriteLazyDictApp currentMod aritiesMap globalClassFields bound lArg)
      in map (\body -> case NonEmptyArray.fromArray extraArgs of
           Just nea -> NeutralExpr (App body nea)
           Nothing -> body) (extractInlineLazyDeferBody currentMod extraArgs lNorm)
    _, _ -> Nothing

-- | Single-use pure Lazy thunk fusion inside a memoizing outer `Data.Lazy.defer`.
-- | If `let x = <pureLazyThunk> in body` only uses `x` syntactically once,
-- | strictly as `Data.Lazy.force x` inside a `Data.Lazy.defer (\_ -> ...)`,
-- | then `x` cannot escape and its thunk evaluates at most once; substituting
-- | `x` eliminates intermediate Lazy cells and closures soundly.
inlineSingleUseLazyLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineSingleUseLazyLet currentMod targetName val body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    isModPrefix modPrefix base e = case directCallName currentMod e of
      Just nm -> nm == (modPrefix <> base) || String.indexOf (Pattern (modPrefix <> base <> "__")) nm == Just 0
      Nothing -> false

    isLazyDict dictNm e = directCallName currentMod e == Just ("Data_Lazy_" <> dictNm)

    isPureLazyThunk e = case stripCodegenWrappers e of
      NeutralExpr (Let _ _ rhs inner) -> isPureLazyThunk rhs && isPureLazyThunk inner
      _ ->
        if isJust (extractInlineLazyDeferBody currentMod [] e) then true
        else
          let Tuple fn args = collectAppSpine e
          in case stripCodegenWrappers fn of
            NeutralExpr (Accessor dict (GetProp "bind"))
              | isLazyDict "bindLazy" dict, [ l, _ ] <- args -> isPureLazyThunk l
            NeutralExpr (Accessor dict (GetProp "map"))
              | isLazyDict "functorLazy" dict, [ _, l ] <- args -> isPureLazyThunk l
            NeutralExpr (Accessor dict (GetProp "apply"))
              | isLazyDict "applyLazy" dict, [ lf, la ] <- args -> isPureLazyThunk lf && isPureLazyThunk la
            _
              | isModPrefix "Control_Bind_" "bind" fn
              , [ dict, l, _ ] <- args, isLazyDict "bindLazy" dict -> isPureLazyThunk l
              | isModPrefix "Data_Functor_" "map" fn
              , [ dict, _, l ] <- args, isLazyDict "functorLazy" dict -> isPureLazyThunk l
              | isModPrefix "Control_Apply_" "apply" fn
              , [ dict, lf, la ] <- args, isLazyDict "applyLazy" dict -> isPureLazyThunk lf && isPureLazyThunk la
              | otherwise -> false

    valFrees = freeVariables val
    combine u1 u2 = { safeForces: u1.safeForces + u2.safeForces, unsafe: u1.unsafe || u2.unsafe }
    emptyU = { safeForces: 0, unsafe: false }
    unsafeU = { safeForces: 0, unsafe: true }

    countUsage inDefer shadowed e = case stripCodegenWrappers e of
      NeutralExpr (Local mbId lvl) ->
        if identOf mbId lvl == targetName then unsafeU else emptyU
      NeutralExpr (Let mbId lvl rhs inner) ->
        let nm = identOf mbId lvl
            ru = countUsage inDefer shadowed rhs
            iu = if nm == targetName then emptyU else countUsage inDefer (Set.insert nm shadowed) inner
        in combine ru iu
      NeutralExpr (EffectBind mbId lvl rhs inner) ->
        let nm = identOf mbId lvl
            ru = countUsage inDefer shadowed rhs
            iu = if nm == targetName then emptyU else countUsage inDefer (Set.insert nm shadowed) inner
        in combine ru iu
      NeutralExpr (App _ _) ->
        let Tuple fn args = collectAppSpine e
        in if directCallName currentMod fn == Just "Data_Lazy_force" then
             case Array.uncons args of
               Just { head, tail } | localVarName head == Just targetName ->
                 let captured = not (Set.isEmpty (Set.intersection shadowed valFrees))
                     here = if not captured then { safeForces: 1, unsafe: false } else unsafeU
                 in Array.foldl (\acc a -> combine acc (countUsage inDefer shadowed a)) here tail
               _ ->
                 Array.foldl (\acc a -> combine acc (countUsage inDefer shadowed a)) (countUsage inDefer shadowed fn) args
           else if directCallName currentMod fn == Just "Data_Lazy_defer" then
             case args of
               [ thunk ] -> case stripCodegenWrappers thunk of
                 NeutralExpr (Abs ps inner)
                   | [ Tuple mbP pLvl ] <- NonEmptyArray.toArray ps ->
                       let pNm = identOf mbP pLvl
                       in if Set.member pNm (freeVariables inner) then countUsage false shadowed thunk
                          else if pNm == targetName then emptyU
                          else countUsage true (Set.insert pNm shadowed) inner
                 _ -> countUsage false shadowed thunk
               _ -> Array.foldl (\acc a -> combine acc (countUsage inDefer shadowed a)) emptyU args
           else
             Array.foldl (\acc a -> combine acc (countUsage inDefer shadowed a)) (countUsage inDefer shadowed fn) args
      NeutralExpr (Abs ps inner) ->
        if Array.any (\(Tuple mbP pLvl) -> identOf mbP pLvl == targetName) (NonEmptyArray.toArray ps) then emptyU
        else if Set.member targetName (freeVariables inner) then unsafeU else emptyU
      NeutralExpr (UncurriedAbs ps inner) ->
        if Array.any (\(Tuple mbP pLvl) -> identOf mbP pLvl == targetName) ps then emptyU
        else if Set.member targetName (freeVariables inner) then unsafeU else emptyU
      NeutralExpr (UncurriedEffectAbs ps inner) ->
        if Array.any (\(Tuple mbP pLvl) -> identOf mbP pLvl == targetName) ps then emptyU
        else if Set.member targetName (freeVariables inner) then unsafeU else emptyU
      NeutralExpr (EffectDefer inner) ->
        if Set.member targetName (freeVariables inner) then unsafeU else emptyU
      NeutralExpr (LetRec _ _ _) ->
        if Set.member targetName (freeVariables e) then unsafeU else emptyU
      NeutralExpr syn ->
        Array.foldl (\acc ch -> combine acc (countUsage inDefer shadowed ch)) emptyU (Array.fromFoldable syn)

    substLocal e@(NeutralExpr syn) = case syn of
      Local mbId lvl | identOf mbId lvl == targetName -> val
      Typed ty inner -> NeutralExpr (Typed ty (substLocal inner))
      Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (substLocal inner) t)
      Let mbId lvl rhs inner ->
        let rhs' = substLocal rhs
            inner' = if identOf mbId lvl == targetName then inner else substLocal inner
        in NeutralExpr (Let mbId lvl rhs' inner')
      EffectBind mbId lvl rhs inner ->
        let rhs' = substLocal rhs
            inner' = if identOf mbId lvl == targetName then inner else substLocal inner
        in NeutralExpr (EffectBind mbId lvl rhs' inner')
      Abs ps inner ->
        if Array.any (\(Tuple mbP pLvl) -> identOf mbP pLvl == targetName) (NonEmptyArray.toArray ps) then e
        else NeutralExpr (Abs ps (substLocal inner))
      UncurriedAbs ps inner ->
        if Array.any (\(Tuple mbP pLvl) -> identOf mbP pLvl == targetName) ps then e
        else NeutralExpr (UncurriedAbs ps (substLocal inner))
      UncurriedEffectAbs ps inner ->
        if Array.any (\(Tuple mbP pLvl) -> identOf mbP pLvl == targetName) ps then e
        else NeutralExpr (UncurriedEffectAbs ps (substLocal inner))
      LetRec l bs inner ->
        let shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetName) (NonEmptyArray.toArray bs)
        in if shadowed then e
           else NeutralExpr (LetRec l (map (\(Tuple mbId rhs) -> Tuple mbId (substLocal rhs)) bs) (substLocal inner))
      _ -> NeutralExpr (map substLocal syn)
  in if not (isPureLazyThunk val) then Nothing
     else
       let usage = countUsage false Set.empty body
       in if not usage.unsafe && usage.safeForces == 1 then
            Just (substLocal body)
          else Nothing

-- | Inline a small same-module ADT-returning helper directly into a tag-dispatch
-- | `Let` RHS (with alpha-renamed local binders) and fuse via `inlineCtorBranchLet`.
inlineLocalCtorHelperLet
  :: String
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> String
  -> Maybe Ident
  -> Level
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe NeutralExpr
inlineLocalCtorHelperLet currentMod helpers targetName targetMbId targetLvl val cont =
  let
    isTagBranchOnTarget = case stripCodegenWrappers cont of
      NeutralExpr (Branch pairs _) ->
        Array.all (\(Pair cond _) -> case stripCodegenWrappers cond of
          NeutralExpr (PrimOp (Op1 (OpIsTag _) scrut)) -> localVarName scrut == Just targetName
          _ -> false) (NonEmptyArray.toArray pairs)
      _ -> false
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    alphaPrefix = "__purust_ch_" <> targetName <> "_"
    alphaRename env e@(NeutralExpr syn) = case syn of
      Local mbId lvl ->
        let nm = identOf mbId lvl
        in case Map.lookup nm env of
          Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-960)))
          Nothing -> e
      Typed ty inner -> NeutralExpr (Typed ty (alphaRename env inner))
      Syn.TypeApp inner ts -> NeutralExpr (Syn.TypeApp (alphaRename env inner) ts)
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = alphaPrefix <> nm
            v' = alphaRename env v
            b' = alphaRename (Map.insert nm fresh env) b
        in NeutralExpr (Let (Just (Ident fresh)) (Level (-961)) v' b')
      EffectBind mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = alphaPrefix <> nm
            v' = alphaRename env v
            b' = alphaRename (Map.insert nm fresh env) b
        in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-961)) v' b')
      Abs ps b ->
        let env' = Array.foldl (\acc (Tuple m l) -> Map.delete (identOf m l) acc) env (NonEmptyArray.toArray ps)
        in NeutralExpr (Abs ps (alphaRename env' b))
      UncurriedAbs ps b ->
        let env' = Array.foldl (\acc (Tuple m l) -> Map.delete (identOf m l) acc) env ps
        in NeutralExpr (UncurriedAbs ps (alphaRename env' b))
      UncurriedEffectAbs ps b ->
        let env' = Array.foldl (\acc (Tuple m l) -> Map.delete (identOf m l) acc) env ps
        in NeutralExpr (UncurriedEffectAbs ps (alphaRename env' b))
      LetRec l bs b ->
        let env' = Array.foldl (\acc (Tuple (Ident n) _) -> Map.delete (sanitizeIdent n) acc) env (NonEmptyArray.toArray bs)
        in NeutralExpr (LetRec l (map (\(Tuple n v) -> Tuple n (alphaRename env' v)) bs) (alphaRename env' b))
      _ -> NeutralExpr (map (alphaRename env) syn)
  in if not isTagBranchOnTarget then Nothing
     else case collectAppSpine val of
       Tuple fn argsArr
         | not (Array.null argsArr)
         , Just fnNm <- directCallName currentMod fn
         , Just h <- Map.lookup fnNm helpers
         , Array.length argsArr == Array.length h.params ->
             let paramMap = Map.fromFoldable (Array.mapWithIndex (\i p -> Tuple p (alphaPrefix <> "p" <> show i)) h.params)
                 renamedBody = alphaRename paramMap h.body
                 inlinedVal = Array.foldr (\(Tuple i (Tuple p arg)) acc ->
                   let fresh = alphaPrefix <> "p" <> show i
                       expTy = fromMaybe Any (Array.index h.argTypes i)
                       typedArg = case expTy of
                         Any -> arg
                         _ -> NeutralExpr (Typed expTy arg)
                   in if p == "_" then NeutralExpr (Let (Just (Ident ("__purust_ch_disc_" <> show i))) (Level (-962)) typedArg acc)
                      else NeutralExpr (Let (Just (Ident fresh)) (Level (-960)) typedArg acc)
                 ) renamedBody (Array.mapWithIndex Tuple (Array.zip h.params argsArr))
             in inlineCtorBranchLet targetName targetMbId targetLvl inlinedVal cont
       _ -> Nothing

-- | Eliminate single-constructor ADT allocations (such as `Tuple` in `StateT`/
-- | `ReaderT`/`WriterT` over `Effect`) returned at the leaves of an `EffectBind`
-- | when the continuation only projects a single field of the bound result.
simplifyEffectBindCtorProj
  :: String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { newName :: String, newVal :: NeutralExpr, newBody :: NeutralExpr }
simplifyEffectBindCtorProj targetName realVal body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    isSafePureEff e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Var _) -> true
      NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.all (\(Tuple _ v) -> isSafePureEff v) fs
      NeutralExpr (PrimOp (Op1 _ a)) -> isSafePureEff a
      NeutralExpr (PrimOp (Op2 OpArrayIndex _ _)) -> false
      NeutralExpr (PrimOp (Op2 _ a b)) -> isSafePureEff a && isSafePureEff b
      _ -> false

    mergeSpec :: Maybe (Tuple String Int) -> Maybe (Tuple String Int) -> Maybe (Maybe (Tuple String Int))
    mergeSpec Nothing b = Just b
    mergeSpec a Nothing = Just a
    mergeSpec (Just x) (Just y) = if x == y then Just (Just x) else Nothing

    findSingleField e@(NeutralExpr syn)
      | not (Set.member targetName (freeVariables e)) = Just Nothing
      | otherwise = case syn of
          Typed _ inner -> findSingleField inner
          Syn.TypeApp inner _ -> findSingleField inner
          Accessor base (GetCtorField _ _ _ (Ident cNm) _ idx)
            | localVarName base == Just targetName -> Just (Just (Tuple cNm idx))
          Local mbId lvl -> if identOf mbId lvl == targetName then Nothing else Just Nothing
          Let mbId lvl v b -> do
            rv <- findSingleField v
            if identOf mbId lvl == targetName then Just rv
            else do
              rb <- findSingleField b
              mergeSpec rv rb
          EffectBind mbId lvl v b -> do
            rv <- findSingleField v
            if identOf mbId lvl == targetName then Just rv
            else do
              rb <- findSingleField b
              mergeSpec rv rb
          Abs ps b ->
            if Array.any (\(Tuple m l) -> identOf m l == targetName) (NonEmptyArray.toArray ps) then Just Nothing
            else findSingleField b
          UncurriedAbs ps b ->
            if Array.any (\(Tuple m l) -> identOf m l == targetName) ps then Just Nothing
            else findSingleField b
          UncurriedEffectAbs ps b ->
            if Array.any (\(Tuple m l) -> identOf m l == targetName) ps then Just Nothing
            else findSingleField b
          LetRec _ bs b ->
            if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetName) (NonEmptyArray.toArray bs) then Just Nothing
            else Array.foldl (\mbA ch -> mbA >>= \a -> findSingleField ch >>= \c -> mergeSpec a c) (findSingleField b) (map (\(Tuple _ v) -> v) (NonEmptyArray.toArray bs))
          _ -> Array.foldl (\mbA ch -> mbA >>= \a -> findSingleField ch >>= \c -> mergeSpec a c) (Just Nothing) (Array.fromFoldable syn)

    rewriteVal ctorNm fieldIdx = go 12
      where
      go depth e
        | depth <= 0 = Nothing
        | otherwise = case e of
            NeutralExpr (Typed _ inner) -> go depth inner
            NeutralExpr (Syn.TypeApp inner _) -> go depth inner
            NeutralExpr (EffectDefer inner) -> go depth inner
            NeutralExpr (Fail _) -> Just e
            NeutralExpr (EffectPure inner) -> case stripCodegenWrappers inner of
              NeutralExpr (CtorSaturated _ _ _ (Ident cn) fs)
                | cn == ctorNm
                , Just (Tuple _ kept) <- Array.index fs fieldIdx
                , Array.all (\(Tuple i (Tuple _ fVal)) -> i == fieldIdx || isSafePureEff fVal) (Array.mapWithIndex Tuple fs) ->
                    Just (NeutralExpr (EffectPure kept))
              NeutralExpr (App cFn cArgs)
                | NeutralExpr (Var (Qualified _ (Ident cn))) <- stripCodegenWrappers cFn
                , cn == ctorNm
                , argsArr <- NonEmptyArray.toArray cArgs
                , Just kept <- Array.index argsArr fieldIdx
                , Array.all (\(Tuple i fVal) -> i == fieldIdx || isSafePureEff fVal) (Array.mapWithIndex Tuple argsArr) ->
                    Just (NeutralExpr (EffectPure kept))
              _ -> Nothing
            NeutralExpr (Branch pairs def) -> do
              pairs' <- traverse (\(Pair c arm) -> Pair c <$> go (depth - 1) arm) pairs
              def' <- case stripCodegenWrappers def of
                NeutralExpr (Fail _) -> Just def
                _ -> go (depth - 1) def
              Just (NeutralExpr (Branch pairs' def'))
            NeutralExpr (Let mId l v b) -> map (NeutralExpr <<< Let mId l v) (go (depth - 1) b)
            NeutralExpr (EffectBind mId l v b) -> map (NeutralExpr <<< EffectBind mId l v) (go (depth - 1) b)
            NeutralExpr (App _ _) ->
              let Tuple headFn allArgs = collectAppSpine e
                  peelAndRewrite remArgs cur = case stripCodegenWrappers cur of
                    NeutralExpr (Abs ps inner) ->
                      let psArr = NonEmptyArray.toArray ps
                          n = Array.length psArr
                      in if Array.length remArgs >= n then
                           let nextRem = Array.drop n remArgs
                           in if Array.null nextRem then map (NeutralExpr <<< Abs ps) (go (depth - 1) inner)
                              else map (NeutralExpr <<< Abs ps) (peelAndRewrite nextRem inner)
                         else Nothing
                    _ -> Nothing
              in case peelAndRewrite allArgs headFn, NonEmptyArray.fromArray allArgs of
                Just newAbs, Just nea -> Just (NeutralExpr (App newAbs nea))
                _, _ -> Nothing
            NeutralExpr (UncurriedApp fn args) -> case stripCodegenWrappers fn of
              NeutralExpr (UncurriedAbs ps inner)
                | Array.length ps == Array.length args ->
                    map (\inner' -> NeutralExpr (UncurriedApp (NeutralExpr (UncurriedAbs ps inner')) args)) (go (depth - 1) inner)
              _ -> Nothing
            _ -> Nothing

    rewriteBody ctorNm fieldIdx newName = go
      where
      newVar = NeutralExpr (Local (Just (Ident newName)) (Level (-955)))
      go e@(NeutralExpr syn)
        | not (Set.member targetName (freeVariables e)) = e
        | otherwise = case syn of
            Accessor base (GetCtorField _ _ _ (Ident cn) _ j)
              | localVarName base == Just targetName && cn == ctorNm && j == fieldIdx -> newVar
            Let mbId lvl v b ->
              let b' = if identOf mbId lvl == targetName then b else go b
              in NeutralExpr (Let mbId lvl (go v) b')
            EffectBind mbId lvl v b ->
              let b' = if identOf mbId lvl == targetName then b else go b
              in NeutralExpr (EffectBind mbId lvl (go v) b')
            Abs ps b ->
              if Array.any (\(Tuple m l) -> identOf m l == targetName) (NonEmptyArray.toArray ps) then e
              else NeutralExpr (Abs ps (go b))
            UncurriedAbs ps b ->
              if Array.any (\(Tuple m l) -> identOf m l == targetName) ps then e
              else NeutralExpr (UncurriedAbs ps (go b))
            UncurriedEffectAbs ps b ->
              if Array.any (\(Tuple m l) -> identOf m l == targetName) ps then e
              else NeutralExpr (UncurriedEffectAbs ps (go b))
            LetRec l bs b ->
              if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetName) (NonEmptyArray.toArray bs) then e
              else NeutralExpr (LetRec l (map (\(Tuple i v) -> Tuple i (go v)) bs) (go b))
            _ -> NeutralExpr (map go syn)
  in do
    mbField <- findSingleField body
    Tuple ctorNm fieldIdx <- mbField
    let newName = "__eb_f_" <> targetName
    guard (not (Set.member newName (freeVariables body)) && not (Set.member newName (boundNames body)))
    newVal <- rewriteVal ctorNm fieldIdx realVal
    pure { newName, newVal, newBody: rewriteBody ctorNm fieldIdx newName body }

inlineLocalRecordHelperProp
  :: String
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, props :: Map.Map String NeutralExpr }
  -> NeutralExpr
  -> String
  -> Maybe NeutralExpr
inlineLocalRecordHelperProp currentMod helpers base fieldKey =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    alphaRename env e@(NeutralExpr syn) = case syn of
      Local mbId lvl ->
        let nm = identOf mbId lvl
        in case Map.lookup nm env of
          Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-966)))
          Nothing -> e
      Typed ty inner -> NeutralExpr (Typed ty (alphaRename env inner))
      Syn.TypeApp inner ts -> NeutralExpr (Syn.TypeApp (alphaRename env inner) ts)
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = "__purust_rh_l_" <> nm
        in NeutralExpr (Let (Just (Ident fresh)) (Level (-967)) (alphaRename env v) (alphaRename (Map.insert nm fresh env) b))
      Abs ps b ->
        let env' = Array.foldl (\acc (Tuple m l) -> Map.delete (identOf m l) acc) env (NonEmptyArray.toArray ps)
        in NeutralExpr (Abs ps (alphaRename env' b))
      UncurriedAbs ps b ->
        let env' = Array.foldl (\acc (Tuple m l) -> Map.delete (identOf m l) acc) env ps
        in NeutralExpr (UncurriedAbs ps (alphaRename env' b))
      UncurriedEffectAbs ps b ->
        let env' = Array.foldl (\acc (Tuple m l) -> Map.delete (identOf m l) acc) env ps
        in NeutralExpr (UncurriedEffectAbs ps (alphaRename env' b))
      LetRec l bs b ->
        let env' = Array.foldl (\acc (Tuple (Ident n) _) -> Map.delete (sanitizeIdent n) acc) env (NonEmptyArray.toArray bs)
        in NeutralExpr (LetRec l (map (\(Tuple n v) -> Tuple n (alphaRename env' v)) bs) (alphaRename env' b))
      _ -> NeutralExpr (map (alphaRename env) syn)
    onlyCalledDirectly targetVar = go
      where
      go e@(NeutralExpr syn) =
        if not (Set.member targetVar (freeVariables e)) then true
        else case syn of
          Typed _ inner -> go inner
          Syn.TypeApp inner _ -> go inner
          App fn args
            | localVarName fn == Just targetVar && NonEmptyArray.length args == 1 ->
                Array.all go (NonEmptyArray.toArray args)
          Local _ _ -> false
          _ -> Array.all go (exprChildren e)
    betaInlineUnary targetVar pName absBody = go
      where
      go e@(NeutralExpr syn) =
        if not (Set.member targetVar (freeVariables e)) then e
        else case syn of
          Typed ty inner -> NeutralExpr (Typed ty (go inner))
          Syn.TypeApp inner ts -> NeutralExpr (Syn.TypeApp (go inner) ts)
          App fn args
            | localVarName fn == Just targetVar
            , [ callArg ] <- NonEmptyArray.toArray args ->
                let freshP = "__purust_rh_a_" <> pName
                    renamedAbs = alphaRename (Map.singleton pName freshP) absBody
                in NeutralExpr (Let (Just (Ident freshP)) (Level (-968)) (go callArg) renamedAbs)
          _ -> NeutralExpr (map go syn)
  in case collectAppSpine base of
    Tuple fn argsArr
      | not (Array.null argsArr)
      , Just fnNm <- directCallName currentMod fn
      , Just h <- Map.lookup fnNm helpers
      , Array.length argsArr == Array.length h.params
      , Just fieldExpr <- Map.lookup fieldKey h.props ->
          let paramNames = Array.mapWithIndex (\i _ -> "__purust_rh_p_" <> show i) h.params
              paramMap = Map.fromFoldable (Array.zip h.params paramNames)
              renamedField = alphaRename paramMap fieldExpr
              -- Beta-reduce unary lambda arguments passed to higher-order record helpers
              Tuple betaField inlinedIdxs = Array.foldl (\(Tuple curExpr doneSet) (Tuple i arg) ->
                let freshP = "__purust_rh_p_" <> show i
                in case stripCodegenWrappers arg of
                  NeutralExpr (Abs absPs absBody)
                    | [ Tuple mbAp lAp ] <- NonEmptyArray.toArray absPs
                    , Set.member freshP (freeVariables curExpr)
                    , onlyCalledDirectly freshP curExpr ->
                        let apNm = identOf mbAp lAp
                        in Tuple (betaInlineUnary freshP apNm absBody curExpr) (Set.insert i doneSet)
                  _ -> Tuple curExpr doneSet
              ) (Tuple renamedField Set.empty) (Array.mapWithIndex Tuple argsArr)
              fvs = freeVariables betaField
              wrapped = Array.foldr (\(Tuple i arg) acc ->
                let freshP = "__purust_rh_p_" <> show i
                    expTy = fromMaybe Any (Array.index h.argTypes i)
                    typedArg = case expTy of
                      Any -> arg
                      _ -> NeutralExpr (Typed expTy arg)
                in if Set.member i inlinedIdxs || not (Set.member freshP fvs) then acc
                   else NeutralExpr (Let (Just (Ident freshP)) (Level (-965 - i)) typedArg acc)
              ) betaField (Array.mapWithIndex Tuple argsArr)
          in Just wrapped
    _ -> Nothing
