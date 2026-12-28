-- | Inlining of local record-builder helper projections (`(mkRec args).field`).
module Purust.CodeGen.Expr.RecordHelperInline
  ( inlineLocalRecordHelperProp
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.TypeRepr (exprChildren, stripCodegenWrappers, directCallName, localVarName, freeVariables, sanitizeIdent)
import Purust.CodeGen.Ir.Core (collectAppSpine)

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
    renameParam (Tuple m l) =
      let nm = identOf m l
      in if nm == "_" then { nm, fresh: "_", p: Tuple m l }
         else let fresh = "__purust_rh_l_" <> nm in { nm, fresh, p: Tuple (Just (Ident fresh)) (Level (-967)) }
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
      EffectBind mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = "__purust_rh_l_" <> nm
        in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-967)) (alphaRename env v) (alphaRename (Map.insert nm fresh env) b))
      Abs ps b ->
        let rps = map renameParam ps
            env' = Array.foldl (\acc r -> if r.nm == "_" then acc else Map.insert r.nm r.fresh acc) env (NonEmptyArray.toArray rps)
        in NeutralExpr (Abs (map _.p rps) (alphaRename env' b))
      UncurriedAbs ps b ->
        let rps = map renameParam ps
            env' = Array.foldl (\acc r -> if r.nm == "_" then acc else Map.insert r.nm r.fresh acc) env rps
        in NeutralExpr (UncurriedAbs (map _.p rps) (alphaRename env' b))
      UncurriedEffectAbs ps b ->
        let rps = map renameParam ps
            env' = Array.foldl (\acc r -> if r.nm == "_" then acc else Map.insert r.nm r.fresh acc) env rps
        in NeutralExpr (UncurriedEffectAbs (map _.p rps) (alphaRename env' b))
      LetRec l bs b ->
        let rbs = map (\(Tuple (Ident n) v) ->
              let nm = sanitizeIdent n
                  fresh = "__purust_rh_l_" <> nm
              in { nm, fresh, id: Ident fresh, v }) bs
            env' = Array.foldl (\acc r -> Map.insert r.nm r.fresh acc) env (NonEmptyArray.toArray rbs)
        in NeutralExpr (LetRec l (map (\r -> Tuple r.id (alphaRename env' r.v)) rbs) (alphaRename env' b))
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
