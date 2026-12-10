-- | Capture-avoiding substitution and alpha-freshening for closure defunctionalization.
module Purust.Opt.ClosureDefunc.Subst
  ( Ref
  , substAndFreshen
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..), fst)
import PureScript.Backend.Optimizer.CoreFn (Ident, Literal(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (deleteLevel, typed)

type Ref = Tuple (Maybe Ident) Level

-- | Capture-avoiding substitution + alpha-freshening of all bound levels >= startLvl.
substAndFreshen :: Int -> Map Ref NeutralExpr -> NeutralExpr -> NeutralExpr
substAndFreshen startLvl initSubst expr0 =
  fst (go startLvl initSubst expr0)
  where
  go nextLvl subst (NeutralExpr s) = case s of
    Local mb lvl ->
      case Map.lookup (Tuple mb lvl) subst of
        Just repl -> Tuple repl nextLvl
        Nothing -> Tuple (NeutralExpr (Local mb lvl)) nextLvl

    Abs params body ->
      let
        step acc (Tuple mb oldLvl) =
          let newLvl = Level acc.next
              newRef = Tuple mb newLvl
              repl = NeutralExpr (Local mb newLvl)
          in { next: acc.next + 1
             , params: Array.snoc acc.params newRef
             , subst: Map.insert (Tuple mb oldLvl) repl (deleteLevel oldLvl acc.subst)
             }
        r = foldl step { next: nextLvl, params: [], subst } (NEA.toArray params)
        Tuple body' next2 = go r.next r.subst body
      in case NEA.fromArray r.params of
           Just ne -> Tuple (NeutralExpr (Abs ne body')) next2
           Nothing -> Tuple body' next2

    UncurriedAbs params body ->
      let
        step acc (Tuple mb oldLvl) =
          let newLvl = Level acc.next
              newRef = Tuple mb newLvl
              repl = NeutralExpr (Local mb newLvl)
          in { next: acc.next + 1
             , params: Array.snoc acc.params newRef
             , subst: Map.insert (Tuple mb oldLvl) repl (deleteLevel oldLvl acc.subst)
             }
        r = foldl step { next: nextLvl, params: [], subst } params
        Tuple body' next2 = go r.next r.subst body
      in Tuple (NeutralExpr (UncurriedAbs r.params body')) next2

    UncurriedEffectAbs params body ->
      let
        step acc (Tuple mb oldLvl) =
          let newLvl = Level acc.next
              newRef = Tuple mb newLvl
              repl = NeutralExpr (Local mb newLvl)
          in { next: acc.next + 1
             , params: Array.snoc acc.params newRef
             , subst: Map.insert (Tuple mb oldLvl) repl (deleteLevel oldLvl acc.subst)
             }
        r = foldl step { next: nextLvl, params: [], subst } params
        Tuple body' next2 = go r.next r.subst body
      in Tuple (NeutralExpr (UncurriedEffectAbs r.params body')) next2

    Let mb oldLvl rhs body ->
      let
        Tuple rhs' next1 = go nextLvl subst rhs
        newLvl = Level next1
        subst' = Map.insert (Tuple mb oldLvl) (NeutralExpr (Local mb newLvl)) (deleteLevel oldLvl subst)
        Tuple body' next2 = go (next1 + 1) subst' body
      in Tuple (NeutralExpr (Let mb newLvl rhs' body')) next2

    EffectBind mb oldLvl rhs body ->
      let
        Tuple rhs' next1 = go nextLvl subst rhs
        newLvl = Level next1
        subst' = Map.insert (Tuple mb oldLvl) (NeutralExpr (Local mb newLvl)) (deleteLevel oldLvl subst)
        Tuple body' next2 = go (next1 + 1) subst' body
      in Tuple (NeutralExpr (EffectBind mb newLvl rhs' body')) next2

    LetRec oldLvl binds body ->
      let
        newLvl = Level nextLvl
        subst' = foldl (\m (Tuple n _) ->
          Map.insert (Tuple (Just n) oldLvl) (NeutralExpr (Local (Just n) newLvl)) m)
          (deleteLevel oldLvl subst)
          (NEA.toArray binds)
        rBinds = foldl (\acc (Tuple n r) ->
          let Tuple r' nx = go acc.next subst' r
          in { next: nx, out: Array.snoc acc.out (Tuple n r') })
          { next: nextLvl + 1, out: [] }
          (NEA.toArray binds)
        Tuple body' next2 = go rBinds.next subst' body
      in case NEA.fromArray rBinds.out of
           Just ne -> Tuple (NeutralExpr (LetRec newLvl ne body')) next2
           Nothing -> Tuple body' next2

    Typed ty inner ->
      let Tuple inner' next1 = go nextLvl subst inner
      in Tuple (typed ty inner') next1

    Syn.TypeApp inner ty ->
      let Tuple inner' next1 = go nextLvl subst inner
      in Tuple (NeutralExpr (Syn.TypeApp inner' ty)) next1

    App fn args ->
      let
        Tuple fn' next1 = go nextLvl subst fn
        rArgs = foldl (\acc a ->
          let Tuple a' nx = go acc.next subst a
          in { next: nx, out: Array.snoc acc.out a' })
          { next: next1, out: [] }
          (NEA.toArray args)
      in case NEA.fromArray rArgs.out of
           Just ne -> Tuple (NeutralExpr (App fn' ne)) rArgs.next
           Nothing -> Tuple fn' rArgs.next

    UncurriedApp fn args ->
      let
        Tuple fn' next1 = go nextLvl subst fn
        rArgs = foldl (\acc a ->
          let Tuple a' nx = go acc.next subst a
          in { next: nx, out: Array.snoc acc.out a' })
          { next: next1, out: [] }
          args
      in Tuple (NeutralExpr (UncurriedApp fn' rArgs.out)) rArgs.next

    CtorSaturated q k tn cn fields ->
      let
        rFields = foldl (\acc (Tuple l f) ->
          let Tuple f' nx = go acc.next subst f
          in { next: nx, out: Array.snoc acc.out (Tuple l f') })
          { next: nextLvl, out: [] }
          fields
      in Tuple (NeutralExpr (CtorSaturated q k tn cn rFields.out)) rFields.next

    Accessor src acc ->
      let Tuple src' next1 = go nextLvl subst src
      in Tuple (NeutralExpr (Accessor src' acc)) next1

    PrimOp op -> case op of
      Op1 o1 a ->
        let Tuple a' nx = go nextLvl subst a
        in Tuple (NeutralExpr (PrimOp (Op1 o1 a'))) nx
      Op2 o2 a b ->
        let Tuple a' nx1 = go nextLvl subst a
            Tuple b' nx2 = go nx1 subst b
        in Tuple (NeutralExpr (PrimOp (Op2 o2 a' b'))) nx2

    Branch pairs fb ->
      let
        rPairs = foldl (\acc (Pair c b) ->
          let Tuple c' nx1 = go acc.next subst c
              Tuple b' nx2 = go nx1 subst b
          in { next: nx2, out: Array.snoc acc.out (Pair c' b') })
          { next: nextLvl, out: [] }
          (NEA.toArray pairs)
        Tuple fb' next2 = go rPairs.next subst fb
      in case NEA.fromArray rPairs.out of
           Just ne -> Tuple (NeutralExpr (Branch ne fb')) next2
           Nothing -> Tuple fb' next2

    EffectPure inner ->
      let Tuple inner' nx = go nextLvl subst inner
      in Tuple (NeutralExpr (EffectPure inner')) nx

    EffectDefer inner ->
      let Tuple inner' nx = go nextLvl subst inner
      in Tuple (NeutralExpr (EffectDefer inner')) nx

    UncurriedEffectApp fn args ->
      let
        Tuple fn' next1 = go nextLvl subst fn
        rArgs = foldl (\acc a ->
          let Tuple a' nx = go acc.next subst a
          in { next: nx, out: Array.snoc acc.out a' })
          { next: next1, out: [] }
          args
      in Tuple (NeutralExpr (UncurriedEffectApp fn' rArgs.out)) rArgs.next

    Lit lit -> case lit of
      LitArray xs ->
        let rXs = foldl (\acc x ->
              let Tuple x' nx = go acc.next subst x
              in { next: nx, out: Array.snoc acc.out x' })
              { next: nextLvl, out: [] }
              xs
        in Tuple (NeutralExpr (Lit (LitArray rXs.out))) rXs.next
      LitRecord props ->
        let rPs = foldl (\acc (CoreFn.Prop k v) ->
              let Tuple v' nx = go acc.next subst v
              in { next: nx, out: Array.snoc acc.out (CoreFn.Prop k v') })
              { next: nextLvl, out: [] }
              props
        in Tuple (NeutralExpr (Lit (LitRecord rPs.out))) rPs.next
      _ -> Tuple (NeutralExpr (Lit lit)) nextLvl

    Update src props ->
      let
        Tuple src' next1 = go nextLvl subst src
        rPs = foldl (\acc (CoreFn.Prop k v) ->
          let Tuple v' nx = go acc.next subst v
          in { next: nx, out: Array.snoc acc.out (CoreFn.Prop k v') })
          { next: next1, out: [] }
          props
      in Tuple (NeutralExpr (Update src' rPs.out)) rPs.next

    other -> Tuple (NeutralExpr other) nextLvl
