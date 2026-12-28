-- | Lazy-defer inlining, local constructor-helper expansion, and EffectBind constructor projection cleanup.
module Purust.CodeGen.Ir.SimplifyLazy
  ( extractInlineLazyDeferBody
  , rewriteLazyDictApp
  , rewriteLazyForceApp
  , inlineSingleUseLazyLet
  , inlineLocalCtorHelperLet
  , simplifyEffectBindCtorProj
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.KeyOrd (collectAppSpine)
import Purust.CodeGen.Ir.TypeInfer (inferTypeExpr)
import Purust.CodeGen.TypeRepr (boundNames, directCallName, extractAllArgTypes, freeVariables, inlineCtorBranchLet, localVarName, sanitizeIdent, stripCodegenWrappers)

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

    combine u1 u2 = { safeForces: u1.safeForces + u2.safeForces, unsafe: u1.unsafe || u2.unsafe }
    emptyU = { safeForces: 0, unsafe: false }
    unsafeU = { safeForces: 0, unsafe: true }

    countUsage valFrees inDefer shadowed e = case stripCodegenWrappers e of
      NeutralExpr (Local mbId lvl) ->
        if identOf mbId lvl == targetName then unsafeU else emptyU
      NeutralExpr (Let mbId lvl rhs inner) ->
        let nm = identOf mbId lvl
            ru = countUsage valFrees inDefer shadowed rhs
            iu = if nm == targetName then emptyU else countUsage valFrees inDefer (Set.insert nm shadowed) inner
        in combine ru iu
      NeutralExpr (EffectBind mbId lvl rhs inner) ->
        let nm = identOf mbId lvl
            ru = countUsage valFrees inDefer shadowed rhs
            iu = if nm == targetName then emptyU else countUsage valFrees inDefer (Set.insert nm shadowed) inner
        in combine ru iu
      NeutralExpr (App _ _) ->
        let Tuple fn args = collectAppSpine e
        in if directCallName currentMod fn == Just "Data_Lazy_force" then
             case Array.uncons args of
               Just { head, tail } | localVarName head == Just targetName ->
                 let captured = not (Set.isEmpty (Set.intersection shadowed valFrees))
                     here = if not captured then { safeForces: 1, unsafe: false } else unsafeU
                 in Array.foldl (\acc a -> combine acc (countUsage valFrees inDefer shadowed a)) here tail
               _ ->
                 Array.foldl (\acc a -> combine acc (countUsage valFrees inDefer shadowed a)) (countUsage valFrees inDefer shadowed fn) args
           else if directCallName currentMod fn == Just "Data_Lazy_defer" then
             case args of
               [ thunk ] -> case stripCodegenWrappers thunk of
                 NeutralExpr (Abs ps inner)
                   | [ Tuple mbP pLvl ] <- NonEmptyArray.toArray ps ->
                       let pNm = identOf mbP pLvl
                       in if Set.member pNm (freeVariables inner) then countUsage valFrees false shadowed thunk
                          else if pNm == targetName then emptyU
                          else countUsage valFrees true (Set.insert pNm shadowed) inner
                 _ -> countUsage valFrees false shadowed thunk
               _ -> Array.foldl (\acc a -> combine acc (countUsage valFrees inDefer shadowed a)) emptyU args
           else
             Array.foldl (\acc a -> combine acc (countUsage valFrees inDefer shadowed a)) (countUsage valFrees inDefer shadowed fn) args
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
        Array.foldl (\acc ch -> combine acc (countUsage valFrees inDefer shadowed ch)) emptyU (Array.fromFoldable syn)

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
       let usage = countUsage (freeVariables val) false Set.empty body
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
    nonLetBoundNames = goB
      where
      goB (NeutralExpr syn) = case syn of
        Abs ps b ->
          Set.union (Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))) (goB b)
        UncurriedAbs ps b ->
          Set.union (Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)) (goB b)
        UncurriedEffectAbs ps b ->
          Set.union (Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)) (goB b)
        LetRec _ bs b ->
          let bNames = Set.fromFoldable (map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs))
          in Array.foldl (\acc (Tuple _ v) -> Set.union acc (goB v)) (Set.union bNames (goB b)) (NonEmptyArray.toArray bs)
        _ -> Array.foldl (\acc ch -> Set.union acc (goB ch)) Set.empty (case syn of
          Typed _ inner -> [ inner ]
          Syn.TypeApp inner _ -> [ inner ]
          Let _ _ v b -> [ v, b ]
          EffectBind _ _ v b -> [ v, b ]
          EffectPure v -> [ v ]
          EffectDefer v -> [ v ]
          App f as -> Array.cons f (NonEmptyArray.toArray as)
          UncurriedApp f as -> Array.cons f as
          UncurriedEffectApp f as -> Array.cons f as
          Branch pairs def -> Array.snoc (Array.concatMap (\(Pair c a) -> [ c, a ]) (NonEmptyArray.toArray pairs)) def
          Accessor base _ -> [ base ]
          Update base ps -> Array.cons base (map (\(Prop _ v) -> v) ps)
          CtorSaturated _ _ _ _ fs -> map (\(Tuple _ v) -> v) fs
          PrimOp (Op1 _ a) -> [ a ]
          PrimOp (Op2 _ a b) -> [ a, b ]
          Lit (LitArray xs) -> xs
          Lit (LitRecord ps) -> map (\(Prop _ v) -> v) ps
          _ -> [])
    renameParam (Tuple m l) =
      let nm = identOf m l
      in if nm == "_" then { nm, fresh: "_", p: Tuple m l }
         else let fresh = alphaPrefix <> nm in { nm, fresh, p: Tuple (Just (Ident fresh)) (Level (-961)) }
    alphaRename env e@(NeutralExpr syn) = case syn of
      Local mbId lvl ->
        let nm = identOf mbId lvl
        in case Map.lookup nm env of
          Just { fresh, mbTy } ->
            let loc = NeutralExpr (Local (Just (Ident fresh)) (Level (-960)))
            in case mbTy of
              Just ty -> NeutralExpr (Typed ty loc)
              Nothing -> loc
          Nothing -> e
      Typed ty inner -> NeutralExpr (Typed ty (alphaRename env inner))
      Syn.TypeApp inner ts -> NeutralExpr (Syn.TypeApp (alphaRename env inner) ts)
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = alphaPrefix <> nm
            v' = alphaRename env v
            b' = alphaRename (Map.insert nm { fresh, mbTy: Nothing } env) b
        in NeutralExpr (Let (Just (Ident fresh)) (Level (-961)) v' b')
      EffectBind mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = alphaPrefix <> nm
            v' = alphaRename env v
            b' = alphaRename (Map.insert nm { fresh, mbTy: Nothing } env) b
        in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-961)) v' b')
      Abs ps b ->
        let rps = map renameParam ps
            env' = Array.foldl (\acc r -> if r.nm == "_" then acc else Map.insert r.nm { fresh: r.fresh, mbTy: Nothing } acc) env (NonEmptyArray.toArray rps)
        in NeutralExpr (Abs (map _.p rps) (alphaRename env' b))
      UncurriedAbs ps b ->
        let rps = map renameParam ps
            env' = Array.foldl (\acc r -> if r.nm == "_" then acc else Map.insert r.nm { fresh: r.fresh, mbTy: Nothing } acc) env rps
        in NeutralExpr (UncurriedAbs (map _.p rps) (alphaRename env' b))
      UncurriedEffectAbs ps b ->
        let rps = map renameParam ps
            env' = Array.foldl (\acc r -> if r.nm == "_" then acc else Map.insert r.nm { fresh: r.fresh, mbTy: Nothing } acc) env rps
        in NeutralExpr (UncurriedEffectAbs (map _.p rps) (alphaRename env' b))
      LetRec l bs b ->
        let rbs = map (\(Tuple (Ident n) v) ->
              let nm = sanitizeIdent n
                  fresh = alphaPrefix <> nm
              in { nm, fresh, id: Ident fresh, v }) bs
            env' = Array.foldl (\acc r -> Map.insert r.nm { fresh: r.fresh, mbTy: Nothing } acc) env (NonEmptyArray.toArray rbs)
        in NeutralExpr (LetRec l (map (\r -> Tuple r.id (alphaRename env' r.v)) rbs) (alphaRename env' b))
      _ -> NeutralExpr (map (alphaRename env) syn)
  in if not isTagBranchOnTarget then Nothing
     else case collectAppSpine val of
       Tuple fn argsArr
         | not (Array.null argsArr)
         , Just fnNm <- directCallName currentMod fn
         , Just h <- Map.lookup fnNm helpers
         , Array.length argsArr == Array.length h.params ->
             let bodyBound = nonLetBoundNames h.body
                 paramPlans = Array.mapWithIndex (\i (Tuple p arg) ->
                   let expTy = fromMaybe Any (Array.index h.argTypes i)
                       mbDirect = case localVarName arg of
                         Just aNm
                           | p /= "_"
                           , aNm /= "_"
                           , aNm /= targetName
                           , not (String.contains (Pattern alphaPrefix) aNm)
                           , not (Set.member aNm bodyBound) -> Just aNm
                         _ -> Nothing
                   in { i, p, arg, expTy, mbDirect }
                 ) (Array.zip h.params argsArr)
                 paramMap = Map.fromFoldable (map (\pl ->
                   case pl.mbDirect of
                     Just aNm -> Tuple pl.p { fresh: aNm, mbTy: if pl.expTy == Any then Nothing else Just pl.expTy }
                     Nothing -> Tuple pl.p { fresh: alphaPrefix <> "p" <> show pl.i, mbTy: Nothing }
                 ) paramPlans)
                 renamedBody = alphaRename paramMap h.body
                 inlinedVal = Array.foldr (\pl acc ->
                   case pl.mbDirect of
                     Just _ -> acc
                     Nothing ->
                       let fresh = alphaPrefix <> "p" <> show pl.i
                           typedArg = case pl.expTy of
                             Any -> pl.arg
                             _ -> NeutralExpr (Typed pl.expTy pl.arg)
                       in if pl.p == "_" then NeutralExpr (Let (Just (Ident ("__purust_ch_disc_" <> show pl.i))) (Level (-962)) typedArg acc)
                          else NeutralExpr (Let (Just (Ident fresh)) (Level (-960)) typedArg acc)
                 ) renamedBody paramPlans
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
