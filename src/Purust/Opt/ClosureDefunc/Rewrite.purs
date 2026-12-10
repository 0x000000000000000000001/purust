-- | Closed-world verification, closure-site collection, and rewriter for
-- | Reynolds closure defunctionalization (`Purust.ClosureDefunc`).
module Purust.Opt.ClosureDefunc.Rewrite
  ( ClosureSite(..)
  , DefuncFamily
  , FamilyResult
  , module Purust.ClosureDefunc.Subst
  , defuncFamily
  , inferExprType
  , mentionsAdt
  , substFnTypeInCtor
  ) where

import Prelude
import Control.Alternative (guard)
import Control.Monad.State (StateT, get, modify_, put, runStateT)
import Control.Monad.Trans.Class (lift)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (any, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Purust.Opt.ClosureDefunc.Subst (Ref, substAndFreshen)
import Purust.Opt.ClosureDefunc.Subst (Ref) as Purust.ClosureDefunc.Subst
import Purust.Opt.IrHelpers (annotation, deleteLevel, peelArrow, strip, typed)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ConstructorType(..), DataConstructor, DataDecl, ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn

type DefuncFamily =
  { argTy :: ExprType
  , retTy :: ExprType
  , fnTy :: ExprType
  , defuncTypeName :: String
  , defuncTy :: ExprType
  , applyFnName :: Ident
  , targetSlots :: Map String (Set Int) -- ctorName -> set of field indices
  , targetCtors :: Set String
  }

data ClosureSite
  = SiteVar (Qualified Ident)
  | SiteAbs
      { paramRef :: Ref
      , captures :: Array { ref :: Ref, ty :: ExprType }
      , body :: NeutralExpr
      }

type FamilyResult =
  { bindings :: Array (BackendBindingGroup Ident NeutralExpr)
  , newDecl :: DataDecl
  , newCtorBindings :: Array (Tuple Ident NeutralExpr)
  , applyBinding :: Tuple Ident NeutralExpr
  , addedArities :: Map String ExprType
  }

type RewriteSt =
  { sites :: Array { ctorName :: String, site :: ClosureSite }
  , applyCount :: Int
  }

type RewriteM = StateT RewriteSt Maybe

isConcreteNonFnTy :: ExprType -> Boolean
isConcreteNonFnTy = case _ of
  Any -> false
  TypeVar _ -> false
  Func _ _ -> false
  ForAll _ _ -> false
  ConstrainedType _ _ -> false
  _ -> true

mentionsAdt :: String -> ExprType -> Boolean
mentionsAdt fullName = go
  where
  go = case _ of
    ADT full fqn args -> full == fullName || String.joinWith "." fqn == fullName || any go args
    Array inner -> go inner
    CoreFn.TypeApp f args -> go f || any go args
    Func args ret -> any go args || go ret
    Record inner -> go inner
    Row props tail -> any (go <<< snd) props || case tail of
      Just t -> go t
      Nothing -> false
    ForAll _ inner -> go inner
    ConstrainedType cs inner -> any (any go <<< snd) cs || go inner
    _ -> false

substFnTypeInCtor :: DefuncFamily -> ExprType -> ExprType
substFnTypeInCtor fam = case _ of
  Func args ret -> Func (map (\t -> if t == fam.fnTy then fam.defuncTy else t) args) ret
  other -> other

inferExprType :: (String -> String) -> ModuleName -> Map String ExprType -> Map String ExprType -> Map Ref ExprType -> NeutralExpr -> ExprType
inferExprType sanitize modName ctorFieldRet arities env = go
  where
  modKey = String.replaceAll (Pattern ".") (Replacement "_") (unwrap modName)
  go (NeutralExpr s) = case s of
    Typed ty _ | ty /= Any -> ty
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Local mb lvl -> fromMaybe Any (Map.lookup (Tuple mb lvl) env)
    Var (Qualified mbOwner (Ident nm)) ->
      let m = case mbOwner of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> modKey
      in fromMaybe Any (Map.lookup (m <> "_" <> sanitize nm) arities)
    CtorSaturated (Qualified _ (Ident ctorNm)) _ _ _ _ ->
      fromMaybe Any (Map.lookup ctorNm ctorFieldRet)
    Accessor src (GetCtorField (Qualified mbOwner (Ident ctorNm)) _ _ _ _ idx) ->
      let m = case mbOwner of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> modKey
      in case Map.lookup (m <> "_" <> sanitize ctorNm) arities of
           Just cTy -> fromMaybe Any (Array.index (peelArrow (idx + 1) cTy).args idx)
           Nothing -> case go src of
             _ -> Any
    App fn args -> (peelArrow (NEA.length args) (go fn)).result
    UncurriedApp fn args -> (peelArrow (Array.length args) (go fn)).result
    Lit (LitInt _) -> Int
    Lit (LitNumber _) -> Number
    Lit (LitBoolean _) -> Boolean
    Lit (LitChar _) -> Char
    Lit (LitString _) -> String
    _ -> Any

-- | Ordered deduplicated free local references of an expression.
freeLocalRefs :: Set Level -> NeutralExpr -> Array Ref
freeLocalRefs initBound expr = (go initBound expr { seen: Set.empty, out: [] }).out
  where
  go bound (NeutralExpr s) acc = case s of
    Local mb lvl ->
      let ref = Tuple mb lvl
      in if Set.member lvl bound || Set.member ref acc.seen then acc
         else { seen: Set.insert ref acc.seen, out: Array.snoc acc.out ref }
    Abs params body ->
      let bound' = foldl (\b (Tuple _ l) -> Set.insert l b) bound (NEA.toArray params)
      in go bound' body acc
    UncurriedAbs params body ->
      let bound' = foldl (\b (Tuple _ l) -> Set.insert l b) bound params
      in go bound' body acc
    UncurriedEffectAbs params body ->
      let bound' = foldl (\b (Tuple _ l) -> Set.insert l b) bound params
      in go bound' body acc
    Let _ lvl rhs body ->
      let acc1 = go bound rhs acc
      in go (Set.insert lvl bound) body acc1
    EffectBind _ lvl rhs body ->
      let acc1 = go bound rhs acc
      in go (Set.insert lvl bound) body acc1
    LetRec lvl binds body ->
      let bound' = Set.insert lvl bound
          acc1 = foldl (\a (Tuple _ r) -> go bound' r a) acc (NEA.toArray binds)
      in go bound' body acc1
    _ -> foldl (\a child -> go bound child a) acc s

defuncFamily
  :: (String -> String)
  -> ModuleName
  -> Array DataDecl
  -> Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> DefuncFamily
  -> Maybe FamilyResult
defuncFamily sanitize modName dataDecls arities groups fam = do
  let
    modDotted = unwrap modName
    modKey = String.replaceAll (Pattern ".") (Replacement "_") modDotted
    ctorRetMap = Map.fromFoldable $ Array.concatMap (\d ->
      let rTy = ADT (modDotted <> "." <> d.name) (Array.snoc (String.split (Pattern ".") modDotted) d.name) []
      in map (\c -> Tuple c.name rTy) d.constructors) dataDecls

    -- Update arities of target constructors so `inferExprType` and downstream passes
    -- see `defuncTy` in target slots.
    updatedCtorArities = Map.fromFoldable $ Array.mapMaybe (\ctorNm ->
      let key = modKey <> "_" <> sanitize ctorNm
      in map (\oldTy -> Tuple key (substFnTypeInCtor fam oldTy)) (Map.lookup key arities))
      (Array.fromFoldable fam.targetCtors)
    effArities = Map.union updatedCtorArities arities

    rewriteGroup group = do
      bindings' <- traverse (\(Tuple ident expr) ->
        if Set.member (unwrap ident) fam.targetCtors then
          case strip expr of
            CtorDef _ _ _ _ ->
              let oldTy = fromMaybe Any (annotation expr)
                  newTy = substFnTypeInCtor fam oldTy
              in pure (Tuple ident (typed newTy (NeutralExpr (strip expr))))
            _ -> do
              e' <- rewriteExpr sanitize modName fam ctorRetMap effArities Map.empty Set.empty expr
              pure (Tuple ident e')
        else do
          e' <- rewriteExpr sanitize modName fam ctorRetMap effArities Map.empty Set.empty expr
          pure (Tuple ident e')) group.bindings
      pure (group { bindings = bindings' })

  Tuple groups' st <- runStateT (traverse rewriteGroup groups) { sites: [], applyCount: 0 }
  guard (not (Array.null st.sites) && st.applyCount > 0)

  let
    ctorKind = if Array.length st.sites == 1 then ProductType else SumType
    -- Fix `ConstructorType` in emitted `CtorSaturated` nodes now that we know
    -- whether the synthesized enum has 1 or multiple constructors.
    groupsFixed =
      if ctorKind == SumType then groups'
      else map (\g -> g { bindings = map (\(Tuple n e) -> Tuple n (fixDefuncCtorKind fam.defuncTypeName ProductType e)) g.bindings }) groups'

    newCtors :: Array DataConstructor
    newCtors = map (\entry ->
      let fields = case entry.site of
            SiteVar _ -> []
            SiteAbs s -> map _.ty s.captures
      in { name: entry.ctorName, fields }) st.sites

    newDecl :: DataDecl
    newDecl =
      { name: fam.defuncTypeName
      , vars: []
      , constructors: newCtors
      }

    ctorTypeFor :: DataConstructor -> ExprType
    ctorTypeFor c =
      if Array.null c.fields then fam.defuncTy
      else Func c.fields fam.defuncTy

    newCtorBindings :: Array (Tuple Ident NeutralExpr)
    newCtorBindings = map (\c ->
      let cTy = ctorTypeFor c
          fieldNames = Array.mapWithIndex (\i _ -> "value" <> show i) c.fields
      in Tuple (Ident c.name) (typed cTy (NeutralExpr (CtorDef ctorKind (ProperName fam.defuncTypeName) (Ident c.name) fieldNames)))) newCtors

    applyTy = Func [ fam.defuncTy, fam.argTy ] fam.retTy
    applyBinding = buildApplyFn modName fam ctorKind applyTy st.sites

    newCtorArities = Map.fromFoldable $ map (\c ->
      Tuple (modKey <> "_" <> sanitize c.name) (ctorTypeFor c)) newCtors
    applyArity = Map.singleton (modKey <> "_" <> sanitize (unwrap fam.applyFnName)) applyTy
    addedArities = Map.union applyArity (Map.union newCtorArities updatedCtorArities)

  pure
    { bindings: groupsFixed
    , newDecl
    , newCtorBindings
    , applyBinding
    , addedArities
    }

fixDefuncCtorKind :: String -> ConstructorType -> NeutralExpr -> NeutralExpr
fixDefuncCtorKind defuncName kind = go
  where
  go (NeutralExpr s) = case s of
    CtorSaturated q _ tn@(ProperName tStr) cn fs | tStr == defuncName ->
      NeutralExpr (CtorSaturated q kind tn cn (map (\(Tuple l e) -> Tuple l (go e)) fs))
    other -> NeutralExpr (map go other)

buildApplyFn
  :: ModuleName
  -> DefuncFamily
  -> ConstructorType
  -> ExprType
  -> Array { ctorName :: String, site :: ClosureSite }
  -> Tuple Ident NeutralExpr
buildApplyFn modName fam ctorKind applyTy sites =
  let
    kRef = Tuple (Just (Ident "__df_k")) (Level 0)
    argRef = Tuple (Just (Ident "__df_arg")) (Level 1)
    kExpr = typed fam.defuncTy (NeutralExpr (Local (Just (Ident "__df_k")) (Level 0)))
    argExpr = typed fam.argTy (NeutralExpr (Local (Just (Ident "__df_arg")) (Level 1)))

    mkArm { ctorName, site } =
      let
        qualCtor = Qualified (Just modName) (Ident ctorName)
        cond = typed Boolean (NeutralExpr (PrimOp (Op1 (OpIsTag qualCtor) kExpr)))
        body = case site of
          SiteVar fnQual ->
            typed fam.retTy (NeutralExpr (App (typed fam.fnTy (NeutralExpr (Var fnQual))) (NEA.singleton argExpr)))
          SiteAbs s ->
            let
              capMap = foldl (\m (Tuple i cap) ->
                let fieldAcc = typed cap.ty (NeutralExpr (Accessor kExpr (GetCtorField qualCtor ctorKind (ProperName fam.defuncTypeName) (Ident ctorName) ("value" <> show i) i)))
                in Map.insert cap.ref fieldAcc m)
                (Map.singleton s.paramRef argExpr)
                (Array.mapWithIndex Tuple s.captures)
            in substAndFreshen 2 capMap s.body
      in Pair cond body

    arms = map mkArm sites
    bodyExpr = case NEA.fromArray arms of
      Just ne -> typed fam.retTy (NeutralExpr (Branch ne (NeutralExpr (Fail "Failed pattern match"))))
      Nothing -> NeutralExpr (Fail "Empty defunc family")
    fnExpr = typed applyTy (NeutralExpr (Abs (NEA.cons' kRef [ argRef ]) bodyExpr))
  in Tuple fam.applyFnName fnExpr

isTargetSlotAccess :: ModuleName -> DefuncFamily -> NeutralExpr -> Boolean
isTargetSlotAccess modName fam e = case strip e of
  Accessor _ (GetCtorField (Qualified mbOwner (Ident ctorNm)) _ _ _ _ idx)
    | mbOwner == Just modName || mbOwner == Nothing ->
        case Map.lookup ctorNm fam.targetSlots of
          Just idxs -> Set.member idx idxs
          Nothing -> false
  _ -> false

isTrackedClosure :: ModuleName -> DefuncFamily -> Set Ref -> NeutralExpr -> Boolean
isTrackedClosure modName fam tracked e = case strip e of
  Local mb lvl -> Set.member (Tuple mb lvl) tracked
  _ -> isTargetSlotAccess modName fam e

rewriteExpr
  :: (String -> String)
  -> ModuleName
  -> DefuncFamily
  -> Map String ExprType
  -> Map String ExprType
  -> Map Ref ExprType
  -> Set Ref
  -> NeutralExpr
  -> RewriteM NeutralExpr
rewriteExpr sanitize modName fam ctorRet arities env tracked expr@(NeutralExpr s) =
  let
    recur = rewriteExpr sanitize modName fam ctorRet arities env tracked
    isLocalMod mbOwner = mbOwner == Just modName || mbOwner == Nothing
  in case s of
    Typed ty inner -> case strip inner of
      Abs _ _ -> do
        inner' <- rewriteAbsWithTy sanitize modName fam ctorRet arities env tracked (Just ty) inner
        pure (typed ty inner')
      UncurriedAbs _ _ -> do
        inner' <- rewriteAbsWithTy sanitize modName fam ctorRet arities env tracked (Just ty) inner
        pure (typed ty inner')
      _ -> do
        inner' <- recur inner
        pure (typed ty inner')

    Syn.TypeApp inner ty -> do
      inner' <- recur inner
      pure (NeutralExpr (Syn.TypeApp inner' ty))

    -- Bare tracked local outside allowed call / target-slot / Let positions -> escape!
    Local mb lvl -> do
      lift (guard (not (Set.member (Tuple mb lvl) tracked)))
      pure expr

    -- Bare Var to one of the modified constructors -> escape!
    Var (Qualified mbOwner (Ident nm)) -> do
      lift (guard (not (isLocalMod mbOwner && Set.member nm fam.targetCtors)))
      pure expr

    -- Bare GetCtorField reading a defunctionalized slot outside allowed positions -> escape!
    Accessor src acc@(GetCtorField (Qualified mbOwner (Ident ctorNm)) _ _ _ _ idx) ->
      if isLocalMod mbOwner && fromMaybe false (map (Set.member idx) (Map.lookup ctorNm fam.targetSlots)) then
        lift Nothing
      else do
        src' <- recur src
        pure (NeutralExpr (Accessor src' acc))

    Accessor src acc -> do
      src' <- recur src
      pure (NeutralExpr (Accessor src' acc))

    -- Constructor construction: rewrite target slots into `__PurustDefunc_N_Ck` values!
    CtorSaturated q@(Qualified mbOwner (Ident ctorNm)) kind tn cn fields ->
      case if isLocalMod mbOwner then Map.lookup ctorNm fam.targetSlots else Nothing of
        Just slotIdxs -> do
          fields' <- traverse (\(Tuple idx (Tuple lbl fExpr)) ->
            if Set.member idx slotIdxs then
              Tuple lbl <$> rewriteClosureSlot sanitize modName fam ctorRet arities env tracked fExpr
            else
              Tuple lbl <$> recur fExpr)
            (Array.mapWithIndex Tuple fields)
          pure (NeutralExpr (CtorSaturated q kind tn cn fields'))
        Nothing -> do
          fields' <- traverse (\(Tuple lbl fExpr) -> Tuple lbl <$> recur fExpr) fields
          pure (NeutralExpr (CtorSaturated q kind tn cn fields'))

    -- Application: if callee is a tracked defunc closure (or target slot access),
    -- rewrite `f arg` -> `__purust_defunc_apply_N f arg`!
    App fn args ->
      if NEA.length args == 1 && isTrackedClosure modName fam tracked fn then do
        fn' <- rewriteTrackedVal sanitize modName fam ctorRet arities env tracked fn
        arg' <- recur (NEA.head args)
        modify_ (\st -> st { applyCount = st.applyCount + 1 })
        let applyTy = Func [ fam.defuncTy, fam.argTy ] fam.retTy
            applyVar = typed applyTy (NeutralExpr (Var (Qualified (Just modName) fam.applyFnName)))
        pure (typed fam.retTy (NeutralExpr (App applyVar (NEA.cons' fn' [ arg' ]))))
      else do
        fn' <- recur fn
        args' <- traverse recur args
        pure (NeutralExpr (App fn' args'))

    UncurriedApp fn args -> do
      lift (guard (not (isTrackedClosure modName fam tracked fn)))
      fn' <- recur fn
      args' <- traverse recur args
      pure (NeutralExpr (UncurriedApp fn' args'))

    Let mb lvl rhs body ->
      if isTrackedClosure modName fam tracked rhs then do
        rhs' <- rewriteTrackedVal sanitize modName fam ctorRet arities env tracked rhs
        let ref = Tuple mb lvl
            env' = Map.insert ref fam.defuncTy (deleteLevel lvl env)
            tracked' = Set.insert ref (Set.filter (\(Tuple _ l) -> l /= lvl) tracked)
        body' <- rewriteExpr sanitize modName fam ctorRet arities env' tracked' body
        pure (NeutralExpr (Let mb lvl rhs' body'))
      else do
        rhs' <- recur rhs
        let rhsTy = inferExprType sanitize modName ctorRet arities env rhs
            env' = Map.insert (Tuple mb lvl) rhsTy (deleteLevel lvl env)
            tracked' = Set.filter (\(Tuple _ l) -> l /= lvl) tracked
        body' <- rewriteExpr sanitize modName fam ctorRet arities env' tracked' body
        pure (NeutralExpr (Let mb lvl rhs' body'))

    EffectBind mb lvl rhs body -> do
      rhs' <- recur rhs
      let rhsTy = inferExprType sanitize modName ctorRet arities env rhs
          env' = Map.insert (Tuple mb lvl) rhsTy (deleteLevel lvl env)
          tracked' = Set.filter (\(Tuple _ l) -> l /= lvl) tracked
      body' <- rewriteExpr sanitize modName fam ctorRet arities env' tracked' body
      pure (NeutralExpr (EffectBind mb lvl rhs' body'))

    LetRec lvl binds body -> do
      let
        env' = foldl (\m (Tuple n r) ->
          Map.insert (Tuple (Just n) lvl) (fromMaybe Any (annotation r)) m)
          (deleteLevel lvl env)
          (NEA.toArray binds)
        tracked' = Set.filter (\(Tuple _ l) -> l /= lvl) tracked
      binds' <- traverse (\(Tuple n r) -> Tuple n <$> rewriteExpr sanitize modName fam ctorRet arities env' tracked' r) binds
      body' <- rewriteExpr sanitize modName fam ctorRet arities env' tracked' body
      pure (NeutralExpr (LetRec lvl binds' body'))

    Abs _ _ -> rewriteAbsWithTy sanitize modName fam ctorRet arities env tracked Nothing expr
    UncurriedAbs _ _ -> rewriteAbsWithTy sanitize modName fam ctorRet arities env tracked Nothing expr
    UncurriedEffectAbs params body -> do
      let env' = foldl (\m (Tuple _ l) -> deleteLevel l m) env params
          tracked' = foldl (\t (Tuple _ l) -> Set.filter (\(Tuple _ l2) -> l2 /= l) t) tracked params
      body' <- rewriteExpr sanitize modName fam ctorRet arities env' tracked' body
      pure (NeutralExpr (UncurriedEffectAbs params body'))

    Branch pairs fb -> do
      pairs' <- traverse (\(Pair c b) -> Pair <$> recur c <*> recur b) pairs
      fb' <- recur fb
      pure (NeutralExpr (Branch pairs' fb'))

    PrimOp op -> case op of
      Op1 o1 a -> NeutralExpr <<< PrimOp <<< Op1 o1 <$> recur a
      Op2 o2 a b -> (\a' b' -> NeutralExpr (PrimOp (Op2 o2 a' b'))) <$> recur a <*> recur b

    EffectPure inner -> NeutralExpr <<< EffectPure <$> recur inner
    EffectDefer inner -> NeutralExpr <<< EffectDefer <$> recur inner
    UncurriedEffectApp fn args -> (\f as -> NeutralExpr (UncurriedEffectApp f as)) <$> recur fn <*> traverse recur args
    Lit lit -> case lit of
      LitArray xs -> NeutralExpr <<< Lit <<< LitArray <$> traverse recur xs
      LitRecord props -> NeutralExpr <<< Lit <<< LitRecord <$> traverse (\(CoreFn.Prop k v) -> CoreFn.Prop k <$> recur v) props
      _ -> pure expr
    Update src props -> (\s' ps' -> NeutralExpr (Update s' ps')) <$> recur src <*> traverse (\(CoreFn.Prop k v) -> CoreFn.Prop k <$> recur v) props
    _ -> pure expr

rewriteAbsWithTy
  :: (String -> String)
  -> ModuleName
  -> DefuncFamily
  -> Map String ExprType
  -> Map String ExprType
  -> Map Ref ExprType
  -> Set Ref
  -> Maybe ExprType
  -> NeutralExpr
  -> RewriteM NeutralExpr
rewriteAbsWithTy sanitize modName fam ctorRet arities env tracked mbTy (NeutralExpr s) = case s of
  Typed ty inner -> do
    inner' <- rewriteAbsWithTy sanitize modName fam ctorRet arities env tracked (Just ty) inner
    pure (typed ty inner')
  Syn.TypeApp inner ty -> do
    inner' <- rewriteAbsWithTy sanitize modName fam ctorRet arities env tracked mbTy inner
    pure (NeutralExpr (Syn.TypeApp inner' ty))
  Abs params body -> do
    let
      pArr = NEA.toArray params
      peeled = case mbTy of
        Just ty -> peelArrow (Array.length pArr) ty
        Nothing -> { args: Array.replicate (Array.length pArr) Any, result: Any }
      env' = foldl (\m (Tuple ref@(Tuple _ l) t) -> Map.insert ref t (deleteLevel l m)) env (Array.zip pArr peeled.args)
      tracked' = foldl (\t (Tuple _ l) -> Set.filter (\(Tuple _ l2) -> l2 /= l) t) tracked pArr
    body' <- case strip body of
      Abs _ _ -> rewriteAbsWithTy sanitize modName fam ctorRet arities env' tracked' (Just peeled.result) body
      UncurriedAbs _ _ -> rewriteAbsWithTy sanitize modName fam ctorRet arities env' tracked' (Just peeled.result) body
      _ -> rewriteExpr sanitize modName fam ctorRet arities env' tracked' body
    pure (NeutralExpr (Abs params body'))
  UncurriedAbs params body -> do
    let
      peeled = case mbTy of
        Just ty -> peelArrow (Array.length params) ty
        Nothing -> { args: Array.replicate (Array.length params) Any, result: Any }
      env' = foldl (\m (Tuple ref@(Tuple _ l) t) -> Map.insert ref t (deleteLevel l m)) env (Array.zip params peeled.args)
      tracked' = foldl (\t (Tuple _ l) -> Set.filter (\(Tuple _ l2) -> l2 /= l) t) tracked params
    body' <- rewriteExpr sanitize modName fam ctorRet arities env' tracked' body
    pure (NeutralExpr (UncurriedAbs params body'))
  _ -> rewriteExpr sanitize modName fam ctorRet arities env tracked (NeutralExpr s)

-- | Rewrite a tracked `Local` or target-slot `GetCtorField` expression, replacing
-- | its old `Func` `Typed` annotation with `fam.defuncTy`.
rewriteTrackedVal
  :: (String -> String)
  -> ModuleName
  -> DefuncFamily
  -> Map String ExprType
  -> Map String ExprType
  -> Map Ref ExprType
  -> Set Ref
  -> NeutralExpr
  -> RewriteM NeutralExpr
rewriteTrackedVal sanitize modName fam ctorRet arities env tracked (NeutralExpr s) = case s of
  Typed _ inner -> do
    inner' <- rewriteTrackedVal sanitize modName fam ctorRet arities env tracked inner
    pure (typed fam.defuncTy inner')
  Syn.TypeApp inner _ ->
    rewriteTrackedVal sanitize modName fam ctorRet arities env tracked inner
  Local mb lvl -> do
    lift (guard (Set.member (Tuple mb lvl) tracked))
    pure (typed fam.defuncTy (NeutralExpr (Local mb lvl)))
  Accessor src acc@(GetCtorField _ _ _ _ _ _) -> do
    src' <- rewriteExpr sanitize modName fam ctorRet arities env tracked src
    pure (typed fam.defuncTy (NeutralExpr (Accessor src' acc)))
  _ -> lift Nothing

-- | Rewrite an expression stored into a defunctionalized constructor slot.
rewriteClosureSlot
  :: (String -> String)
  -> ModuleName
  -> DefuncFamily
  -> Map String ExprType
  -> Map String ExprType
  -> Map Ref ExprType
  -> Set Ref
  -> NeutralExpr
  -> RewriteM NeutralExpr
rewriteClosureSlot sanitize modName fam ctorRet arities env tracked fExpr =
  if isTrackedClosure modName fam tracked fExpr then
    rewriteTrackedVal sanitize modName fam ctorRet arities env tracked fExpr
  else case strip fExpr of
    Var q@(Qualified mbOwner (Ident nm)) -> do
      let m = case mbOwner of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> String.replaceAll (Pattern ".") (Replacement "_") (unwrap modName)
      -- Do not allow referencing a modified constructor as a bare function
      lift (guard (not ((mbOwner == Just modName || mbOwner == Nothing) && Set.member nm fam.targetCtors)))
      lift (guard (isJust (Map.lookup (m <> "_" <> sanitize nm) arities) || annotation fExpr == Just fam.fnTy))
      ctorName <- registerSite fam (SiteVar q)
      pure (typed fam.defuncTy (NeutralExpr (CtorSaturated (Qualified (Just modName) (Ident ctorName)) SumType (ProperName fam.defuncTypeName) (Ident ctorName) [])))

    Abs params body | NEA.length params == 1 -> do
      let
        paramRef@(Tuple _ paramLvl) = NEA.head params
        env' = Map.insert paramRef fam.argTy (deleteLevel paramLvl env)
        tracked' = Set.filter (\(Tuple _ l) -> l /= paramLvl) tracked
      body' <- rewriteExpr sanitize modName fam ctorRet arities env' tracked' body
      let fvs = freeLocalRefs (Set.singleton paramLvl) body'
      captures <- lift $ traverse (\ref -> do
        ty0 <- Map.lookup ref env
        let ty = if Set.member ref tracked then fam.defuncTy else ty0
        guard (isConcreteNonFnTy ty)
        pure { ref, ty }) fvs
      ctorName <- registerSite fam (SiteAbs { paramRef, captures, body: body' })
      let fieldExprs = Array.mapWithIndex (\i cap ->
            Tuple ("value" <> show i) (typed cap.ty (NeutralExpr (Local (fst cap.ref) (snd cap.ref))))) captures
      pure (typed fam.defuncTy (NeutralExpr (CtorSaturated (Qualified (Just modName) (Ident ctorName)) SumType (ProperName fam.defuncTypeName) (Ident ctorName) fieldExprs)))

    _ -> lift Nothing

registerSite :: DefuncFamily -> ClosureSite -> RewriteM String
registerSite fam site = do
  st <- get
  let idx = Array.length st.sites
      ctorName = fam.defuncTypeName <> "_C" <> show idx
  put (st { sites = Array.snoc st.sites { ctorName, site } })
  pure ctorName
