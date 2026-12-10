-- | Recognizes balanced 2-child tree layouts, rebalancers, inserters, builders, and read-only consumers.
module Purust.Opt.BalancedLoop.Analysis
  ( extractTreeLayout
  , extractFnDefs
  , findFamilies
  , recognizeConsumer
  , stripExpr
  , localName
  , sameModuleCtor
  , sameModuleVar
  , isEmptyExpr
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType(..), Ident(..), Literal(..), ModuleName, ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.ChildBranches as ChildBranches
import Purust.Opt.BalancedLoop.Types (BalancerSpec, BalancedEnv, BuildStep(..), BuildTree(..), BuilderSpec, ConsumerSpec, DescentAction(..), DescentTree(..), FnDef, InserterSpec, NormalizerSpec, RotFieldVal(..), RotationCase, TreeLayout)

extractTreeLayout :: BalancedEnv -> DataDecl -> Maybe TreeLayout
extractTreeLayout env decl = do
  let selfRepr = "std::rc::Rc<crate::" <> env.sanitizeIdent decl.name <> ">"
  guard (Set.member selfRepr env.plainTrees)
  guard (Array.length decl.constructors == 2)
  emptyC <- Array.find (Array.null <<< _.fields) decl.constructors
  nodeC <- Array.find (not <<< Array.null <<< _.fields) decl.constructors
  let recIndices = Array.mapMaybe (\(Tuple i ty) ->
        if env.representation ty == selfRepr then Just i else Nothing)
        (Array.mapWithIndex Tuple nodeC.fields)
  Tuple leftIdx rightIdx <- case recIndices of
    [ l, r ] -> Just (Tuple l r)
    _ -> Nothing
  guard (Array.all (\(Tuple i ty) -> i == leftIdx || i == rightIdx || env.copyScalar ty)
    (Array.mapWithIndex Tuple nodeC.fields))
  pure
    { typeName: decl.name
    , emptyCtor: emptyC.name
    , nodeCtor: nodeC.name
    , fields: nodeC.fields
    , selfRepr
    , leftIdx
    , rightIdx
    }

extractFnDefs :: BalancedEnv -> Array FnDef
extractFnDefs env = Array.concatMap (\group ->
  let isSelfRec = group.recursive && Array.length group.bindings == 1
  in Array.mapMaybe (\(Tuple (Ident name) expr) ->
    let fullName = env.modNameStr <> "_" <> env.sanitizeIdent name
        ty = env.inferType expr
        argTypes = env.extractArgs ty
        retType = env.extractRet ty
    in if Array.null argTypes || not (Set.member fullName env.closedCalls) then Nothing
       else case extractLeadingAbs (Array.length argTypes) expr of
         Just (Tuple params body) ->
           Just { ident: name, fullName, params, argTypes, retType, body, recursive: isSelfRec }
         Nothing -> Nothing
  ) group.bindings) env.namedGroups

extractLeadingAbs :: Int -> NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractLeadingAbs 0 expr = Just (Tuple [] expr)
extractLeadingAbs n (NeutralExpr (Typed _ inner)) = extractLeadingAbs n inner
extractLeadingAbs n (NeutralExpr (Syn.TypeApp inner _)) = extractLeadingAbs n inner
extractLeadingAbs n (NeutralExpr (Abs params body)) =
  let pNames = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident x) -> x
        Nothing -> "lvl_" <> show (unwrap lvl)) (NEA.toArray params)
      len = Array.length pNames
  in if n >= len then do
       Tuple rest inner <- extractLeadingAbs (n - len) body
       pure (Tuple (pNames <> rest) inner)
     else Nothing
extractLeadingAbs _ _ = Nothing

stripExpr :: NeutralExpr -> NeutralExpr
stripExpr (NeutralExpr (Typed _ inner)) = stripExpr inner
stripExpr (NeutralExpr (Syn.TypeApp inner _)) = stripExpr inner
stripExpr other = other

localName :: NeutralExpr -> Maybe String
localName expr = case stripExpr expr of
  NeutralExpr (Local (Just (Ident n)) _) -> Just n
  NeutralExpr (Local Nothing lvl) -> Just ("lvl_" <> show (unwrap lvl))
  _ -> Nothing

sameModuleCtor :: ModuleName -> Qualified Ident -> Maybe String
sameModuleCtor modName (Qualified mbMod (Ident name)) =
  if mbMod == Nothing || mbMod == Just modName then Just name else Nothing

sameModuleVar :: ModuleName -> NeutralExpr -> Maybe String
sameModuleVar modName expr = case stripExpr expr of
  NeutralExpr (Var (Qualified mbMod (Ident name)))
    | mbMod == Nothing || mbMod == Just modName -> Just name
  _ -> Nothing

isEmptyExpr :: ModuleName -> TreeLayout -> Maybe String -> NeutralExpr -> Boolean
isEmptyExpr modName layout mbKnownEmpty expr = case stripExpr expr of
  NeutralExpr (CtorSaturated q _ (ProperName tn) (Ident cn) []) ->
    tn == layout.typeName && cn == layout.emptyCtor && isJust (sameModuleCtor modName q)
  NeutralExpr (Var q) -> sameModuleCtor modName q == Just layout.emptyCtor
  NeutralExpr (Local (Just (Ident n)) _) -> mbKnownEmpty == Just n
  _ -> false

findFamilies :: BalancedEnv -> TreeLayout -> Array FnDef -> Array { builder :: BuilderSpec }
findFamilies env layout fnDefs =
  let
    balancers = Array.mapMaybe (recognizeBalancer env layout) fnDefs
  in Array.concatMap (\bal ->
    let
      inserters = Array.mapMaybe (\fn ->
        if fn.ident == bal.fn.ident then Nothing
        else recognizeInserter env bal fn) fnDefs
    in Array.concatMap (\ins ->
      let
        normalizers = Array.mapMaybe (\fn ->
          if fn.ident == bal.fn.ident || fn.ident == ins.fn.ident then Nothing
          else recognizeNormalizer env fnDefs ins fn) fnDefs
      in Array.concatMap (\norm ->
        Array.mapMaybe (\fn ->
          if fn.ident == bal.fn.ident || fn.ident == ins.fn.ident || fn.ident == norm.fn.ident then Nothing
          else map (\builder -> { builder }) (recognizeBuilder env norm fn)
        ) fnDefs
      ) normalizers
    ) inserters
  ) balancers

-- ---------------------------------------------------------------------------
-- 1. Balancer recognition (4-state regular tree automaton proof)
-- ---------------------------------------------------------------------------

type PathFact = { path :: Array Int, ctor :: String }

recognizeBalancer :: BalancedEnv -> TreeLayout -> FnDef -> Maybe BalancerSpec
recognizeBalancer env layout fn = do
  guard (not fn.recursive)
  guard (Array.length fn.argTypes == Array.length layout.fields)
  guard (env.representation fn.retType == layout.selfRepr)
  let
    ctorInfo (Qualified mbMod (Ident name)) =
      if mbMod /= Nothing && mbMod /= Just env.modName then Nothing
      else Array.findMap (\decl ->
        let resTy = ADT decl.name [ unwrap env.modName, decl.name ] []
        in Array.find (\c -> c.name == name) decl.constructors <#> \c ->
          { resultType: resTy, fields: c.fields }
      ) env.dataDecls
  predRes <- ChildBranches.constructorPredicate env.representation env.copyEnum ctorInfo
    fn.params fn.argTypes fn.retType fn.body
  guard (sameModuleCtor env.modName predRes.constructor == Just layout.nodeCtor)
  let ProperName tn = predRes.typeName
  guard (tn == layout.typeName)
  -- Map each parameter name to its canonical field index in nodeCtor.fields
  let paramToField = Map.fromFoldable (Array.mapMaybe (\(Tuple fIdx pIdx) ->
        Array.index fn.params pIdx <#> \pName -> Tuple pName [ fIdx ])
        (Array.mapWithIndex Tuple predRes.fieldParams))
  leaves <- collectBalLeaves env layout paramToField [] fn.body
  -- Classify each leaf as either identity default or a 3-node rotation
  classified <- traverse (classifyBalLeaf env layout) leaves
  let rotations0 = Array.catMaybes classified
  -- Must cover all 4 (childSlot, grandSlot) shapes and agree on tagIdx / guardTag / triggerTag
  firstRot <- Array.head rotations0
  guard (Array.all (\r -> r.tagIdx == firstRot.tagIdx && r.guardTag == firstRot.guardTag && r.triggerTag == firstRot.triggerTag) rotations0)
  tagTy <- Array.index layout.fields firstRot.tagIdx
  guard (env.copyEnum tagTy)
  guard (firstRot.guardTag /= firstRot.triggerTag)
  -- Deduplicate rotations by (childSlot, grandSlot), ensuring identical definitions if duplicated
  deduped <- foldl (\mbAcc r -> do
    acc <- mbAcc
    case Array.find (\x -> x.childSlot == r.rot.childSlot && x.grandSlot == r.rot.grandSlot) acc of
      Just existing -> do
        guard (existing.rootFields == r.rot.rootFields && existing.leftFields == r.rot.leftFields && existing.rightFields == r.rot.rightFields)
        pure acc
      Nothing -> pure (Array.snoc acc r.rot)
  ) (Just []) rotations0
  let requiredShapes =
        [ Tuple layout.leftIdx layout.leftIdx
        , Tuple layout.leftIdx layout.rightIdx
        , Tuple layout.rightIdx layout.leftIdx
        , Tuple layout.rightIdx layout.rightIdx
        ]
  guard (Array.all (\(Tuple c g) -> Array.any (\r -> r.childSlot == c && r.grandSlot == g) deduped) requiredShapes)
  pure
    { fn
    , layout
    , fieldParams: predRes.fieldParams
    , tagIdx: firstRot.tagIdx
    , tagTypeRepr: env.representation tagTy
    , guardTag: firstRot.guardTag
    , triggerTag: firstRot.triggerTag
    , rotations: deduped
    }

type BalLeaf =
  { aliases :: Map String (Array Int)
  , facts :: Array PathFact
  , value :: NeutralExpr
  }

resolveFieldPath :: BalancedEnv -> TreeLayout -> Map String (Array Int) -> NeutralExpr -> Maybe (Array Int)
resolveFieldPath env layout aliases expr = case stripExpr expr of
  NeutralExpr (Local (Just (Ident n)) _) -> Map.lookup n aliases
  NeutralExpr (Local Nothing lvl) -> Map.lookup ("lvl_" <> show (unwrap lvl)) aliases
  NeutralExpr (Accessor base (GetCtorField q _ (ProperName tn) (Ident cn) _ idx)) -> do
    guard (tn == layout.typeName && cn == layout.nodeCtor && sameModuleCtor env.modName q == Just layout.nodeCtor)
    p <- resolveFieldPath env layout aliases base
    pure (Array.snoc p idx)
  _ -> Nothing

extractCondFacts :: BalancedEnv -> TreeLayout -> Map String (Array Int) -> NeutralExpr -> Maybe (Array PathFact)
extractCondFacts env layout aliases expr = case stripExpr expr of
  NeutralExpr (Lit (LitBoolean true)) -> Just []
  NeutralExpr (PrimOp (Op1 (OpIsTag q) target)) -> do
    ctorName <- sameModuleCtor env.modName q
    path <- resolveFieldPath env layout aliases target
    pure [ { path, ctor: ctorName } ]
  NeutralExpr (PrimOp (Op2 OpBooleanAnd l r)) -> do
    fl <- extractCondFacts env layout aliases l
    fr <- extractCondFacts env layout aliases r
    pure (fl <> fr)
  _ -> Nothing

collectBalLeaves :: BalancedEnv -> TreeLayout -> Map String (Array Int) -> Array PathFact -> NeutralExpr -> Maybe (Array BalLeaf)
collectBalLeaves env layout aliases facts expr = case stripExpr expr of
  NeutralExpr (Let mbId lvl val body) -> do
    path <- resolveFieldPath env layout aliases val
    let nm = case mbId of
          Just (Ident n) -> n
          Nothing -> "lvl_" <> show (unwrap lvl)
    collectBalLeaves env layout (Map.insert nm path aliases) facts body
  NeutralExpr (Branch branches def) -> do
    let goBranches arr = case Array.uncons arr of
          Nothing -> collectBalLeaves env layout aliases facts def
          Just { head: Pair cond yes, tail } -> do
            newFacts <- extractCondFacts env layout aliases cond
            yesLeaves <- collectBalLeaves env layout aliases (facts <> newFacts) yes
            noLeaves <- goBranches tail
            pure (yesLeaves <> noLeaves)
    goBranches (NEA.toArray branches)
  NeutralExpr (CtorSaturated _ _ _ _ _) ->
    Just [ { aliases, facts, value: stripExpr expr } ]
  _ -> Nothing

matchNodeCtor :: BalancedEnv -> TreeLayout -> NeutralExpr -> Maybe (Array NeutralExpr)
matchNodeCtor env layout expr = case stripExpr expr of
  NeutralExpr (CtorSaturated q _ (ProperName tn) (Ident cn) fields)
    | tn == layout.typeName && cn == layout.nodeCtor
      && sameModuleCtor env.modName q == Just layout.nodeCtor
      && Array.length fields == Array.length layout.fields ->
        Just (map (\(Tuple _ v) -> v) fields)
  _ -> Nothing

matchEnumCtor :: BalancedEnv -> NeutralExpr -> Maybe String
matchEnumCtor env expr = case stripExpr expr of
  NeutralExpr (CtorSaturated q _ _ (Ident cn) []) | sameModuleCtor env.modName q == Just cn -> Just cn
  NeutralExpr (CtorDef _ _ (Ident cn) []) -> Just cn
  NeutralExpr (Var q) -> sameModuleCtor env.modName q
  _ -> Nothing

classifyBalLeaf
  :: BalancedEnv
  -> TreeLayout
  -> BalLeaf
  -> Maybe (Maybe { tagIdx :: Int, guardTag :: String, triggerTag :: String, rot :: RotationCase })
classifyBalLeaf env layout leaf = do
  rootArgs <- matchNodeCtor env layout leaf.value
  -- Check if identity default: rootArgs[i] == path [i] for every i
  let isIdentity = Array.all (\(Tuple i arg) ->
        resolveFieldPath env layout leaf.aliases arg == Just [ i ]) (Array.mapWithIndex Tuple rootArgs)
  if isIdentity then Just Nothing
  else do
    -- Must be a 3-node rotation: left and right children of rootArgs are both nodeCtor
    leftExpr <- Array.index rootArgs layout.leftIdx
    rightExpr <- Array.index rootArgs layout.rightIdx
    leftArgs <- matchNodeCtor env layout leftExpr
    rightArgs <- matchNodeCtor env layout rightExpr
    -- Find (tagIdx, guardTag, childSlot, grandSlot, triggerTag) from leaf.facts!
    -- Pick the active grandchild fact [cs, gs, ti] FIRST (an outer branch may also carry
    -- a sibling [otherChild, ti] fact when the sibling failed its own grandchild check!).
    rootTagFact <- Array.find (\f -> case f.path of
      [ ti ] -> maybeCopyEnum layout.fields ti
      _ -> false) leaf.facts
    tagIdx <- Array.head rootTagFact.path
    let guardTag = rootTagFact.ctor
    grandTagFact <- Array.find (\f -> case f.path of
      [ cs, gs, ti ] ->
        (cs == layout.leftIdx || cs == layout.rightIdx)
        && (gs == layout.leftIdx || gs == layout.rightIdx)
        && ti == tagIdx
        && f.ctor /= guardTag
        && Array.any (\cf -> cf.path == [ cs, ti ] && cf.ctor == f.ctor) leaf.facts
      _ -> false) leaf.facts
    childSlot <- Array.head grandTagFact.path
    grandSlot <- Array.index grandTagFact.path 1
    let triggerTag = grandTagFact.ctor
    guard (triggerTag /= guardTag)
    -- Verify child and grandchild constructors are nodeCtor
    guard (Array.any (\f -> f.path == [ childSlot ] && f.ctor == layout.nodeCtor) leaf.facts)
    guard (Array.any (\f -> f.path == [ childSlot, grandSlot ] && f.ctor == layout.nodeCtor) leaf.facts)
    -- Verify 4-state automaton tag invariant: root gets triggerTag, both children get guardTag!
    rootTagExpr <- Array.index rootArgs tagIdx
    leftTagExpr <- Array.index leftArgs tagIdx
    rightTagExpr <- Array.index rightArgs tagIdx
    guard (matchEnumCtor env rootTagExpr == Just triggerTag)
    guard (matchEnumCtor env leftTagExpr == Just guardTag)
    guard (matchEnumCtor env rightTagExpr == Just guardTag)
    -- Verify frontier conservation: the 4 child slots of leftArgs & rightArgs are a permutation of the 4 frontiers
    let otherChild = if childSlot == layout.leftIdx then layout.rightIdx else layout.leftIdx
        otherGrand = if grandSlot == layout.leftIdx then layout.rightIdx else layout.leftIdx
        expectedFrontiers = Set.fromFoldable
          [ [ childSlot, grandSlot, layout.leftIdx ]
          , [ childSlot, grandSlot, layout.rightIdx ]
          , [ childSlot, otherGrand ]
          , [ otherChild ]
          ]
    let classifyField isRoot (Tuple i arg) =
          if isRoot && i == layout.leftIdx then Just (RFCell "left")
          else if isRoot && i == layout.rightIdx then Just (RFCell "right")
          else if i == layout.leftIdx || i == layout.rightIdx then do
            p <- resolveFieldPath env layout leaf.aliases arg
            guard (Set.member p expectedFrontiers)
            pure (RFSubtree p)
          else case matchEnumCtor env arg of
            Just cn -> Just (RFEnum cn)
            Nothing -> do
              p <- resolveFieldPath env layout leaf.aliases arg
              let prefix = Array.dropEnd 1 p
              guard (Array.null prefix || prefix == [ childSlot ] || prefix == [ childSlot, grandSlot ])
              pure (RFScalar p)
    rootFields <- traverse (classifyField true) (Array.mapWithIndex Tuple rootArgs)
    leftFields <- traverse (classifyField false) (Array.mapWithIndex Tuple leftArgs)
    rightFields <- traverse (classifyField false) (Array.mapWithIndex Tuple rightArgs)
    let actualFrontiers = Set.fromFoldable $ Array.mapMaybe (\f -> case f of
          RFSubtree p -> Just p
          _ -> Nothing) (leftFields <> rightFields)
    guard (actualFrontiers == expectedFrontiers)
    pure (Just { tagIdx, guardTag, triggerTag, rot: { childSlot, grandSlot, rootFields, leftFields, rightFields } })
  where
  maybeCopyEnum fields i = case Array.index fields i of
    Just ty -> env.copyEnum ty
    Nothing -> false

-- ---------------------------------------------------------------------------
-- 2. Inserter recognition
-- ---------------------------------------------------------------------------

recognizeInserter :: BalancedEnv -> BalancerSpec -> FnDef -> Maybe InserterSpec
recognizeInserter env bal fn = do
  let layout = bal.layout
  guard fn.recursive
  guard (env.representation fn.retType == layout.selfRepr)
  let treeIndices = Array.mapMaybe (\(Tuple i ty) ->
        if env.representation ty == layout.selfRepr then Just i else Nothing)
        (Array.mapWithIndex Tuple fn.argTypes)
  treeArgIdx <- case treeIndices of
    [ idx ] -> Just idx
    _ -> Nothing
  treeParam <- Array.index fn.params treeArgIdx
  let scalarIndices = Array.filter (_ /= treeArgIdx) (Array.mapWithIndex (\i _ -> i) fn.argTypes)
  guard (Array.all (\i -> maybe false env.copyScalar (Array.index fn.argTypes i)) scalarIndices)
  -- Top-level branch on emptyCtor vs nodeCtor of treeParam
  Tuple emptyArm nodeArm <- splitEmptyNodeBranch env layout treeParam fn.body
  -- Empty arm must construct nodeCtor with tag=triggerTag, left=E, right=E, and pure scalar fields
  emptyFields <- matchNodeCtor env layout emptyArm
  eTag <- Array.index emptyFields bal.tagIdx
  guard (matchEnumCtor env eTag == Just bal.triggerTag)
  eLeft <- Array.index emptyFields layout.leftIdx
  eRight <- Array.index emptyFields layout.rightIdx
  guard (isEmptyExpr env.modName layout (Just treeParam) eLeft)
  guard (isEmptyExpr env.modName layout (Just treeParam) eRight)
  let scalarParamSet = Set.fromFoldable (Array.mapMaybe (Array.index fn.params) scalarIndices)
  leafScalars <- traverse (\(Tuple i e) -> do
    guard (Set.isEmpty (Set.difference (env.freeVars e) scalarParamSet))
    pure (Tuple i e))
    (Array.filter (\(Tuple i _) -> i /= layout.leftIdx && i /= layout.rightIdx) (Array.mapWithIndex Tuple emptyFields))
  -- Node arm must be a pure scalar decision tree whose leaves are DescendLeft / DescendRight / KeepUnchanged
  descent <- parseDescentTree env bal fn treeArgIdx treeParam scalarParamSet nodeArm
  pure { fn, bal, treeArgIdx, scalarIndices, leafScalars, descent }

splitEmptyNodeBranch :: BalancedEnv -> TreeLayout -> String -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
splitEmptyNodeBranch env layout treeParam expr = case stripExpr expr of
  NeutralExpr (Branch branches def) ->
    let
      bs = NEA.toArray branches
      isTagOf ctor cond = case stripExpr cond of
        NeutralExpr (PrimOp (Op1 (OpIsTag q) v)) ->
          sameModuleCtor env.modName q == Just ctor && localName v == Just treeParam
        _ -> false
      isFail e = case stripExpr e of
        NeutralExpr (Fail _) -> true
        _ -> false
    in case bs of
      [ Pair c1 a1, Pair c2 a2 ] | isFail def ->
        if isTagOf layout.emptyCtor c1 && isTagOf layout.nodeCtor c2 then Just (Tuple a1 a2)
        else if isTagOf layout.nodeCtor c1 && isTagOf layout.emptyCtor c2 then Just (Tuple a2 a1)
        else Nothing
      [ Pair c1 a1 ] ->
        if isTagOf layout.emptyCtor c1 then Just (Tuple a1 def)
        else if isTagOf layout.nodeCtor c1 then Just (Tuple def a1)
        else Nothing
      _ -> Nothing
  _ -> Nothing

parseDescentTree
  :: BalancedEnv
  -> BalancerSpec
  -> FnDef
  -> Int
  -> String
  -> Set String
  -> NeutralExpr
  -> Maybe DescentTree
parseDescentTree env bal insFn treeArgIdx treeParam allowedScalars = go allowedScalars
  where
  layout = bal.layout
  scalarFieldAccessor expr = case stripExpr expr of
    NeutralExpr (Accessor base (GetCtorField q _ (ProperName tn) (Ident cn) _ idx))
      | tn == layout.typeName && cn == layout.nodeCtor
        && sameModuleCtor env.modName q == Just layout.nodeCtor
        && localName base == Just treeParam -> Just idx
    _ -> Nothing

  isPureNodeScalarExpr locals e =
    let fvs = env.freeVars e
        onlyAllowed = Set.isEmpty (Set.difference fvs (Set.insert treeParam locals))
    in onlyAllowed && treeOnlyScalarAccessed e

  treeOnlyScalarAccessed expr = case stripExpr expr of
    NeutralExpr (Local (Just (Ident n)) _) -> n /= treeParam
    NeutralExpr (Accessor base (GetCtorField q _ (ProperName tn) (Ident cn) _ idx))
      | localName base == Just treeParam ->
          tn == layout.typeName && cn == layout.nodeCtor
          && sameModuleCtor env.modName q == Just layout.nodeCtor
          && idx /= layout.leftIdx && idx /= layout.rightIdx
    NeutralExpr (PrimOp (Op1 _ a)) -> treeOnlyScalarAccessed a
    NeutralExpr (PrimOp (Op2 _ a b)) -> treeOnlyScalarAccessed a && treeOnlyScalarAccessed b
    NeutralExpr (Lit _) -> true
    NeutralExpr (Var _) -> true
    NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.all (\(Tuple _ v) -> treeOnlyScalarAccessed v) fs
    NeutralExpr (App f args) -> treeOnlyScalarAccessed f && Array.all treeOnlyScalarAccessed (NEA.toArray args)
    _ -> false

  matchesSelfRec sideIdx expr = case stripExpr expr of
    NeutralExpr (App f args) | sameModuleVar env.modName f == Just insFn.ident ->
      let argsArr = NEA.toArray args
      in Array.length argsArr == Array.length insFn.params &&
         Array.all (\(Tuple i arg) ->
           if i == treeArgIdx then scalarFieldAccessor arg == Just sideIdx
           else localName arg == Array.index insFn.params i) (Array.mapWithIndex Tuple argsArr)
    _ -> false

  matchesBalDescent sideIdx expr = case stripExpr expr of
    NeutralExpr (App f args) | sameModuleVar env.modName f == Just bal.fn.ident ->
      let argsArr = NEA.toArray args
      in Array.length argsArr == Array.length bal.fieldParams &&
         Array.all (\(Tuple fIdx pIdx) -> case Array.index argsArr pIdx of
           Just arg ->
             if fIdx == sideIdx then matchesSelfRec sideIdx arg
             else scalarFieldAccessor arg == Just fIdx
           Nothing -> false) (Array.mapWithIndex Tuple bal.fieldParams)
    _ -> false

  matchesKeepUnchanged expr =
    localName expr == Just treeParam ||
    case matchNodeCtor env layout expr of
      Just fields -> Array.all (\(Tuple i f) -> scalarFieldAccessor f == Just i) (Array.mapWithIndex Tuple fields)
      Nothing -> false

  go locals expr =
    if matchesBalDescent layout.leftIdx expr then Just (DescentLeaf DescendLeft)
    else if matchesBalDescent layout.rightIdx expr then Just (DescentLeaf DescendRight)
    else if matchesKeepUnchanged expr then Just (DescentLeaf KeepUnchanged)
    else case stripExpr expr of
      NeutralExpr (Let mbId lvl val body) -> do
        guard (isPureNodeScalarExpr locals val)
        let nm = case mbId of
              Just (Ident n) -> n
              Nothing -> "lvl_" <> show (unwrap lvl)
        bTree <- go (Set.insert nm locals) body
        pure (DescentLet nm val bTree)
      NeutralExpr (Branch branches def) ->
        let goBs arr = case Array.uncons arr of
              Nothing -> go locals def
              Just { head: Pair cond yes, tail } -> do
                guard (isPureNodeScalarExpr locals cond)
                yesT <- go locals yes
                noT <- goBs tail
                pure (DescentBranch cond yesT noT)
        in goBs (NEA.toArray branches)
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- 3. Normalizer recognition (`insert x s = makeBlack (ins x s)`)
-- ---------------------------------------------------------------------------

recognizeNormalizer :: BalancedEnv -> Array FnDef -> InserterSpec -> FnDef -> Maybe NormalizerSpec
recognizeNormalizer env fnDefs ins fn = do
  let bal = ins.bal
      layout = bal.layout
  guard (not fn.recursive)
  guard (env.representation fn.retType == layout.selfRepr)
  let treeIndices = Array.mapMaybe (\(Tuple i ty) ->
        if env.representation ty == layout.selfRepr then Just i else Nothing)
        (Array.mapWithIndex Tuple fn.argTypes)
  treeArgIdx <- case treeIndices of
    [ idx ] -> Just idx
    _ -> Nothing
  treeParam <- Array.index fn.params treeArgIdx
  let scalarIndices = Array.filter (_ /= treeArgIdx) (Array.mapWithIndex (\i _ -> i) fn.argTypes)
  guard (Array.all (\i -> maybe false env.copyScalar (Array.index fn.argTypes i)) scalarIndices)
  let scalarParamSet = Set.fromFoldable (Array.mapMaybe (Array.index fn.params) scalarIndices)
  let matchInsCall e = case stripExpr e of
        NeutralExpr (App f args) | sameModuleVar env.modName f == Just ins.fn.ident ->
          let argsArr = NEA.toArray args
          in if Array.length argsArr /= Array.length ins.fn.params then Nothing
             else do
               tArg <- Array.index argsArr ins.treeArgIdx
               guard (localName tArg == Just treeParam)
               insScalars <- traverse (\i -> do
                 a <- Array.index argsArr i
                 guard (Set.isEmpty (Set.difference (env.freeVars a) scalarParamSet))
                 pure a) ins.scalarIndices
               pure insScalars
        _ -> Nothing
  let isMakeBlackBody varName body = case splitEmptyNodeBranch env layout varName body of
        Just (Tuple emptyArm nodeArm) ->
          isEmptyExpr env.modName layout (Just varName) emptyArm &&
          case matchNodeCtor env layout nodeArm of
            Just fields -> Array.all (\(Tuple i f) ->
              if i == bal.tagIdx then matchEnumCtor env f == Just bal.guardTag
              else case stripExpr f of
                NeutralExpr (Accessor base (GetCtorField q _ (ProperName tn) (Ident cn) _ idx)) ->
                  tn == layout.typeName && cn == layout.nodeCtor
                    && sameModuleCtor env.modName q == Just layout.nodeCtor
                    && localName base == Just varName && idx == i
                _ -> false) (Array.mapWithIndex Tuple fields)
            Nothing -> false
        Nothing -> false
  insScalarArgs <- case stripExpr fn.body of
    -- Inlined makeBlack: `let t = ins x s in case t of T _ a y b -> T B a y b; E -> E`
    NeutralExpr (Let mbId lvl val body) -> do
      sArgs <- matchInsCall val
      let nm = case mbId of
            Just (Ident n) -> n
            Nothing -> "lvl_" <> show (unwrap lvl)
      guard (isMakeBlackBody nm body)
      pure sArgs
    -- Direct call `makeBlack (ins x s)`
    NeutralExpr (App f args) -> do
      helperName <- sameModuleVar env.modName f
      arg <- case NEA.toArray args of
        [ a ] -> Just a
        _ -> Nothing
      sArgs <- matchInsCall arg
      helper <- Array.find (\d -> d.ident == helperName && Array.length d.params == 1) fnDefs
      p0 <- Array.head helper.params
      guard (isMakeBlackBody p0 helper.body)
      pure sArgs
    _ -> Nothing
  pure { fn, ins, treeArgIdx, scalarIndices, insScalarArgs }

-- ---------------------------------------------------------------------------
-- 4. Tail-recursive builder recognition (`buildTree n acc`)
-- ---------------------------------------------------------------------------

recognizeBuilder :: BalancedEnv -> NormalizerSpec -> FnDef -> Maybe BuilderSpec
recognizeBuilder env norm fn = do
  let layout = norm.ins.bal.layout
  guard fn.recursive
  guard (env.representation fn.retType == layout.selfRepr)
  let treeIndices = Array.mapMaybe (\(Tuple i ty) ->
        if env.representation ty == layout.selfRepr then Just i else Nothing)
        (Array.mapWithIndex Tuple fn.argTypes)
  treeArgIdx <- case treeIndices of
    [ idx ] -> Just idx
    _ -> Nothing
  treeParam <- Array.index fn.params treeArgIdx
  let scalarIndices = Array.filter (_ /= treeArgIdx) (Array.mapWithIndex (\i _ -> i) fn.argTypes)
  guard (Array.all (\i -> maybe false env.copyScalar (Array.index fn.argTypes i)) scalarIndices)
  let scalarParamSet = Set.fromFoldable (Array.mapMaybe (Array.index fn.params) scalarIndices)
  body <- parseBuildTree env norm fn treeArgIdx treeParam scalarIndices scalarParamSet fn.body
  guard (hasRecurse body)
  pure { fn, norm, treeArgIdx, scalarIndices, body }
  where
  hasRecurse = case _ of
    BuildLeaf (BuildRecurse _ _) -> true
    BuildLeaf (BuildDone _) -> false
    BuildBranch _ y n -> hasRecurse y || hasRecurse n
    BuildLet _ _ b -> hasRecurse b

parseBuildTree
  :: BalancedEnv
  -> NormalizerSpec
  -> FnDef
  -> Int
  -> String
  -> Array Int
  -> Set String
  -> NeutralExpr
  -> Maybe BuildTree
parseBuildTree env norm buildFn treeArgIdx treeParam scalarIndices = go
  where
  layout = norm.ins.bal.layout
  noTree locals e = Set.isEmpty (Set.difference (env.freeVars e) locals)
  matchNormCall locals e = case stripExpr e of
    NeutralExpr (App f args) | sameModuleVar env.modName f == Just norm.fn.ident ->
      let argsArr = NEA.toArray args
      in if Array.length argsArr /= Array.length norm.fn.params then Nothing
         else do
           tArg <- Array.index argsArr norm.treeArgIdx
           guard (localName tArg == Just treeParam)
           nScalars <- traverse (\i -> do
             a <- Array.index argsArr i
             guard (noTree locals a)
             pure a) norm.scalarIndices
           pure nScalars
    _ -> Nothing

  go locals expr =
    if localName expr == Just treeParam then Just (BuildLeaf (BuildDone true))
    else if isEmptyExpr env.modName layout Nothing expr then Just (BuildLeaf (BuildDone false))
    else case stripExpr expr of
      NeutralExpr (App f args) | sameModuleVar env.modName f == Just buildFn.ident -> do
        let argsArr = NEA.toArray args
        guard (Array.length argsArr == Array.length buildFn.params)
        tArg <- Array.index argsArr treeArgIdx
        normScalars <- matchNormCall locals tArg
        nextScalars <- traverse (\i -> do
          a <- Array.index argsArr i
          guard (noTree locals a)
          pure a) scalarIndices
        pure (BuildLeaf (BuildRecurse nextScalars normScalars))
      NeutralExpr (Let mbId lvl val body) -> do
        guard (noTree locals val)
        let nm = case mbId of
              Just (Ident n) -> n
              Nothing -> "lvl_" <> show (unwrap lvl)
        bTree <- go (Set.insert nm locals) body
        pure (BuildLet nm val bTree)
      NeutralExpr (Branch branches def) ->
        let goBs arr = case Array.uncons arr of
              Nothing -> go locals def
              Just { head: Pair cond yes, tail } -> do
                guard (noTree locals cond)
                yesT <- go locals yes
                noT <- goBs tail
                pure (BuildBranch cond yesT noT)
        in goBs (NEA.toArray branches)
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- 5. Closed read-only consumer recognition (`depth`, `size`, `sum`, ...)
-- ---------------------------------------------------------------------------

recognizeConsumer :: BalancedEnv -> TreeLayout -> FnDef -> Maybe ConsumerSpec
recognizeConsumer env layout fn = do
  guard (env.copyScalar fn.retType)
  guard (env.representation fn.retType /= layout.selfRepr)
  let treeIndices = Array.mapMaybe (\(Tuple i ty) ->
        if env.representation ty == layout.selfRepr then Just i else Nothing)
        (Array.mapWithIndex Tuple fn.argTypes)
  treeArgIdx <- case treeIndices of
    [ idx ] -> Just idx
    _ -> Nothing
  treeParam <- Array.index fn.params treeArgIdx
  let otherIndices = Array.filter (_ /= treeArgIdx) (Array.mapWithIndex (\i _ -> i) fn.argTypes)
  guard (Array.all (\i -> maybe false env.copyScalar (Array.index fn.argTypes i)) otherIndices)
  guard (isReadOnlyTreeUse env layout fn.ident treeArgIdx treeParam fn.body)
  pure { fn, layout, treeArgIdx, otherIndices }

isReadOnlyTreeUse :: BalancedEnv -> TreeLayout -> String -> Int -> String -> NeutralExpr -> Boolean
isReadOnlyTreeUse env layout selfIdent treeArgIdx treeParam = go
  where
  isChildAccess expr = case stripExpr expr of
    NeutralExpr (Accessor base (GetCtorField q _ (ProperName tn) (Ident cn) _ idx)) ->
      tn == layout.typeName && cn == layout.nodeCtor
        && sameModuleCtor env.modName q == Just layout.nodeCtor
        && localName base == Just treeParam
        && (idx == layout.leftIdx || idx == layout.rightIdx)
    _ -> false

  go expr =
    if not (Set.member treeParam (env.freeVars expr)) then true
    else case stripExpr expr of
      NeutralExpr (PrimOp (Op1 (OpIsTag q) v)) ->
        case sameModuleCtor env.modName q of
          Just cn | (cn == layout.emptyCtor || cn == layout.nodeCtor) && localName v == Just treeParam -> true
          _ -> false
      NeutralExpr (Accessor base (GetCtorField q _ (ProperName tn) (Ident cn) _ idx)) ->
        tn == layout.typeName && cn == layout.nodeCtor
          && sameModuleCtor env.modName q == Just layout.nodeCtor
          && localName base == Just treeParam
          && idx /= layout.leftIdx && idx /= layout.rightIdx
      NeutralExpr (App f args) | sameModuleVar env.modName f == Just selfIdent ->
        let argsArr = NEA.toArray args
        in Array.all (\(Tuple i a) ->
             if i == treeArgIdx then isChildAccess a
             else not (Set.member treeParam (env.freeVars a))) (Array.mapWithIndex Tuple argsArr)
      NeutralExpr (App f args) ->
        not (Set.member treeParam (env.freeVars f)) && Array.all go (NEA.toArray args)
      NeutralExpr (PrimOp (Op1 _ a)) -> go a
      NeutralExpr (PrimOp (Op2 _ a b)) -> go a && go b
      NeutralExpr (Let _ _ v b) -> go v && go b
      NeutralExpr (Branch bs def) ->
        Array.all (\(Pair c y) -> go c && go y) (NEA.toArray bs) && go def
      NeutralExpr (Fail _) -> true
      _ -> false
