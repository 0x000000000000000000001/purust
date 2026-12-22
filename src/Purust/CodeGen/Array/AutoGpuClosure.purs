-- | Phase 8.2 transitive cross-module closure builder for `Purwgsl.Kernel`.
-- | Collects the minimal set of upstream bindings, flat ADTs, and newtypes
-- | referenced by a candidate GPU kernel with strict cycle & size guards.
module Purust.CodeGen.Array.AutoGpuClosure
  ( isWgslEligibleBinding
  , collectCoreFnNewtypes
  , extractGpuExportMod
  , buildClosureModulesAndTypes
  , hasLargeConstIntMulAcross
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binding(..), DataDecl, Expr(..), ExprType(..), Ident(..), Literal(..), Meta(..), Module(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.RoutingTypes (GpuExportMod, PureFnInfo)
import Purust.CodeGen.TypeRepr (directCallName, extractAllArgTypes, extractFinalRetType, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purwgsl.Builtins as WgslBuiltins

adtFqn :: String -> Array String -> String
adtFqn name parts =
  if String.contains (Pattern ".") name then name
  else String.joinWith "." parts

-- | Conservative fast check whether a type can appear in a WGSL-eligible pure helper
-- | (excludes `Number`, `String`, `Char`, `Effect`, `ST`, higher-order closures, etc.).
isWgslCandidateType :: Boolean -> ExprType -> Boolean
isWgslCandidateType allowTopArray = go true
  where
  go top ty = case unwrapType ty of
    Int -> true
    Boolean -> true
    Unit -> true
    Number -> false
    String -> false
    Char -> false
    Any -> false
    Func _ _ -> false
    TypeVar _ -> true
    Array el -> top && allowTopArray && (unwrapType el == Int || isFloat32Type el)
    Record (Row fields Nothing) ->
      Array.all (\(Tuple _ fTy) -> go false fTy) fields
    Record _ -> false
    ADT name fqnParts args ->
      not (isForbiddenGpuAdt (adtFqn name fqnParts)) && Array.all (go false) args
    _ -> false

isForbiddenGpuAdt :: String -> Boolean
isForbiddenGpuAdt fqn =
  String.indexOf (Pattern "Effect.") fqn == Just 0
    || String.indexOf (Pattern "Control.Monad.ST.") fqn == Just 0
    || String.indexOf (Pattern "Data.List.") fqn == Just 0
    || String.indexOf (Pattern "Data.Map.") fqn == Just 0
    || String.indexOf (Pattern "Data.Set.") fqn == Just 0
    || fqn == "Prim.String"
    || fqn == "Prim.Number"
    || fqn == "Prim.Char"

isWgslIntrinsicVar :: Qualified Ident -> Boolean
isWgslIntrinsicVar q@(Qualified mbMod (Ident nm)) =
  WgslBuiltins.isBuiltinQualified q
    || case mbMod of
         Just (ModuleName "Data.Array") -> nm == "indexImpl" || nm == "length"
         Just (ModuleName "Purwgsl.Hof") -> true
         _ -> false

-- | Fast O(AST) check whether a pure top-level binding is a WGSL candidate
-- | (allowing calls to WGSL builtins, local/upstream `wgslEligible` helpers, and pure constructors).
isWgslEligibleBinding
  :: String
  -> Map String PureFnInfo
  -> Set String
  -> ExprType
  -> NeutralExpr
  -> Boolean
isWgslEligibleBinding currentMod pureFns selfNames rawTy expr =
  let
    args = extractAllArgTypes rawTy
    ret = extractFinalRetType rawTy
    sigOk =
      Array.all (isWgslCandidateType true) args
        && isWgslCandidateType false ret
  in sigOk && go Set.empty expr
  where
  go localLvls e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Lit lit) -> case lit of
      LitInt _ -> true
      LitNumber _ -> true
      LitBoolean _ -> true
      LitRecord props -> Array.all (\(Prop _ v) -> go localLvls v) props
      _ -> false
    NeutralExpr (Var q@(Qualified mbMod (Ident nm))) ->
      if isWgslIntrinsicVar q then true
      else
        let
          modStr = case mbMod of
            Just (ModuleName m) -> String.replaceAll (Pattern ".") (Replacement "_") m
            Nothing -> currentMod
          fullName = modStr <> "_" <> sanitizeIdent nm
          firstCh = String.take 1 nm
        in
          Set.member fullName selfNames
            || (firstCh >= "A" && firstCh <= "Z" && not (isForbiddenGpuAdt (maybeDotted mbMod <> "." <> nm)))
            || case Map.lookup fullName pureFns of
                 Just info -> info.wgslEligible
                 Nothing -> false
    NeutralExpr (PrimOp op) -> case op of
      Op1 _ a -> go localLvls a
      Op2 op2 a b -> case op2 of
        OpNumberNum _ -> false
        OpNumberOrd _ -> false
        OpStringAppend -> false
        OpStringOrd _ -> false
        OpCharOrd _ -> false
        _ -> go localLvls a && go localLvls b
    NeutralExpr (Abs bs b) ->
      let lvls = foldl (\s (Tuple _ l) -> Set.insert l s) localLvls (NonEmptyArray.toArray bs)
      in go lvls b
    NeutralExpr (UncurriedAbs bs b) ->
      let lvls = foldl (\s (Tuple _ l) -> Set.insert l s) localLvls bs
      in go lvls b
    NeutralExpr (App fn args) ->
      go localLvls fn && Array.all (go localLvls) (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) ->
      go localLvls fn && Array.all (go localLvls) args
    NeutralExpr (Accessor t _) -> go localLvls t
    NeutralExpr (Update t ps) ->
      go localLvls t && Array.all (\(Prop _ v) -> go localLvls v) ps
    NeutralExpr (CtorSaturated _ _ _ _ fs) ->
      Array.all (\(Tuple _ v) -> go localLvls v) fs
    NeutralExpr (Let _ lvl v b) ->
      go localLvls v && go (Set.insert lvl localLvls) b
    NeutralExpr (LetRec lvl bs b) ->
      let lvls = Set.insert lvl localLvls
      in Array.all (\(Tuple _ rhs) -> go lvls rhs) (NonEmptyArray.toArray bs) && go lvls b
    NeutralExpr (Branch bs fb) ->
      Array.all (\(Pair c a) -> go localLvls c && go localLvls a) (NonEmptyArray.toArray bs)
        && (isUnreachable fb || go localLvls fb)
    NeutralExpr PrimUndefined -> true
    NeutralExpr (Fail _) -> true
    _ -> false

  maybeDotted = case _ of
    Just (ModuleName m) -> m
    Nothing -> String.replaceAll (Pattern "_") (Replacement ".") currentMod

  isUnreachable x = case stripCodegenWrappers x of
    NeutralExpr (Fail _) -> true
    NeutralExpr PrimUndefined -> true
    _ -> false

-- | Collect CoreFn `IsNewtype` type and constructor FQNs from a module (matches `purwgsl`).
collectCoreFnNewtypes :: Module Ann -> { newtypeTypes :: Set String, newtypeCtors :: Set String }
collectCoreFnNewtypes (Module m) =
  let
    dotted = unwrap m.name
    exprMeta = case _ of
      ExprAbs (Ann a) _ _ -> a.meta
      ExprConstructor (Ann a) _ _ _ -> a.meta
      ExprVar (Ann a) _ -> a.meta
      _ -> Nothing
    isNtBind (Ann a) e = a.meta == Just IsNewtype || exprMeta e == Just IsNewtype
    ctorsInMod = foldl (\s b -> case b of
      NonRec (Binding ann (Ident n) e) | isNtBind ann e -> Set.insert (dotted <> "." <> n) s
      _ -> s
    ) Set.empty m.decls
    typesInMod = foldl (\s decl -> case decl.constructors of
      [ single ] | Array.length single.fields == 1 && Set.member (dotted <> "." <> single.name) ctorsInMod ->
        Set.insert (dotted <> "." <> decl.name) s
      _ -> s
    ) Set.empty m.dataDecls
  in { newtypeTypes: typesInMod, newtypeCtors: ctorsInMod }

-- | Check whether a `DataDecl` is flat and non-recursive (safe to register in WGSL `TypeRegistry`).
isFlatGpuDataDecl :: String -> DataDecl -> Boolean
isFlatGpuDataDecl dotted decl =
  let
    selfFqn = dotted <> "." <> decl.name
    okField ty = case unwrapType ty of
      ADT name fqnParts args ->
        let fqn = adtFqn name fqnParts
        in fqn /= selfFqn && not (isForbiddenGpuAdt fqn) && Array.all okField args
      other -> isWgslCandidateType false other
  in
    not (Array.null decl.constructors)
      && Array.all (\c -> Array.all okField c.fields) decl.constructors

-- | Extract the compact GPU-exportable slice of a module (`wgslEligible` non-recursive
-- | bindings + flat `dataDecls` + newtypes). Returns `Nothing` when nothing is exportable.
extractGpuExportMod
  :: Module Ann
  -> BackendModule
  -> Map String ExprType
  -> Map String PureFnInfo
  -> Maybe GpuExportMod
extractGpuExportMod coreFnMod backendMod aritiesMap modPureFns =
  let
    dotted = unwrap backendMod.name
    modStr = String.replaceAll (Pattern ".") (Replacement "_") dotted
    eligibleBindings = Array.concatMap (\g ->
      if g.recursive then []
      else Array.filter (\(Tuple (Ident n) _) ->
        let fullName = modStr <> "_" <> sanitizeIdent n
        in case Map.lookup fullName modPureFns of
             Just info -> info.wgslEligible
             Nothing -> false
      ) g.bindings
    ) backendMod.bindings
    eligibleArities = foldl (\acc (Tuple (Ident n) _) ->
      let fullName = modStr <> "_" <> sanitizeIdent n
      in case Map.lookup fullName aritiesMap of
           Just ty -> Map.insert fullName ty acc
           Nothing -> acc
    ) Map.empty eligibleBindings
    flatDecls = Array.filter (isFlatGpuDataDecl dotted) backendMod.dataDecls
    nt = collectCoreFnNewtypes coreFnMod
  in
    if Array.null eligibleBindings && Array.null flatDecls && Set.isEmpty nt.newtypeTypes then Nothing
    else Just
      { name: backendMod.name
      , dataDecls: flatDecls
      , bindings: eligibleBindings
      , arities: eligibleArities
      , newtypeTypes: nt.newtypeTypes
      , newtypeCtors: nt.newtypeCtors
      }

-- | Collect all `Qualified Ident` function references and external module names
-- | (from ADTs, constructors, and value references) inside an expression.
collectExprRefs
  :: ModuleName
  -> NeutralExpr
  -> { fnRefs :: Array (Qualified Ident), adtMods :: Set String }
collectExprRefs selfMod = go { fnRefs: [], adtMods: Set.empty }
  where
  addAdtModFromFqn fqn acc =
    case String.lastIndexOf (Pattern ".") fqn of
      Just idx ->
        let mn = String.take idx fqn
        in if mn == unwrap selfMod || mn == "Prim" || mn == "Data.Maybe" || mn == "Data.Ordering" || mn == "Data.Tuple" || mn == "Data.Either" || mn == "Data.Float32"
           then acc
           else acc { adtMods = Set.insert mn acc.adtMods }
      Nothing -> acc

  onType acc ty = case ty of
    ADT name fqnParts args -> foldl onType (addAdtModFromFqn (adtFqn name fqnParts) acc) args
    Array el -> onType acc el
    Record (Row fs tl) ->
      let a1 = foldl (\a (Tuple _ t) -> onType a t) acc fs
      in fromMaybe a1 (map (onType a1) tl)
    Func as r -> onType (foldl onType acc as) r
    CoreFn.TypeApp f as -> foldl onType (onType acc f) as
    ForAll _ t -> onType acc t
    ConstrainedType _ t -> onType acc t
    _ -> acc

  addQualMod mbMod acc = case mbMod of
    Just (ModuleName mn) | mn /= unwrap selfMod && mn /= "Data.Maybe" && mn /= "Data.Ordering" && mn /= "Data.Tuple" && mn /= "Data.Either" && mn /= "Data.Float32" ->
      acc { adtMods = Set.insert mn acc.adtMods }
    _ -> acc

  go acc (NeutralExpr syn) = case syn of
    Typed ty inner -> go (onType acc ty) inner
    Var q@(Qualified mbMod (Ident nm)) ->
      if isWgslIntrinsicVar q then acc
      else
        let firstCh = String.take 1 nm
        in if firstCh >= "A" && firstCh <= "Z" then addQualMod mbMod acc
           else acc { fnRefs = Array.snoc acc.fnRefs q }
    Lit (LitArray es) -> foldl go acc es
    Lit (LitRecord ps) -> foldl (\a (Prop _ v) -> go a v) acc ps
    PrimOp (Op1 _ a) -> go acc a
    PrimOp (Op2 _ a b) -> go (go acc a) b
    App f args -> foldl go (go acc f) (NonEmptyArray.toArray args)
    UncurriedApp f args -> foldl go (go acc f) args
    Abs _ b -> go acc b
    UncurriedAbs _ b -> go acc b
    Accessor t accKind ->
      let acc1 = case accKind of
            GetCtorField (Qualified mbMod _) _ _ _ _ _ -> addQualMod mbMod acc
            _ -> acc
      in go acc1 t
    Update t ps -> foldl (\a (Prop _ v) -> go a v) (go acc t) ps
    CtorSaturated (Qualified mbMod _) _ _ _ fs ->
      foldl (\a (Tuple _ v) -> go a v) (addQualMod mbMod acc) fs
    Let _ _ v b -> go (go acc v) b
    LetRec _ bs b -> go (foldl (\a (Tuple _ rhs) -> go a rhs) acc (NonEmptyArray.toArray bs)) b
    Branch bs fb ->
      go (foldl (\a (Pair c arm) -> go (go a c) arm) acc (NonEmptyArray.toArray bs)) fb
    _ -> acc

-- | Collect external module names referenced in an `ExprType`.
collectTypeAdtMods :: ModuleName -> ExprType -> Set String
collectTypeAdtMods selfMod = go Set.empty
  where
  addFqn fqn acc = case String.lastIndexOf (Pattern ".") fqn of
    Just idx ->
      let mn = String.take idx fqn
      in if mn == unwrap selfMod || mn == "Prim" || mn == "Data.Maybe" || mn == "Data.Ordering" || mn == "Data.Tuple" || mn == "Data.Either" || mn == "Data.Float32"
         then acc
         else Set.insert mn acc
    Nothing -> acc
  go acc = case _ of
    ADT name fqnParts args -> foldl go (addFqn (adtFqn name fqnParts) acc) args
    Array el -> go acc el
    Record (Row fs tl) ->
      let a1 = foldl (\a (Tuple _ t) -> go a t) acc fs
      in fromMaybe a1 (map (go a1) tl)
    Func as r -> go (foldl go acc as) r
    CoreFn.TypeApp f as -> go (foldl go acc as) f
    ForAll _ t -> go acc t
    ConstrainedType _ t -> go acc t
    _ -> acc

-- | Build the minimal transitive set of `BackendModule`s, `rawTypes`, and `NewtypeInfo`
-- | needed by `Purwgsl.Kernel` to compile `entryExpr`.
-- | Fast path: single-module kernels avoid all closure overhead.
-- | Bounded to 64 transitive functions and 16 modules; rejects cyclic cross-module recursion cleanly.
buildClosureModulesAndTypes
  :: String
  -> Map String ExprType
  -> Map String GpuExportMod
  -> BackendModule
  -> Ident
  -> ExprType
  -> NeutralExpr
  -> Maybe
       { modules :: Array BackendModule
       , rawTypes :: Map (Qualified Ident) ExprType
       , newtypeInfo :: { newtypeTypes :: Set String, newtypeCtors :: Set String }
       , entryQual :: Qualified Ident
       }
buildClosureModulesAndTypes currentMod aritiesMap extGpuMods backendMod entryIdent entryTy entryExpr =
  let
    modName = backendMod.name
    selfDotted = unwrap modName
    entryQual = Qualified (Just modName) entryIdent
    localExprMap = Map.fromFoldable $ Array.concatMap
      (\g -> map (\(Tuple id e) -> Tuple id e) g.bindings)
      backendMod.bindings
    modTypes = foldl (\acc g ->
      foldl (\m (Tuple id@(Ident n) _) ->
        case Map.lookup (currentMod <> "_" <> sanitizeIdent n) aritiesMap of
          Just ty -> Map.insert (Qualified (Just modName) id) ty m
          Nothing -> m
      ) acc g.bindings
    ) Map.empty backendMod.bindings
    baseRawTypes = Map.insert entryQual entryTy modTypes
    augMod = backendMod
      { bindings = Array.snoc backendMod.bindings
          { recursive: false
          , bindings: [ Tuple entryIdent entryExpr ]
          }
      }
    -- Seed queue from entryExpr + any local bindings it calls
    seedLocal visitedL accExt queueL = case Array.uncons queueL of
      Nothing -> accExt
      Just { head: e, tail } ->
        let
          refs = collectExprRefs modName e
          nextStep st (Qualified mbMod id) = case mbMod of
            Nothing ->
              if Set.member id st.visL then st
              else case Map.lookup id localExprMap of
                Just le -> st { visL = Set.insert id st.visL, qL = Array.snoc st.qL le }
                Nothing -> st
            Just m | m == modName ->
              if Set.member id st.visL then st
              else case Map.lookup id localExprMap of
                Just le -> st { visL = Set.insert id st.visL, qL = Array.snoc st.qL le }
                Nothing -> st
            Just (ModuleName depDotted) ->
              st { extFns = Array.snoc st.extFns (Tuple depDotted id) }
          res = foldl nextStep { visL: visitedL, qL: tail, extFns: accExt.extFns } refs.fnRefs
        in seedLocal res.visL { extFns: res.extFns, adtMods: Set.union accExt.adtMods refs.adtMods } res.qL

    seeded = seedLocal Set.empty { extFns: [], adtMods: collectTypeAdtMods modName entryTy } [ entryExpr ]
    localNt = case Map.lookup selfDotted extGpuMods of
      Just selfDep -> { newtypeTypes: selfDep.newtypeTypes, newtypeCtors: selfDep.newtypeCtors }
      Nothing -> { newtypeTypes: Set.empty, newtypeCtors: Set.empty }
  in
    if Array.null seeded.extFns && Set.isEmpty seeded.adtMods then
      Just
        { modules: [ augMod ]
        , rawTypes: baseRawTypes
        , newtypeInfo: localNt
        , entryQual
        }
    else
      -- BFS transitive closure across upstream `extGpuMods`
      let
        maxFns = 64
        maxMods = 16
        bfs st queue = case Array.uncons queue of
          Nothing -> Just st
          Just { head: Tuple depDotted id@(Ident nm), tail } ->
            let key = depDotted <> "." <> nm
            in if Set.member key st.visitedFns then bfs st tail
               else if Set.size st.visitedFns >= maxFns then Nothing
               else case Map.lookup depDotted extGpuMods of
                 Nothing -> Nothing -- Missing upstream GPU export -> conservative reject
                 Just depMod ->
                   let
                     depModStr = String.replaceAll (Pattern ".") (Replacement "_") depDotted
                     fullName = depModStr <> "_" <> sanitizeIdent nm
                   in case Array.find (\(Tuple bid _) -> bid == id) depMod.bindings of
                     Nothing -> Nothing -- Symbol not GPU-eligible in upstream module
                     Just (Tuple _ depExpr) -> do
                       depTy <- case Map.lookup fullName depMod.arities of
                         Just t -> Just t
                         Nothing -> Map.lookup fullName aritiesMap
                       let
                         refs = collectExprRefs depMod.name depExpr
                         -- Reject cycles back into selfDotted
                         hasSelfCycle = Array.any (\(Qualified mbM _) -> mbM == Just modName) refs.fnRefs
                       if hasSelfCycle then Nothing
                       else
                         let
                           nextQueue = foldl (\q (Qualified mbM cid) ->
                             let targetMod = case mbM of
                                   Just (ModuleName m) -> m
                                   Nothing -> depDotted
                             in Array.snoc q (Tuple targetMod cid)
                           ) tail refs.fnRefs
                           prevBinds = fromMaybe [] (Map.lookup depDotted st.modBindings)
                           nextMods = Set.unions [ Set.insert depDotted st.includedMods, refs.adtMods, collectTypeAdtMods depMod.name depTy ]
                         in if Set.size nextMods > maxMods then Nothing
                            else bfs
                              { visitedFns: Set.insert key st.visitedFns
                              , includedMods: nextMods
                              , modBindings: Map.insert depDotted (Array.snoc prevBinds (Tuple id depExpr)) st.modBindings
                              , rawTypes: Map.insert (Qualified (Just depMod.name) id) depTy st.rawTypes
                              }
                              nextQueue
      in do
        finalSt <- bfs
          { visitedFns: Set.empty
          , includedMods: seeded.adtMods
          , modBindings: Map.empty
          , rawTypes: baseRawTypes
          }
          seeded.extFns
        -- Materialize minimal BackendModule for every included upstream module
        let
          buildDepMod depDotted = do
            dep <- Map.lookup depDotted extGpuMods
            let binds = fromMaybe [] (Map.lookup depDotted finalSt.modBindings)
            Just
              { mod:
                  { name: dep.name
                  , comments: []
                  , imports: Set.empty
                  , dataTypes: Map.empty
                  , bindings: map (\b -> { recursive: false, bindings: [ b ] }) binds
                  , exports: Set.empty
                  , reExports: Set.empty
                  , dataDecls: dep.dataDecls
                  , classDecls: []
                  , foreign: Map.empty
                  , implementations: Map.empty
                  , directives: Map.empty
                  }
              , ntTypes: dep.newtypeTypes
              , ntCtors: dep.newtypeCtors
              }
          depList = Array.fromFoldable (Set.delete selfDotted finalSt.includedMods)
        builtDeps <- Array.foldM (\acc d -> map (Array.snoc acc) (buildDepMod d)) [] depList
        let
          ntInfo = foldl (\acc d ->
            { newtypeTypes: Set.union acc.newtypeTypes d.ntTypes
            , newtypeCtors: Set.union acc.newtypeCtors d.ntCtors
            }
          ) localNt builtDeps
        Just
          { modules: Array.cons augMod (map _.mod builtDeps)
          , rawTypes: finalSt.rawTypes
          , newtypeInfo: ntInfo
          , entryQual
          }

-- | Cross-module version of `hasLargeConstIntMul`: checks both local bindings
-- | and any transitively called upstream bindings in `extGpuMods`.
hasLargeConstIntMulAcross :: String -> Map String GpuExportMod -> BackendModule -> NeutralExpr -> Boolean
hasLargeConstIntMulAcross currentMod extGpuMods backendMod root =
  let
    localExprs :: Map String NeutralExpr
    localExprs = Map.fromFoldable $ Array.concatMap
      (\g -> map (\(Tuple (Ident n) e) -> Tuple (currentMod <> "_" <> sanitizeIdent n) e) g.bindings)
      backendMod.bindings
    lookupExt nm = case Map.lookup nm localExprs of
      Just e -> Just e
      Nothing ->
        -- Scan extGpuMods only when a Var isn't local
        Array.findMap (\dep ->
          let depModStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap dep.name)
              prefix = depModStr <> "_"
          in if String.indexOf (Pattern prefix) nm == Just 0 then
               let suffix = String.drop (String.length prefix) nm
               in map (\(Tuple _ e) -> e) (Array.find (\(Tuple (Ident bn) _) -> sanitizeIdent bn == suffix) dep.bindings)
             else Nothing
        ) (Array.fromFoldable (Map.values extGpuMods))
    isLargeLit e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt k)) -> k > 2097152 || k < (-2097152)
      _ -> false
    go visited expr = case stripCodegenWrappers expr of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) a b)) ->
        isLargeLit a || isLargeLit b || go visited a || go visited b
      NeutralExpr (PrimOp (Op1 _ a)) -> go visited a
      NeutralExpr (PrimOp (Op2 _ a b)) -> go visited a || go visited b
      NeutralExpr (App fn args) ->
        go visited fn || Array.any (go visited) (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) ->
        go visited fn || Array.any (go visited) args
      NeutralExpr (Var _) -> case directCallName currentMod expr of
        Just nm | not (Set.member nm visited) -> case lookupExt nm of
          Just rhs -> go (Set.insert nm visited) rhs
          Nothing -> false
        _ -> false
      NeutralExpr (Let _ _ v b) -> go visited v || go visited b
      NeutralExpr (LetRec _ binds b) ->
        Array.any (\(Tuple _ rhs) -> go visited rhs) (NonEmptyArray.toArray binds) || go visited b
      NeutralExpr (Abs _ b) -> go visited b
      NeutralExpr (UncurriedAbs _ b) -> go visited b
      NeutralExpr (Branch bs fb) ->
        Array.any (\(Pair c a) -> go visited c || go visited a) (NonEmptyArray.toArray bs) || go visited fb
      NeutralExpr (Accessor t _) -> go visited t
      NeutralExpr (Update t ps) ->
        go visited t || Array.any (\(Prop _ v) -> go visited v) ps
      NeutralExpr (CtorSaturated _ _ _ _ fs) ->
        Array.any (\(Tuple _ v) -> go visited v) fs
      NeutralExpr (Lit (LitRecord ps)) ->
        Array.any (\(Prop _ v) -> go visited v) ps
      _ -> false
  in go Set.empty root
