-- | Global specialisation for the Rust backend.
-- |
-- | The optimizer keeps polymorphic definitions generic, so a Church numeral
-- | or a fold passed through a type variable stays boxed at every use. This
-- | pass collects the types a global is actually instantiated at, injects a
-- | specialised binding for each of them, and rewrites the call sites, which
-- | also eliminates the dictionaries that become dead (DPE).
-- |
-- | Ported from the Go backend integration (`Gopurs.Monomorphization`), which
-- | runs the same pass in production.
module Purust.Opt.Monomorphization
  ( buildGlobalTypes
  , monomorphizeLocalConstrained
  , monomorphizeModules
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.List (List)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), Expr(..), ExprType(..), Guard(..), Ident(..), Import(..), Module(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn.Usage (invalidateSourceUsageModule)
import PureScript.Backend.Optimizer.FfiSupport (hashString)
import PureScript.Backend.Optimizer.Monomorphize (Instantiation, collectInstantiations, getExprAnn, isStatic, monomorphize, transitiveCollect)
import Purust.Opt.AdtMonomorph (eligiblePolyAdtKeys)
import Purust.Dependencies as Dependencies

type GlobalAstMap = Map String (Binding Ann)

-- | TAST types indexed by qualified name, foreign declarations included. The
-- | monomorphizer filters candidates with the type table captured before any
-- | specialisation happened.
buildGlobalTypes :: Array (Module Ann) -> Map String ExprType
buildGlobalTypes = Array.foldl addModuleTypes Map.empty

addModuleTypes :: Map String ExprType -> Module Ann -> Map String ExprType
addModuleTypes types (Module mod) =
  let
    moduleName = unwrap mod.name
    withDefinitions = Array.foldl (addBindTypes moduleName) types mod.decls
    foreignTypes = Map.toUnfoldable mod.foreign :: Array (Tuple Ident (Maybe ExprType))
  in
    foldl (addForeignType moduleName) withDefinitions foreignTypes

addBindTypes :: String -> Map String ExprType -> Bind Ann -> Map String ExprType
addBindTypes moduleName types = case _ of
  NonRec binding -> addBindingType moduleName types binding
  Rec bindings -> Array.foldl (addBindingType moduleName) types bindings

addBindingType :: String -> Map String ExprType -> Binding Ann -> Map String ExprType
addBindingType moduleName types binding@(Binding _ (Ident name) _) =
  case bindingType binding of
    Just ty -> Map.insert (moduleName <> "." <> name) ty types
    Nothing -> types

-- Prefer the binding annotation, then the expression annotation, then the
-- fallback for application results. An explicit Any is preserved.
bindingType :: Binding Ann -> Maybe ExprType
bindingType (Binding (Ann annotation) _ expr) = case annotation.type of
  Just ty -> Just ty
  Nothing -> case getExprAnn expr of
    Ann { type: Just ty } -> Just ty
    _ -> inferExprType expr

addForeignType :: String -> Map String ExprType -> Tuple Ident (Maybe ExprType) -> Map String ExprType
addForeignType moduleName types (Tuple (Ident name) mbType) = case mbType of
  Just ty -> Map.insert (moduleName <> "." <> name) ty types
  Nothing -> types

inferExprType :: Expr Ann -> Maybe ExprType
inferExprType (ExprApp _ fn _) = case getExprAnn fn of
  Ann { type: Just ty } -> getReturnType ty
  _ -> case inferExprType fn of
    Just ty -> getReturnType ty
    Nothing -> Nothing
inferExprType (ExprTypeApp _ fn _) = inferExprType fn
inferExprType _ = Nothing

getReturnType :: ExprType -> Maybe ExprType
getReturnType (ForAll _ ty) = getReturnType ty
getReturnType (ConstrainedType _ ty) = getReturnType ty
getReturnType (Func _ ret) = Just ret
getReturnType _ = Nothing

-- | Specialise same-module typeclass-constrained bindings (and same-module
-- | polymorphic helpers operating on eligible polymorphic ADTs) at their
-- | concrete call sites without rewriting cross-module stdlib intrinsics. Runs
-- | in milliseconds, never introduces crate cycles, and preserves all backend
-- | library intrinsics (`Data.Array`, `Data.List`, `Data.Map`, `Data.Set`, ...).
monomorphizeLocalConstrained :: Map String ExprType -> List (Module Ann) -> List (Module Ann)
monomorphizeLocalConstrained globalTypes inputModules =
  let
    foreignGlobals = collectForeignGlobals inputModules
    foreignForwarders = collectForeignForwarders inputModules
    polyAdtKeys = eligiblePolyAdtKeys inputModules
    isCtorBinding = case _ of
      Binding _ _ (ExprConstructor _ _ _ _) -> true
      _ -> false
    recBindingNames = foldl (\acc (Module m) ->
      let mn = unwrap m.name
      in Array.foldl (\a bn -> case bn of
        Rec bs -> Array.foldl (\a2 (Binding _ (Ident nm) _) -> Set.insert (mn <> "." <> nm) a2) a bs
        NonRec (Binding _ (Ident nm) rhs) ->
          if exprHasRecLet rhs then Set.insert (mn <> "." <> nm) a else a
      ) acc m.decls
    ) Set.empty inputModules
    isConstrainedName name = case Map.lookup name globalTypes of
      Just ty -> hasConstraints ty
      Nothing -> false
    isPolyAdtName name = case Map.lookup name globalTypes of
      Just ty -> not (hasConstraints ty) && Set.member name recBindingNames && hasPolyAdtArg polyAdtKeys ty
      Nothing -> false
    isEligible name =
      not (Set.member name foreignForwarders)
        && not (isIntrinsicStdlibModule (definingModule name))
        && shouldMonomorphize globalTypes foreignGlobals name
        && (isConstrainedName name || isPolyAdtName name)
    eligibleAstMap = Map.filter (not <<< isCtorBinding) (Map.filterKeys isEligible (buildGlobalAstMap inputModules))
    polyAstMap = Map.filterKeys isPolyAdtName eligibleAstMap
  in
    if Map.isEmpty eligibleAstMap then inputModules
    else
      let
        modules = map invalidateSourceUsageModule inputModules
        rawInstantiations = foldl (collectInstantiations eligibleAstMap) Map.empty modules
        polyTrans = transitiveCollect polyAstMap (Map.filterKeys isPolyAdtName rawInstantiations)
        transInstantiations = Map.unionWith Map.union (Map.filterKeys isConstrainedName rawInstantiations) polyTrans
        knownModules = foldl (\acc (Module m) -> Set.insert (unwrap m.name) acc) Set.empty modules
        directImports = foldl (\acc (Module m) ->
          Map.insert (unwrap m.name) (Set.fromFoldable (map (\(Import _ mn) -> unwrap mn) m.imports)) acc
        ) Map.empty modules
        ancestorsMap = Dependencies.transitiveImports directImports
        keepSameModule qualifiedName typeMap =
          let defMod = definingModule qualifiedName
              isConstrained = case Map.lookup qualifiedName globalTypes of
                Just ty -> hasConstraints ty
                Nothing -> false
              kept = Map.filterWithKey (\_ info ->
                not (Set.isEmpty info.callers)
                  && Array.all (_ == defMod) (Set.toUnfoldable info.callers :: Array String)
                  && (isConstrained || (Array.all (not <<< isStatic) info.normalArgs && Array.all (not <<< containsFuncType) (Array.fromFoldable (Map.values info.subst))))
                  && acyclicInstantiation knownModules ancestorsMap qualifiedName info
              ) typeMap
          in if Map.isEmpty kept then Nothing else Just kept
        instantiations = Map.mapMaybeWithKey keepSameModule (Map.filterKeys (\k -> Map.member k eligibleAstMap) transInstantiations)
        instantiatedMods = Set.fromFoldable (map definingModule (Array.fromFoldable (Map.keys instantiations)))
      in
        if Map.isEmpty instantiations then inputModules
        else map (\mod@(Module m) ->
          if Set.member (unwrap m.name) instantiatedMods
            then monomorphize eligibleAstMap instantiations (invalidateSourceUsageModule mod)
            else mod
        ) inputModules

hasConstraints :: ExprType -> Boolean
hasConstraints = case _ of
  ForAll _ body -> hasConstraints body
  ConstrainedType cs _ -> not (Array.null cs)
  Func _ ret -> hasConstraints ret
  _ -> false

containsFuncType :: ExprType -> Boolean
containsFuncType = case _ of
  Func _ _ -> true
  Array t -> containsFuncType t
  ADT _ _ args -> Array.any containsFuncType args
  Record row -> containsFuncType row
  Row props tail -> Array.any (\(Tuple _ v) -> containsFuncType v) props || fromMaybe false (map containsFuncType tail)
  TypeApp c args -> containsFuncType c || Array.any containsFuncType args
  ForAll _ body -> containsFuncType body
  ConstrainedType cs body -> Array.any (\(Tuple _ as) -> Array.any containsFuncType as) cs || containsFuncType body
  _ -> false

hasPolyAdtArg :: Set String -> ExprType -> Boolean
hasPolyAdtArg polyAdtKeys = go
  where
  go = case _ of
    ADT nm fqn args ->
      let key = if Array.length fqn >= 2 then String.joinWith "." fqn else nm
      in (Set.member key polyAdtKeys && Array.any hasTypeVariables args) || Array.any go args
    Func args ret -> Array.any go args || go ret
    Array t -> go t
    Record row -> go row
    Row props tail -> Array.any (\(Tuple _ v) -> go v) props || fromMaybe false (map go tail)
    TypeApp c args -> go c || Array.any go args
    ForAll _ body -> go body
    ConstrainedType cs body -> Array.any (\(Tuple _ as) -> Array.any go as) cs || go body
    _ -> false

exprHasRecLet :: Expr Ann -> Boolean
exprHasRecLet = case _ of
  ExprLet _ binds body ->
    Array.any (\b -> case b of
      Rec _ -> true
      NonRec (Binding _ _ e) -> exprHasRecLet e
    ) binds || exprHasRecLet body
  ExprAbs _ _ body -> exprHasRecLet body
  ExprApp _ f a -> exprHasRecLet f || exprHasRecLet a
  ExprTypeApp _ inner _ -> exprHasRecLet inner
  ExprCase _ scruts alts ->
    Array.any exprHasRecLet scruts || Array.any (\(CaseAlternative _ g) -> case g of
      Unconditional e -> exprHasRecLet e
      Guarded gs -> Array.any (\(Guard c b) -> exprHasRecLet c || exprHasRecLet b) gs
    ) alts
  ExprAccessor _ b _ -> exprHasRecLet b
  ExprUpdate _ b ps -> exprHasRecLet b || Array.any (\(Prop _ v) -> exprHasRecLet v) ps
  ExprLit _ lit -> foldl (\a e -> a || exprHasRecLet e) false lit
  _ -> false

isIntrinsicStdlibModule :: String -> Boolean
isIntrinsicStdlibModule mn =
  Array.elem mn
    [ "Data.Array", "Data.List", "Data.Map", "Data.Map.Internal", "Data.Set"
    , "Data.Enum", "Data.Foldable", "Data.FoldableWithIndex"
    , "Data.Traversable", "Data.TraversableWithIndex"
    , "Data.Eq", "Data.Ord", "Data.Semiring", "Data.Ring", "Data.EuclideanRing"
    , "Data.HeytingAlgebra", "Data.Show", "Data.Int", "Data.Number", "Data.String"
    , "Foreign.Object", "Control.Monad.Rec.Class", "Control.Monad.ST", "Control.Monad.ST.Internal"
    , "Effect", "Effect.Ref", "Record", "Record.Builder"
    ]
    || Array.any (\p -> String.indexOf (Pattern p) mn == Just 0)
         [ "Data.Array.", "Data.List.", "Data.Map.", "Data.Set."
         , "Data.String.", "Data.Int.", "Data.Number.", "Foreign.Object."
         , "Control.Monad.ST.", "Effect.", "Record."
         ]

-- | Specialise every polymorphic global at the types the program uses.
monomorphizeModules :: Map String ExprType -> List (Module Ann) -> List (Module Ann)
monomorphizeModules globalTypes inputModules =
  let
    -- Source identities and usage proofs belong to the exported CoreFn.
    -- Specialisation copies bindings; analyze the final IR afresh instead.
    modules = map invalidateSourceUsageModule inputModules
    -- Keep negate's dictionary until its signed-zero intrinsic is recognized.
    intrinsicGlobals = Set.singleton "Data.Ring.negate"
    -- Thin wrappers over value-level foreign imports gain nothing from
    -- specialization: the FFI boundary is boxed by construction.
    foreignForwarders = collectForeignForwarders modules
    globalAstMap = Map.filterKeys (not <<< flip Set.member intrinsicGlobals) (buildGlobalAstMap modules)
    rawInstantiations = foldl (collectInstantiations globalAstMap) Map.empty modules
    foreignGlobals = Set.union intrinsicGlobals (collectForeignGlobals modules)
    transitiveInstantiations = transitiveCollect globalAstMap rawInstantiations
    knownModules = foldl (\acc (Module m) -> Set.insert (unwrap m.name) acc) Set.empty modules
    directImports = foldl (\acc (Module m) ->
      Map.insert (unwrap m.name) (Set.fromFoldable (map (\(Import _ mn) -> unwrap mn) m.imports)) acc
    ) Map.empty modules
    ancestorsMap = Dependencies.transitiveImports directImports
    originalNames = Set.unions
      [ Map.keys globalAstMap
      , foreignGlobals
      , foldl (\acc (Module m) ->
          let modName = unwrap m.name
          in foldl (\a decl -> foldl (\a2 ctor -> Set.insert (modName <> "." <> ctor.name) a2) a decl.constructors) acc m.dataDecls
        ) Set.empty modules
      ]
    -- Allow cross-module specialization whenever every module referenced by the
    -- instantiation (its concrete types, dictionary arguments, normal arguments,
    -- and type substitutions) already lies in the defining module's transitive
    -- imports. Then prune to a fixed point so no kept specialization references
    -- a dropped specialization in its static/normal arguments.
    acyclicInsts = Map.mapMaybeWithKey (keepGlobal knownModules ancestorsMap)
      (Map.filterKeys
        (\name -> not (Set.member name foreignForwarders) && shouldMonomorphize globalTypes foreignGlobals name)
        transitiveInstantiations)
    instantiations = pruneDanglingSpecializations originalNames acyclicInsts
  in
    if Map.isEmpty instantiations then modules
    else map (monomorphize globalAstMap instantiations) modules

specKeySuffix :: String -> String
specKeySuffix key = case String.stripPrefix (Pattern "#k_") key of
  Just rest -> case String.indexOf (Pattern "_") rest of
    Just idx -> String.take idx rest
    Nothing -> hashString key
  Nothing -> hashString key

keptSpecializedNames :: Map String (Map String Instantiation) -> Set String
keptSpecializedNames instMap =
  foldl (\acc (Tuple qualName typeMap) ->
    foldl (\a specKey -> Set.insert (qualName <> "__" <> specKeySuffix specKey) a)
      acc (Array.fromFoldable (Map.keys typeMap))
  ) Set.empty (Map.toUnfoldable instMap :: Array (Tuple String (Map String Instantiation)))

pruneDanglingSpecializations :: Set String -> Map String (Map String Instantiation) -> Map String (Map String Instantiation)
pruneDanglingSpecializations originalNames current =
  let
    keptNames = keptSpecializedNames current
    validRef v = not (String.contains (Pattern "__") v) || Set.member v originalNames || Set.member v keptNames
    keepEntry qualName _ info =
      let defMod = definingModule qualName
          refs = Set.union (foldMap (exprVars defMod) info.dictArgs) (foldMap (exprVars defMod) info.normalArgs)
      in Array.all validRef (Set.toUnfoldable refs :: Array String)
    next = Map.mapMaybeWithKey (\qualName typeMap ->
      let filtered = Map.filterWithKey (keepEntry qualName) typeMap
      in if Map.isEmpty filtered then Nothing else Just filtered
    ) current
  in
    if Set.size (keptSpecializedNames next) == Set.size keptNames
      then next
      else pruneDanglingSpecializations originalNames next

exprVars :: String -> Expr Ann -> Set String
exprVars defMod = case _ of
  ExprVar _ (Qualified mbMod (Ident nm)) ->
    let mn = case mbMod of
          Just (ModuleName m) -> m
          Nothing -> defMod
    in Set.singleton (mn <> "." <> nm)
  ExprLit _ lit -> foldMap (exprVars defMod) lit
  ExprConstructor _ _ _ _ -> Set.empty
  ExprAccessor _ base _ -> exprVars defMod base
  ExprUpdate _ base props -> Set.union (exprVars defMod base) (foldMap (\(Prop _ v) -> exprVars defMod v) props)
  ExprAbs _ _ body -> exprVars defMod body
  ExprApp _ fn arg -> Set.union (exprVars defMod fn) (exprVars defMod arg)
  ExprCase _ scrutinees alts ->
    Set.union (foldMap (exprVars defMod) scrutinees) (foldMap (\(CaseAlternative _ g) -> case g of
      Unconditional e -> exprVars defMod e
      Guarded gs -> foldMap (\(Guard c b) -> Set.union (exprVars defMod c) (exprVars defMod b)) gs) alts)
  ExprLet _ binds body ->
    Set.union (foldMap (\b -> case b of
      NonRec (Binding _ _ e) -> exprVars defMod e
      Rec bs -> foldMap (\(Binding _ _ e) -> exprVars defMod e) bs) binds) (exprVars defMod body)
  ExprTypeApp _ inner _ -> exprVars defMod inner

definingModule :: String -> String
definingModule qualifiedName =
  String.joinWith "." (Array.dropEnd 1 (String.split (Pattern ".") qualifiedName))

acyclicInstantiation :: Set String -> Map String (Set String) -> String -> Instantiation -> Boolean
acyclicInstantiation knownModules ancestorsMap qualifiedName info =
  let
    defMod = definingModule qualifiedName
    allowed = Set.insert defMod (fromMaybe Set.empty (Map.lookup defMod ancestorsMap))
    refs = Set.intersection knownModules (instantiationModules info)
  in
    Set.subset refs allowed

instantiationModules :: Instantiation -> Set String
instantiationModules info = Set.unions
  [ typeModules info.instType
  , foldMap exprModules info.dictArgs
  , foldMap exprModules info.normalArgs
  , foldMap typeModules (Map.values info.subst)
  ]

annModules :: Ann -> Set String
annModules (Ann ann) = case ann.type of
  Just ty -> typeModules ty
  Nothing -> Set.empty

typeModules :: ExprType -> Set String
typeModules = case _ of
  ADT _ fqn args ->
    let own = if Array.length fqn >= 2
                then Set.singleton (String.joinWith "." (Array.dropEnd 1 fqn))
                else Set.empty
    in Set.union own (foldMap typeModules args)
  Func args ret -> Set.union (foldMap typeModules args) (typeModules ret)
  Array t -> typeModules t
  Record row -> typeModules row
  Row props tail -> Set.union (foldMap (\(Tuple _ v) -> typeModules v) props) (fromMaybe Set.empty (map typeModules tail))
  TypeApp c args -> Set.union (typeModules c) (foldMap typeModules args)
  ForAll _ body -> typeModules body
  ConstrainedType constraints body ->
    let cMods = foldMap (\(Tuple fqn args) ->
          let own = if Array.length fqn >= 2
                      then Set.singleton (String.joinWith "." (Array.dropEnd 1 fqn))
                      else Set.empty
          in Set.union own (foldMap typeModules args)) constraints
    in Set.union cMods (typeModules body)
  _ -> Set.empty

qualModule :: forall a. Qualified a -> Set String
qualModule (Qualified (Just (ModuleName mn)) _) = Set.singleton mn
qualModule (Qualified Nothing _) = Set.empty

exprModules :: Expr Ann -> Set String
exprModules = case _ of
  ExprVar ann q -> Set.union (annModules ann) (qualModule q)
  ExprLit ann lit -> Set.union (annModules ann) (foldMap exprModules lit)
  ExprConstructor ann _ _ _ -> annModules ann
  ExprAccessor ann base _ -> Set.union (annModules ann) (exprModules base)
  ExprUpdate ann base props -> Set.union (annModules ann) (Set.union (exprModules base) (foldMap (\(Prop _ v) -> exprModules v) props))
  ExprAbs ann _ body -> Set.union (annModules ann) (exprModules body)
  ExprApp ann fn arg -> Set.union (annModules ann) (Set.union (exprModules fn) (exprModules arg))
  ExprCase ann scrutinees alts ->
    Set.unions [ annModules ann, foldMap exprModules scrutinees, foldMap altModules alts ]
  ExprLet ann binds body ->
    Set.unions [ annModules ann, foldMap bindModules binds, exprModules body ]
  ExprTypeApp ann inner ty -> Set.unions [ annModules ann, exprModules inner, typeModules ty ]

bindModules :: Bind Ann -> Set String
bindModules = case _ of
  NonRec (Binding ann _ e) -> Set.union (annModules ann) (exprModules e)
  Rec bs -> foldMap (\(Binding ann _ e) -> Set.union (annModules ann) (exprModules e)) bs

altModules :: CaseAlternative Ann -> Set String
altModules (CaseAlternative binders guard) =
  Set.union (foldMap binderModules binders) (case guard of
    Unconditional e -> exprModules e
    Guarded gs -> foldMap (\(Guard c b) -> Set.union (exprModules c) (exprModules b)) gs)

binderModules :: Binder Ann -> Set String
binderModules = case _ of
  BinderNull ann -> annModules ann
  BinderVar ann _ -> annModules ann
  BinderNamed ann _ b -> Set.union (annModules ann) (binderModules b)
  BinderLit ann lit -> Set.union (annModules ann) (foldMap binderModules lit)
  BinderConstructor ann qTy qCtor args ->
    Set.unions [ annModules ann, qualModule qTy, qualModule qCtor, foldMap binderModules args ]

-- The outer key is the qualified global; inner keys mangle the instantiated
-- type, so the module test must use the outer one.
keepGlobal :: Set String -> Map String (Set String) -> String -> Map String Instantiation -> Maybe (Map String Instantiation)
keepGlobal knownModules ancestorsMap qualifiedName typeMap =
  let kept = Map.filterWithKey (\_ info -> acyclicInstantiation knownModules ancestorsMap qualifiedName info) typeMap
  in if Map.isEmpty kept then Nothing else Just kept

buildGlobalAstMap :: List (Module Ann) -> GlobalAstMap
buildGlobalAstMap = foldl addModuleBindings Map.empty

addModuleBindings :: GlobalAstMap -> Module Ann -> GlobalAstMap
addModuleBindings bindings (Module mod) =
  Array.foldl (addBind (unwrap mod.name)) bindings mod.decls

addBind :: String -> GlobalAstMap -> Bind Ann -> GlobalAstMap
addBind moduleName bindings = case _ of
  NonRec binding -> addBinding moduleName bindings binding
  Rec group -> Array.foldl (addBinding moduleName) bindings group

addBinding :: String -> GlobalAstMap -> Binding Ann -> GlobalAstMap
addBinding moduleName bindings binding@(Binding _ ident _) =
  Map.insert (moduleName <> "." <> unwrap ident) binding bindings

collectForeignGlobals :: List (Module Ann) -> Set String
collectForeignGlobals = foldl addModuleForeignGlobals Set.empty

addModuleForeignGlobals :: Set String -> Module Ann -> Set String
addModuleForeignGlobals globals (Module mod) =
  let
    foreigns = Map.toUnfoldable mod.foreign :: Array (Tuple Ident (Maybe ExprType))
  in
    Array.foldl (addForeignGlobal (unwrap mod.name)) globals foreigns

addForeignGlobal :: String -> Set String -> Tuple Ident (Maybe ExprType) -> Set String
addForeignGlobal moduleName globals (Tuple (Ident name) _) =
  Set.insert (moduleName <> "." <> name) globals

-- Filter only after transitive collection, using the original global type table.
shouldMonomorphize :: Map String ExprType -> Set String -> String -> Boolean
shouldMonomorphize globalTypes foreignGlobals name =
  not (Set.member name foreignGlobals) && case Map.lookup name globalTypes of
    Just ty -> hasTypeVariables ty
    Nothing -> false

-- | Bindings whose body eta-forwards to a foreign import of the same module,
-- | optionally wrapping arguments and result in `unsafeCoerce`. Specializing
-- | such a binding cannot unbox anything across the FFI, so it is skipped.
collectForeignForwarders :: List (Module Ann) -> Set String
collectForeignForwarders = foldl addModuleForwarders Set.empty

addModuleForwarders :: Set String -> Module Ann -> Set String
addModuleForwarders acc (Module mod) =
  let
    moduleName = unwrap mod.name
    foreignIdents = Set.fromFoldable
      (map (\(Tuple (Ident name) _) -> name) (Map.toUnfoldable mod.foreign :: Array (Tuple Ident (Maybe ExprType))))
  in
    Array.foldl (addForwardingBind moduleName foreignIdents) acc mod.decls

addForwardingBind :: String -> Set String -> Set String -> Bind Ann -> Set String
addForwardingBind moduleName foreignIdents acc = case _ of
  NonRec binding -> addForwarder moduleName foreignIdents acc binding
  Rec group -> Array.foldl (addForwarder moduleName foreignIdents) acc group

addForwarder :: String -> Set String -> Set String -> Binding Ann -> Set String
addForwarder moduleName foreignIdents acc (Binding _ (Ident ident) body) =
  if isForeignForwarder moduleName foreignIdents body then
    Set.insert (moduleName <> "." <> ident) acc
  else acc

isForeignForwarder :: String -> Set String -> Expr Ann -> Boolean
isForeignForwarder moduleName foreignIdents body = case collectLambdaParams body of
  { params, body: inner } ->
    not (Array.null params)
      && Set.size (Set.fromFoldable params) == Array.length params
      && case unapplyExpr inner of
        { head: ExprVar _ (Qualified mbModule (Ident ffi)), args } ->
          Set.member ffi foreignIdents
            && sameModule mbModule
            && (mbModule /= Nothing || not (Array.elem (Ident ffi) params))
            && Array.length args == Array.length params
            && foldl (&&) true (Array.zipWith isParameterReference args params)
        _ -> false
  where
  sameModule = case _ of
    Just mn -> unwrap mn == moduleName
    Nothing -> true

collectLambdaParams :: Expr Ann -> { params :: Array Ident, body :: Expr Ann }
collectLambdaParams (ExprAbs _ param body) =
  case collectLambdaParams body of
    rest -> rest { params = Array.cons param rest.params }
collectLambdaParams body = { params: [], body }

unapplyExpr :: Expr Ann -> { head :: Expr Ann, args :: Array (Expr Ann) }
unapplyExpr expr = case stripCoercions expr of
  ExprApp _ fn arg ->
    case unapplyExpr fn of
      inner -> inner { args = Array.snoc inner.args arg }
  other -> { head: other, args: [] }

stripCoercions :: Expr Ann -> Expr Ann
stripCoercions expr = case expr of
  ExprTypeApp _ inner _ -> stripCoercions inner
  ExprApp _ fn arg | isUnsafeCoerce fn -> stripCoercions arg
  _ -> expr

-- `unsafeCoerce` is polymorphic, so its use is wrapped in type applications.
isUnsafeCoerce :: Expr Ann -> Boolean
isUnsafeCoerce fn = case stripTypeApps fn of
  ExprVar _ (Qualified (Just moduleName) (Ident "unsafeCoerce")) -> unwrap moduleName == "Unsafe.Coerce"
  _ -> false

stripTypeApps :: Expr Ann -> Expr Ann
stripTypeApps (ExprTypeApp _ inner _) = stripTypeApps inner
stripTypeApps expr = expr

isParameterReference :: Expr Ann -> Ident -> Boolean
isParameterReference expr (Ident name) = case stripCoercions expr of
  ExprVar _ (Qualified Nothing (Ident used)) -> used == name
  _ -> false

hasTypeVariables :: ExprType -> Boolean
hasTypeVariables (TypeVar v) = String.take 1 v == String.toLower (String.take 1 v)

hasTypeVariables (Func args ret) = Array.any hasTypeVariables args || hasTypeVariables ret
hasTypeVariables (Array t) = hasTypeVariables t
hasTypeVariables (Record row) = hasTypeVariables row
hasTypeVariables (Row props tail) =
  let tailHas = case tail of
        Nothing -> false
        Just t -> hasTypeVariables t
  in Array.any (\(Tuple _ v) -> hasTypeVariables v) props || tailHas
hasTypeVariables (TypeApp c args) = hasTypeVariables c || Array.any hasTypeVariables args
hasTypeVariables (ForAll _ body) = hasTypeVariables body
hasTypeVariables (ConstrainedType constraints body) = Array.any (\(Tuple _ a) -> Array.any hasTypeVariables a) constraints || hasTypeVariables body
hasTypeVariables Int = false
hasTypeVariables String = false
hasTypeVariables Char = false
hasTypeVariables Number = false
hasTypeVariables Boolean = false
hasTypeVariables Unit = false
hasTypeVariables (TypeLevelString _) = false
hasTypeVariables (ADT _ _ args) = Array.any hasTypeVariables args
hasTypeVariables Any = false
