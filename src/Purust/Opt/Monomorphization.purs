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
  ( addModuleTypes
  , buildGlobalTypes
  , monomorphizeLocalConstrained
  , monomorphizeLocalConstrainedWithInfo
  , monomorphizeModules
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.List (List)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), Comment(..), Expr(..), ExprType(..), Guard(..), Ident(..), Import(..), Module(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn.Usage (invalidateSourceUsageModule)
import PureScript.Backend.Optimizer.FfiSupport (hashString)
import PureScript.Backend.Optimizer.Monomorphize (Instantiation, collectInstantiations, getExprAnn, isStatic, monomorphize, transitiveCollect)
import Purust.Frontend.MuHost as MuHost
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
  (monomorphizeLocalConstrainedWithInfo globalTypes inputModules).modules

monomorphizeLocalConstrainedWithInfo :: Map String ExprType -> List (Module Ann) -> { modules :: List (Module Ann), modifiedMods :: Set String, crossMonoSpecsByMod :: Map String (Array String) }
monomorphizeLocalConstrainedWithInfo globalTypes inputModules =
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
    globalAstMap = buildGlobalAstMap inputModules
    eligibleAstMap = Map.filter (not <<< isCtorBinding) (Map.filterKeys isEligible globalAstMap)
  in
    if Map.isEmpty eligibleAstMap then { modules: inputModules, modifiedMods: Set.empty, crossMonoSpecsByMod: Map.empty }
    else
      let
        modulesArr = List.toUnfoldable inputModules :: Array (Module Ann)
        mergeInstMap = Map.unionWith (Map.unionWith (\a b -> a { callers = Set.union a.callers b.callers }))
        perModInsts = MuHost.parMap (\mod -> collectInstantiations eligibleAstMap Map.empty mod) modulesArr
        rawInstantiations = Array.foldl mergeInstMap Map.empty perModInsts
        -- Keep same-module instantiations for poly-ADT bindings, and both
        -- same-module and cross-module instantiations for non-stdlib
        -- typeclass-constrained bindings (e.g. Deferred/Monad helpers).
        rawEligible = Map.mapMaybeWithKey (\qualifiedName typeMap ->
          let defMod = definingModule qualifiedName
              allowCross = isConstrainedName qualifiedName
              kept = Map.filter (\info ->
                not (Set.isEmpty info.callers)
                  && (allowCross || Array.all (_ == defMod) (Set.toUnfoldable info.callers :: Array String))
              ) typeMap
          in if Map.isEmpty kept then Nothing else Just kept
        ) rawInstantiations
        transInstantiations = transitiveCollect eligibleAstMap rawEligible
        knownModules = Array.foldl (\acc (Module m) -> Set.insert (unwrap m.name) acc) Set.empty modulesArr
        directImports = Array.foldl (\acc (Module m) ->
          Map.insert (unwrap m.name) (Set.fromFoldable (map (\(Import _ mn) -> unwrap mn) m.imports)) acc
        ) Map.empty modulesArr
        ancestorsMap = Dependencies.transitiveImports directImports
        originalNames = Set.unions
          [ Map.keys globalAstMap
          , foreignGlobals
          , Array.foldl (\acc (Module m) ->
              let modName = unwrap m.name
              in Array.foldl (\a decl -> Array.foldl (\a2 ctor -> Set.insert (modName <> "." <> ctor.name) a2) a decl.constructors) acc m.dataDecls
            ) Set.empty modulesArr
          ]
        keepEligible qualifiedName typeMap =
          let defMod = definingModule qualifiedName
              isConstrained = isConstrainedName qualifiedName
              kept = Map.filterWithKey (\_ info ->
                let sameModOnly = Array.all (_ == defMod) (Set.toUnfoldable info.callers :: Array String)
                in not (Set.isEmpty info.callers)
                  && (isConstrained || (sameModOnly && Array.all (not <<< isStatic) info.normalArgs && Array.all (not <<< containsFuncType) (Array.fromFoldable (Map.values info.subst))))
                  && acyclicInstantiation knownModules ancestorsMap qualifiedName info
              ) typeMap
              hasCrossCaller = Array.any (\info -> Array.any (_ /= defMod) (Set.toUnfoldable info.callers :: Array String)) (Array.fromFoldable (Map.values kept))
          in if Map.isEmpty kept || (hasCrossCaller && Map.size kept > 4) then Nothing else Just kept
        rawKeptInsts = Map.mapMaybeWithKey keepEligible (Map.filterKeys (\k -> Map.member k eligibleAstMap) transInstantiations)
        instantiations = pruneDanglingSpecializations originalNames rawKeptInsts
        instantiatedMods = Set.fromFoldable (map definingModule (Array.fromFoldable (Map.keys instantiations)))
        crossModDefs = Set.fromFoldable $ Array.mapMaybe (\(Tuple qualName typeMap) ->
          let defMod = definingModule qualName
              hasCross = Array.any (\info -> Array.any (_ /= defMod) (Set.toUnfoldable info.callers :: Array String)) (Array.fromFoldable (Map.values typeMap))
          in if hasCross then Just defMod else Nothing
        ) (Map.toUnfoldable instantiations :: Array (Tuple String (Map String Instantiation)))
        addSpecTag modName tag = Map.alter (Just <<< maybe [ tag ] (\xs -> Array.snoc xs tag)) modName
        crossMonoSpecsByMod = foldl (\acc (Tuple qualName typeMap) ->
          let defMod = definingModule qualName
          in foldl (\a (Tuple specKey info) ->
               let crossCallers = Array.filter (_ /= defMod) (Set.toUnfoldable info.callers :: Array String)
               in if Array.null crossCallers then a
                  else
                    let a1 = addSpecTag defMod ("def:" <> qualName <> ":" <> specKey) a
                    in Array.foldl (\a2 cm -> addSpecTag cm ("call:" <> qualName <> ":" <> specKey) a2) a1 crossCallers
             ) acc (Map.toUnfoldable typeMap :: Array (Tuple String Instantiation))
        ) Map.empty (Map.toUnfoldable instantiations :: Array (Tuple String (Map String Instantiation)))
        callerMods = Array.foldl (\acc typeMap ->
          Array.foldl (\a info -> Set.union a info.callers) acc (Array.fromFoldable (Map.values typeMap))
        ) Set.empty (Array.fromFoldable (Map.values instantiations))
        affectedMods = Set.union instantiatedMods callerMods
        constrainedOrigs = Set.fromFoldable (Array.filter isConstrainedName (Array.fromFoldable (Map.keys instantiations)))
      in
        if Map.isEmpty instantiations then { modules: inputModules, modifiedMods: Set.empty, crossMonoSpecsByMod: Map.empty }
        else
          let
            rewritten = List.fromFoldable $ MuHost.parMap (\mod@(Module m) ->
              let modName = unwrap m.name
              in if Set.member modName affectedMods
                then
                  case monomorphize globalAstMap instantiations (invalidateSourceUsageModule mod) of
                    Module m' ->
                      let finalExports = if Set.member modName crossModDefs then m'.exports else m.exports
                          extraComments =
                            if Set.member modName instantiatedMods then
                              singleUseConstrainedInlineComments m.name finalExports m.decls constrainedOrigs m'.decls
                            else []
                      in Module (m' { exports = finalExports, comments = m'.comments <> extraComments })
                else mod
            ) modulesArr
          in { modules: rewritten, modifiedMods: affectedMods, crossMonoSpecsByMod }

singleUseConstrainedInlineComments
  :: ModuleName
  -> Array Ident
  -> Array (Bind Ann)
  -> Set String
  -> Array (Bind Ann)
  -> Array Comment
singleUseConstrainedInlineComments modName origExports origDecls constrainedOrigs finalDecls =
  let
    modStr = unwrap modName
    exportSet = Set.fromFoldable origExports
    origNames = Set.fromFoldable (Array.concatMap bindIdents origDecls)
    refCounts = countLocalCoreFnRefs modName finalDecls
    isConstrainedSpec (Ident nm) = case String.indexOf (Pattern "__") nm of
      Just idx -> Set.member (modStr <> "." <> String.take idx nm) constrainedOrigs
      Nothing -> false
  in Array.mapMaybe (\b -> case b of
    NonRec (Binding _ ident@(Ident nm) rhs)
      | not (Set.member ident origNames)
      , not (Set.member ident exportSet)
      , isConstrainedSpec ident
      , Map.lookup ident refCounts == Just 1
      , coreFnAbsArity rhs >= 1
      , not (exprHasRecLet rhs)
      , coreFnSize rhs <= 250 ->
          Just (LineComment (" @inline " <> modStr <> "." <> nm <> " arity=1"))
    _ -> Nothing
  ) finalDecls
  where
  bindIdents = case _ of
    NonRec (Binding _ id _) -> [ id ]
    Rec bs -> map (\(Binding _ id _) -> id) bs

  coreFnAbsArity = case _ of
    ExprAbs _ _ body -> 1 + coreFnAbsArity body
    ExprTypeApp _ inner _ -> coreFnAbsArity inner
    _ -> 0

  coreFnSize = case _ of
    ExprVar _ _ -> 1
    ExprLit _ lit -> 1 + foldl (\a e -> a + coreFnSize e) 0 lit
    ExprApp _ f x -> 1 + coreFnSize f + coreFnSize x
    ExprAbs _ _ b -> 1 + coreFnSize b
    ExprTypeApp _ i _ -> coreFnSize i
    ExprAccessor _ i _ -> 1 + coreFnSize i
    ExprUpdate _ b ps -> 1 + coreFnSize b + foldl (\a (Prop _ v) -> a + coreFnSize v) 0 ps
    ExprConstructor _ _ _ _ -> 1
    ExprLet _ bs b -> 1 + foldl (\a bn -> a + case bn of
      NonRec (Binding _ _ r) -> coreFnSize r
      Rec rs -> foldl (\a2 (Binding _ _ r) -> a2 + coreFnSize r) 0 rs) 0 bs + coreFnSize b
    ExprCase _ ss alts -> 1 + foldl (\a s -> a + coreFnSize s) 0 ss + foldl (\a (CaseAlternative _ g) -> a + case g of
      Unconditional e -> coreFnSize e
      Guarded gs -> foldl (\a2 (Guard c e) -> a2 + coreFnSize c + coreFnSize e) 0 gs) 0 alts

countLocalCoreFnRefs :: ModuleName -> Array (Bind Ann) -> Map Ident Int
countLocalCoreFnRefs modName = foldl countBind Map.empty
  where
  bump id = Map.alter (Just <<< fromMaybe 1 <<< map (_ + 1)) id
  countBind acc = case _ of
    NonRec (Binding _ _ e) -> countExpr Set.empty acc e
    Rec bs -> foldl (\a (Binding _ _ e) -> countExpr Set.empty a e) acc bs
  binderIds = case _ of
    BinderVar _ id -> Set.singleton id
    BinderNamed _ id b -> Set.insert id (binderIds b)
    BinderConstructor _ _ _ bs -> foldl (\s b -> Set.union s (binderIds b)) Set.empty bs
    BinderLit _ lit -> foldl (\s b -> Set.union s (binderIds b)) Set.empty lit
    BinderNull _ -> Set.empty
  countExpr sh acc = case _ of
    ExprVar _ (Qualified (Just mn) id) | mn == modName -> bump id acc
    ExprVar _ (Qualified Nothing id) | not (Set.member id sh) -> bump id acc
    ExprVar _ _ -> acc
    ExprLit _ lit -> foldl (countExpr sh) acc lit
    ExprApp _ f x -> countExpr sh (countExpr sh acc f) x
    ExprAbs _ id b -> countExpr (Set.insert id sh) acc b
    ExprTypeApp _ i _ -> countExpr sh acc i
    ExprAccessor _ i _ -> countExpr sh acc i
    ExprUpdate _ b ps -> foldl (\a (Prop _ v) -> countExpr sh a v) (countExpr sh acc b) ps
    ExprConstructor _ _ _ _ -> acc
    ExprLet _ bs b ->
      let sh' = foldl (\s bn -> case bn of
            NonRec (Binding _ id _) -> Set.insert id s
            Rec rs -> foldl (\s2 (Binding _ id _) -> Set.insert id s2) s rs) sh bs
          acc1 = foldl (\a bn -> case bn of
            NonRec (Binding _ _ r) -> countExpr sh' a r
            Rec rs -> foldl (\a2 (Binding _ _ r) -> countExpr sh' a2 r) a rs) acc bs
      in countExpr sh' acc1 b
    ExprCase _ ss alts ->
      let acc1 = foldl (countExpr sh) acc ss
      in foldl (\a (CaseAlternative bs g) ->
           let sh' = foldl (\s b -> Set.union s (binderIds b)) sh bs
           in case g of
             Unconditional e -> countExpr sh' a e
             Guarded gs -> foldl (\a2 (Guard c e) -> countExpr sh' (countExpr sh' a2 c) e) a gs
         ) acc1 alts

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
  TypeLam _ body -> typeModules body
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
hasTypeVariables = go Set.empty
  where
  go bound = case _ of
    TypeVar v -> not (Set.member v bound) && String.take 1 v == String.toLower (String.take 1 v)
    Func args ret -> Array.any (go bound) args || go bound ret
    Array t -> go bound t
    Record row -> go bound row
    Row props tail ->
      let tailHas = case tail of
            Nothing -> false
            Just t -> go bound t
      in Array.any (\(Tuple _ v) -> go bound v) props || tailHas
    TypeApp c args -> go bound c || Array.any (go bound) args
    ForAll _ body -> go bound body
    TypeLam vars body -> go (foldl (flip Set.insert) bound vars) body
    ConstrainedType constraints body -> Array.any (\(Tuple _ a) -> Array.any (go bound) a) constraints || go bound body
    Int -> false
    String -> false
    Char -> false
    Number -> false
    Boolean -> false
    Unit -> false
    TypeLevelString _ -> false
    ADT _ _ args -> Array.any (go bound) args
    Any -> false
