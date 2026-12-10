-- | Whole-program, module-closed polymorphic ADT monomorphization on CoreFn.
-- |
-- | In PureScript CoreFn, polymorphic algebraic data types (`List a`, `Cmd a`,
-- | `Free a`, user-defined trees/stacks/etc.) erase type parameters to boxed
-- | runtime `Value` fields in the generic Rust enum. When a concrete ground
-- | instantiation `(ADT, args)` is strictly closed inside a consumer module `M`
-- | (never crossing to another module, foreign import, `unsafeCoerce`, or
-- | untouched polymorphic binding), this pass emits a monomorphic `DataDecl`
-- | and constructor bindings inside `M` and rewrites all uses, binders, and
-- | type annotations in `M` to the monomorphic enum.
-- |
-- | Because the transformation happens on CoreFn before PBO and CodeGen, the
-- | monomorphic enums automatically inherit Perceus in-place reuse, `plainTrees`
-- | borrowing, TRMC, stack-ADT scalarization, and unboxed scalar/Rc fields.
module Purust.Opt.AdtMonomorph
  ( eligiblePolyAdtKeys
  , monomorphizeAdts
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.List (List)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), ConstructorType(..), DataConstructor, DataDecl, Expr(..), ExprType(..), Guard(..), Ident(..), Import(..), Literal(..), Meta(..), Module(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..), ReExport(..), emptySpan)
import PureScript.Backend.Optimizer.CoreFn.Usage (invalidateSourceUsageModule)
import PureScript.Backend.Optimizer.FfiSupport (hashString)
import Purust.DataLayout (isNullaryEnum)

type PolyAdtInfo =
  { key :: String
  , modName :: String
  , decl :: DataDecl
  , ctorFields :: Map String (Array String)
  , conType :: ConstructorType
  }

type InstKey = Tuple String (Array ExprType)

type MonoInfo =
  { key :: String
  , args :: Array ExprType
  , monoName :: String
  , monoFqn :: Array String
  , monoTy :: ExprType
  , ctorNames :: Map String String
  , polyInfo :: PolyAdtInfo
  }

-- | Keys (`"Mod.Name.TypeName"`) of polymorphic ADTs eligible for module-closed
-- | monomorphization. Shared with `Purust.Monomorphization` so same-module
-- | polymorphic helpers operating on these ADTs are specialized beforehand.
eligiblePolyAdtKeys :: List (Module Ann) -> Set String
eligiblePolyAdtKeys = Map.keys <<< collectPolyDataDecls

-- | Specialize every module-closed ground instantiation of eligible polymorphic
-- | ADTs inside non-stdlib modules.
monomorphizeAdts :: Map String ExprType -> List (Module Ann) -> List (Module Ann)
monomorphizeAdts globalTypes modules =
  let
    polyDecls = collectPolyDataDecls modules
  in
    if Map.isEmpty polyDecls then modules
    else
      let
        ctorToAdt = buildCtorToAdt polyDecls
        ext = collectExternalRefs modules
      in
        map (monomorphizeModule polyDecls ctorToAdt globalTypes ext) modules

isExcludedAdt :: String -> Boolean
isExcludedAdt key =
  Array.elem key
    [ "Data.Maybe.Maybe"
    , "Data.Either.Either"
    , "Data.Tuple.Tuple"
    , "Data.Map.Internal.Map"
    , "Data.Set.Set"
    , "Data.Array.NonEmpty.Internal.NonEmptyArray"
    , "Data.Array.NonEmpty.NonEmptyArray"
    , "Data.List.Types.NonEmptyList"
    , "Control.Monad.Rec.Class.Step"
    , "Foreign.Object.Object"
    , "Effect.Effect"
    , "Effect.Ref.Ref"
    , "Effect.Aff.Aff"
    , "Control.Monad.ST.Internal.ST"
    , "Control.Monad.ST.Internal.STRef"
    , "Data.Array.ST.Internal.STArray"
    , "Prim.Array"
    , "Prim.Function"
    , "Prim.Record"
    ]
    || String.indexOf (Pattern "Prim.") key == Just 0

isIntrinsicStdlibModule :: String -> Boolean
isIntrinsicStdlibModule mn =
  Array.elem mn
    [ "Data.Array", "Data.List", "Data.List.Types", "Data.Map", "Data.Map.Internal", "Data.Set"
    , "Data.Maybe", "Data.Either", "Data.Tuple", "Data.Enum", "Data.Foldable", "Data.FoldableWithIndex"
    , "Data.Traversable", "Data.TraversableWithIndex"
    , "Data.Eq", "Data.Ord", "Data.Semiring", "Data.Ring", "Data.EuclideanRing"
    , "Data.HeytingAlgebra", "Data.Show", "Data.Int", "Data.Number", "Data.String"
    , "Foreign.Object", "Control.Monad.Rec.Class", "Control.Monad.ST", "Control.Monad.ST.Internal"
    , "Effect", "Effect.Ref", "Effect.Aff", "Record", "Record.Builder"
    ]
    || Array.any (\p -> String.indexOf (Pattern p) mn == Just 0)
         [ "Data.Array.", "Data.List.", "Data.Map.", "Data.Set."
         , "Data.String.", "Data.Int.", "Data.Number.", "Foreign.Object."
         , "Control.Monad.ST.", "Effect.", "Record."
         ]

collectPolyDataDecls :: List (Module Ann) -> Map String PolyAdtInfo
collectPolyDataDecls = foldl addMod Map.empty
  where
  addMod acc (Module m) =
    let
      modName = unwrap m.name
      -- Collect real ExprConstructor bindings in this module (excludes newtypes).
      ctorBindings = foldl collectBindCtors Map.empty m.decls
      collectBindCtors cm = case _ of
        NonRec b -> collectCtor cm b
        Rec bs -> Array.foldl collectCtor cm bs
      collectCtor cm (Binding _ (Ident nm) (ExprConstructor _ (ProperName tyNm) (Ident cNm) fields))
        | nm == cNm = Map.insert (tyNm <> ":" <> cNm) fields cm
      collectCtor cm _ = cm
    in
      Array.foldl (\a decl ->
        let
          key = modName <> "." <> decl.name
          varsSet = Set.fromFoldable decl.vars
          allRealCtors = Array.all (\c -> Map.member (decl.name <> ":" <> c.name) ctorBindings) decl.constructors
          usesTypeVar = Array.any (\c -> Array.any (mentionsAnyVar varsSet) c.fields) decl.constructors
          hasHkt = Array.any (\c -> Array.any (hasHktTypeVar varsSet) c.fields) decl.constructors
        in
          if not (Array.null decl.vars)
            && not (Array.null decl.constructors)
            && not (isNullaryEnum decl)
            && not (isExcludedAdt key)
            && allRealCtors
            && usesTypeVar
            && not hasHkt
          then
            let
              ctorFields = Map.fromFoldable $ Array.mapMaybe (\c ->
                map (Tuple c.name) (Map.lookup (decl.name <> ":" <> c.name) ctorBindings)
              ) decl.constructors
              conType = if Array.length decl.constructors == 1 then ProductType else SumType
            in
              Map.insert key { key, modName, decl, ctorFields, conType } a
          else a
      ) acc m.dataDecls

buildCtorToAdt :: Map String PolyAdtInfo -> Map String String
buildCtorToAdt polyDecls =
  foldl (\acc info ->
    Array.foldl (\a c -> Map.insert (info.modName <> "." <> c.name) info.key a) acc info.decl.constructors
  ) Map.empty (Array.fromFoldable (Map.values polyDecls))

mentionsAnyVar :: Set String -> ExprType -> Boolean
mentionsAnyVar vars = case _ of
  TypeVar v -> Set.member v vars
  Array t -> mentionsAnyVar vars t
  Func args ret -> Array.any (mentionsAnyVar vars) args || mentionsAnyVar vars ret
  Record row -> mentionsAnyVar vars row
  Row props tail -> Array.any (\(Tuple _ t) -> mentionsAnyVar vars t) props || fromMaybe false (map (mentionsAnyVar vars) tail)
  ADT _ _ args -> Array.any (mentionsAnyVar vars) args
  TypeApp c args -> mentionsAnyVar vars c || Array.any (mentionsAnyVar vars) args
  ForAll bound body ->
    let vars' = Array.foldl (flip Set.delete) vars bound
    in mentionsAnyVar vars' body
  ConstrainedType cs body ->
    Array.any (\(Tuple _ as) -> Array.any (mentionsAnyVar vars) as) cs || mentionsAnyVar vars body
  _ -> false

hasHktTypeVar :: Set String -> ExprType -> Boolean
hasHktTypeVar vars = case _ of
  TypeApp (TypeVar v) _ -> Set.member v vars
  TypeApp c args -> hasHktTypeVar vars c || Array.any (hasHktTypeVar vars) args
  Array t -> hasHktTypeVar vars t
  Func args ret -> Array.any (hasHktTypeVar vars) args || hasHktTypeVar vars ret
  Record row -> hasHktTypeVar vars row
  Row props tail -> Array.any (\(Tuple _ t) -> hasHktTypeVar vars t) props || fromMaybe false (map (hasHktTypeVar vars) tail)
  ADT _ _ args -> Array.any (hasHktTypeVar vars) args
  ForAll bound body ->
    let vars' = Array.foldl (flip Set.delete) vars bound
    in hasHktTypeVar vars' body
  ConstrainedType cs body ->
    Array.any (\(Tuple _ as) -> Array.any (hasHktTypeVar vars) as) cs || hasHktTypeVar vars body
  _ -> false

isGroundType :: ExprType -> Boolean
isGroundType = case _ of
  Int -> true
  Number -> true
  String -> true
  Char -> true
  Boolean -> true
  Unit -> true
  TypeLevelString _ -> true
  Array t -> isGroundType t
  Func args ret -> Array.all isGroundType args && isGroundType ret
  Record row -> isGroundType row
  Row props Nothing -> Array.all (\(Tuple _ t) -> isGroundType t) props
  Row _ (Just _) -> false
  ADT _ _ args -> Array.all isGroundType args
  TypeVar _ -> false
  TypeApp _ _ -> false
  ForAll _ _ -> false
  ConstrainedType _ _ -> false
  Any -> false

adtKeyOf :: String -> Array String -> String
adtKeyOf name fqn =
  if Array.length fqn >= 2 then String.joinWith "." fqn else name

-- | Collect all value-level and type-level references that cross module boundaries.
type ExternalRefs =
  { valRefs :: Set String
  , typeRefs :: Set String
  }

collectExternalRefs :: List (Module Ann) -> ExternalRefs
collectExternalRefs = foldl addMod { valRefs: Set.empty, typeRefs: Set.empty }
  where
  addMod acc (Module m) =
    let
      curMod = unwrap m.name
      addVal mn nm s = if mn /= curMod then Set.insert (mn <> "." <> nm) s else s
      addType k s =
        let parts = String.split (Pattern ".") k
            tMod = String.joinWith "." (Array.dropEnd 1 parts)
        in if Array.length parts >= 2 && tMod /= curMod then Set.insert k s else s
      collectTy s = case _ of
        ADT nm fqn args ->
          Array.foldl collectTy (addType (adtKeyOf nm fqn) s) args
        Array t -> collectTy s t
        Func args ret -> collectTy (Array.foldl collectTy s args) ret
        Record row -> collectTy s row
        Row props tail ->
          let sr1 = Array.foldl (\st (Tuple _ t) -> collectTy st t) s props
          in case tail of
            Just t -> collectTy sr1 t
            Nothing -> sr1
        TypeApp c args -> Array.foldl collectTy (collectTy s c) args
        ForAll _ body -> collectTy s body
        ConstrainedType cs body ->
          collectTy (Array.foldl (\st (Tuple _ as) -> Array.foldl collectTy st as) s cs) body
        _ -> s
      collectAnn (Ann a) s = case a.type of
        Just t -> collectTy s t
        Nothing -> s
      collectBinder st = case _ of
        BinderNull ann -> st { typeRefs = collectAnn ann st.typeRefs }
        BinderVar ann _ -> st { typeRefs = collectAnn ann st.typeRefs }
        BinderNamed ann _ b -> collectBinder (st { typeRefs = collectAnn ann st.typeRefs }) b
        BinderLit ann lit -> foldl collectBinder (st { typeRefs = collectAnn ann st.typeRefs }) lit
        BinderConstructor ann (Qualified mbTyM (ProperName tyNm)) (Qualified mbCM (Ident cNm)) sub ->
          let
            tRefs1 = collectAnn ann st.typeRefs
            tRefs2 = case mbTyM of
              Just (ModuleName mn) -> addType (mn <> "." <> tyNm) tRefs1
              Nothing -> tRefs1
            vRefs1 = case mbCM of
              Just (ModuleName mn) -> addVal mn cNm st.valRefs
              Nothing -> st.valRefs
          in
            Array.foldl collectBinder { valRefs: vRefs1, typeRefs: tRefs2 } sub
      collectExpr st = case _ of
        ExprVar ann (Qualified mbM (Ident nm)) ->
          let
            tRefs1 = collectAnn ann st.typeRefs
            vRefs1 = case mbM of
              Just (ModuleName mn) -> addVal mn nm st.valRefs
              Nothing -> st.valRefs
          in
            { valRefs: vRefs1, typeRefs: tRefs1 }
        ExprLit ann lit -> foldl collectExpr (st { typeRefs = collectAnn ann st.typeRefs }) lit
        ExprConstructor ann _ _ _ -> st { typeRefs = collectAnn ann st.typeRefs }
        ExprAccessor ann base _ -> collectExpr (st { typeRefs = collectAnn ann st.typeRefs }) base
        ExprUpdate ann base props ->
          Array.foldl (\s (Prop _ v) -> collectExpr s v) (collectExpr (st { typeRefs = collectAnn ann st.typeRefs }) base) props
        ExprAbs ann _ body -> collectExpr (st { typeRefs = collectAnn ann st.typeRefs }) body
        ExprApp ann fn arg -> collectExpr (collectExpr (st { typeRefs = collectAnn ann st.typeRefs }) fn) arg
        ExprCase ann scruts alts ->
          let sc1 = Array.foldl collectExpr (st { typeRefs = collectAnn ann st.typeRefs }) scruts
          in Array.foldl (\s (CaseAlternative bs g) ->
               let sc2 = Array.foldl collectBinder s bs
               in case g of
                 Unconditional e -> collectExpr sc2 e
                 Guarded gs -> Array.foldl (\sg (Guard c b) -> collectExpr (collectExpr sg c) b) sc2 gs
             ) sc1 alts
        ExprLet ann binds body ->
          collectExpr (Array.foldl collectBind (st { typeRefs = collectAnn ann st.typeRefs }) binds) body
        ExprTypeApp ann inner ty ->
          collectExpr (st { typeRefs = collectTy (collectAnn ann st.typeRefs) ty }) inner
      collectBind st = case _ of
        NonRec (Binding ann _ e) -> collectExpr (st { typeRefs = collectAnn ann st.typeRefs }) e
        Rec bs -> Array.foldl (\s (Binding ann _ e) -> collectExpr (s { typeRefs = collectAnn ann s.typeRefs }) e) st bs

      s0 = Array.foldl (\s (ReExport (ModuleName mn) (Ident nm)) -> s { valRefs = addVal mn nm s.valRefs }) acc m.reExports
      s1 = Array.foldl (\s decl ->
             Array.foldl (\sd ctor -> sd { typeRefs = Array.foldl collectTy sd.typeRefs ctor.fields }) s decl.constructors
           ) s0 m.dataDecls
      s2 = foldl (\s mbT -> case mbT of
             Just t -> s { typeRefs = collectTy s.typeRefs t }
             Nothing -> s
           ) s1 (Map.values m.foreign)
    in
      Array.foldl collectBind s2 m.decls

substituteTypeVars :: Map String ExprType -> ExprType -> ExprType
substituteTypeVars subst = go
  where
  go = case _ of
    TypeVar v -> fromMaybe (TypeVar v) (Map.lookup v subst)
    Array t -> Array (go t)
    Func args ret -> Func (map go args) (go ret)
    Record row -> Record (go row)
    Row props tail -> Row (map (\(Tuple k t) -> Tuple k (go t)) props) (map go tail)
    ADT nm fqn args -> ADT nm fqn (map go args)
    TypeApp c args -> TypeApp (go c) (map go args)
    ForAll bound body ->
      let subst' = Array.foldl (flip Map.delete) subst bound
      in ForAll bound (substituteTypeVars subst' body)
    ConstrainedType cs body ->
      ConstrainedType (map (\(Tuple c as) -> Tuple c (map go as)) cs) (go body)
    other -> other

typeModules :: ExprType -> Set String
typeModules = case _ of
  ADT _ fqn args ->
    let own = if Array.length fqn >= 2
                then Set.singleton (String.joinWith "." (Array.dropEnd 1 fqn))
                else Set.empty
    in Set.union own (foldMap typeModules args)
  Array t -> typeModules t
  Func args ret -> Set.union (foldMap typeModules args) (typeModules ret)
  Record row -> typeModules row
  Row props tail -> Set.union (foldMap (\(Tuple _ t) -> typeModules t) props) (fromMaybe Set.empty (map typeModules tail))
  TypeApp c args -> Set.union (typeModules c) (foldMap typeModules args)
  ForAll _ body -> typeModules body
  ConstrainedType cs body ->
    let cMods = foldMap (\(Tuple fqn as) ->
          let own = if Array.length fqn >= 2 then Set.singleton (String.joinWith "." (Array.dropEnd 1 fqn)) else Set.empty
          in Set.union own (foldMap typeModules as)) cs
    in Set.union cMods (typeModules body)
  _ -> Set.empty

showTypeKey :: ExprType -> String
showTypeKey = case _ of
  Int -> "Int"
  Number -> "Number"
  String -> "String"
  Char -> "Char"
  Boolean -> "Boolean"
  Unit -> "Unit"
  Any -> "Any"
  TypeLevelString s -> "S(" <> s <> ")"
  TypeVar v -> "V(" <> v <> ")"
  Array t -> "Arr(" <> showTypeKey t <> ")"
  Func args ret -> "Fn(" <> String.joinWith "," (map showTypeKey args) <> "->" <> showTypeKey ret <> ")"
  Record row -> "Rec(" <> showTypeKey row <> ")"
  Row props tail ->
    "Row(" <> String.joinWith "," (map (\(Tuple k t) -> k <> ":" <> showTypeKey t) props)
      <> (case tail of
            Just t -> "|" <> showTypeKey t
            Nothing -> "")
      <> ")"
  ADT nm fqn args ->
    "Adt(" <> adtKeyOf nm fqn <> "[" <> String.joinWith "," (map showTypeKey args) <> "])"
  TypeApp c args ->
    "App(" <> showTypeKey c <> "[" <> String.joinWith "," (map showTypeKey args) <> "])"
  ForAll vs body -> "Fa(" <> String.joinWith "," vs <> "." <> showTypeKey body <> ")"
  ConstrainedType cs body ->
    "Ct(" <> String.joinWith "," (map (\(Tuple fqn as) -> String.joinWith "." fqn <> "[" <> String.joinWith "," (map showTypeKey as) <> "]") cs) <> "=>" <> showTypeKey body <> ")"

finalReturnType :: ExprType -> ExprType
finalReturnType = case _ of
  ForAll _ body -> finalReturnType body
  ConstrainedType _ body -> finalReturnType body
  Func _ ret -> finalReturnType ret
  other -> other

hasNonGroundPolyAdt :: Map String PolyAdtInfo -> ExprType -> Boolean
hasNonGroundPolyAdt polyDecls = go
  where
  go = case _ of
    ADT nm fqn args ->
      let k = adtKeyOf nm fqn
          badHere = case Map.lookup k polyDecls of
            Just info -> Array.length args /= Array.length info.decl.vars || not (Array.all isGroundType args)
            Nothing -> false
      in badHere || Array.any go args
    TypeApp c args ->
      let badHere = case c of
            ADT nm fqn _ -> Map.member (adtKeyOf nm fqn) polyDecls
            _ -> false
      in badHere || go c || Array.any go args
    Array t -> go t
    Func args ret -> Array.any go args || go ret
    Record row -> go row
    Row props tail -> Array.any (\(Tuple _ t) -> go t) props || fromMaybe false (map go tail)
    ForAll _ body -> go body
    ConstrainedType cs body -> Array.any (\(Tuple _ as) -> Array.any go as) cs || go body
    _ -> false

peelTypeApps :: Expr Ann -> { outerAnn :: Ann, inner :: Expr Ann, tyArgs :: Array ExprType }
peelTypeApps = go []
  where
  go acc = case _ of
    ExprTypeApp ann inner tyArg ->
      let res = go (Array.cons tyArg acc) inner
      in res { outerAnn = ann }
    other -> { outerAnn: exprAnnOf other, inner: other, tyArgs: acc }

exprAnnOf :: Expr Ann -> Ann
exprAnnOf = case _ of
  ExprVar a _ -> a
  ExprLit a _ -> a
  ExprConstructor a _ _ _ -> a
  ExprAccessor a _ _ -> a
  ExprUpdate a _ _ -> a
  ExprAbs a _ _ -> a
  ExprApp a _ _ -> a
  ExprCase a _ _ -> a
  ExprLet a _ _ -> a
  ExprTypeApp a _ _ -> a

binderNames :: Binder Ann -> Set String
binderNames = case _ of
  BinderNull _ -> Set.empty
  BinderVar _ (Ident nm) -> Set.singleton nm
  BinderNamed _ (Ident nm) b -> Set.insert nm (binderNames b)
  BinderLit _ lit -> foldMap binderNames lit
  BinderConstructor _ _ _ sub -> foldMap binderNames sub

bindingDeclType :: Binding Ann -> Maybe ExprType
bindingDeclType (Binding (Ann a) _ rhs) = case a.type of
  Just t -> Just t
  Nothing -> case exprAnnOf rhs of
    Ann ra -> ra.type

bindingHasNonGroundPolyAdt :: Map String PolyAdtInfo -> Binding Ann -> Boolean
bindingHasNonGroundPolyAdt polyDecls b@(Binding _ _ rhs) =
  maybe false (hasNonGroundPolyAdt polyDecls) (bindingDeclType b) || exprHasNonGround rhs
  where
  maybe def f = case _ of
    Just x -> f x
    Nothing -> def
  annBad (Ann a) = case a.type of
    Just t -> hasNonGroundPolyAdt polyDecls t
    Nothing -> false
  binderBad = case _ of
    BinderNull ann -> annBad ann
    BinderVar ann _ -> annBad ann
    BinderNamed ann _ sub -> annBad ann || binderBad sub
    BinderLit ann lit -> annBad ann || Array.any binderBad (litElements lit)
    BinderConstructor ann _ _ sub -> annBad ann || Array.any binderBad sub
  litElements :: forall a. Literal a -> Array a
  litElements = case _ of
    LitArray xs -> xs
    LitRecord props -> map (\(Prop _ v) -> v) props
    _ -> []
  bindBad = case _ of
    NonRec nb -> bindingHasNonGroundPolyAdt polyDecls nb
    Rec bs -> Array.any (bindingHasNonGroundPolyAdt polyDecls) bs
  exprHasNonGround e = case e of
    ExprTypeApp _ _ _ ->
      let spine = peelTypeApps e
      in annBad spine.outerAnn
           || Array.any (hasNonGroundPolyAdt polyDecls) spine.tyArgs
           || case spine.inner of
                ExprVar _ _ -> false
                other -> exprHasNonGround other
    ExprVar ann _ -> annBad ann
    ExprLit ann lit -> annBad ann || Array.any exprHasNonGround (litElements lit)
    ExprConstructor ann _ _ _ -> annBad ann
    ExprAccessor ann base _ -> annBad ann || exprHasNonGround base
    ExprUpdate ann base props -> annBad ann || exprHasNonGround base || Array.any (\(Prop _ v) -> exprHasNonGround v) props
    ExprAbs ann _ body -> annBad ann || exprHasNonGround body
    ExprApp ann fn arg -> annBad ann || exprHasNonGround fn || exprHasNonGround arg
    ExprCase ann scruts alts ->
      annBad ann
        || Array.any exprHasNonGround scruts
        || Array.any (\(CaseAlternative bs g) ->
             Array.any binderBad bs || case g of
               Unconditional body -> exprHasNonGround body
               Guarded gs -> Array.any (\(Guard c body) -> exprHasNonGround c || exprHasNonGround body) gs
           ) alts
    ExprLet ann binds body ->
      annBad ann || Array.any bindBad binds || exprHasNonGround body

type ScanState =
  { escapedKeys :: Set String
  , escapedInsts :: Set InstKey
  , candidates :: Set InstKey
  , abortModule :: Boolean
  }

emptyScan :: ScanState
emptyScan =
  { escapedKeys: Set.empty
  , escapedInsts: Set.empty
  , candidates: Set.empty
  , abortModule: false
  }

monomorphizeModule
  :: Map String PolyAdtInfo
  -> Map String String
  -> Map String ExprType
  -> ExternalRefs
  -> Module Ann
  -> Module Ann
monomorphizeModule polyDecls ctorToAdt globalTypes ext mod@(Module m) =
  let
    modName = unwrap m.name
  in
    if isIntrinsicStdlibModule modName then mod
    else
      let
        allowedMods = Set.insert modName $ Set.insert "Prim" $
          Set.fromFoldable (map (\(Import _ mn) -> unwrap mn) m.imports)

        allBindings = Array.concatMap (\b -> case b of
          NonRec x -> [ x ]
          Rec xs -> xs
        ) m.decls

        -- Original polymorphic ADT constructors in this module stay untouched.
        localPolyCtorNames = Set.fromFoldable $ Array.concatMap (\decl ->
          if Map.member (modName <> "." <> decl.name) polyDecls
            then map _.name decl.constructors
            else []
        ) m.dataDecls

        -- Externalized monomorphic data decls of M cannot have their field types changed.
        externalMonoDecls = Set.fromFoldable $ Array.mapMaybe (\decl ->
          if Array.null decl.vars
            && (Set.member (modName <> "." <> decl.name) ext.typeRefs
                || Array.any (\c -> Set.member (modName <> "." <> c.name) ext.valRefs) decl.constructors)
          then Just decl.name
          else Nothing
        ) m.dataDecls

        externalMonoCtorNames = Set.fromFoldable $ Array.concatMap (\decl ->
          if Set.member decl.name externalMonoDecls then map _.name decl.constructors else []
        ) m.dataDecls

        untouchedBindings = Set.unions
          [ localPolyCtorNames
          , externalMonoCtorNames
          , Set.fromFoldable $ Array.mapMaybe (\b@(Binding _ (Ident nm) _) ->
              let polyDeclTy = case bindingDeclType b of
                    Just t -> hasTypeVars t
                    Nothing -> false
              in if polyDeclTy || bindingHasNonGroundPolyAdt polyDecls b then Just nm else Nothing
            ) allBindings
          ]

        markTypeEscaped :: ExprType -> ScanState -> ScanState
        markTypeEscaped ty st = case ty of
          ADT nm fqn args ->
            let
              k = adtKeyOf nm fqn
              st1 = case Map.lookup k polyDecls of
                Just info ->
                  if Array.length args == Array.length info.decl.vars && Array.all isGroundType args
                    then st { escapedInsts = Set.insert (Tuple k args) st.escapedInsts }
                    else st { escapedKeys = Set.insert k st.escapedKeys }
                Nothing -> st
            in
              Array.foldl (flip markTypeEscaped) st1 args
          TypeApp c args ->
            let
              st1 = case c of
                ADT nm fqn _ | Map.member (adtKeyOf nm fqn) polyDecls ->
                  st { escapedKeys = Set.insert (adtKeyOf nm fqn) st.escapedKeys }
                _ -> st
            in
              Array.foldl (flip markTypeEscaped) (markTypeEscaped c st1) args
          Array t -> markTypeEscaped t st
          Func args ret -> markTypeEscaped ret (Array.foldl (flip markTypeEscaped) st args)
          Record row -> markTypeEscaped row st
          Row props tail ->
            let st1 = Array.foldl (\s (Tuple _ t) -> markTypeEscaped t s) st props
            in case tail of
              Just t -> markTypeEscaped t st1
              Nothing -> st1
          ForAll _ body -> markTypeEscaped body st
          ConstrainedType cs body ->
            markTypeEscaped body (Array.foldl (\s (Tuple _ as) -> Array.foldl (flip markTypeEscaped) s as) st cs)
          _ -> st

        recordCandidate :: String -> Array ExprType -> ScanState -> ScanState
        recordCandidate k args st = case Map.lookup k polyDecls of
          Nothing -> st
          Just info ->
            if Array.length args == Array.length info.decl.vars && Array.all isGroundType args then
              let
                varSubst = Map.fromFoldable (Array.zip info.decl.vars args)
                subFields = Array.concatMap (\c -> map (substituteTypeVars varSubst) c.fields) info.decl.constructors
                modsOk = Array.all (\fTy -> Set.subset (typeModules fTy) allowedMods) subFields
              in
                if modsOk then st { candidates = Set.insert (Tuple k args) st.candidates }
                else st { escapedInsts = Set.insert (Tuple k args) st.escapedInsts }
            else
              st { escapedKeys = Set.insert k st.escapedKeys }

        -- 1. Escape types in foreign imports.
        stForeign = foldl (\st mbTy -> case mbTy of
          Just ty -> markTypeEscaped ty st
          Nothing -> st { abortModule = true }
        ) emptyScan (Map.values m.foreign)

        -- 2. Escape types in externally-referenced / entry-point top-level signatures.
        stExports = Array.foldl (\st b@(Binding _ (Ident nm) _) ->
          if Set.member nm untouchedBindings then st
          else if Set.member (modName <> "." <> nm) ext.valRefs
                || nm == "main" || nm == "prepare" || nm == "act" || nm == "describe"
          then case bindingDeclType b of
            Just ty -> markTypeEscaped ty st
            Nothing -> st { abortModule = true }
          else st
        ) stForeign allBindings

        -- 3. Escape types in externally-referenced monomorphic data decls.
        stMonoDecls = Array.foldl (\st decl ->
          if Set.member decl.name externalMonoDecls then
            Array.foldl (\s c -> Array.foldl (flip markTypeEscaped) s c.fields) st decl.constructors
          else st
        ) stExports m.dataDecls

        -- 4. Scan all rewritable bindings for candidates and escaping calls/binders.
        scanBinder :: Binder Ann -> ScanState -> ScanState
        scanBinder b st = case b of
          BinderNull _ -> st
          BinderVar _ _ -> st
          BinderNamed _ _ sub -> scanBinder sub st
          BinderLit _ lit -> foldl (flip scanBinder) st lit
          BinderConstructor (Ann bAnn) (Qualified mbTyM (ProperName tyNm)) _ sub ->
            let
              tyMod = fromMaybe modName (map unwrap mbTyM)
              k = tyMod <> "." <> tyNm
              st1 = if Map.member k polyDecls then
                case bAnn.type of
                  Just (ADT _ _ args) -> recordCandidate k args st
                  _ -> st { escapedKeys = Set.insert k st.escapedKeys }
                else st
            in
              Array.foldl (flip scanBinder) st1 sub

        scanExpr :: Set String -> Expr Ann -> ScanState -> ScanState
        scanExpr locals expr st =
          if st.abortModule then st
          else case expr of
            ExprTypeApp _ _ _ ->
              let spine = peelTypeApps expr
              in case spine.inner of
                ExprVar _ q -> scanGlobalOrLocal locals spine.outerAnn spine.tyArgs q st
                other -> scanExpr locals other st
            ExprVar ann q -> scanGlobalOrLocal locals ann [] q st
            ExprLit _ lit -> foldl (flip (scanExpr locals)) st lit
            ExprConstructor _ _ _ _ -> st
            ExprAccessor _ base _ -> scanExpr locals base st
            ExprUpdate _ base props ->
              Array.foldl (\s (Prop _ v) -> scanExpr locals v s) (scanExpr locals base st) props
            ExprAbs _ (Ident p) body -> scanExpr (Set.insert p locals) body st
            ExprApp _ fn arg -> scanExpr locals arg (scanExpr locals fn st)
            ExprCase _ scruts alts ->
              let st1 = Array.foldl (flip (scanExpr locals)) st scruts
              in Array.foldl (\s (CaseAlternative bs g) ->
                   let
                     s2 = Array.foldl (flip scanBinder) s bs
                     locals' = Set.union locals (foldMap binderNames bs)
                   in case g of
                     Unconditional body -> scanExpr locals' body s2
                     Guarded gs -> Array.foldl (\sg (Guard c body) -> scanExpr locals' body (scanExpr locals' c sg)) s2 gs
                 ) st1 alts
            ExprLet _ binds body ->
              let
                bindNames = foldMap (\bn -> case bn of
                  NonRec (Binding _ (Ident nm) _) -> Set.singleton nm
                  Rec bs -> foldMap (\(Binding _ (Ident nm) _) -> Set.singleton nm) bs
                ) binds
                locals' = Set.union locals bindNames
                st1 = Array.foldl (\s bn -> case bn of
                  NonRec (Binding _ _ rhs) -> scanExpr locals rhs s
                  Rec bs -> Array.foldl (\sr (Binding _ _ rhs) -> scanExpr locals' rhs sr) s bs
                ) st binds
              in
                scanExpr locals' body st1

        scanGlobalOrLocal :: Set String -> Ann -> Array ExprType -> Qualified Ident -> ScanState -> ScanState
        scanGlobalOrLocal locals (Ann outerAnn) tyArgs (Qualified mbMod (Ident nm)) st =
          if mbMod == Nothing && Set.member nm locals then st
          else
            let
              targetMod = fromMaybe modName (map unwrap mbMod)
              fqnKey = targetMod <> "." <> nm
            in
              case Map.lookup fqnKey ctorToAdt of
                -- Reference to a constructor of an eligible polymorphic ADT:
                Just adtKey ->
                  case outerAnn.type of
                    Just fullTy ->
                      if hasNonGroundPolyAdt polyDecls fullTy then
                        st { escapedKeys = Set.insert adtKey st.escapedKeys }
                      else case finalReturnType fullTy of
                        ADT _ _ args -> recordCandidate adtKey args st
                        _ -> st { escapedKeys = Set.insert adtKey st.escapedKeys }
                    Nothing -> st { escapedKeys = Set.insert adtKey st.escapedKeys }
                Nothing ->
                  -- Same-module rewritable binding: internal call, no escape.
                  if targetMod == modName
                    && not (Set.member nm untouchedBindings)
                    && not (Map.member (Ident nm) m.foreign)
                  then st
                  else
                    -- External call, foreign import, or untouched polymorphic binding: boundary!
                    let
                      st1 = Array.foldl (flip markTypeEscaped) st tyArgs
                    in case outerAnn.type of
                      Just Any -> case Map.lookup fqnKey globalTypes of
                        Just gTy ->
                          if hasTypeVars gTy then st1 { abortModule = true }
                          else markTypeEscaped gTy st1
                        Nothing -> st1 { abortModule = true }
                      Just ty -> markTypeEscaped ty st1
                      Nothing -> case Map.lookup fqnKey globalTypes of
                        Just gTy ->
                          if hasTypeVars gTy then st1 { abortModule = true }
                          else markTypeEscaped gTy st1
                        Nothing -> st1 { abortModule = true }

        rewritableBindingTypes :: Map String (Maybe ExprType)
        rewritableBindingTypes = Map.fromFoldable $ Array.mapMaybe (\b@(Binding _ (Ident nm) _) ->
          if Set.member nm untouchedBindings then Nothing
          else Just (Tuple nm (bindingDeclType b))
        ) allBindings

        localMonoDeclMap = Map.fromFoldable $ Array.mapMaybe (\decl ->
          if Array.null decl.vars && not (Set.member decl.name externalMonoDecls)
            then Just (Tuple decl.name decl)
            else Nothing
        ) m.dataDecls

        localMonoCtorToDecl = Map.fromFoldable $ Array.concatMap (\decl ->
          if Array.null decl.vars && not (Set.member decl.name externalMonoDecls)
            then map (\c -> Tuple c.name decl) decl.constructors
            else []
        ) m.dataDecls

        escapeMonoDecl decl st =
          Array.foldl (\s c -> Array.foldl (flip markTypeEscaped) s c.fields) st decl.constructors

        scanUntouchedBinder :: Binder Ann -> ScanState -> ScanState
        scanUntouchedBinder b st = case b of
          BinderNull _ -> st
          BinderVar _ _ -> st
          BinderNamed _ _ sub -> scanUntouchedBinder sub st
          BinderLit _ lit -> foldl (flip scanUntouchedBinder) st lit
          BinderConstructor _ (Qualified mbTyM (ProperName tyNm)) _ sub ->
            let
              tyMod = fromMaybe modName (map unwrap mbTyM)
              st1 = if tyMod == modName then
                case Map.lookup tyNm localMonoDeclMap of
                  Just decl -> escapeMonoDecl decl st
                  Nothing -> st
                else st
            in Array.foldl (flip scanUntouchedBinder) st1 sub

        -- An untouched binding keeps original polymorphic ADT representations,
        -- so any reference from it to a rewritable binding or local monomorphic
        -- ADT is an escape boundary for that binding/ADT's types.
        scanUntouchedExpr :: Set String -> Expr Ann -> ScanState -> ScanState
        scanUntouchedExpr locals expr st =
          if st.abortModule then st
          else case expr of
            ExprVar (Ann vAnn) (Qualified mbMod (Ident nm)) ->
              if mbMod == Nothing && Set.member nm locals then st
              else
                let targetMod = fromMaybe modName (map unwrap mbMod)
                in if targetMod /= modName then st
                   else
                     let
                       st1 = case Map.lookup nm rewritableBindingTypes of
                         Just (Just fTy) -> markTypeEscaped fTy st
                         Just Nothing -> st { abortModule = true }
                         Nothing -> st
                       st2 = case Map.lookup nm localMonoCtorToDecl of
                         Just decl -> escapeMonoDecl decl st1
                         Nothing -> st1
                     in case vAnn.type of
                       Just ty | Map.member nm rewritableBindingTypes -> markTypeEscaped ty st2
                       _ -> st2
            ExprTypeApp _ inner _ -> scanUntouchedExpr locals inner st
            ExprLit _ lit -> foldl (flip (scanUntouchedExpr locals)) st lit
            ExprConstructor _ _ _ _ -> st
            ExprAccessor _ base _ -> scanUntouchedExpr locals base st
            ExprUpdate _ base props ->
              Array.foldl (\s (Prop _ v) -> scanUntouchedExpr locals v s) (scanUntouchedExpr locals base st) props
            ExprAbs _ (Ident p) body -> scanUntouchedExpr (Set.insert p locals) body st
            ExprApp _ fn arg -> scanUntouchedExpr locals arg (scanUntouchedExpr locals fn st)
            ExprCase _ scruts alts ->
              let st1 = Array.foldl (flip (scanUntouchedExpr locals)) st scruts
              in Array.foldl (\s (CaseAlternative bs g) ->
                   let
                     s2 = Array.foldl (flip scanUntouchedBinder) s bs
                     locals' = Set.union locals (foldMap binderNames bs)
                   in case g of
                     Unconditional body -> scanUntouchedExpr locals' body s2
                     Guarded gs -> Array.foldl (\sg (Guard c body) -> scanUntouchedExpr locals' body (scanUntouchedExpr locals' c sg)) s2 gs
                 ) st1 alts
            ExprLet _ binds body ->
              let
                bindNames = foldMap (\bn -> case bn of
                  NonRec (Binding _ (Ident nm) _) -> Set.singleton nm
                  Rec bs -> foldMap (\(Binding _ (Ident nm) _) -> Set.singleton nm) bs
                ) binds
                locals' = Set.union locals bindNames
                st1 = Array.foldl (\s bn -> case bn of
                  NonRec (Binding _ _ rhs) -> scanUntouchedExpr locals rhs s
                  Rec bs -> Array.foldl (\sr (Binding _ _ rhs) -> scanUntouchedExpr locals' rhs sr) s bs
                ) st binds
              in scanUntouchedExpr locals' body st1

        stScanned = Array.foldl (\st (Binding _ (Ident nm) rhs) ->
          if Set.member nm untouchedBindings then scanUntouchedExpr Set.empty rhs st
          else scanExpr Set.empty rhs st
        ) stMonoDecls allBindings

        -- Filter surviving candidates and propagate field-level escapes to a fixed point.
        initialKept = Array.filter (\(Tuple k args) ->
          not (Set.member k stScanned.escapedKeys)
            && not (Set.member (Tuple k args) stScanned.escapedInsts)
        ) (Array.fromFoldable stScanned.candidates)

        pruneEscaped currentSet =
          let
            nextSet = Set.filter (\(Tuple k args) -> case Map.lookup k polyDecls of
              Nothing -> false
              Just info ->
                let
                  varSubst = Map.fromFoldable (Array.zip info.decl.vars args)
                  subFields = Array.concatMap (\c -> map (substituteTypeVars varSubst) c.fields) info.decl.constructors
                in
                  Array.all (fieldRefsSafe currentSet) subFields
            ) currentSet
          in
            if Set.size nextSet == Set.size currentSet then nextSet else pruneEscaped nextSet

        fieldRefsSafe _ = go
          where
          go = case _ of
            ADT nm fqn args ->
              let
                k = adtKeyOf nm fqn
                okHere = case Map.lookup k polyDecls of
                  Nothing -> true
                  Just _ ->
                    not (Set.member k stScanned.escapedKeys)
                      && not (Set.member (Tuple k args) stScanned.escapedInsts)
              in
                okHere && Array.all go args
            Array t -> go t
            Func args ret -> Array.all go args && go ret
            Record row -> go row
            Row props tail -> Array.all (\(Tuple _ t) -> go t) props && fromMaybe true (map go tail)
            TypeApp c args -> go c && Array.all go args
            ForAll _ body -> go body
            ConstrainedType cs body -> Array.all (\(Tuple _ as) -> Array.all go as) cs && go body
            _ -> true

        keptSet = if stScanned.abortModule then Set.empty else pruneEscaped (Set.fromFoldable initialKept)
      in
        if Set.isEmpty keptSet then mod
        else
          let
            modParts = String.split (Pattern ".") modName
            keptMap :: Map InstKey MonoInfo
            keptMap = Map.fromFoldable $ Array.mapMaybe (\inst@(Tuple k args) ->
              Map.lookup k polyDecls <#> \info ->
                let
                  keyStr = k <> ":" <> String.joinWith "," (map showTypeKey args)
                  suffix = String.take 8 (hashString keyStr)
                  monoName = "Mono_" <> info.decl.name <> "_" <> suffix
                  monoFqn = Array.snoc modParts monoName
                  monoTy = ADT monoName monoFqn []
                  ctorNames = Map.fromFoldable (map (\c -> Tuple c.name (monoName <> "_" <> c.name)) info.decl.constructors)
                in
                  Tuple inst { key: k, args, monoName, monoFqn, monoTy, ctorNames, polyInfo: info }
            ) (Array.fromFoldable keptSet)

            -- Top-down type rewriting so nested instantiations like `List (List Int)`
            -- match their exact outer entry in `keptMap` before descending into args.
            rewriteType :: ExprType -> ExprType
            rewriteType = case _ of
              ADT nm fqn args ->
                let k = adtKeyOf nm fqn
                in case Map.lookup (Tuple k args) keptMap of
                  Just mi -> mi.monoTy
                  Nothing -> ADT nm fqn (map rewriteType args)
              Array t -> Array (rewriteType t)
              Func args ret -> Func (map rewriteType args) (rewriteType ret)
              Record row -> Record (rewriteType row)
              Row props tail -> Row (map (\(Tuple l t) -> Tuple l (rewriteType t)) props) (map rewriteType tail)
              TypeApp c args -> TypeApp (rewriteType c) (map rewriteType args)
              ForAll vs body -> ForAll vs (rewriteType body)
              ConstrainedType cs body ->
                ConstrainedType (map (\(Tuple c as) -> Tuple c (map rewriteType as)) cs) (rewriteType body)
              other -> other

            rewriteAnn :: Ann -> Ann
            rewriteAnn (Ann a) = Ann (a { type = map rewriteType a.type, sourceUsage = Nothing })

            -- Build the new monomorphic DataDecls and ExprConstructor bindings.
            newDataDecls :: Array DataDecl
            newDataDecls = map (\mi ->
              let
                varSubst = Map.fromFoldable (Array.zip mi.polyInfo.decl.vars mi.args)
                newCtors :: Array DataConstructor
                newCtors = map (\c ->
                  { name: fromMaybe (mi.monoName <> "_" <> c.name) (Map.lookup c.name mi.ctorNames)
                  , fields: map (rewriteType <<< substituteTypeVars varSubst) c.fields
                  }
                ) mi.polyInfo.decl.constructors
              in
                { name: mi.monoName, vars: [], constructors: newCtors }
            ) (Array.fromFoldable (Map.values keptMap))

            newCtorDecls :: Array (Bind Ann)
            newCtorDecls = Array.concatMap (\mi ->
              let
                varSubst = Map.fromFoldable (Array.zip mi.polyInfo.decl.vars mi.args)
              in
                map (\c ->
                  let
                    monoCtor = fromMaybe (mi.monoName <> "_" <> c.name) (Map.lookup c.name mi.ctorNames)
                    subFields = map (rewriteType <<< substituteTypeVars varSubst) c.fields
                    fieldNames = fromMaybe (Array.mapWithIndex (\i _ -> "value" <> show i) subFields) (Map.lookup c.name mi.polyInfo.ctorFields)
                    ctorTy = if Array.null subFields then mi.monoTy else Func subFields mi.monoTy
                    bindAnn = Ann
                      { span: emptySpan
                      , meta: Just (IsConstructor mi.polyInfo.conType (map Ident fieldNames))
                      , type: Just ctorTy
                      , sourceUsage: Nothing
                      }
                    exprAnn = Ann { span: emptySpan, meta: Nothing, type: Just ctorTy, sourceUsage: Nothing }
                  in
                    NonRec (Binding bindAnn (Ident monoCtor) (ExprConstructor exprAnn (ProperName mi.monoName) (Ident monoCtor) fieldNames))
                ) mi.polyInfo.decl.constructors
            ) (Array.fromFoldable (Map.values keptMap))

            -- Rewrite local monomorphic DataDecls that are not externally visible (e.g. ContStack).
            rewrittenDataDecls = map (\decl ->
              if Array.null decl.vars && not (Set.member decl.name externalMonoDecls) then
                decl { constructors = map (\c -> c { fields = map rewriteType c.fields }) decl.constructors }
              else decl
            ) m.dataDecls

            rewriteBinder :: Binder Ann -> Binder Ann
            rewriteBinder = case _ of
              BinderNull ann -> BinderNull (rewriteAnn ann)
              BinderVar ann ident -> BinderVar (rewriteAnn ann) ident
              BinderNamed ann ident sub -> BinderNamed (rewriteAnn ann) ident (rewriteBinder sub)
              BinderLit ann lit -> BinderLit (rewriteAnn ann) (map rewriteBinder lit)
              BinderConstructor ann@(Ann bAnn) qTy@(Qualified mbTyM (ProperName tyNm)) qCtor@(Qualified _ (Ident cNm)) sub ->
                let
                  tyMod = fromMaybe modName (map unwrap mbTyM)
                  k = tyMod <> "." <> tyNm
                  sub' = map rewriteBinder sub
                in case bAnn.type of
                  Just (ADT _ _ args) | Just mi <- Map.lookup (Tuple k args) keptMap ->
                    let monoCtor = fromMaybe (mi.monoName <> "_" <> cNm) (Map.lookup cNm mi.ctorNames)
                    in BinderConstructor (rewriteAnn ann) (Qualified (Just m.name) (ProperName mi.monoName)) (Qualified (Just m.name) (Ident monoCtor)) sub'
                  _ -> BinderConstructor (rewriteAnn ann) qTy qCtor sub'

            rewriteCtorRef :: Ann -> Ann -> Qualified Ident -> Maybe (Expr Ann)
            rewriteCtorRef (Ann outerAnn) (Ann innerAnn) (Qualified mbMod (Ident cNm)) = do
              let targetMod = fromMaybe modName (map unwrap mbMod)
              adtKey <- Map.lookup (targetMod <> "." <> cNm) ctorToAdt
              fullTy <- outerAnn.type
              case finalReturnType fullTy of
                ADT _ _ args -> do
                  mi <- Map.lookup (Tuple adtKey args) keptMap
                  let monoCtor = fromMaybe (mi.monoName <> "_" <> cNm) (Map.lookup cNm mi.ctorNames)
                      newAnn = Ann
                        { span: outerAnn.span
                        , meta: if isJust innerAnn.meta then innerAnn.meta else outerAnn.meta
                        , type: Just (rewriteType fullTy)
                        , sourceUsage: Nothing
                        }
                  pure (ExprVar newAnn (Qualified (Just m.name) (Ident monoCtor)))
                _ -> Nothing

            rewriteExpr :: Set String -> Expr Ann -> Expr Ann
            rewriteExpr locals expr = case expr of
              ExprTypeApp ann inner tyArg ->
                let spine = peelTypeApps expr
                in case spine.inner of
                  ExprVar innerAnn q@(Qualified mbMod (Ident nm))
                    | not (mbMod == Nothing && Set.member nm locals)
                    , Just replaced <- rewriteCtorRef spine.outerAnn innerAnn q ->
                        replaced
                  _ -> ExprTypeApp (rewriteAnn ann) (rewriteExpr locals inner) (rewriteType tyArg)
              ExprVar ann q@(Qualified mbMod (Ident nm))
                | not (mbMod == Nothing && Set.member nm locals)
                , Just replaced <- rewriteCtorRef ann ann q ->
                    replaced
                | otherwise -> ExprVar (rewriteAnn ann) q
              ExprLit ann lit -> ExprLit (rewriteAnn ann) (map (rewriteExpr locals) lit)
              ExprConstructor ann tyNm cNm fields -> ExprConstructor (rewriteAnn ann) tyNm cNm fields
              ExprAccessor ann base prop -> ExprAccessor (rewriteAnn ann) (rewriteExpr locals base) prop
              ExprUpdate ann base props ->
                ExprUpdate (rewriteAnn ann) (rewriteExpr locals base) (map (\(Prop k v) -> Prop k (rewriteExpr locals v)) props)
              ExprAbs ann p@(Ident pn) body -> ExprAbs (rewriteAnn ann) p (rewriteExpr (Set.insert pn locals) body)
              ExprApp ann fn arg -> ExprApp (rewriteAnn ann) (rewriteExpr locals fn) (rewriteExpr locals arg)
              ExprCase ann scruts alts ->
                ExprCase (rewriteAnn ann) (map (rewriteExpr locals) scruts) (map (\(CaseAlternative bs g) ->
                  let locals' = Set.union locals (foldMap binderNames bs)
                  in CaseAlternative (map rewriteBinder bs) (case g of
                    Unconditional body -> Unconditional (rewriteExpr locals' body)
                    Guarded gs -> Guarded (map (\(Guard c body) -> Guard (rewriteExpr locals' c) (rewriteExpr locals' body)) gs))
                ) alts)
              ExprLet ann binds body ->
                let
                  bindNames = foldMap (\bn -> case bn of
                    NonRec (Binding _ (Ident nm) _) -> Set.singleton nm
                    Rec bs -> foldMap (\(Binding _ (Ident nm) _) -> Set.singleton nm) bs
                  ) binds
                  locals' = Set.union locals bindNames
                  binds' = map (\bn -> case bn of
                    NonRec (Binding bAnn nm rhs) -> NonRec (Binding (rewriteAnn bAnn) nm (rewriteExpr locals rhs))
                    Rec bs -> Rec (map (\(Binding bAnn nm rhs) -> Binding (rewriteAnn bAnn) nm (rewriteExpr locals' rhs)) bs)
                  ) binds
                in
                  ExprLet (rewriteAnn ann) binds' (rewriteExpr locals' body)

            rewriteBinding :: Binding Ann -> Binding Ann
            rewriteBinding b@(Binding ann ident@(Ident nm) rhs) =
              if Set.member nm untouchedBindings then b
              else Binding (rewriteAnn ann) ident (rewriteExpr Set.empty rhs)

            rewrittenDecls = map (\bn -> case bn of
              NonRec b -> NonRec (rewriteBinding b)
              Rec bs -> Rec (map rewriteBinding bs)
            ) m.decls
          in
            invalidateSourceUsageModule $ Module $ m
              { dataDecls = rewrittenDataDecls <> newDataDecls
              , decls = newCtorDecls <> rewrittenDecls
              }

hasTypeVars :: ExprType -> Boolean
hasTypeVars = case _ of
  TypeVar _ -> true
  Array t -> hasTypeVars t
  Func args ret -> Array.any hasTypeVars args || hasTypeVars ret
  Record row -> hasTypeVars row
  Row props tail -> Array.any (\(Tuple _ t) -> hasTypeVars t) props || fromMaybe false (map hasTypeVars tail)
  ADT _ _ args -> Array.any hasTypeVars args
  TypeApp c args -> hasTypeVars c || Array.any hasTypeVars args
  ForAll _ body -> hasTypeVars body
  ConstrainedType cs body -> Array.any (\(Tuple _ as) -> Array.any hasTypeVars as) cs || hasTypeVars body
  _ -> false
