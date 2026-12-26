-- | Whole-program polymorphic ADT inventory, external-reference escape collection, and CoreFn type helpers.
module Purust.Opt.AdtMonomorph.Collect
  ( PolyAdtInfo
  , InstKey
  , MonoInfo
  , ExternalRefs
  , ScanState
  , eligiblePolyAdtKeys
  , isExcludedAdt
  , isIntrinsicStdlibModule
  , collectPolyDataDecls
  , buildCtorToAdt
  , isGroundType
  , canonicalizeType
  , instKeyOf
  , adtKeyOf
  , collectExternalRefs
  , substituteTypeVars
  , typeModules
  , rustReferencedTypeModules
  , showTypeKey
  , finalReturnType
  , hasNonGroundPolyAdt
  , peelTypeApps
  , exprAnnOf
  , binderNames
  , bindingDeclType
  , bindingHasNonGroundPolyAdt
  , emptyScan
  , hasTypeVars
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.List (List)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..), fst)
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), ConstructorType(..), DataDecl, Expr(..), ExprType(..), Guard(..), Ident(..), Literal(..), Module(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..), ReExport(..))
import Purust.Analysis.RecordLayouts (markVisitedType, newTypeVisitSet)
import Purust.DataLayout (isNullaryEnum)
import Purust.Frontend.MuHost as MuHost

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
  TypeLam _ _ -> false
  Any -> false

adtKeyOf :: String -> Array String -> String
adtKeyOf name fqn =
  if Array.length fqn >= 2 then String.joinWith "." fqn else name

-- | Canonicalize row field order and nested curried function arrows so
-- | structurally equivalent PureScript types share one monomorphization key.
canonicalizeType :: ExprType -> ExprType
canonicalizeType = case _ of
  Array t -> Array (canonicalizeType t)
  Func args ret ->
    let
      cArgs = map canonicalizeType args
    in case canonicalizeType ret of
      Func rArgs rRet -> Func (cArgs <> rArgs) rRet
      cRet -> Func cArgs cRet
  Record row -> Record (canonicalizeType row)
  Row props tail ->
    Row (Array.sortWith fst (map (\(Tuple k t) -> Tuple k (canonicalizeType t)) props)) (map canonicalizeType tail)
  ADT nm fqn args -> ADT nm fqn (map canonicalizeType args)
  TypeApp c args -> TypeApp (canonicalizeType c) (map canonicalizeType args)
  ForAll vs body -> ForAll vs (canonicalizeType body)
  TypeLam vs body -> TypeLam vs (canonicalizeType body)
  ConstrainedType cs body ->
    ConstrainedType (map (\(Tuple c as) -> Tuple c (map canonicalizeType as)) cs) (canonicalizeType body)
  other -> other

instKeyOf :: String -> Array ExprType -> InstKey
instKeyOf k args = Tuple k (map canonicalizeType args)

-- | Collect all value-level and type-level references that cross module boundaries.
type ExternalRefs =
  { valRefs :: Set String
  , typeRefs :: Set String
  }

collectExternalRefs :: List (Module Ann) -> ExternalRefs
collectExternalRefs mods =
  let
    perMod = MuHost.parMap collectMod (List.toUnfoldable mods :: Array (Module Ann))
  in
    Array.foldl (\acc r -> { valRefs: Set.union acc.valRefs r.valRefs, typeRefs: Set.union acc.typeRefs r.typeRefs }) { valRefs: Set.empty, typeRefs: Set.empty } perMod
  where
  collectMod (Module m) =
    let
      visited = newTypeVisitSet 256
      curMod = unwrap m.name
      addVal mn nm s = if mn /= curMod then Set.insert (mn <> "." <> nm) s else s
      addType k s =
        let parts = String.split (Pattern ".") k
            tMod = String.joinWith "." (Array.dropEnd 1 parts)
        in if Array.length parts >= 2 && tMod /= curMod then Set.insert k s else s
      collectTy s ty =
        if markVisitedType visited false ty then s
        else case ty of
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

      s0 = Array.foldl (\s (ReExport (ModuleName mn) (Ident nm)) -> s { valRefs = addVal mn nm s.valRefs }) { valRefs: Set.empty, typeRefs: Set.empty } m.reExports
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
    TypeLam bound body ->
      let subst' = Array.foldl (flip Map.delete) subst bound
      in TypeLam bound (substituteTypeVars subst' body)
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
  TypeLam _ body -> typeModules body
  ConstrainedType cs body ->
    let cMods = foldMap (\(Tuple fqn as) ->
          let own = if Array.length fqn >= 2 then Set.singleton (String.joinWith "." (Array.dropEnd 1 fqn)) else Set.empty
          in Set.union own (foldMap typeModules as)) cs
    in Set.union cMods (typeModules body)
  _ -> Set.empty

-- | Modules whose Rust type names can actually be emitted in a generated
-- | monomorphic enum field (`ADT` outer type and `Func` signatures). `Record`,
-- | `Array`, and `ADT` type arguments render as `crate::UnknownType` or erased
-- | generic carriers, so transitively re-exported types inside them never emit
-- | direct `Purs_<Mod>::` field type paths.
rustReferencedTypeModules :: ExprType -> Set String
rustReferencedTypeModules = case _ of
  ADT _ fqn _ ->
    if Array.length fqn >= 2
      then Set.singleton (String.joinWith "." (Array.dropEnd 1 fqn))
      else Set.empty
  Func args ret -> Set.union (foldMap rustReferencedTypeModules args) (rustReferencedTypeModules ret)
  ForAll _ body -> rustReferencedTypeModules body
  TypeLam _ body -> rustReferencedTypeModules body
  ConstrainedType cs body ->
    let cMods = foldMap (\(Tuple fqn _) ->
          if Array.length fqn >= 2 then Set.singleton (String.joinWith "." (Array.dropEnd 1 fqn)) else Set.empty
        ) cs
    in Set.union cMods (rustReferencedTypeModules body)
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
  TypeLam vs body -> "Tl(" <> String.joinWith "," vs <> "." <> showTypeKey body <> ")"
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
