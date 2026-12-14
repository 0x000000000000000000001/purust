-- | Product-tree shape analysis, projection, reconstruction, and IR utilities for product loop scalarization.
module Purust.Opt.ProductLoopScalarization.Shape
  ( PathStep(..)
  , ProductPath
  , ProductShape(..)
  , LeafSpec
  , ProdBinding
  , PrefixLet
  , SelfTarget
  , LoopRewriteRes
  , isScalarLeafTy
  , unwrapTy
  , normalizeLeafTy
  , isTupleQual
  , tupleQual
  , shapeFromType
  , topShapeFromType
  , topShapeFromTypeIn
  , isValidTopShape
  , isFlatRecordShape
  , flattenShape
  , shapeToType
  , subShapeAt
  , sameStructure
  , intersectShape
  , widenShapeLeaves
  , inferSimpleScalarTy
  , shapeFromExpr
  , projectFromBase
  , reconstructShape
  , maximumLevel
  , freshLevel
  , hasEffectOrRec
  , hasLetOrEffectOrRec
  , isTrivialExpr
  , projectedRootPath
  , mentionsHead
  , wrapPrefixLets
  , preserveConcreteOuterType
  , traverseMaybe
  , countStateLeaves
  , boundLevelsIn
  ) where

import Prelude

import Control.Alternative (guard)
import Control.Monad.State (State, get, modify_)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all, any, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.CoreFn (ConstructorType(..), ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (annotation, strip, typed)

data PathStep
  = StepFst
  | StepSnd
  | StepProp String

derive instance eqPathStep :: Eq PathStep
derive instance ordPathStep :: Ord PathStep

type ProductPath = Array PathStep

data ProductShape
  = PSLeaf ExprType
  | PSTuple ProductShape ProductShape
  | PSRecord (Array (Tuple String ProductShape))

derive instance eqProductShape :: Eq ProductShape

type LeafSpec =
  { path :: ProductPath
  , ty :: ExprType
  }

type ProdBinding =
  { shape :: ProductShape
  , leaves :: Map ProductPath NeutralExpr
  }

type PrefixLet =
  { mbId :: Maybe Ident
  , lvl :: Level
  , rhs :: NeutralExpr
  }

type SelfTarget =
  { isSelfHead :: NeutralExpr -> Boolean
  , emitSelfHead :: NeutralExpr
  , arity :: Int
  , paramIdx :: Int
  , stateLvl :: Level
  , targetShape :: ProductShape
  , targetLeaves :: Array LeafSpec
  , workerRetTy :: ExprType
  }

type LoopRewriteRes =
  { expr :: NeutralExpr
  , sawSelfCall :: Boolean
  , sawUpdate :: Boolean
  }

isScalarLeafTy :: ExprType -> Boolean
isScalarLeafTy = case _ of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  _ -> false

unwrapTy :: ExprType -> ExprType
unwrapTy = case _ of
  ForAll _ t -> unwrapTy t
  ConstrainedType _ t -> unwrapTy t
  t -> t

normalizeLeafTy :: ExprType -> ExprType
normalizeLeafTy = normalizeLeafTyWith Set.empty

normalizeLeafTyWith :: Set String -> ExprType -> ExprType
normalizeLeafTyWith refMods ty =
  let u = unwrapTy ty
      preserveArg t = case unwrapTy t of
        Record (Row fs Nothing) | not (Array.null fs) -> Record (Row fs Nothing)
        _ -> normalizeLeafTyWith refMods t
  in if isScalarLeafTy u then u
     else case u of
       Array inner -> case unwrapTy inner of
         Record (Row fs Nothing) | not (Array.null fs) -> Array (Record (Row fs Nothing))
         Int -> Array Int
         Number -> Array Number
         String -> Array String
         Boolean -> Array Boolean
         _ -> Any
       ADT nm [ "Data", "Either", "Either" ] [ l, r ]
         | Set.member "Data.Either" refMods ->
             ADT nm [ "Data", "Either", "Either" ] [ preserveArg l, preserveArg r ]
       ADT nm [ "Data", "Maybe", "Maybe" ] [ a ]
         | Set.member "Data.Maybe" refMods ->
             ADT nm [ "Data", "Maybe", "Maybe" ] [ preserveArg a ]
       CoreFn.TypeApp (ADT nm [ "Data", "Either", "Either" ] []) [ l, r ]
         | Set.member "Data.Either" refMods ->
             ADT nm [ "Data", "Either", "Either" ] [ preserveArg l, preserveArg r ]
       CoreFn.TypeApp (ADT nm [ "Data", "Maybe", "Maybe" ] []) [ a ]
         | Set.member "Data.Maybe" refMods ->
             ADT nm [ "Data", "Maybe", "Maybe" ] [ preserveArg a ]
       _ -> Any

collectExprRefMods :: NeutralExpr -> Set String
collectExprRefMods = go
  where
  addQ (Qualified mbMod _) s = case mbMod of
    Just (ModuleName mn) -> Set.insert mn s
    Nothing -> s
  go (NeutralExpr syn) =
    let here = case syn of
          Var q -> addQ q Set.empty
          CtorSaturated q _ _ _ _ -> addQ q Set.empty
          PrimOp (Op1 (OpIsTag q) _) -> addQ q Set.empty
          Accessor _ (GetCtorField q _ _ _ _ _) -> addQ q Set.empty
          _ -> Set.empty
    in foldl (\acc ch -> Set.union acc (go ch)) here syn

isTupleQual :: Qualified Ident -> Boolean
isTupleQual (Qualified mbMod (Ident nm)) =
  nm == "Tuple" && case mbMod of
    Just (ModuleName mn) -> mn == "Data.Tuple"
    Nothing -> false

tupleQual :: Qualified Ident
tupleQual = Qualified (Just (ModuleName "Data.Tuple")) (Ident "Tuple")

shapeFromType :: Int -> ExprType -> Maybe ProductShape
shapeFromType = shapeFromTypeWith Set.empty

shapeFromTypeWith :: Set String -> Int -> ExprType -> Maybe ProductShape
shapeFromTypeWith refMods depth ty = case unwrapTy ty of
  _ | depth > 6 -> Just (PSLeaf (normalizeLeafTyWith refMods ty))
  ADT _ [ "Data", "Tuple", "Tuple" ] [ a, b ] -> do
    sa <- shapeFromTypeWith refMods (depth + 1) a
    sb <- shapeFromTypeWith refMods (depth + 1) b
    pure (PSTuple sa sb)
  Record (Row fields Nothing)
    | not (Array.null fields)
    , Array.length (Array.nub (map fst fields)) == Array.length fields -> do
        let sorted = Array.sortWith fst fields
        children <- traverse (\(Tuple k v) -> Tuple k <$> shapeFromTypeWith refMods (depth + 1) v) sorted
        pure (PSRecord children)
  other -> Just (PSLeaf (normalizeLeafTyWith refMods other))

topShapeFromTypeIn :: NeutralExpr -> ExprType -> Maybe ProductShape
topShapeFromTypeIn body ty = do
  s <- shapeFromTypeWith (collectExprRefMods body) 0 ty
  guard (isValidTopShape s)
  pure s

topShapeFromType :: ExprType -> Maybe ProductShape
topShapeFromType ty = do
  s <- shapeFromType 0 ty
  guard (isValidTopShape s)
  pure s

isValidTopShape :: ProductShape -> Boolean
isValidTopShape s = case s of
  PSLeaf _ -> false
  _ ->
    let n = Array.length (flattenShape s)
    in n >= 2 && n <= 16

isFlatRecordShape :: ProductShape -> Boolean
isFlatRecordShape = case _ of
  PSRecord fs -> all (\(Tuple _ sub) -> case sub of
    PSLeaf _ -> true
    _ -> false) fs
  _ -> false

flattenShape :: ProductShape -> Array LeafSpec
flattenShape = go []
  where
  go path = case _ of
    PSLeaf ty -> [ { path, ty } ]
    PSTuple a b -> go (Array.snoc path StepFst) a <> go (Array.snoc path StepSnd) b
    PSRecord fs -> Array.concatMap (\(Tuple k sub) -> go (Array.snoc path (StepProp k)) sub) fs

shapeToType :: ProductShape -> ExprType
shapeToType = case _ of
  PSLeaf ty -> ty
  PSTuple a b -> ADT "Tuple" [ "Data", "Tuple", "Tuple" ] [ shapeToType a, shapeToType b ]
  PSRecord fs -> Record (Row (map (\(Tuple k s) -> Tuple k (shapeToType s)) fs) Nothing)

subShapeAt :: ProductPath -> ProductShape -> Maybe ProductShape
subShapeAt steps shape = case Array.uncons steps of
  Nothing -> Just shape
  Just { head, tail } -> case head, shape of
    StepFst, PSTuple a _ -> subShapeAt tail a
    StepSnd, PSTuple _ b -> subShapeAt tail b
    StepProp k, PSRecord fs -> do
      Tuple _ sub <- Array.find (\(Tuple fk _) -> fk == k) fs
      subShapeAt tail sub
    _, _ -> Nothing

sameStructure :: ProductShape -> ProductShape -> Boolean
sameStructure s1 s2 = case s1, s2 of
  PSLeaf _, PSLeaf _ -> true
  PSTuple a1 b1, PSTuple a2 b2 -> sameStructure a1 a2 && sameStructure b1 b2
  PSRecord fs1, PSRecord fs2 ->
    Array.length fs1 == Array.length fs2
      && all (\(Tuple (Tuple k1 c1) (Tuple k2 c2)) -> k1 == k2 && sameStructure c1 c2) (Array.zip fs1 fs2)
  _, _ -> false

intersectShape :: ProductShape -> ProductShape -> Maybe ProductShape
intersectShape s1 s2 = case s1, s2 of
  PSLeaf t1, PSLeaf t2 -> Just (PSLeaf (if t1 == t2 then t1 else Any))
  PSTuple a1 b1, PSTuple a2 b2 -> PSTuple <$> intersectShape a1 a2 <*> intersectShape b1 b2
  PSRecord fs1, PSRecord fs2
    | Array.length fs1 == Array.length fs2
    , all (\(Tuple (Tuple k1 _) (Tuple k2 _)) -> k1 == k2) (Array.zip fs1 fs2) ->
        PSRecord <$> traverse (\(Tuple (Tuple k c1) (Tuple _ c2)) -> Tuple k <$> intersectShape c1 c2) (Array.zip fs1 fs2)
  _, _ -> Nothing

widenShapeLeaves :: Set ProductPath -> ProductShape -> ProductShape
widenShapeLeaves bad = go []
  where
  go p = case _ of
    PSLeaf ty -> PSLeaf (if Set.member p bad then Any else ty)
    PSTuple a b -> PSTuple (go (Array.snoc p StepFst) a) (go (Array.snoc p StepSnd) b)
    PSRecord fs -> PSRecord (map (\(Tuple k s) -> Tuple k (go (Array.snoc p (StepProp k)) s)) fs)

inferSimpleScalarTy :: NeutralExpr -> ExprType
inferSimpleScalarTy expr = case expr of
  NeutralExpr (Typed ty inner) ->
    let u = unwrapTy ty
    in if isScalarLeafTy u then u else inferSimpleScalarTy inner
  NeutralExpr (Syn.TypeApp inner _) -> inferSimpleScalarTy inner
  NeutralExpr (Lit lit) -> case lit of
    LitInt _ -> Int
    LitNumber _ -> Number
    LitBoolean _ -> Boolean
    LitChar _ -> Char
    _ -> Any
  NeutralExpr (PrimOp (Op1 op _)) -> case op of
    OpIntNegate -> Int
    OpIntBitNot -> Int
    OpArrayLength -> Int
    OpNumberNegate -> Number
    OpBooleanNot -> Boolean
    OpIsTag _ -> Boolean
  NeutralExpr (PrimOp (Op2 op _ _)) -> case op of
    OpIntNum _ -> Int
    OpIntBitAnd -> Int
    OpIntBitOr -> Int
    OpIntBitXor -> Int
    OpIntBitShiftLeft -> Int
    OpIntBitShiftRight -> Int
    OpIntBitZeroFillShiftRight -> Int
    OpNumberNum _ -> Number
    OpBooleanAnd -> Boolean
    OpBooleanOr -> Boolean
    OpBooleanOrd _ -> Boolean
    OpIntOrd _ -> Boolean
    OpNumberOrd _ -> Boolean
    OpStringOrd _ -> Boolean
    OpCharOrd _ -> Boolean
    _ -> Any
  NeutralExpr (Branch arms fb) ->
    let fbTy = inferSimpleScalarTy fb
    in if isScalarLeafTy fbTy && all (\(Pair _ b) -> inferSimpleScalarTy b == fbTy) (NEA.toArray arms)
         then fbTy else Any
  NeutralExpr (Let _ _ _ b) -> inferSimpleScalarTy b
  _ -> Any

shapeFromExpr :: Int -> Map Level ExprType -> NeutralExpr -> ProductShape
shapeFromExpr depth localTys expr =
  if depth > 6 then PSLeaf (inferLeaf expr)
  else case strip expr of
    CtorSaturated q _ _ _ [ Tuple _ a, Tuple _ b ] | isTupleQual q ->
      PSTuple (shapeFromExpr (depth + 1) localTys a) (shapeFromExpr (depth + 1) localTys b)
    App fn args
      | Var q <- strip fn
      , isTupleQual q
      , [ a, b ] <- NEA.toArray args ->
          PSTuple (shapeFromExpr (depth + 1) localTys a) (shapeFromExpr (depth + 1) localTys b)
    Lit (LitRecord props)
      | not (Array.null props)
      , Array.length (Array.nub (map (\(Prop k _) -> k) props)) == Array.length props ->
          let sorted = Array.sortWith (\(Prop k _) -> k) props
          in PSRecord (map (\(Prop k v) -> Tuple k (shapeFromExpr (depth + 1) localTys v)) sorted)
    _ -> case annotation expr >>= shapeFromType depth of
      Just s@(PSTuple _ _) -> s
      Just s@(PSRecord _) -> s
      _ -> PSLeaf (inferLeaf expr)
  where
  inferLeaf e = case strip e of
    Local _ lvl -> fromMaybe (inferSimpleScalarTy e) (Map.lookup lvl localTys)
    _ -> inferSimpleScalarTy e

projectFromBase :: NeutralExpr -> ProductShape -> ProductPath -> NeutralExpr
projectFromBase base0 shape0 path0 = go base0 shape0 path0
  where
  go cur shape steps = case Array.uncons steps of
    Nothing -> case shape of
      PSLeaf ty | isScalarLeafTy ty -> typed ty cur
      _ -> cur
    Just { head, tail } -> case head, shape of
      StepFst, PSTuple a _ ->
        let next = NeutralExpr (Accessor cur (GetCtorField tupleQual ProductType (ProperName "Tuple") (Ident "Tuple") "value0" 0))
        in go next a tail
      StepSnd, PSTuple _ b ->
        let next = NeutralExpr (Accessor cur (GetCtorField tupleQual ProductType (ProperName "Tuple") (Ident "Tuple") "value1" 1))
        in go next b tail
      StepProp k, PSRecord fs ->
        let sub = fromMaybe (PSLeaf Any) (map snd (Array.find (\(Tuple fk _) -> fk == k) fs))
            next = NeutralExpr (Accessor cur (GetProp k))
        in go next sub tail
      _, _ -> cur

reconstructShape :: ProductShape -> Map ProductPath NeutralExpr -> Maybe NeutralExpr
reconstructShape shape0 leafMap = go [] shape0
  where
  go path = case _ of
    PSLeaf ty -> do
      e <- Map.lookup path leafMap
      pure (if isScalarLeafTy ty then typed ty e else e)
    s@(PSTuple a b) -> do
      ea <- go (Array.snoc path StepFst) a
      eb <- go (Array.snoc path StepSnd) b
      pure (typed (shapeToType s) (NeutralExpr (CtorSaturated tupleQual ProductType (ProperName "Tuple") (Ident "Tuple")
        [ Tuple "value0" ea, Tuple "value1" eb ])))
    s@(PSRecord fs) -> do
      props <- traverse (\(Tuple k sub) -> Prop k <$> go (Array.snoc path (StepProp k)) sub) fs
      pure (typed (shapeToType s) (NeutralExpr (Lit (LitRecord props))))

maximumLevel :: NeutralExpr -> Int
maximumLevel (NeutralExpr syn) =
  let
    own = case syn of
      Local _ (Level n) -> n
      Let _ (Level n) _ _ -> n
      EffectBind _ (Level n) _ _ -> n
      LetRec (Level n) _ _ -> n
      Abs params _ -> foldl (\acc (Tuple _ (Level n)) -> max acc n) (-1) params
      UncurriedAbs params _ -> foldl (\acc (Tuple _ (Level n)) -> max acc n) (-1) params
      UncurriedEffectAbs params _ -> foldl (\acc (Tuple _ (Level n)) -> max acc n) (-1) params
      _ -> -1
  in foldl (\acc e -> max acc (maximumLevel e)) own syn

freshLevel :: State Int Level
freshLevel = do
  n <- get
  modify_ (_ + 1)
  pure (Level n)

hasEffectOrRec :: NeutralExpr -> Boolean
hasEffectOrRec (NeutralExpr syn) = case syn of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  EffectDefer _ -> true
  PrimEffect _ -> true
  UncurriedEffectAbs _ _ -> true
  UncurriedEffectApp _ _ -> true
  LetRec _ _ _ -> true
  _ -> any hasEffectOrRec syn

hasLetOrEffectOrRec :: NeutralExpr -> Boolean
hasLetOrEffectOrRec (NeutralExpr syn) = case syn of
  Let _ _ _ _ -> true
  LetRec _ _ _ -> true
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  EffectDefer _ -> true
  PrimEffect _ -> true
  UncurriedEffectAbs _ _ -> true
  UncurriedEffectApp _ _ -> true
  _ -> any hasLetOrEffectOrRec syn

isTrivialExpr :: NeutralExpr -> Boolean
isTrivialExpr e = case strip e of
  Local _ _ -> true
  Lit (LitInt _) -> true
  Lit (LitNumber _) -> true
  Lit (LitBoolean _) -> true
  Lit (LitChar _) -> true
  Var _ -> true
  _ -> false

-- | Match a projection chain (`GetProp` and `Tuple` `GetCtorField`) rooted at a `Local`.
projectedRootPath :: NeutralExpr -> Maybe { rootLvl :: Level, steps :: ProductPath }
projectedRootPath expr = case strip expr of
  Local _ lvl -> Just { rootLvl: lvl, steps: [] }
  Accessor base (GetProp k) -> do
    r <- projectedRootPath base
    pure (r { steps = Array.snoc r.steps (StepProp k) })
  Accessor base (GetCtorField q _ _ _ _ idx)
    | isTupleQual q && (idx == 0 || idx == 1) -> do
        r <- projectedRootPath base
        pure (r { steps = Array.snoc r.steps (if idx == 0 then StepFst else StepSnd) })
  _ -> Nothing

mentionsHead :: (NeutralExpr -> Boolean) -> NeutralExpr -> Boolean
mentionsHead isHead e@(NeutralExpr syn) =
  isHead e || any (mentionsHead isHead) syn

wrapPrefixLets :: ExprType -> Array PrefixLet -> NeutralExpr -> NeutralExpr
wrapPrefixLets bodyTy lets body =
  Array.foldr (\pl acc ->
    let node = NeutralExpr (Let pl.mbId pl.lvl pl.rhs acc)
    in if bodyTy /= Any then typed bodyTy node else node
  ) body lets

preserveConcreteOuterType :: NeutralExpr -> NeutralExpr -> NeutralExpr
preserveConcreteOuterType orig leafExpr = case orig of
  NeutralExpr (Typed ty _) ->
    let u = unwrapTy ty
    in case u of
      Any -> leafExpr
      TypeVar _ -> leafExpr
      _ | Just leafTy <- annotation leafExpr, unwrapTy leafTy == u -> leafExpr
      _ -> typed ty leafExpr
  _ -> leafExpr

traverseMaybe :: forall a b. (a -> State Int (Maybe b)) -> Array a -> State Int (Maybe (Array b))
traverseMaybe f arr = go 0 []
  where
  go i acc = case Array.index arr i of
    Nothing -> pure (Just acc)
    Just x -> do
      mb <- f x
      case mb of
        Nothing -> pure Nothing
        Just y -> go (i + 1) (Array.snoc acc y)

countStateLeaves :: NeutralExpr -> Int
countStateLeaves = case _ of
  NeutralExpr (Typed _ inner) -> countStateLeaves inner
  NeutralExpr (Syn.TypeApp inner _) -> countStateLeaves inner
  NeutralExpr (Let _ _ _ b) -> countStateLeaves b
  NeutralExpr (Branch arms fb) ->
    foldl (\acc (Pair _ b) -> acc + countStateLeaves b) (countStateLeaves fb) (NEA.toArray arms)
  _ -> 1

boundLevelsIn :: NeutralExpr -> Set Level
boundLevelsIn (NeutralExpr syn) =
  let
    own = case syn of
      Let _ l _ _ -> Set.singleton l
      EffectBind _ l _ _ -> Set.singleton l
      LetRec l _ _ -> Set.singleton l
      Abs ps _ -> Set.fromFoldable (map snd (NEA.toArray ps))
      UncurriedAbs ps _ -> Set.fromFoldable (map snd ps)
      UncurriedEffectAbs ps _ -> Set.fromFoldable (map snd ps)
      _ -> Set.empty
  in foldl (\acc e -> Set.union acc (boundLevelsIn e)) own syn
