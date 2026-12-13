-- | Analysis helpers for general catamorphism-producer fusion (hylomorphism deforestation).
module Purust.Opt.CatamorphismFusion.Analysis
  ( Algebra(..)
  , FoldAlgebra(..)
  , FoldElemShape(..)
  , FoldVar(..)
  , ParamMode(..)
  , CandidateInfo
  , Consumer
  , FusionPlan
  , Ref
  , Shape
  , VerifiedProducer
  , abstractions
  , buildWorkerFnType
  , closeReachable
  , compatible
  , compatibleShape
  , globalIdent
  , hasTargetInspect
  , instantiateAlgebra
  , isCarrierType
  , isLocal
  , isProducerFnType
  , isProducerFnTypeWithUsage
  , isShapeCarrierType
  , isShapeProducerFnType
  , isShapeProducerFnTypeWithUsage
  , isShapeTarget
  , isTrivialPureArg
  , isWrapperCtor
  , maximumLevel
  , mentionsLevel
  , mentionsRef
  , mentionsShape
  , mentionsType
  , normalizeShapeTy
  , projectExpectedField
  , projectWrapperField
  , recognizeConsumer
  , refineWithExpected
  , substShape
  , substType
  , module IrReExport
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all, any, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (ConstructorType(..), ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(LetRec, EffectBind, Let, UncurriedEffectAbs, UncurriedAbs, Abs, Local, CtorSaturated, Var, Lit, Accessor, PrimOp, App, Fail, Branch), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (abstractionsAll, annotation, application, arrow, strip, typed)
import Purust.Opt.IrHelpers (annotation, application, arrow, deleteLevel, peelArrow, strip, typed) as IrReExport

type Ref = Tuple (Maybe Ident) Level

type Shape =
  { ty :: ExprType
  , aliases :: Array ExprType
  , name :: String
  , constructorType :: ConstructorType
  , constructors :: Map (Qualified Ident) (Array ExprType)
  }

data FoldElemShape
  = ElemSelf
  | ElemInt
  | ElemPairSelf
  | ElemPairIntSelf
  | ElemPairSelfInt

data FoldVar
  = FvAcc
  | FvElem
  | FvFst
  | FvSnd

data FoldAlgebra
  = FVar FoldVar
  | FConst Int
  | FUnary BackendOperator1 FoldAlgebra
  | FBinary BackendOperator2 FoldAlgebra FoldAlgebra

data Algebra
  = Field Int
  | Constant Int
  | Unary BackendOperator1 Algebra
  | Binary BackendOperator2 Algebra Algebra
  | FoldArray
      { arrField :: Int
      , elemShape :: FoldElemShape
      , init :: Algebra
      , step :: FoldAlgebra
      }

data ParamMode
  = ParamKeep
  | ParamInput
  | ParamOutput

type Consumer =
  { name :: Ident
  , shape :: Shape
  , cases :: Map (Qualified Ident) Algebra
  }

type CandidateInfo =
  { name :: Ident
  , worker :: Ident
  , origType :: ExprType
  , argTypes :: Array ExprType
  , usedParams :: Array Boolean
  , keptParams :: Array Boolean
  , paramModes :: Array ParamMode
  , isTransform :: Boolean
  , workerType :: ExprType
  , retType :: ExprType
  , isEntry :: Boolean
  , origExpr :: NeutralExpr
  }

type VerifiedProducer =
  { info :: CandidateInfo
  , binding :: NeutralExpr
  , ctorCount :: Int
  , callees :: Set Ident
  }

type FusionPlan =
  { consumer :: Consumer
  , entries :: Map Ident VerifiedProducer
  , allProducers :: Map Ident VerifiedProducer
  }

abstractions :: NeutralExpr -> { args :: Array Ref, body :: NeutralExpr }
abstractions = abstractionsAll

maximumLevel :: NeutralExpr -> Int
maximumLevel = go
  where
  lvlInt (Level n) = n
  maxArr = foldl max 0
  go (NeutralExpr syntax) = case syntax of
    Local _ l -> lvlInt l
    Abs params body -> max (maxArr (map (lvlInt <<< snd) (NEA.toArray params))) (go body)
    UncurriedAbs params body -> max (maxArr (map (lvlInt <<< snd) params)) (go body)
    UncurriedEffectAbs params body -> max (maxArr (map (lvlInt <<< snd) params)) (go body)
    Let _ l rhs body -> max (lvlInt l) (max (go rhs) (go body))
    EffectBind _ l rhs body -> max (lvlInt l) (max (go rhs) (go body))
    LetRec l binds body ->
      max (lvlInt l) (max (maxArr (map (go <<< snd) (NEA.toArray binds))) (go body))
    other -> foldl (\acc child -> max acc (go child)) 0 other

closeReachable :: Map Ident VerifiedProducer -> Set Ident -> Array Ident -> Set Ident
closeReachable producers visited queue = case Array.uncons queue of
  Nothing -> visited
  Just { head, tail } ->
    let
      next = case Map.lookup head producers of
        Nothing -> []
        Just p -> Array.filter (\c -> not (Set.member c visited) && Map.member c producers) (Array.fromFoldable p.callees)
      visited' = foldl (\s x -> Set.insert x s) visited next
    in
      closeReachable producers visited' (tail <> next)

compatible :: ExprType -> NeutralExpr -> Boolean
compatible ty value = case annotation value of
  Nothing -> true
  Just actual -> actual == ty

compatibleShape :: Shape -> ExprType -> NeutralExpr -> Boolean
compatibleShape shape ty value = case annotation value of
  Nothing -> true
  Just Any -> true
  Just (TypeVar _) -> true
  Just actual -> normalizeShapeTy shape actual == normalizeShapeTy shape ty

globalIdent :: ModuleName -> NeutralExpr -> Maybe Ident
globalIdent owner value = case strip value of
  Var (Qualified actual name) | actual == Just owner || actual == Nothing -> Just name
  _ -> Nothing

localInt :: Ref -> NeutralExpr
localInt (Tuple name level) = typed Int (NeutralExpr (Local name level))

isLocal :: Ref -> NeutralExpr -> Boolean
isLocal ref value = case strip value of
  Local name level -> ref == Tuple name level
  _ -> false

integer :: Int -> NeutralExpr
integer value = typed Int (NeutralExpr (Lit (LitInt value)))

isShapeTarget :: Shape -> ExprType -> Boolean
isShapeTarget shape t =
  t == shape.ty
    || Array.elem t shape.aliases
    || (not (Array.null shape.aliases) && case shape.ty, t of
          ADT full1 _ args1, ADT full2 _ args2 ->
            full1 == full2 && Array.length args1 == Array.length args2
              && all (\(Tuple a1 a2) -> a1 == a2 || (Array.elem a1 shape.aliases && isShapeTarget shape a2)) (Array.zip args1 args2)
          _, _ -> false)

normalizeShapeTy :: Shape -> ExprType -> ExprType
normalizeShapeTy shape = go
  where
  go ty
    | isShapeTarget shape ty = shape.ty
    | otherwise = case ty of
        Array a -> Array (go a)
        ADT full path args -> ADT full path (map go args)
        CoreFn.TypeApp f args -> CoreFn.TypeApp (go f) (map go args)
        Func args ret -> Func (map go args) (go ret)
        Row props tail -> Row (map (\(Tuple k v) -> Tuple k (go v)) props) (map go tail)
        Record inner -> Record (go inner)
        ForAll vs inner -> ForAll vs (go inner)
        ConstrainedType cs inner ->
          ConstrainedType (map (\(Tuple c args) -> Tuple c (map go args)) cs) (go inner)
        other -> other

mentionsShape :: Shape -> ExprType -> Boolean
mentionsShape shape ty =
  mentionsType shape.ty ty || any (\a -> mentionsType a ty) shape.aliases

substShape :: Shape -> ExprType -> ExprType -> ExprType
substShape shape repl = go
  where
  go ty
    | isShapeTarget shape ty = repl
    | otherwise = case ty of
        Array a -> Array (go a)
        ADT full path args -> ADT full path (map go args)
        CoreFn.TypeApp f args -> CoreFn.TypeApp (go f) (map go args)
        Func args ret -> Func (map go args) (go ret)
        Row props tail -> Row (map (\(Tuple k v) -> Tuple k (go v)) props) (map go tail)
        Record inner -> Record (go inner)
        ForAll vs inner -> ForAll vs (go inner)
        ConstrainedType cs inner ->
          ConstrainedType (map (\(Tuple c args) -> Tuple c (map go args)) cs) (go inner)
        other -> other

classifyArrayField :: ExprType -> ExprType -> Maybe FoldElemShape
classifyArrayField targetTy field = case field of
  Array elem
    | elem == targetTy -> Just ElemSelf
    | elem == Int -> Just ElemInt
    | ADT "Data.Tuple.Tuple" _ [ a, b ] <- elem ->
        if a == targetTy && b == targetTy then Just ElemPairSelf
        else if a == Int && b == targetTy then Just ElemPairIntSelf
        else if a == targetTy && b == Int then Just ElemPairSelfInt
        else Nothing
  _ -> Nothing

treeShape :: BackendModule -> ExprType -> Maybe Shape
treeShape mod ty = do
  info <- case ty of
    ADT full _ args -> Just { full, args }
    _ -> Nothing
  decl <- Array.find (\d -> unwrap mod.name <> "." <> d.name == info.full) mod.dataDecls
  guard (not (Array.null decl.constructors) && Array.length decl.vars == Array.length info.args)
  let
    modDot = unwrap mod.name <> "."
    dataNames = Set.fromFoldable (map _.name mod.dataDecls)
    isFixAlias = case _ of
      ADT f _ [] ->
        String.indexOf (Pattern modDot) f == Just 0
          && not (Set.member (String.drop (String.length modDot) f) dataNames)
      _ -> false
    aliases = Array.filter isFixAlias info.args
  guard (Array.length aliases <= 1)
  guard (all (\a -> a == Int || isFixAlias a) info.args)
  let
    argRepl a = if isFixAlias a then ty else a
    variables = Map.fromFoldable (Array.zip decl.vars (map argRepl info.args))
    substitute = case _ of
      TypeVar name -> fromMaybe (TypeVar name) (Map.lookup name variables)
      Array a -> Array (substitute a)
      ADT full path args -> ADT full path (map substitute args)
      other -> other
    constructors = Map.fromFoldable
      (map (\ctor -> Tuple (Qualified (Just mod.name) (Ident ctor.name)) (map substitute ctor.fields)) decl.constructors)
    fields = Array.concatMap (map substitute <<< _.fields) decl.constructors
    isAllowedField f = f == Int || f == ty || case classifyArrayField ty f of
      Just _ -> true
      Nothing -> false
  guard (Map.size constructors == Array.length decl.constructors)
  guard (all isAllowedField fields && any (mentionsType ty) fields)
  pure
    { ty
    , aliases
    , name: decl.name
    , constructors
    , constructorType: if Array.length decl.constructors == 1 then ProductType else SumType
    }

recognizeConsumer :: BackendModule -> Ident -> NeutralExpr -> Maybe Consumer
recognizeConsumer mod name value = do
  signature <- arrow <$> annotation value
  ty <- case signature.args, signature.result of
    [ arg ], Int -> Just arg
    _, _ -> Nothing
  shape <- treeShape mod ty
  let lambda = abstractions value
  input <- case lambda.args of
    [ ref ] -> Just ref
    _ -> Nothing
  branches <- case strip lambda.body of
    Branch cases failure -> case strip failure of
      Fail _ -> Just (NEA.toArray cases)
      _ -> Nothing
    _ -> Nothing
  cases <- traverse
    (\(Pair condition body) -> do
      ctor <- case strip condition of
        PrimOp (Op1 (OpIsTag ctor) source) | isLocal input source -> Just ctor
        _ -> Nothing
      fields <- Map.lookup ctor shape.constructors
      algebra <- recognizeAlgebra mod.name name shape ctor fields input body
      guard (validAlgebraFields fields algebra)
      pure (Tuple ctor algebra))
    branches
  let indexed = Map.fromFoldable cases
  guard (Map.size indexed == Array.length cases && Map.keys indexed == Map.keys shape.constructors)
  pure { name, shape, cases: indexed }

validAlgebraFields :: Array ExprType -> Algebra -> Boolean
validAlgebraFields fields alg =
  let
    n = Array.length fields
    usedArrs = collectArrFields alg
    inBounds = all (\i -> i >= 0 && i < n) (fieldIndices alg)
  in inBounds && Array.length (Array.nub usedArrs) == Array.length usedArrs
  where
  fieldIndices = case _ of
    Field i -> [ i ]
    Constant _ -> []
    Unary _ c -> fieldIndices c
    Binary _ l r -> fieldIndices l <> fieldIndices r
    FoldArray fa -> [ fa.arrField ] <> fieldIndices fa.init
  collectArrFields = case _ of
    FoldArray fa -> [ fa.arrField ] <> collectArrFields fa.init
    Unary _ c -> collectArrFields c
    Binary _ l r -> collectArrFields l <> collectArrFields r
    _ -> []

fieldIndex :: Shape -> Qualified Ident -> Array ExprType -> Ref -> NeutralExpr -> Maybe Int
fieldIndex shape ctor fields input value = case strip value of
  Accessor source (GetCtorField actual kind typeName ctorName label index) -> do
    guard (isLocal input source && actual == ctor && kind == shape.constructorType)
    guard (typeName == ProperName shape.name && Qualified (case ctor of Qualified owner _ -> owner) ctorName == ctor)
    guard (label == "value" <> show index)
    ty <- Array.index fields index
    guard (compatibleShape shape ty value)
    pure index
  _ -> Nothing

isFoldlArrayVar :: NeutralExpr -> Boolean
isFoldlArrayVar e = case strip e of
  Var (Qualified (Just (ModuleName "Data.Foldable")) (Ident "foldlArray")) -> true
  _ -> false

recognizeFoldStep :: ModuleName -> Ident -> Ref -> Ref -> FoldElemShape -> NeutralExpr -> Maybe FoldAlgebra
recognizeFoldStep owner self accRef elemRef elemShape = goStep Map.empty
  where
  isTupleProj idx e = case strip e of
    Accessor src (GetCtorField (Qualified (Just (ModuleName "Data.Tuple")) (Ident "Tuple")) _ _ _ _ i) ->
      i == idx && isLocal elemRef src
    _ -> false
  goStep aliases expr = case strip expr of
    Let mb lvl rhs body ->
      if isTupleProj 0 rhs then goStep (Map.insert (Tuple mb lvl) 0 aliases) body
      else if isTupleProj 1 rhs then goStep (Map.insert (Tuple mb lvl) 1 aliases) body
      else Nothing
    Lit (LitInt n) -> Just (FConst n)
    Local _ _ | isLocal accRef expr -> Just (FVar FvAcc)
    Local _ _ -> case elemShape of
      ElemInt | isLocal elemRef expr -> Just (FVar FvElem)
      ElemPairIntSelf | matchAlias 0 aliases expr -> Just (FVar FvFst)
      ElemPairSelfInt | matchAlias 1 aliases expr -> Just (FVar FvSnd)
      _ -> Nothing
    Accessor _ _ -> case elemShape of
      ElemPairIntSelf | isTupleProj 0 expr -> Just (FVar FvFst)
      ElemPairSelfInt | isTupleProj 1 expr -> Just (FVar FvSnd)
      _ -> Nothing
    App _ _ -> do
      let call = application expr
      guard (globalIdent owner call.head == Just self)
      arg <- case call.args of
        [ a ] -> Just a
        _ -> Nothing
      case elemShape of
        ElemSelf | isLocal elemRef arg -> Just (FVar FvElem)
        ElemPairSelf
          | isTupleProj 0 arg || matchAlias 0 aliases arg -> Just (FVar FvFst)
          | isTupleProj 1 arg || matchAlias 1 aliases arg -> Just (FVar FvSnd)
        ElemPairIntSelf
          | isTupleProj 1 arg || matchAlias 1 aliases arg -> Just (FVar FvSnd)
        ElemPairSelfInt
          | isTupleProj 0 arg || matchAlias 0 aliases arg -> Just (FVar FvFst)
        _ -> Nothing
    PrimOp (Op1 op child) | op == OpIntNegate || op == OpIntBitNot ->
      FUnary op <$> goStep aliases child
    PrimOp (Op2 op left right) | totalIntOperator op ->
      FBinary op <$> goStep aliases left <*> goStep aliases right
    _ -> Nothing
  matchAlias idx aliases e = case strip e of
    Local mb lvl -> Map.lookup (Tuple mb lvl) aliases == Just idx
    _ -> false

recognizeAlgebra :: ModuleName -> Ident -> Shape -> Qualified Ident -> Array ExprType -> Ref -> NeutralExpr -> Maybe Algebra
recognizeAlgebra owner self shape ctor fields input value = do
  guard (compatible Int value)
  case strip value of
    Lit (LitInt n) -> Just (Constant n)
    Accessor _ _ -> do
      index <- fieldIndex shape ctor fields input value
      guard (Array.index fields index == Just Int)
      pure (Field index)
    App _ _ ->
      let call = application value
      in if globalIdent owner call.head == Just self then do
        child <- case call.args of
          [ arg ] -> Just arg
          _ -> Nothing
        index <- fieldIndex shape ctor fields input child
        guard (Array.index fields index == Just shape.ty)
        pure (Field index)
      else if isFoldlArrayVar call.head then case call.args of
        [ stepExpr, initExpr, arrExpr ] -> do
          arrField <- fieldIndex shape ctor fields input arrExpr
          arrTy <- Array.index fields arrField
          elemShape <- classifyArrayField shape.ty arrTy
          let stepLam = abstractions stepExpr
          Tuple accRef elemRef <- case stepLam.args of
            [ a, e ] -> Just (Tuple a e)
            _ -> Nothing
          step <- recognizeFoldStep owner self accRef elemRef elemShape stepLam.body
          init <- go initExpr
          pure (FoldArray { arrField, elemShape, init, step })
        _ -> Nothing
      else Nothing
    PrimOp (Op1 op child) | op == OpIntNegate || op == OpIntBitNot ->
      Unary op <$> go child
    PrimOp (Op2 op left right) | totalIntOperator op ->
      Binary op <$> go left <*> go right
    _ -> Nothing
  where
  go = recognizeAlgebra owner self shape ctor fields input

totalIntOperator :: BackendOperator2 -> Boolean
totalIntOperator = case _ of
  OpIntNum OpAdd -> true
  OpIntNum OpSubtract -> true
  OpIntNum OpMultiply -> true
  OpIntNum OpDivide -> true
  OpIntNum OpMod -> true
  OpIntBitAnd -> true
  OpIntBitOr -> true
  OpIntBitXor -> true
  OpIntBitShiftLeft -> true
  OpIntBitShiftRight -> true
  OpIntBitZeroFillShiftRight -> true
  _ -> false

instantiateFoldAlgebra :: Ref -> Ref -> FoldElemShape -> FoldAlgebra -> NeutralExpr
instantiateFoldAlgebra accRef elemRef _elemShape = goF
  where
  tupleMod = Just (ModuleName "Data.Tuple")
  tupleQ = Qualified tupleMod (Ident "Tuple")
  projPair idx = typed Int (NeutralExpr (Accessor (NeutralExpr (Local (fst elemRef) (snd elemRef))) (GetCtorField tupleQ ProductType (ProperName "Tuple") (Ident "Tuple") ("value" <> show idx) idx)))
  goF = case _ of
    FVar FvAcc -> localInt accRef
    FVar FvElem -> localInt elemRef
    FVar FvFst -> projPair 0
    FVar FvSnd -> projPair 1
    FConst n -> integer n
    FUnary op c -> typed Int (NeutralExpr (PrimOp (Op1 op (goF c))))
    FBinary op l r -> typed Int (NeutralExpr (PrimOp (Op2 op (goF l) (goF r))))

instantiateAlgebra :: Int -> Array Ref -> Algebra -> Maybe (Tuple Int NeutralExpr)
instantiateAlgebra lvl0 refs = go lvl0
  where
  go lvl = case _ of
    Field index -> map (\r -> Tuple lvl (localInt r)) (Array.index refs index)
    Constant n -> Just (Tuple lvl (integer n))
    Unary op child -> do
      Tuple l1 c' <- go lvl child
      pure (Tuple l1 (typed Int (NeutralExpr (PrimOp (Op1 op c')))))
    Binary op left right -> do
      Tuple l1 a <- go lvl left
      Tuple l2 b <- go l1 right
      pure (Tuple l2 (typed Int (NeutralExpr (PrimOp (Op2 op a b)))))
    FoldArray { arrField, elemShape, init, step } -> do
      arrRef <- Array.index refs arrField
      Tuple l1 initExpr <- go lvl init
      let
        accRef = Tuple Nothing (Level l1)
        elemRef = Tuple Nothing (Level (l1 + 1))
        elemTy = case elemShape of
          ElemSelf -> Int
          ElemInt -> Int
          ElemPairSelf -> ADT "Data.Tuple.Tuple" [ "Data", "Tuple", "Tuple" ] [ Int, Int ]
          ElemPairIntSelf -> ADT "Data.Tuple.Tuple" [ "Data", "Tuple", "Tuple" ] [ Int, Int ]
          ElemPairSelfInt -> ADT "Data.Tuple.Tuple" [ "Data", "Tuple", "Tuple" ] [ Int, Int ]
        stepBody = instantiateFoldAlgebra accRef elemRef elemShape step
        stepFnTy = Func [ Int, elemTy ] Int
        stepFn = typed stepFnTy (NeutralExpr (Abs (NEA.cons' accRef [ elemRef ]) stepBody))
        foldVar = NeutralExpr (Var (Qualified (Just (ModuleName "Data.Foldable")) (Ident "foldlArray")))
        arrLocal = typed (Array elemTy) (NeutralExpr (Local (fst arrRef) (snd arrRef)))
        foldCall = typed Int (NeutralExpr (App foldVar (NEA.cons' stepFn [ initExpr, arrLocal ])))
      pure (Tuple (l1 + 2) foldCall)

mentionsType :: ExprType -> ExprType -> Boolean
mentionsType target ty
  | ty == target = true
  | otherwise = case ty of
      Array a -> mentionsType target a
      ADT _ _ args -> any (mentionsType target) args
      CoreFn.TypeApp f args -> mentionsType target f || any (mentionsType target) args
      Func args ret -> any (mentionsType target) args || mentionsType target ret
      Row props tail -> any (mentionsType target <<< snd) props || maybeFalse (mentionsType target) tail
      Record inner -> mentionsType target inner
      ForAll _ inner -> mentionsType target inner
      ConstrainedType cs inner -> any (any (mentionsType target) <<< snd) cs || mentionsType target inner
      _ -> false
  where
  maybeFalse f = case _ of
    Nothing -> false
    Just x -> f x

substType :: ExprType -> ExprType -> ExprType -> ExprType
substType target repl ty
  | ty == target = repl
  | otherwise = case ty of
      Array a -> Array (substType target repl a)
      ADT full path args -> ADT full path (map (substType target repl) args)
      CoreFn.TypeApp f args -> CoreFn.TypeApp (substType target repl f) (map (substType target repl) args)
      Func args ret -> Func (map (substType target repl) args) (substType target repl ret)
      Row props tail -> Row (map (\(Tuple k v) -> Tuple k (substType target repl v)) props) (map (substType target repl) tail)
      Record inner -> Record (substType target repl inner)
      ForAll vs inner -> ForAll vs (substType target repl inner)
      ConstrainedType cs inner ->
        ConstrainedType (map (\(Tuple c args) -> Tuple c (map (substType target repl) args)) cs) (substType target repl inner)
      other -> other

-- | A carrier type is T-free, T itself, or composed from standard polymorphic
-- | wrapper ADTs (Either, Maybe, Tuple, Array) around carrier types.
isCarrierType :: ExprType -> ExprType -> Boolean
isCarrierType target ty
  | ty == target = true
  | not (mentionsType target ty) = true
  | otherwise = case ty of
      Array a -> isCarrierType target a
      ADT "Data.Either.Either" _ [ l, r ] ->
        isCarrierType target l && isCarrierType target r
      ADT "Data.Maybe.Maybe" _ [ a ] ->
        isCarrierType target a
      ADT "Data.Tuple.Tuple" _ [ a, b ] ->
        isCarrierType target a && isCarrierType target b
      CoreFn.TypeApp f args ->
        (not (mentionsType target f) || isCarrierType target f || isProducerFnType target f)
          && all (isCarrierType target) args
      _ -> false

isShapeCarrierType :: Shape -> ExprType -> Boolean
isShapeCarrierType shape = isCarrierType shape.ty <<< normalizeShapeTy shape

isProducerFnTypeWithUsage :: ExprType -> Array Boolean -> ExprType -> Boolean
isProducerFnTypeWithUsage target usedMask ty =
  let
    sig = arrow ty
    paired = Array.zip sig.args usedMask
    usedArgTypes = Array.mapMaybe (\(Tuple t u) -> if u then Just t else Nothing) paired
  in not (Array.null sig.args)
    && Array.length sig.args == Array.length usedMask
    && (mentionsType target sig.result || any (mentionsType target) usedArgTypes)
    && all (isCarrierType target) usedArgTypes
    && isCarrierType target sig.result

isShapeProducerFnTypeWithUsage :: Shape -> Array Boolean -> ExprType -> Boolean
isShapeProducerFnTypeWithUsage shape usedMask = isProducerFnTypeWithUsage shape.ty usedMask <<< normalizeShapeTy shape

isProducerFnType :: ExprType -> ExprType -> Boolean
isProducerFnType target ty =
  let sig = arrow ty
  in not (Array.null sig.args)
    && mentionsType target ty
    && all (isCarrierType target) sig.args
    && isCarrierType target sig.result

isShapeProducerFnType :: Shape -> ExprType -> Boolean
isShapeProducerFnType shape = isProducerFnType shape.ty <<< normalizeShapeTy shape

buildWorkerFnType :: Shape -> ExprType -> Array ParamMode -> Array Boolean -> ExprType -> ExprType
buildWorkerFnType shape repl paramModes keptMask origTy =
  let
    sig = arrow origTy
    keptArgs = Array.mapMaybe
      (\(Tuple i ty) ->
        if fromMaybe true (Array.index keptMask i) then
          Just $ case Array.index paramModes i of
            Just ParamOutput -> substShape shape repl ty
            _ -> ty
        else
          Nothing)
      (Array.mapWithIndex Tuple sig.args)
    ret' = substShape shape repl sig.result
  in
    if Array.null keptArgs then ret'
    else Func keptArgs ret'

hasTargetInspect :: Shape -> NeutralExpr -> Boolean
hasTargetInspect shape = go
  where
  go (NeutralExpr syn) = case syn of
    PrimOp (Op1 (OpIsTag ctor) _) | Map.member ctor shape.constructors -> true
    Accessor _ (GetCtorField ctor _ _ _ _ _) | Map.member ctor shape.constructors -> true
    other -> any go other

isTrivialPureArg :: NeutralExpr -> Boolean
isTrivialPureArg expr = case strip expr of
  Lit (LitInt _) -> true
  Lit (LitBoolean _) -> true
  Lit (LitString _) -> true
  Lit (LitChar _) -> true
  Lit (LitNumber _) -> true
  Local _ _ -> true
  Var _ -> true
  Syn.PrimUndefined -> true
  Abs _ _ -> true
  UncurriedAbs _ _ -> true
  Accessor inner (GetCtorField _ _ _ _ _ _) -> isTrivialPureArg inner
  Accessor inner (GetProp _) -> isTrivialPureArg inner
  CtorSaturated _ _ _ _ fields -> all (isTrivialPureArg <<< snd) fields
  _ -> false

refineWithExpected :: ExprType -> Maybe ExprType -> ExprType -> ExprType
refineWithExpected _ mbExpected ty = case mbExpected of
  Nothing -> ty
  Just expected -> go expected ty
  where
  isUnk = case _ of
    Any -> true
    TypeVar _ -> true
    CoreFn.TypeApp _ _ -> true
    _ -> false
  go exp t
    | isUnk t && not (isUnk exp) = exp
    | otherwise = case exp, t of
        ADT f1 p1 a1, ADT f2 _ a2 | f1 == f2 && Array.length a1 == Array.length a2 ->
          ADT f1 p1 (Array.zipWith go a1 a2)
        Func a1 r1, Func a2 r2 | Array.length a1 == Array.length a2 ->
          Func (Array.zipWith go a1 a2) (go r1 r2)
        _, _ -> t

projectExpectedField :: Qualified Ident -> Int -> Maybe ExprType -> Maybe ExprType
projectExpectedField ctor idx mbExp = mbExp >>= projectWrapperField ctor idx

mentionsRef :: Ref -> NeutralExpr -> Boolean
mentionsRef targetRef@(Tuple _ targetLvl) = go
  where
  go (NeutralExpr syntax) = case syntax of
    Local mb lvl -> Tuple mb lvl == targetRef
    Abs params body ->
      not (any (\p -> snd p == targetLvl) (NEA.toArray params)) && go body
    UncurriedAbs params body ->
      not (any (\p -> snd p == targetLvl) params) && go body
    UncurriedEffectAbs params body ->
      not (any (\p -> snd p == targetLvl) params) && go body
    Let _ lvl rhs body -> go rhs || (lvl /= targetLvl && go body)
    EffectBind _ lvl rhs body -> go rhs || (lvl /= targetLvl && go body)
    LetRec lvl binds body -> lvl /= targetLvl && (any (go <<< snd) (NEA.toArray binds) || go body)
    other -> any go other

isWrapperCtor :: Qualified Ident -> Boolean
isWrapperCtor (Qualified (Just (ModuleName m)) (Ident n)) = case m, n of
  "Data.Either", "Left" -> true
  "Data.Either", "Right" -> true
  "Data.Maybe", "Nothing" -> true
  "Data.Maybe", "Just" -> true
  "Data.Tuple", "Tuple" -> true
  _, _ -> false
isWrapperCtor _ = false

projectWrapperField :: Qualified Ident -> Int -> ExprType -> Maybe ExprType
projectWrapperField (Qualified (Just (ModuleName m)) (Ident n)) idx ty = case m, n, idx, ty of
  "Data.Either", "Left", 0, ADT "Data.Either.Either" _ [ l, _ ] -> Just l
  "Data.Either", "Right", 0, ADT "Data.Either.Either" _ [ _, r ] -> Just r
  "Data.Maybe", "Just", 0, ADT "Data.Maybe.Maybe" _ [ a ] -> Just a
  "Data.Tuple", "Tuple", 0, ADT "Data.Tuple.Tuple" _ [ a, _ ] -> Just a
  "Data.Tuple", "Tuple", 1, ADT "Data.Tuple.Tuple" _ [ _, b ] -> Just b
  _, _, _, _ -> Nothing
projectWrapperField _ _ _ = Nothing

mentionsLevel :: Level -> NeutralExpr -> Boolean
mentionsLevel targetLvl = go
  where
  go (NeutralExpr syntax) = case syntax of
    Local _ lvl -> lvl == targetLvl
    Abs params body -> not (any (\p -> snd p == targetLvl) (NEA.toArray params)) && go body
    UncurriedAbs params body -> not (any (\p -> snd p == targetLvl) params) && go body
    UncurriedEffectAbs params body -> not (any (\p -> snd p == targetLvl) params) && go body
    Let _ lvl rhs body -> go rhs || (lvl /= targetLvl && go body)
    EffectBind _ lvl rhs body -> go rhs || (lvl /= targetLvl && go body)
    LetRec lvl binds body -> lvl /= targetLvl && (any (go <<< snd) (NEA.toArray binds) || go body)
    other -> any go other
