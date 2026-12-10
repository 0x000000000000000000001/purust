-- | Scalarizes loop-carried closed records into individual unboxed scalar parameters.
module Purust.Opt.RecordScalarization (optimizeRecordLoops) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldMap, foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName, Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (abstractions, annotation, arrow, strip, typed)
import Purust.Opt.RecordScalarCalls (Dependency(..), Summary)
import Purust.Opt.RecordScalarCalls as Calls

type Groups = Array (BackendBindingGroup Ident NeutralExpr)
type Ref = Tuple (Maybe Ident) Level
type Path = Array String
type Scalar = { expr :: NeutralExpr, ty :: ExprType, read :: Set.Set Path }
type RecordState = { values :: Map.Map Path NeutralExpr, written :: Set.Set Path, read :: Set.Set Path }
type Tail = { expr :: NeutralExpr, written :: Set.Set Path, read :: Set.Set Path, recursive :: Boolean, base :: Boolean }
type Environment =
  { moduleName :: ModuleName
  , original :: Ident
  , worker :: Ident
  , workerType :: ExprType
  , argTypes :: Array ExprType
  , recordIndex :: Int
  , recordRef :: Ref
  , recordType :: ExprType
  , scalarLocals :: Map.Map Level ExprType
  , fields :: Array { path :: Path, ref :: Ref }
  , changed :: Ref
  , written :: Set.Set Path
  , summaries :: Array Summary
  }

type ProjWorkerInfo =
  { path :: Path
  , worker :: Ident
  , workerType :: ExprType
  , binding :: BackendBindingGroup Ident NeutralExpr
  }

type ProjSummary =
  { original :: Ident
  , argTypes :: Array ExprType
  , recordIndex :: Int
  , recordType :: ExprType
  , usedFields :: Array { path :: Path, ref :: Ref }
  , written :: Set.Set Path
  , projWorkers :: Map.Map Path ProjWorkerInfo
  }

-- A backend worker/wrapper transformation over the final PBO expression.
-- Only closed trees of Int fields and pure scalar operations are accepted.
-- The original record is an immutable reconstruction anchor; its fields stay
-- in native worker arguments across tail calls. Unknown consumers, captures,
-- open rows, recursive local scopes and record aliases keep their old code.
-- No source usage count or heap uniqueness assumption participates here.
optimizeRecordLoops
  :: (String -> String)
  -> Set.Set String
  -> ModuleName
  -> Groups
  -> { bindings :: Groups, workers :: Set.Set Ident }
optimizeRecordLoops sanitize reserved moduleName groups =
  let
    summaries = Calls.summarizeCalls sanitize reserved groups
    helperNames = Set.fromFoldable (Array.concatMap (map _.worker <<< _.fields) summaries)
    names = Set.fromFoldable (Array.concatMap (map fst <<< _.bindings) groups)
      <> Set.map Ident reserved <> helperNames
    result = foldl transform { names, bindings: [], workers: Set.empty, projSummaries: [], projBindings: [] } groups
    transform acc group = case group.bindings of
      [ Tuple original expr ] | group.recursive ->
        let worker = freshName sanitize acc.names original 0
        in case recognize sanitize (Set.insert worker acc.names) summaries moduleName original worker expr of
          Just generated ->
            let nextNames = foldl (\s pw -> Set.insert pw.worker s) (Set.insert worker acc.names) generated.projWorkers
            in
              { names: nextNames
              , bindings: acc.bindings <>
                  [ { recursive: true, bindings: [ Tuple worker generated.worker ] }
                  , { recursive: false, bindings: [ Tuple original generated.wrapper ] }
                  ]
              , workers: Set.insert worker acc.workers
              , projSummaries: Array.snoc acc.projSummaries generated.projSummary
              , projBindings: acc.projBindings <> map _.binding generated.projWorkers
              }
          Nothing -> acc { bindings = Array.snoc acc.bindings group }
      _ -> acc { bindings = Array.snoc acc.bindings group }
    rewrittenBindings =
      if Array.null result.projSummaries then result.bindings
      else map (\group ->
        group { bindings = map (\(Tuple nm e) -> Tuple nm (rewriteProjectedCalls moduleName result.projSummaries (maximumLevel e + 1) e)) group.bindings }
      ) result.bindings
    projNames = Set.fromFoldable (Array.concatMap (map fst <<< _.bindings) result.projBindings)
    usedProjNames = foldMap (foldMap (references moduleName projNames <<< snd) <<< _.bindings) rewrittenBindings
    usedProjBindings = Array.filter (\group -> Array.any (\(Tuple name _) -> Set.member name usedProjNames) group.bindings) result.projBindings
    allFinalBindings = usedProjBindings <> rewrittenBindings
    usedHelpers = foldMap (foldMap (references moduleName helperNames <<< snd) <<< _.bindings) allFinalBindings
    helpers = Array.filter (\group -> Array.any (\(Tuple name _) -> Set.member name usedHelpers) group.bindings)
      (Calls.workerBindings summaries)
  in { bindings: helpers <> allFinalBindings, workers: result.workers <> usedProjNames <> usedHelpers }

references :: ModuleName -> Set.Set Ident -> NeutralExpr -> Set.Set Ident
references moduleName candidates (NeutralExpr syn) = case syn of
  Var (Qualified owner name) | (owner == Nothing || owner == Just moduleName) && Set.member name candidates -> Set.singleton name
  _ -> foldMap (references moduleName candidates) syn

freshName :: (String -> String) -> Set.Set Ident -> Ident -> Int -> Ident
freshName sanitize names (Ident original) index =
  let
    candidate = original <> "__purust_record_loop_" <> show index
    emitted = Set.map (\(Ident name) -> sanitize name) names
  in if Set.member (Ident candidate) names || Set.member (sanitize candidate) emitted
    then freshName sanitize names (Ident original) (index + 1)
    else Ident candidate

local :: ExprType -> Ref -> NeutralExpr
local ty (Tuple ident level) = typed ty (NeutralExpr (Local ident level))

boolean :: Boolean -> NeutralExpr
boolean value = typed Boolean (NeutralExpr (Lit (LitBoolean value)))

spine :: NeutralExpr -> { head :: NeutralExpr, args :: Array NeutralExpr }
spine = go []
  where
  go args expr = case strip expr of
    App head more -> go (NEA.toArray more <> args) head
    _ -> { head: expr, args }

call :: ModuleName -> Ident -> ExprType -> ExprType -> Array NeutralExpr -> Maybe NeutralExpr
call moduleName name functionType resultType args = do
  nonempty <- NEA.fromArray args
  pure (typed resultType (NeutralExpr (App
    (typed functionType (NeutralExpr (Var (Qualified (Just moduleName) name)))) nonempty)))

-- Bound expansion as well as emitted worker arity. Unsupported shapes simply
-- use the ordinary code generator, including records with opaque leaf types.
leafPaths :: Int -> Path -> ExprType -> Maybe (Array Path)
leafPaths depth path ty
  | depth > 8 = Nothing
  | otherwise = case ty of
      Int -> Just [ path ]
      Record (Row fields Nothing) -> do
        guard (not (Array.null fields))
        guard (Array.length (Array.nub (map fst fields)) == Array.length fields)
        children <- traverse (\(Tuple label child) -> leafPaths (depth + 1) (Array.snoc path label) child) fields
        let leaves = Array.concat children
        guard (Array.length leaves <= 32)
        pure leaves
      _ -> Nothing

maximumLevel :: NeutralExpr -> Int
maximumLevel (NeutralExpr syn) =
  let
    own = case syn of
      Local _ (Level n) -> n
      Let _ (Level n) _ _ -> n
      Abs params _ -> foldl (\acc (Tuple _ (Level n)) -> max acc n) (-1) params
      _ -> -1
  in foldl (\acc expr -> max acc (maximumLevel expr)) own syn

freshProjName :: (String -> String) -> Set.Set Ident -> Ident -> Int -> Ident
freshProjName sanitize names (Ident original) index =
  let
    candidate = original <> "__purust_record_proj_" <> show index
    emitted = Set.map (\(Ident name) -> sanitize name) names
  in if Set.member (Ident candidate) names || Set.member (sanitize candidate) emitted
    then freshProjName sanitize names (Ident original) (index + 1)
    else Ident candidate

recognize
  :: (String -> String)
  -> Set.Set Ident
  -> Array Summary
  -> ModuleName
  -> Ident
  -> Ident
  -> NeutralExpr
  -> Maybe { worker :: NeutralExpr, wrapper :: NeutralExpr, projWorkers :: Array ProjWorkerInfo, projSummary :: ProjSummary }
recognize sanitize existingNames summaries moduleName original worker expr = do
  originalType <- annotation expr
  let signature = arrow originalType
      lambda = abstractions expr
  guard (not (Array.null lambda.args) && Array.length lambda.args == Array.length signature.args)
  guard (Array.length (Array.nub (map snd lambda.args)) == Array.length lambda.args)
  recordIndex <- case Array.mapMaybe (\(Tuple i ty) -> if ty == signature.result then Just i else Nothing)
      (Array.mapWithIndex Tuple signature.args) of
    [ index ] -> Just index
    _ -> Nothing
  case signature.result of
    Record (Row _ Nothing) -> pure unit
    _ -> Nothing
  paths <- leafPaths 0 [] signature.result
  guard (Array.all (\(Tuple i ty) -> i == recordIndex || ty == Int || ty == Boolean)
    (Array.mapWithIndex Tuple signature.args))
  recordRef <- Array.index lambda.args recordIndex
  parameters <- NEA.fromArray lambda.args
  let
    next = maximumLevel expr + 1
    fields = Array.mapWithIndex (\i path -> { path, ref: Tuple Nothing (Level (next + i)) }) paths
    changed = Tuple Nothing (Level (next + Array.length fields))
    workerType = Func (signature.args <> map (const Int) fields <> [ Boolean ]) signature.result
    scalarLocals = Map.fromFoldable (Array.mapMaybe (\(Tuple i (Tuple _ level)) -> do
      guard (i /= recordIndex)
      ty <- Array.index signature.args i
      pure (Tuple level ty)) (Array.mapWithIndex Tuple lambda.args))
    env = { moduleName, original, worker, workerType, argTypes: signature.args, recordIndex
          , recordRef, recordType: signature.result, scalarLocals, fields, changed, written: Set.empty, summaries }
  proof <- tailTerm env lambda.body
  guard (proof.recursive && proof.base && not (Set.isEmpty proof.written))
  let
    usedPaths = Set.union proof.read proof.written
    usedFields = Array.filter (\f -> Set.member f.path usedPaths) fields
    usedWorkerType = Func (signature.args <> map (const Int) usedFields <> [ Boolean ]) signature.result
    prunedEnv = env { fields = usedFields, workerType = usedWorkerType, written = proof.written }
  body <- tailTerm prunedEnv lambda.body
  workerParams <- NEA.fromArray (lambda.args <> map _.ref usedFields <> [ changed ])
  initial <- traverse (\field -> projection recordRef signature.result field.path) usedFields
  wrapperBody <- call moduleName worker usedWorkerType signature.result
    (Array.zipWith local signature.args lambda.args <> map (local Int <<< _.ref) usedFields <> [ boolean false ])
  -- Read fields before moving the anchor. Passing projections as later call
  -- arguments would keep the wrapper's record alive and force a clone for the
  -- worker's earlier anchor argument, defeating unique-input reconstruction.
  let initialized = Array.foldr (\(Tuple field value) continuation ->
        case field.ref of
          Tuple name level -> typed signature.result (NeutralExpr (Let name level value continuation)))
        wrapperBody (Array.zip usedFields initial)
      nonRecArgTypes = Array.mapMaybe (\(Tuple i ty) -> if i == recordIndex then Nothing else Just ty) (Array.mapWithIndex Tuple signature.args)
      nonRecArgs = Array.mapMaybe (\(Tuple i ref) -> if i == recordIndex then Nothing else Just ref) (Array.mapWithIndex Tuple lambda.args)
      projWorkerType = Func (nonRecArgTypes <> map (const Int) usedFields) Int
      projWorkers =
        case NEA.fromArray (nonRecArgs <> map _.ref usedFields) of
          Nothing -> []
          Just projParams ->
            let buildOne acc targetField =
                  let pwName = freshProjName sanitize acc.names original (Array.length acc.items)
                  in case projTailTerm targetField.ref pwName projWorkerType prunedEnv lambda.body of
                    Nothing -> acc
                    Just pBody ->
                      let pwExpr = typed projWorkerType (NeutralExpr (Abs projParams pBody))
                          info =
                            { path: targetField.path
                            , worker: pwName
                            , workerType: projWorkerType
                            , binding: { recursive: true, bindings: [ Tuple pwName pwExpr ] }
                            }
                      in { names: Set.insert pwName acc.names, items: Array.snoc acc.items info }
                writtenFields = Array.filter (\f -> Set.member f.path proof.written) usedFields
            in (foldl buildOne { names: existingNames, items: [] } writtenFields).items
      projSummary =
        { original
        , argTypes: signature.args
        , recordIndex
        , recordType: signature.result
        , usedFields
        , written: proof.written
        , projWorkers: Map.fromFoldable (map (\pw -> Tuple pw.path pw) projWorkers)
        }
  pure
    { worker: typed usedWorkerType (NeutralExpr (Abs workerParams body.expr))
    , wrapper: typed originalType (NeutralExpr (Abs parameters initialized))
    , projWorkers
    , projSummary
    }

projection :: Ref -> ExprType -> Path -> Maybe NeutralExpr
projection ref ty path = go (local ty ref) ty path
  where
  go base _ [] = Just base
  go base parent labels = do
    { head: label, tail } <- Array.uncons labels
    child <- case parent of
      Record (Row fields Nothing) -> snd <$> Array.find (\(Tuple field _) -> field == label) fields
      _ -> Nothing
    go (typed child (NeutralExpr (Accessor base (GetProp label)))) child tail

projectedPath :: Ref -> ExprType -> NeutralExpr -> Maybe Path
projectedPath ref ty expr = case expr of
  NeutralExpr (Typed annotated inner) -> do
    path <- projectedPath ref ty inner
    projected <- projection ref ty path
    guard (annotation projected == Just annotated)
    pure path
  NeutralExpr (Syn.TypeApp inner _) -> projectedPath ref ty inner
  NeutralExpr (Local _ level) | level == snd ref -> Just []
  NeutralExpr (Accessor base (GetProp label)) -> do
    parent <- projectedPath ref ty base
    let path = Array.snoc parent label
    _ <- projection ref ty path
    pure path
  _ -> Nothing

scalarTerm :: Environment -> NeutralExpr -> Maybe Scalar
scalarTerm env expr = case expr of
  NeutralExpr (Typed ty inner) -> do
    result <- scalarTerm env inner
    guard (result.ty == ty)
    pure result
  NeutralExpr (Syn.TypeApp inner _) -> scalarTerm env inner
  NeutralExpr (Lit value@(LitInt _)) -> Just { expr: typed Int (NeutralExpr (Lit value)), ty: Int, read: Set.empty }
  NeutralExpr (Lit value@(LitBoolean _)) -> Just { expr: typed Boolean (NeutralExpr (Lit value)), ty: Boolean, read: Set.empty }
  NeutralExpr (Local ident level) -> do
    ty <- Map.lookup level env.scalarLocals
    pure { expr: local ty (Tuple ident level), ty, read: Set.empty }
  NeutralExpr (Accessor _ _) -> do
    path <- projectedPath env.recordRef env.recordType expr
    field <- Array.find (\field -> field.path == path) env.fields
    pure { expr: local Int field.ref, ty: Int, read: Set.singleton field.path }
  NeutralExpr (PrimOp (Op1 op value)) -> do
    input <- scalarTerm env value
    ty <- case op of
      OpIntNegate | input.ty == Int -> Just Int
      OpIntBitNot | input.ty == Int -> Just Int
      OpBooleanNot | input.ty == Boolean -> Just Boolean
      _ -> Nothing
    pure { expr: typed ty (NeutralExpr (PrimOp (Op1 op input.expr))), ty, read: input.read }
  NeutralExpr (PrimOp (Op2 op left right)) -> do
    lhs <- scalarTerm env left
    rhs <- scalarTerm env right
    guard (lhs.ty == rhs.ty)
    ty <- case op of
      OpIntNum _ | lhs.ty == Int -> Just Int
      OpIntOrd _ | lhs.ty == Int -> Just Boolean
      OpIntBitAnd | lhs.ty == Int -> Just Int
      OpIntBitOr | lhs.ty == Int -> Just Int
      OpIntBitXor | lhs.ty == Int -> Just Int
      OpIntBitShiftLeft | lhs.ty == Int -> Just Int
      OpIntBitShiftRight | lhs.ty == Int -> Just Int
      OpIntBitZeroFillShiftRight | lhs.ty == Int -> Just Int
      OpBooleanAnd | lhs.ty == Boolean -> Just Boolean
      OpBooleanOr | lhs.ty == Boolean -> Just Boolean
      OpBooleanOrd _ | lhs.ty == Boolean -> Just Boolean
      _ -> Nothing
    pure { expr: typed ty (NeutralExpr (PrimOp (Op2 op lhs.expr rhs.expr))), ty, read: Set.union lhs.read rhs.read }
  NeutralExpr (Branch branches fallback) -> do
    other <- scalarTerm env fallback
    arms <- traverse (\(Pair condition body) -> do
      test <- scalarTerm env condition
      guard (test.ty == Boolean)
      result <- scalarTerm env body
      guard (result.ty == other.ty)
      pure { pair: Pair test.expr result.expr, read: Set.union test.read result.read }) branches
    pure { expr: typed other.ty (NeutralExpr (Branch (map _.pair arms) other.expr)), ty: other.ty, read: Set.union other.read (foldMap _.read arms) }
  _ -> Nothing

currentValues :: Environment -> Path -> Map.Map Path NeutralExpr
currentValues env prefix = Map.fromFoldable (Array.mapMaybe (\field -> do
  guard (Array.take (Array.length prefix) field.path == prefix)
  pure (Tuple field.path (local Int field.ref))) env.fields)

-- Every replacement is interpreted against the old iteration's scalar
-- environment. In particular r { a = r.b, b = r.a } is a simultaneous swap.
recordState :: Environment -> Path -> ExprType -> NeutralExpr -> Maybe RecordState
recordState env path ty expr = case expr of
  NeutralExpr (Typed annotated inner) -> do
    guard (annotated == ty)
    recordState env path ty inner
  NeutralExpr (Syn.TypeApp inner _) -> recordState env path ty inner
  NeutralExpr (App _ _) -> do
    applied <- Calls.callSummary env.moduleName env.summaries expr
    guard (applied.summary.recordType == ty)
    recordArg <- Array.index applied.args applied.summary.recordIndex
    -- Keeping the record argument as the current state avoids duplicating any
    -- record-producing computation among the independent field workers.
    guard (projectedPath env.recordRef env.recordType recordArg == Just path)
    args <- traverse (\(Tuple index arg) ->
      if index == applied.summary.recordIndex then pure Nothing
      else do
        scalar <- scalarTerm env arg
        guard (scalar.ty == Int)
        -- Field workers may each use the same parameter. Until we introduce
        -- ordered argument lets, admit only already evaluated scalar values.
        -- A typed record projection becomes such a worker-local scalar too.
        case strip scalar.expr of
          Local _ _ -> pure (Just scalar)
          Lit (LitInt _) -> pure (Just scalar)
          _ -> Nothing) (Array.mapWithIndex Tuple applied.args)
    let values = currentValues env path
        resolve (Parameter index) = Array.index args index >>= identity <#> _.expr
        resolve (RecordField relative) = Map.lookup (path <> relative) values
        argReads = foldMap (\mb -> case mb of
          Just s -> s.read
          Nothing -> Set.empty) args
        depReads = foldMap (\field -> foldMap (\dep -> case dep of
          RecordField relative -> Set.singleton (path <> relative)
          Parameter _ -> Set.empty) field.dependencies) applied.summary.fields
    replacements <- traverse (\field -> do
      value <- Calls.applyFieldWorker field resolve
      pure (Tuple (path <> field.path) value)) applied.summary.fields
    pure
      { values: Map.union (Map.fromFoldable replacements) values
      , written: Set.fromFoldable (map fst replacements)
      , read: Set.union argReads depReads
      }
  NeutralExpr (Update base props) -> do
    guard (projectedPath env.recordRef env.recordType base == Just path)
    fields <- case ty of
      Record (Row fields Nothing) -> Just fields
      _ -> Nothing
    guard (Array.length (Array.nub (map (\(Prop key _) -> key) props)) == Array.length props)
    replacements <- traverse (\(Prop key value) -> do
      Tuple _ childType <- Array.find (\(Tuple label _) -> label == key) fields
      let childPath = Array.snoc path key
      case childType of
        Int -> do
          scalar <- scalarTerm env value
          guard (scalar.ty == Int)
          pure { values: Map.singleton childPath scalar.expr, written: Set.singleton childPath, read: scalar.read }
        _ -> recordState env childPath childType value) props
    pure
      { values: foldl (\values replacement -> Map.union replacement.values values) (currentValues env path) replacements
      , written: foldMap _.written replacements
      , read: foldMap _.read replacements
      }
  _ -> do
    guard (projectedPath env.recordRef env.recordType expr == Just path)
    pure { values: currentValues env path, written: Set.empty, read: Set.empty }

reconstruct :: Environment -> Path -> ExprType -> Maybe NeutralExpr
reconstruct env path ty = do
  base <- projection env.recordRef env.recordType path
  case ty of
    Int -> do
      field <- Array.find (\field -> field.path == path) env.fields
      pure (local Int field.ref)
    Record (Row fields Nothing) -> do
      props <- traverse (\(Tuple label child) -> do
        let childPath = Array.snoc path label
        value <- reconstruct env childPath child
        pure (Prop label value)) (Array.filter (\(Tuple label _) ->
          let childPath = Array.snoc path label
          in Array.any (\written -> Array.take (Array.length childPath) written == childPath)
            (Set.toUnfoldable env.written :: Array Path)) fields)
      pure if Array.null props then base else typed ty (NeutralExpr (Update base props))
    _ -> Nothing

tailTerm :: Environment -> NeutralExpr -> Maybe Tail
tailTerm env expr = case expr of
  NeutralExpr (Typed ty inner) -> do
    guard (ty == env.recordType)
    tailTerm env inner
  NeutralExpr (Syn.TypeApp inner _) -> tailTerm env inner
  NeutralExpr (Local _ level) | level == snd env.recordRef -> do
    rebuilt <- reconstruct env [] env.recordType
    arms <- NEA.fromArray [ Pair (local Boolean env.changed) rebuilt ]
    pure { expr: typed env.recordType (NeutralExpr (Branch arms (local env.recordType env.recordRef)))
         , written: Set.empty, read: Set.empty, recursive: false, base: true }
  NeutralExpr (Let ident level value body) -> do
    scalar <- scalarTerm env value
    -- Levels are lexical identities; accepting a shadow of a worker parameter
    -- would conflate its field provenance with the original record.
    guard (level /= snd env.recordRef && not (Map.member level env.scalarLocals))
    result <- tailTerm (env { scalarLocals = Map.insert level scalar.ty env.scalarLocals }) body
    pure (result { expr = typed env.recordType (NeutralExpr (Let ident level scalar.expr result.expr))
                 , read = Set.union scalar.read result.read })
  NeutralExpr (Branch branches fallback) -> do
    other <- tailTerm env fallback
    arms <- traverse (\(Pair condition body) -> do
      test <- scalarTerm env condition
      guard (test.ty == Boolean)
      result <- tailTerm env body
      pure { condition: test.expr, condRead: test.read, result }) branches
    pure
      { expr: typed env.recordType (NeutralExpr (Branch (map (\arm -> Pair arm.condition arm.result.expr) arms) other.expr))
      , written: other.written <> foldMap (_.written <<< _.result) arms
      , read: other.read <> foldMap (\arm -> Set.union arm.condRead arm.result.read) arms
      , recursive: other.recursive || Array.any (_.recursive <<< _.result) (NEA.toArray arms)
      , base: other.base || Array.any (_.base <<< _.result) (NEA.toArray arms)
      }
  NeutralExpr (App _ _) -> do
    let applied = spine expr
    case strip applied.head of
      Var (Qualified owner name)
        | name == env.original && (owner == Nothing || owner == Just env.moduleName) -> pure unit
      _ -> Nothing
    guard (Array.length applied.args == Array.length env.argTypes)
    recordArg <- Array.index applied.args env.recordIndex
    state <- recordState env [] env.recordType recordArg
    args <- traverse (\(Tuple i arg) -> if i == env.recordIndex
      then pure { expr: local env.recordType env.recordRef, read: Set.empty }
      else do
        scalar <- scalarTerm env arg
        guard (Array.index env.argTypes i == Just scalar.ty)
        pure { expr: scalar.expr, read: scalar.read }) (Array.mapWithIndex Tuple applied.args)
    values <- traverse (\field -> Map.lookup field.path state.values) env.fields
    let changed = if Set.isEmpty state.written then local Boolean env.changed else boolean true
    result <- call env.moduleName env.worker env.workerType env.recordType (map _.expr args <> values <> [ changed ])
    pure { expr: result, written: state.written, read: Set.union state.read (foldMap _.read args), recursive: true, base: false }
  _ -> Nothing

-- | Emit a record-free scalar loop computing a single projected Int field of a
-- | scalarized record-updating recursion, preserving exact loop termination.
projTailTerm :: Ref -> Ident -> ExprType -> Environment -> NeutralExpr -> Maybe NeutralExpr
projTailTerm targetRef projWorker projWorkerType env expr = case expr of
  NeutralExpr (Typed ty inner) -> do
    guard (ty == env.recordType)
    projTailTerm targetRef projWorker projWorkerType env inner
  NeutralExpr (Syn.TypeApp inner _) -> projTailTerm targetRef projWorker projWorkerType env inner
  NeutralExpr (Local _ level) | level == snd env.recordRef ->
    Just (local Int targetRef)
  NeutralExpr (Let ident level value body) -> do
    scalar <- scalarTerm env value
    guard (level /= snd env.recordRef && not (Map.member level env.scalarLocals))
    res <- projTailTerm targetRef projWorker projWorkerType (env { scalarLocals = Map.insert level scalar.ty env.scalarLocals }) body
    pure (typed Int (NeutralExpr (Let ident level scalar.expr res)))
  NeutralExpr (Branch branches fallback) -> do
    other <- projTailTerm targetRef projWorker projWorkerType env fallback
    arms <- traverse (\(Pair condition body) -> do
      test <- scalarTerm env condition
      guard (test.ty == Boolean)
      res <- projTailTerm targetRef projWorker projWorkerType env body
      pure (Pair test.expr res)) branches
    pure (typed Int (NeutralExpr (Branch arms other)))
  NeutralExpr (App _ _) -> do
    let applied = spine expr
    case strip applied.head of
      Var (Qualified owner name)
        | name == env.original && (owner == Nothing || owner == Just env.moduleName) -> pure unit
      _ -> Nothing
    guard (Array.length applied.args == Array.length env.argTypes)
    recordArg <- Array.index applied.args env.recordIndex
    state <- recordState env [] env.recordType recordArg
    nonRecArgs <- traverse (\(Tuple _ arg) -> do
      scalar <- scalarTerm env arg
      pure scalar.expr) (Array.filter (\(Tuple i _) -> i /= env.recordIndex) (Array.mapWithIndex Tuple applied.args))
    values <- traverse (\field -> Map.lookup field.path state.values) env.fields
    call env.moduleName projWorker projWorkerType Int (nonRecArgs <> values)
  _ -> Nothing

-- | Deforest record-loop calls when the consumer only projects scalar fields:
-- | (A) direct leaf projection `(f args... r).p`, or
-- | (B) `let r2 = f args... r in body` where `r2` never escapes and only projects
-- |     at most one written leaf path (plus any number of untouched fields).
rewriteProjectedCalls :: ModuleName -> Array ProjSummary -> Int -> NeutralExpr -> NeutralExpr
rewriteProjectedCalls moduleName summaries nextLvlStart = go nextLvlStart
  where
  matchOrigCall expr =
    let applied = spine expr
    in case strip applied.head of
      Var (Qualified owner name) ->
        Array.find (\s -> s.original == name && (owner == Nothing || owner == Just moduleName) && Array.length applied.args == Array.length s.argTypes) summaries
          <#> \summary -> { summary, args: applied.args }
      _ -> Nothing

  peelProj expr = case strip expr of
    Accessor base (GetProp label) ->
      let inner = peelProj base
      in { root: inner.root, path: Array.snoc inner.path label }
    _ -> { root: expr, path: [] }

  bindsLevel target (NeutralExpr syn) = case syn of
    Let _ l _ b -> l == target || bindsLevel target b
    Abs ps b -> Array.any (\p -> snd p == target) (NEA.toArray ps) || bindsLevel target b
    _ -> Array.any (bindsLevel target) (childrenOf syn)

  childrenOf :: BackendSyntax NeutralExpr -> Array NeutralExpr
  childrenOf syn = foldl Array.snoc [] syn

  -- Collect all leaf projection paths of `targetLvl`; return Nothing if it escapes.
  collectProjUses :: Level -> ExprType -> NeutralExpr -> Maybe (Set.Set Path)
  collectProjUses targetLvl recTy = goUse
    where
    goUse e = case strip e of
      Local _ l | l == targetLvl -> Nothing
      Accessor _ (GetProp _) ->
        let peeled = peelProj e
        in case strip peeled.root of
          Local _ l | l == targetLvl -> do
            p <- projection (Tuple Nothing targetLvl) recTy peeled.path
            guard (annotation p == Just Int)
            pure (Set.singleton peeled.path)
          _ -> goChildren e
      Abs ps body ->
        if Array.any (\p -> snd p == targetLvl) (NEA.toArray ps) then Just Set.empty
        else if mentionsLevel targetLvl body then Nothing else Just Set.empty
      UncurriedAbs ps body ->
        if Array.any (\p -> snd p == targetLvl) ps then Just Set.empty
        else if mentionsLevel targetLvl body then Nothing else Just Set.empty
      UncurriedEffectAbs ps body ->
        if Array.any (\p -> snd p == targetLvl) ps then Just Set.empty
        else if mentionsLevel targetLvl body then Nothing else Just Set.empty
      LetRec _ bs body ->
        if mentionsLevel targetLvl body || Array.any (\b -> mentionsLevel targetLvl (snd b)) (NEA.toArray bs) then Nothing
        else Just Set.empty
      Let _ l v b -> do
        uV <- goUse v
        if l == targetLvl then pure uV
        else do
          uB <- goUse b
          pure (Set.union uV uB)
      _ -> goChildren e
    goChildren (NeutralExpr syn) =
      map (foldl Set.union Set.empty) (traverse goUse (childrenOf syn))

  mentionsLevel target (NeutralExpr syn) = case syn of
    Local _ l -> l == target
    Let _ l v b -> mentionsLevel target v || (l /= target && mentionsLevel target b)
    Abs ps b -> not (Array.any (\p -> snd p == target) (NEA.toArray ps)) && mentionsLevel target b
    _ -> Array.any (mentionsLevel target) (childrenOf syn)

  replaceProjUses :: Level -> Ref -> ExprType -> Path -> Ref -> NeutralExpr -> NeutralExpr
  replaceProjUses targetLvl anchorRef recTy wp wpRef = goRep
    where
    goRep e@(NeutralExpr syn) = case syn of
      Typed ty inner -> NeutralExpr (Typed ty (goRep inner))
      Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (goRep inner) t)
      Accessor _ (GetProp _) ->
        let peeled = peelProj e
        in case strip peeled.root of
          Local _ l | l == targetLvl ->
            if peeled.path == wp then local Int wpRef
            else fromMaybe e (projection anchorRef recTy peeled.path)
          _ -> NeutralExpr (map goRep syn)
      Let mbId l v b ->
        if l == targetLvl then NeutralExpr (Let mbId l (goRep v) b)
        else NeutralExpr (Let mbId l (goRep v) (goRep b))
      _ -> NeutralExpr (map goRep syn)

  buildProjCall :: ProjSummary -> ProjWorkerInfo -> Array NeutralExpr -> Int -> Maybe { expr :: NeutralExpr, anchorRef :: Ref, wrapAnchor :: NeutralExpr -> NeutralExpr, nextLvl :: Int }
  buildProjCall s pw args curLvl = do
    recArg <- Array.index args s.recordIndex
    let nonRecArgs = Array.mapMaybe (\(Tuple i a) -> if i == s.recordIndex then Nothing else Just a) (Array.mapWithIndex Tuple args)
    case strip recArg of
      Local rId rLvl -> do
        let anchorRef = Tuple rId rLvl
        inits <- traverse (\f -> projection anchorRef s.recordType f.path) s.usedFields
        called <- call moduleName pw.worker pw.workerType Int (nonRecArgs <> inits)
        pure { expr: called, anchorRef, wrapAnchor: identity, nextLvl: curLvl }
      _ -> do
        let anchorRef = Tuple Nothing (Level curLvl)
        inits <- traverse (\f -> projection anchorRef s.recordType f.path) s.usedFields
        called <- call moduleName pw.worker pw.workerType Int (nonRecArgs <> inits)
        let wrapAnchor inner =
              let ty = fromMaybe Int (annotation inner)
              in typed ty (NeutralExpr (Let Nothing (Level curLvl) recArg inner))
        pure { expr: called, anchorRef, wrapAnchor, nextLvl: curLvl + 1 }

  go nextLvl e@(NeutralExpr syn) = case syn of
    Accessor _ (GetProp _) ->
      let peeled = peelProj e
      in case matchOrigCall peeled.root of
        Just m -> case Map.lookup peeled.path m.summary.projWorkers of
          Just pw ->
            let rewrittenArgs = map (go nextLvl) m.args
            in case buildProjCall m.summary pw rewrittenArgs nextLvl of
              Just built -> built.wrapAnchor built.expr
              Nothing -> NeutralExpr (map (go nextLvl) syn)
          Nothing -> NeutralExpr (map (go nextLvl) syn)
        Nothing -> NeutralExpr (map (go nextLvl) syn)
    Let mbId l v b ->
      let v' = go nextLvl v
          b' = go nextLvl b
      in case matchOrigCall v' of
        Just m -> case collectProjUses l m.summary.recordType b' of
          Just paths ->
            let writtenUsed = Array.filter (\p -> Set.member p m.summary.written) (Array.fromFoldable paths)
            in case writtenUsed of
              [ wp ] -> case Map.lookup wp m.summary.projWorkers of
                Just pw ->
                  let recIsRebound = case Array.index m.args m.summary.recordIndex of
                        Just rA -> case strip rA of
                          Local _ rLvl -> bindsLevel rLvl b'
                          _ -> false
                        Nothing -> true
                  in if recIsRebound then NeutralExpr (Let mbId l v' b')
                     else case buildProjCall m.summary pw m.args nextLvl of
                       Just built ->
                         let wpRef = Tuple Nothing (Level built.nextLvl)
                             rewrittenBody = replaceProjUses l built.anchorRef m.summary.recordType wp wpRef b'
                             letNode = NeutralExpr (Let Nothing (Level built.nextLvl) built.expr rewrittenBody)
                             wrappedLet = case annotation b' of
                               Just ty -> typed ty letNode
                               Nothing -> letNode
                         in built.wrapAnchor wrappedLet
                       Nothing -> NeutralExpr (Let mbId l v' b')
                Nothing -> NeutralExpr (Let mbId l v' b')
              _ -> NeutralExpr (Let mbId l v' b')
          Nothing -> NeutralExpr (Let mbId l v' b')
        Nothing -> NeutralExpr (Let mbId l v' b')
    _ -> NeutralExpr (map (go nextLvl) syn)
