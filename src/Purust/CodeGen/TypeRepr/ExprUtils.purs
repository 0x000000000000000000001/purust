-- | Core neutral-IR expression inspection, free-variable, wrapper-stripping, and lambda-peeling utilities.
module Purust.CodeGen.TypeRepr.ExprUtils
  ( exprMentionsVar
  , extractAbsParams
  , extractCheapAbsParams
  , isCheapHoistableLetVal
  , stageNeutralFuncType
  , leadingAbsArity
  , extractDirectAbsParams
  , exprChildren
  , boundNames
  , exprBindsName
  , stripCodegenWrappers
  , directCallName
  , isEffectNode
  , extractIsSymbolLabel
  , extractShowRecordFields
  , localVarName
  , extractFoldStep2
  , freeVariables
  , onlyReadsOtherRecordFields
  , extractFusedUnconsBranch
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (any)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.TypeRepr.Names (localIdentOfPure, sanitizeIdentPure)
import Purust.CodeGen.TypeRepr.Render (getTyPrefix)

exprMentionsVar :: String -> NeutralExpr -> Boolean
exprMentionsVar target expr = go expr
  where
  go (NeutralExpr syn) = case syn of
    Local mbId lvl -> localIdentOfPure mbId lvl == target
    Var _ -> false
    CtorDef _ _ _ _ -> false
    PrimUndefined -> false
    Fail _ -> false
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Accessor base _ -> go base
    EffectPure value -> go value
    EffectDefer inner -> go inner
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 _ a b) -> go a || go b
    PrimEffect operation -> any go operation
    App fn args -> go fn || goArr (NonEmptyArray.toArray args)
    UncurriedApp fn args -> go fn || goArr args
    UncurriedEffectApp fn args -> go fn || goArr args
    Let mbId lvl v b -> go v || (localIdentOfPure mbId lvl /= target && go b)
    EffectBind mbId lvl v b -> go v || (localIdentOfPure mbId lvl /= target && go b)
    Abs ps b -> not (anyBinder (NonEmptyArray.toArray ps)) && go b
    UncurriedAbs ps b -> not (anyBinder ps) && go b
    UncurriedEffectAbs ps b -> not (anyBinder ps) && go b
    LetRec _ bs b ->
      let bsArr = NonEmptyArray.toArray bs
      in not (anyRecBinder bsArr) && (goTupleVals bsArr || go b)
    Branch branches def -> goPairs (NonEmptyArray.toArray branches) || go def
    Update base props -> go base || goProps props
    CtorSaturated _ _ _ _ fields -> goTupleVals fields
    Lit (LitArray values) -> goArr values
    Lit (LitRecord props) -> goProps props
    Lit _ -> false

  anyBinder arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Tuple m l) -> if localIdentOfPure m l == target then true else loop (i + 1)
          Nothing -> false

  anyRecBinder arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Tuple (Ident n) _) -> if sanitizeIdentPure n == target then true else loop (i + 1)
          Nothing -> false

  goArr arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just x -> if go x then true else loop (i + 1)
          Nothing -> false

  goProps arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Prop _ v) -> if go v then true else loop (i + 1)
          Nothing -> false

  goTupleVals :: forall k. Array (Tuple k NeutralExpr) -> Boolean
  goTupleVals arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Tuple _ v) -> if go v then true else loop (i + 1)
          Nothing -> false

  goPairs arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Pair c b) -> if go c || go b then true else loop (i + 1)
          Nothing -> false

extractAbsParams :: Int -> NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractAbsParams total expr = go false total expr
  where
  go _ 0 e = Just (Tuple [] e)
  go seen n (NeutralExpr (Typed _ e)) = go seen n e
  go seen n (NeutralExpr (Syn.TypeApp e _)) = go seen n e
  go _ n (NeutralExpr (Abs params body)) =
    let pNames = map (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl) (NonEmptyArray.toArray params)
        len = Array.length pNames
    in if n >= len then
         case go true (n - len) body of
           Just (Tuple rest inner) -> Just (Tuple (pNames <> rest) inner)
           Nothing -> Nothing
       else Nothing
  go true n (NeutralExpr (Let ident ty val body)) =
    case go true n body of
      Just (Tuple rest inner) -> Just (Tuple rest (NeutralExpr (Let ident ty val inner)))
      Nothing -> Nothing
  go _ _ _ = Nothing

-- Pure, zero-state, zero-allocation expressions that can be safely re-evaluated
-- inside an inner lambda without changing semantics or repeating user work
-- (e.g. superclass dictionary thunks `dict.Super0 unit`, accessors, scalars, vars).
isCheapHoistableLetVal :: NeutralExpr -> Boolean
isCheapHoistableLetVal (NeutralExpr syn) = case syn of
  Typed _ inner -> isCheapHoistableLetVal inner
  Syn.TypeApp inner _ -> isCheapHoistableLetVal inner
  Local _ _ -> true
  Var _ -> true
  CtorDef _ _ _ _ -> true
  Abs _ _ -> true
  UncurriedAbs _ _ -> true
  Lit (LitInt _) -> true
  Lit (LitNumber _) -> true
  Lit (LitString _) -> true
  Lit (LitChar _) -> true
  Lit (LitBoolean _) -> true
  Accessor base _ -> isCheapHoistableLetVal base
  App fn args -> case stripCodegenWrappers fn, NonEmptyArray.toArray args of
    NeutralExpr (Accessor base _), [ arg ] ->
      isCheapHoistableLetVal base && case stripCodegenWrappers arg of
        NeutralExpr (Var (Qualified (Just (ModuleName "Data.Unit")) (Ident "unit"))) -> true
        NeutralExpr (Lit (LitRecord [])) -> true
        NeutralExpr PrimUndefined -> true
        _ -> false
    _, _ -> false
  _ -> false

-- Like `extractAbsParams`, but refuses to float a non-cheap `Let` binding inside
-- an inner lambda (preserving staged closures such as `let m = newInterner n in \s -> ...`).
extractCheapAbsParams :: Int -> NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractCheapAbsParams total expr = go false total expr
  where
  go _ 0 e = Just (Tuple [] e)
  go seen n (NeutralExpr (Typed _ e)) = go seen n e
  go seen n (NeutralExpr (Syn.TypeApp e _)) = go seen n e
  go _ n (NeutralExpr (Abs params body)) =
    let pNames = map (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl) (NonEmptyArray.toArray params)
        len = Array.length pNames
    in if n >= len then
         case go true (n - len) body of
           Just (Tuple rest inner) -> Just (Tuple (pNames <> rest) inner)
           Nothing -> Nothing
       else Nothing
  go true n (NeutralExpr (Let ident ty val body)) | isCheapHoistableLetVal val =
    case go true n body of
      Just (Tuple rest inner) -> Just (Tuple rest (NeutralExpr (Let ident ty val inner)))
      Nothing -> Nothing
  go _ _ _ = Nothing

-- Split a flat `Func [a, b] c` type at a staged `Abs [a] (Let m nonCheap (Abs [b] ...))`
-- boundary so local/inlined closures evaluate `nonCheap` once on the first argument.
stageNeutralFuncType :: NeutralExpr -> ExprType -> ExprType
stageNeutralFuncType rootExpr ty =
  case stagedPrefix 0 Set.empty rootExpr of
    Just k | k >= 1 -> splitAtK k ty
    _ -> ty
  where
  isFnExpr fnBinds e = case stripCodegenWrappers e of
    NeutralExpr (Abs _ _) -> true
    NeutralExpr (Local mbId lvl) -> Set.member (localIdentOfPure mbId lvl) fnBinds
    NeutralExpr (Let mbId lvl val body) ->
      let nm = localIdentOfPure mbId lvl
          fnBinds' = if isFnExpr fnBinds val then Set.insert nm fnBinds else Set.delete nm fnBinds
      in isFnExpr fnBinds' body
    NeutralExpr (LetRec lvl binds body) ->
      let bs = NonEmptyArray.toArray binds
          pass s = Array.foldl (\a (Tuple ident rhs) ->
            let nm = localIdentOfPure (Just ident) lvl
            in if isFnExpr a rhs then Set.insert nm a else a) s bs
      in isFnExpr (pass (pass fnBinds)) body
    NeutralExpr (Branch pairs def) ->
      let ps = NonEmptyArray.toArray pairs
          isFail arm = case stripCodegenWrappers arm of
            NeutralExpr (Fail _) -> true
            _ -> false
          armIsFn arm = isFnExpr fnBinds arm || isFail arm
      in Array.any (\(Pair _ arm) -> isFnExpr fnBinds arm) ps
         && Array.all (\(Pair _ arm) -> armIsFn arm) ps
         && armIsFn def
    _ -> false

  isSimpleBranchCond e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op1 _ a)) -> isSimpleBranchCond a
    NeutralExpr (PrimOp (Op2 _ a b)) -> isSimpleBranchCond a && isSimpleBranchCond b
    other -> isCheapHoistableLetVal other

  hasBranchStagingWork fnBinds = go
    where
    go expr = case stripCodegenWrappers expr of
      NeutralExpr (Let mbId lvl val body) ->
        let nm = localIdentOfPure mbId lvl
            fnBinds' = if isFnExpr fnBinds val then Set.insert nm fnBinds else Set.delete nm fnBinds
        in if isCheapHoistableLetVal val then go body
           else isFnExpr fnBinds' body
      NeutralExpr (Branch pairs def) ->
        let ps = NonEmptyArray.toArray pairs
        in (Array.any (\(Pair c _) -> not (isSimpleBranchCond c)) ps && isFnExpr fnBinds expr)
           || Array.any (\(Pair _ arm) -> go arm) ps
           || go def
      _ -> false

  stagedPrefix k fnBinds e = case stripCodegenWrappers e of
    NeutralExpr (Abs params body) ->
      let fnBinds' = Array.foldl (\s (Tuple mbId lvl) -> Set.delete (localIdentOfPure mbId lvl) s) fnBinds (NonEmptyArray.toArray params)
      in stagedPrefix (k + NonEmptyArray.length params) fnBinds' body
    NeutralExpr (Let mbId lvl val body) | k >= 1 ->
      let nm = localIdentOfPure mbId lvl
          fnBinds' = if isFnExpr fnBinds val then Set.insert nm fnBinds else Set.delete nm fnBinds
      in if isCheapHoistableLetVal val then stagedPrefix k fnBinds' body
         else if isFnExpr fnBinds' body then Just k
         else Nothing
    NeutralExpr (Branch _ _)
      | k >= 1
      , hasBranchStagingWork fnBinds e
      , isFnExpr fnBinds e -> Just k
    _ -> Nothing

  splitAtK k = case _ of
    ForAll vars inner -> ForAll vars (splitAtK k inner)
    ConstrainedType cs inner ->
      let c = Array.length cs
      in if k > c then ConstrainedType cs (splitAtK (k - c) inner)
         else if k == c then
           let csArgs = map (\(Tuple fqn args) -> ADT (fromMaybe "" (Array.last fqn)) fqn args) cs
               innerOk = case inner of
                 Func innerArgs _ -> Array.length innerArgs <= maxNativeFunctionArity
                 _ -> true
           in if innerOk then Func csArgs inner else ConstrainedType cs inner
         else ConstrainedType cs inner
    Func args ret | k >= 1 && k < Array.length args && Array.length args - k <= maxNativeFunctionArity ->
      Func (Array.take k args) (Func (Array.drop k args) ret)
    other -> other

-- Count consecutive lambda binders. Stop before a let or branch that
-- computes a function-valued result.
leadingAbsArity :: NeutralExpr -> Int
leadingAbsArity (NeutralExpr (Typed _ inner)) = leadingAbsArity inner
leadingAbsArity (NeutralExpr (Abs params body)) = NonEmptyArray.length params + leadingAbsArity body
leadingAbsArity _ = 0

exprChildren :: NeutralExpr -> Array NeutralExpr
exprChildren (NeutralExpr expr) = case expr of
  Syn.TypeApp a _ -> [ a ]
  App fn args -> Array.cons fn (NonEmptyArray.toArray args)
  Abs _ body -> [ body ]
  UncurriedApp fn args -> Array.cons fn args
  UncurriedAbs _ body -> [ body ]
  UncurriedEffectApp fn args -> Array.cons fn args
  UncurriedEffectAbs _ body -> [ body ]
  Accessor base _ -> [ base ]
  Update base props -> Array.cons base (map (\(Prop _ v) -> v) props)
  CtorSaturated _ _ _ _ fields -> map (\(Tuple _ v) -> v) fields
  LetRec _ binds body -> Array.cons body (map (\(Tuple _ v) -> v) (NonEmptyArray.toArray binds))
  Let _ _ value body -> [ value, body ]
  EffectBind _ _ value body -> [ value, body ]
  EffectPure value -> [ value ]
  EffectDefer inner -> [ inner ]
  Branch branches def -> Array.snoc (Array.concatMap (\(Pair cond body) -> [ cond, body ]) (NonEmptyArray.toArray branches)) def
  PrimOp op -> case op of
    Op1 _ a -> [ a ]
    Op2 _ a b -> [ a, b ]
  PrimEffect operation -> Array.fromFoldable operation
  Typed _ inner -> [ inner ]
  Lit (LitArray values) -> values
  Lit (LitRecord props) -> map (\(Prop _ v) -> v) props
  _ -> []

-- Identifiers bound anywhere inside an expression. A view is rejected when the
-- loop body could shadow the captured array.
boundNames :: NeutralExpr -> Set.Set String
boundNames expr0 = go Set.empty expr0
  where
  identName (Ident n) = sanitizeIdentPure n
  addMbId mbId acc = case mbId of
    Just ident -> Set.insert (identName ident) acc
    Nothing -> acc
  addBinders arr acc = Array.foldl (\s (Tuple mbId _) -> addMbId mbId s) acc arr
  addRecBinders arr acc = Array.foldl (\s (Tuple ident _) -> Set.insert (identName ident) s) acc arr
  goArr arr acc = Array.foldl go acc arr
  goProps arr acc = Array.foldl (\s (Prop _ v) -> go s v) acc arr
  goTupleVals :: forall a. Array (Tuple a NeutralExpr) -> Set.Set String -> Set.Set String
  goTupleVals arr acc = Array.foldl (\s (Tuple _ v) -> go s v) acc arr
  goPairs arr acc = Array.foldl (\s (Pair c b) -> go (go s c) b) acc arr
  go acc (NeutralExpr syn) = case syn of
    Syn.TypeApp a _ -> go acc a
    Typed _ inner -> go acc inner
    App fn args -> goArr (NonEmptyArray.toArray args) (go acc fn)
    Abs params body -> go (addBinders (NonEmptyArray.toArray params) acc) body
    UncurriedApp fn args -> goArr args (go acc fn)
    UncurriedAbs params body -> go (addBinders params acc) body
    UncurriedEffectApp fn args -> goArr args (go acc fn)
    UncurriedEffectAbs params body -> go (addBinders params acc) body
    Accessor base _ -> go acc base
    Update base props -> goProps props (go acc base)
    CtorSaturated _ _ _ _ fields -> goTupleVals fields acc
    LetRec _ binds body ->
      let arr = NonEmptyArray.toArray binds
      in go (goTupleVals arr (addRecBinders arr acc)) body
    Let mbId _ value body -> go (go (addMbId mbId acc) value) body
    EffectBind mbId _ value body -> go (go (addMbId mbId acc) value) body
    EffectPure value -> go acc value
    EffectDefer inner -> go acc inner
    Branch branches def -> go (goPairs (NonEmptyArray.toArray branches) acc) def
    PrimOp (Op1 _ a) -> go acc a
    PrimOp (Op2 _ a b) -> go (go acc a) b
    PrimEffect operation -> Array.foldl go acc (Array.fromFoldable operation)
    Lit (LitArray values) -> goArr values acc
    Lit (LitRecord props) -> goProps props acc
    _ -> acc

-- Zero-allocation early-exit check equivalent to `Set.member target (boundNames expr)`.
exprBindsName :: String -> NeutralExpr -> Boolean
exprBindsName target expr0 = go expr0
  where
  identMatches (Ident n) = sanitizeIdentPure n == target
  mbMatches mbId = case mbId of
    Just ident -> identMatches ident
    Nothing -> false
  anyBinder arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Tuple mbId _) -> if mbMatches mbId then true else loop (i + 1)
          Nothing -> false
  anyRecBinder arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Tuple ident _) -> if identMatches ident then true else loop (i + 1)
          Nothing -> false
  goArr arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just e -> if go e then true else loop (i + 1)
          Nothing -> false
  goProps arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Prop _ v) -> if go v then true else loop (i + 1)
          Nothing -> false
  goTupleVals :: forall a. Array (Tuple a NeutralExpr) -> Boolean
  goTupleVals arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Tuple _ v) -> if go v then true else loop (i + 1)
          Nothing -> false
  goPairs arr = loop 0
    where
    len = Array.length arr
    loop i
      | i >= len = false
      | otherwise = case Array.index arr i of
          Just (Pair c b) -> if go c || go b then true else loop (i + 1)
          Nothing -> false
  go (NeutralExpr syn) = case syn of
    Syn.TypeApp a _ -> go a
    Typed _ inner -> go inner
    App fn args -> go fn || goArr (NonEmptyArray.toArray args)
    Abs params body -> anyBinder (NonEmptyArray.toArray params) || go body
    UncurriedApp fn args -> go fn || goArr args
    UncurriedAbs params body -> anyBinder params || go body
    UncurriedEffectApp fn args -> go fn || goArr args
    UncurriedEffectAbs params body -> anyBinder params || go body
    Accessor base _ -> go base
    Update base props -> go base || goProps props
    CtorSaturated _ _ _ _ fields -> goTupleVals fields
    LetRec _ binds body ->
      let arr = NonEmptyArray.toArray binds
      in anyRecBinder arr || go body || goTupleVals arr
    Let mbId _ value body -> mbMatches mbId || go value || go body
    EffectBind mbId _ value body -> mbMatches mbId || go value || go body
    EffectPure value -> go value
    EffectDefer inner -> go inner
    Branch branches def -> goPairs (NonEmptyArray.toArray branches) || go def
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 _ a b) -> go a || go b
    PrimEffect operation -> any go operation
    Lit (LitArray values) -> goArr values
    Lit (LitRecord props) -> goProps props
    _ -> false

-- Strip the erasure wrappers used to inspect a callee or producer expression.
stripCodegenWrappers :: NeutralExpr -> NeutralExpr
stripCodegenWrappers (NeutralExpr (Typed _ inner)) = stripCodegenWrappers inner
stripCodegenWrappers (NeutralExpr (Syn.TypeApp inner _)) = stripCodegenWrappers inner
stripCodegenWrappers e = e

-- Rust spelling of a direct global call target.
directCallName :: String -> NeutralExpr -> Maybe String
directCallName currentMod e = case stripCodegenWrappers e of
  NeutralExpr (Var q@(Qualified _ (Ident name))) -> Just (getTyPrefix currentMod q <> sanitizeIdentPure name)
  _ -> Nothing

isEffectNode :: NeutralExpr -> Boolean
isEffectNode (NeutralExpr e) = case e of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  PrimEffect _ -> true
  UncurriedEffectApp _ _ -> true
  Let _ _ _ body -> isEffectNode body
  LetRec _ _ body -> isEffectNode body
  Typed _ inner -> isEffectNode inner
  EffectDefer inner -> isEffectNode inner
  _ -> false

extractIsSymbolLabel :: NeutralExpr -> Maybe String
extractIsSymbolLabel expr = case stripCodegenWrappers expr of
  NeutralExpr (Lit (LitRecord [ Prop "reflectSymbol" fn ])) ->
    case extractDirectAbsParams 1 fn of
      Just (Tuple _ body) -> case stripCodegenWrappers body of
        NeutralExpr (Lit (LitString s)) -> Just s
        _ -> Nothing
      Nothing -> Nothing
  _ -> Nothing

extractShowRecordFields :: String -> NeutralExpr -> Maybe (Array { label :: String, showDict :: NeutralExpr })
extractShowRecordFields currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (Var _)
    | directCallName currentMod expr == Just "Data_Show_showRecordFieldsNil" -> Just []
  NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
    Just "Data_Show_showRecordFieldsConsNil", [ isSym, showDict ]
      | not (isPrimUndefinedExpr showDict) -> do
          label <- extractIsSymbolLabel isSym
          pure [ { label, showDict } ]
    Just "Data_Show_showRecordFieldsCons", [ isSym, tailDict, showDict ]
      | not (isPrimUndefinedExpr showDict) -> do
          label <- extractIsSymbolLabel isSym
          rest <- extractShowRecordFields currentMod tailDict
          pure (Array.cons { label, showDict } rest)
    _, _ -> Nothing
  _ -> Nothing
  where
  isPrimUndefinedExpr e = case stripCodegenWrappers e of
    NeutralExpr PrimUndefined -> true
    _ -> false

extractDirectAbsParams :: Int -> NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractDirectAbsParams 0 expr = Just (Tuple [] expr)
extractDirectAbsParams n (NeutralExpr (Typed _ expr)) = extractDirectAbsParams n expr
extractDirectAbsParams n (NeutralExpr (Syn.TypeApp expr _)) = extractDirectAbsParams n expr
extractDirectAbsParams n (NeutralExpr (Abs params body)) =
  let pNames = map (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl) (NonEmptyArray.toArray params)
      len = Array.length pNames
  in if n >= len then
       map (\(Tuple rest inner) -> Tuple (pNames <> rest) inner) (extractDirectAbsParams (n - len) body)
     else Nothing
extractDirectAbsParams n (NeutralExpr (UncurriedAbs params body)) =
  let pNames = map (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl) params
      len = Array.length pNames
  in if n >= len then
       map (\(Tuple rest inner) -> Tuple (pNames <> rest) inner) (extractDirectAbsParams (n - len) body)
     else Nothing
extractDirectAbsParams _ _ = Nothing

localVarName :: NeutralExpr -> Maybe String
localVarName expr = case stripCodegenWrappers expr of
  NeutralExpr (Local (Just (Ident nm)) _) -> Just (sanitizeIdentPure nm)
  NeutralExpr (Local Nothing lvl) -> Just ("lvl_" <> show (unwrap lvl))
  _ -> Nothing

extractFoldStep2 :: NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractFoldStep2 fExpr = case extractAbsParams 2 fExpr of
  Just res -> Just res
  Nothing -> case extractAbsParams 1 fExpr of
    Just (Tuple [ p0 ] body) -> case stripCodegenWrappers body of
      NeutralExpr (App g args) ->
        let eta = NeutralExpr (Local (Just (Ident "__fl_eta_1")) (Level (-1)))
        in Just (Tuple [ p0, "__fl_eta_1" ] (NeutralExpr (App g (NonEmptyArray.snoc args eta))))
      _ -> Nothing
    _ -> case stripCodegenWrappers fExpr of
      NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
        let eta0 = NeutralExpr (Local (Just (Ident "__fl_eta_0")) (Level (-1)))
            eta1 = NeutralExpr (Local (Just (Ident "__fl_eta_1")) (Level (-1)))
            primBody = case mbMod, nm of
              Just (ModuleName "Data.Semiring"), "intAdd" -> Just (NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) eta0 eta1)))
              Just (ModuleName "Data.Semiring"), "intMul" -> Just (NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) eta0 eta1)))
              Just (ModuleName "Data.Ring"), "intSub" -> Just (NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) eta0 eta1)))
              Just (ModuleName "Data.Semiring"), "numAdd" -> Just (NeutralExpr (PrimOp (Op2 (OpNumberNum OpAdd) eta0 eta1)))
              Just (ModuleName "Data.Semiring"), "numMul" -> Just (NeutralExpr (PrimOp (Op2 (OpNumberNum OpMultiply) eta0 eta1)))
              Just (ModuleName "Data.Ring"), "numSub" -> Just (NeutralExpr (PrimOp (Op2 (OpNumberNum OpSubtract) eta0 eta1)))
              Just (ModuleName "Data.Semigroup"), "concatString" -> Just (NeutralExpr (PrimOp (Op2 OpStringAppend eta0 eta1)))
              Just (ModuleName "Data.HeytingAlgebra"), "boolConj" -> Just (NeutralExpr (PrimOp (Op2 OpBooleanAnd eta0 eta1)))
              Just (ModuleName "Data.HeytingAlgebra"), "boolDisj" -> Just (NeutralExpr (PrimOp (Op2 OpBooleanOr eta0 eta1)))
              Just (ModuleName "Data.Int.Bits"), "and" -> Just (NeutralExpr (PrimOp (Op2 OpIntBitAnd eta0 eta1)))
              Just (ModuleName "Data.Int.Bits"), "or" -> Just (NeutralExpr (PrimOp (Op2 OpIntBitOr eta0 eta1)))
              Just (ModuleName "Data.Int.Bits"), "xor" -> Just (NeutralExpr (PrimOp (Op2 OpIntBitXor eta0 eta1)))
              Just (ModuleName "Data.Int.Bits"), "shl" -> Just (NeutralExpr (PrimOp (Op2 OpIntBitShiftLeft eta0 eta1)))
              Just (ModuleName "Data.Int.Bits"), "shr" -> Just (NeutralExpr (PrimOp (Op2 OpIntBitShiftRight eta0 eta1)))
              Just (ModuleName "Data.Int.Bits"), "zshr" -> Just (NeutralExpr (PrimOp (Op2 OpIntBitZeroFillShiftRight eta0 eta1)))
              _, _ -> Nothing
        in Just (Tuple [ "__fl_eta_0", "__fl_eta_1" ] (fromMaybe (NeutralExpr (App fExpr (NonEmptyArray.cons' eta0 [ eta1 ]))) primBody))
      _ -> Nothing

freeVariables :: NeutralExpr -> Set String
freeVariables = go Set.empty Set.empty
  where
  go bound acc (NeutralExpr expr) = case expr of
    Syn.TypeApp a _ -> go bound acc a
    -- Globals do not participate in lexical liveness or closure captures.
    Var _ -> acc
    Local mbId lvl ->
      let name = localIdentOfPure mbId lvl
      in if Set.member name bound then acc else Set.insert name acc
    App fn args ->
      Array.foldl (go bound) (go bound acc fn) (NonEmptyArray.toArray args)
    Let mbId lvl val body ->
      let acc1 = go bound acc val
          name = localIdentOfPure mbId lvl
      in go (Set.insert name bound) acc1 body
    Typed _ inner -> go bound acc inner
    Update base props ->
      Array.foldl (\a (Prop _ v) -> go bound a v) (go bound acc base) props
    Branch branches def ->
      let acc1 = Array.foldl (\a (Pair cond body) -> go bound (go bound a cond) body) acc (NonEmptyArray.toArray branches)
      in go bound acc1 def
    PrimOp (Op1 _ a) -> go bound acc a
    PrimOp (Op2 _ a b) -> go bound (go bound acc a) b
    PrimEffect operation -> Array.foldl (go bound) acc (Array.fromFoldable operation)
    Accessor base _ -> go bound acc base
    EffectBind mbIdent lvl val body ->
      let acc1 = go bound acc val
          name = localIdentOfPure mbIdent lvl
      in go (Set.insert name bound) acc1 body
    EffectPure val -> go bound acc val
    LetRec _ binds body ->
      let bindsArr = NonEmptyArray.toArray binds
          bound' = Array.foldl (\b (Tuple (Ident n) _) -> Set.insert (sanitizeIdentPure n) b) bound bindsArr
          acc1 = Array.foldl (\a (Tuple _ v) -> go bound' a v) acc bindsArr
      in go bound' acc1 body
    Abs params body ->
      let bound' = Array.foldl (\b (Tuple mbId lvl) -> Set.insert (localIdentOfPure mbId lvl) b) bound (NonEmptyArray.toArray params)
      in go bound' acc body
    UncurriedAbs params body ->
      let bound' = Array.foldl (\b (Tuple mbId lvl) -> Set.insert (localIdentOfPure mbId lvl) b) bound params
      in go bound' acc body
    UncurriedEffectAbs params body ->
      let bound' = Array.foldl (\b (Tuple mbId lvl) -> Set.insert (localIdentOfPure mbId lvl) b) bound params
      in go bound' acc body
    UncurriedApp fn args ->
      Array.foldl (go bound) (go bound acc fn) args
    UncurriedEffectApp fn args ->
      Array.foldl (go bound) (go bound acc fn) args
    Fail _ -> acc
    EffectDefer inner -> go bound acc inner
    Lit (LitArray arr) -> Array.foldl (go bound) acc arr
    Lit (LitRecord props) -> Array.foldl (\a (Prop _ v) -> go bound a v) acc props
    CtorSaturated _ _ _ _ fields -> Array.foldl (\a (Tuple _ v) -> go bound a v) acc fields
    _ -> acc

onlyReadsOtherRecordFields :: String -> String -> NeutralExpr -> Boolean
onlyReadsOtherRecordFields targetVar excludedProp = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Accessor base (GetProp k) | localVarName base == Just targetVar -> k /= excludedProp
    Local mbId lvl -> localIdentOfPure mbId lvl /= targetVar
    Let mbId lvl v b -> go v && (localIdentOfPure mbId lvl == targetVar || go b)
    EffectBind mbId lvl v b -> go v && (localIdentOfPure mbId lvl == targetVar || go b)
    Abs ps _ ->
      if Array.any (\(Tuple m l) -> localIdentOfPure m l == targetVar) (NonEmptyArray.toArray ps) then true
      else not (exprMentionsVar targetVar e)
    UncurriedAbs ps _ ->
      if Array.any (\(Tuple m l) -> localIdentOfPure m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    UncurriedEffectAbs ps _ ->
      if Array.any (\(Tuple m l) -> localIdentOfPure m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    LetRec _ _ _ -> not (exprMentionsVar targetVar e)
    _ -> Array.all go (exprChildren e)

-- | Match `case (Data.String.CodeUnits.uncons s) of Nothing -> n; Just r -> j`
-- | where `r` is only projected via `.head` and `.tail`, rewriting projections
-- | to unboxed `headVar :: Char` and borrowed `tailVar :: &str`.
extractFusedUnconsBranch
  :: String
  -> String
  -> String
  -> NeutralExpr
  -> Maybe { justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedUnconsBranch targetName headVar tailVar body =
  let
    isJustField e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
        | localVarName base == Just targetName -> true
      _ -> false
    headLocal = NeutralExpr (Typed Char (NeutralExpr (Local (Just (Ident headVar)) (Level (-940)))))
    tailLocal = NeutralExpr (Typed String (NeutralExpr (Local (Just (Ident tailVar)) (Level (-941)))))
    rewriteJust e@(NeutralExpr syn) = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetProp "head")) | isJustField base -> Just headLocal
      NeutralExpr (Accessor base (GetProp "tail")) | isJustField base -> Just tailLocal
      _ -> case syn of
        Typed ty inner -> map (\i' -> NeutralExpr (Typed ty i')) (rewriteJust inner)
        Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (rewriteJust inner)
        Local mbId lvl -> if localIdentOfPure mbId lvl == targetName then Nothing else Just e
        Var _ -> Just e
        CtorDef _ _ _ _ -> Just e
        PrimUndefined -> Just e
        Fail _ -> Just e
        Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse rewriteJust xs)
        Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (rewriteJust v)) ps)
        Lit _ -> Just e
        Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (rewriteJust base)
        Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> rewriteJust base <*> traverse (\(Prop k v) -> map (Prop k) (rewriteJust v)) ps
        App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> rewriteJust fn <*> traverse rewriteJust args
        UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> rewriteJust fn <*> traverse rewriteJust args
        UncurriedEffectApp fn args -> (\f' as' -> NeutralExpr (UncurriedEffectApp f' as')) <$> rewriteJust fn <*> traverse rewriteJust args
        PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (rewriteJust a)
        PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> rewriteJust a <*> rewriteJust b
        CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (rewriteJust v)) fs)
        Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> rewriteJust c <*> rewriteJust b) pairs <*> rewriteJust def
        Let mbId lvl v b ->
          let nm = localIdentOfPure mbId lvl
          in if nm == targetName then map (\v' -> NeutralExpr (Let mbId lvl v' b)) (rewriteJust v)
             else (\v' b' -> NeutralExpr (Let mbId lvl v' b')) <$> rewriteJust v <*> rewriteJust b
        _ -> if exprMentionsVar targetName e then Nothing else Just e
    matchIsTag ctorNm cond = case stripCodegenWrappers cond of
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
        | cn == ctorNm && localVarName scrut == Just targetName -> true
      _ -> false
  in case stripCodegenWrappers body of
    NeutralExpr (Branch pairs def) ->
      case NonEmptyArray.toArray pairs of
        [ Pair c1 a1, Pair c2 a2 ]
          | matchIsTag "Nothing" c1 && matchIsTag "Just" c2
          , not (exprMentionsVar targetName a1)
          , not (exprMentionsVar targetName def) ->
              map (\j' -> { justArm: j', nothingArm: a1 }) (rewriteJust a2)
          | matchIsTag "Just" c1 && matchIsTag "Nothing" c2
          , not (exprMentionsVar targetName a2)
          , not (exprMentionsVar targetName def) ->
              map (\j' -> { justArm: j', nothingArm: a2 }) (rewriteJust a1)
        _ -> Nothing
    _ -> Nothing
