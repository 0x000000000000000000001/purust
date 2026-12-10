-- | Core neutral-IR expression inspection, free-variable, wrapper-stripping, and lambda-peeling utilities.
module Purust.CodeGen.TypeRepr.ExprUtils
  ( exprMentionsVar
  , extractAbsParams
  , leadingAbsArity
  , extractDirectAbsParams
  , exprChildren
  , boundNames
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
import Data.Foldable (foldMap)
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
import Purust.CodeGen.TypeRepr.Names (localIdentOfPure, sanitizeIdentPure)
import Purust.CodeGen.TypeRepr.Render (getTyPrefix)

exprMentionsVar :: String -> NeutralExpr -> Boolean
exprMentionsVar target = go
  where
  go e@(NeutralExpr syn) = case syn of
    Local mbId lvl -> localIdentOfPure mbId lvl == target
    Let mbId lvl v b -> go v || (localIdentOfPure mbId lvl /= target && go b)
    EffectBind mbId lvl v b -> go v || (localIdentOfPure mbId lvl /= target && go b)
    Abs ps b -> not (Array.any (\(Tuple m l) -> localIdentOfPure m l == target) (NonEmptyArray.toArray ps)) && go b
    UncurriedAbs ps b -> not (Array.any (\(Tuple m l) -> localIdentOfPure m l == target) ps) && go b
    UncurriedEffectAbs ps b -> not (Array.any (\(Tuple m l) -> localIdentOfPure m l == target) ps) && go b
    LetRec _ bs b ->
      not (Array.any (\(Tuple (Ident n) _) -> sanitizeIdentPure n == target) (NonEmptyArray.toArray bs))
        && (Array.any (\(Tuple _ v) -> go v) (NonEmptyArray.toArray bs) || go b)
    _ -> Array.any go (exprChildren e)

extractAbsParams :: Int -> NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractAbsParams 0 expr = Just (Tuple [] expr)
extractAbsParams n (NeutralExpr (Typed _ expr)) = extractAbsParams n expr
extractAbsParams n (NeutralExpr (Syn.TypeApp expr _)) = extractAbsParams n expr
extractAbsParams n (NeutralExpr (Abs params body)) = 
  let pNames = map (\(Tuple mbId lvl) -> localIdentOfPure mbId lvl) (NonEmptyArray.toArray params)
      len = Array.length pNames
  in if n >= len then
       case extractAbsParams (n - len) body of
         Just (Tuple rest inner) -> Just (Tuple (pNames <> rest) inner)
         Nothing -> Nothing
     else Nothing
extractAbsParams n (NeutralExpr (Let ident ty val body)) =
  case extractAbsParams n body of
    Just (Tuple rest inner) -> Just (Tuple rest (NeutralExpr (Let ident ty val inner)))
    Nothing -> Nothing
extractAbsParams _ _ = Nothing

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
boundNames expr@(NeutralExpr syn) = ownBinders syn <> foldMap boundNames (exprChildren expr)
  where
  identName (Ident n) = sanitizeIdentPure n
  binderSet = Set.fromFoldable <<< Array.mapMaybe (\(Tuple mbId _) -> identName <$> mbId)
  ownBinders = case _ of
    Abs params _ -> binderSet (NonEmptyArray.toArray params)
    UncurriedAbs params _ -> binderSet params
    UncurriedEffectAbs params _ -> binderSet params
    Let mbId _ _ _ -> Set.fromFoldable (identName <$> mbId)
    LetRec _ binds _ -> Set.fromFoldable (map (\(Tuple ident _) -> identName ident) (NonEmptyArray.toArray binds))
    EffectBind mbId _ _ _ -> Set.fromFoldable (identName <$> mbId)
    _ -> Set.empty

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
              _, _ -> Nothing
        in Just (Tuple [ "__fl_eta_0", "__fl_eta_1" ] (fromMaybe (NeutralExpr (App fExpr (NonEmptyArray.cons' eta0 [ eta1 ]))) primBody))
      _ -> Nothing

freeVariables :: NeutralExpr -> Set String
freeVariables (NeutralExpr expr) = case expr of
  Syn.TypeApp a _ -> freeVariables a
  -- Globals do not participate in lexical liveness or closure captures.
  Var _ -> Set.empty
  Local mbId lvl -> Set.singleton (localIdentOfPure mbId lvl)
  App fn args -> 
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) (NonEmptyArray.toArray args)
  Let mbId lvl val body ->
    let name = localIdentOfPure mbId lvl
    in Set.union (freeVariables val) (Set.delete name (freeVariables body))
  Typed _ inner -> freeVariables inner
  Update base props ->
    Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) (freeVariables base) props
  Branch branches def ->
    let branchVars = Array.foldl (\acc (Pair cond body) -> Set.union acc (Set.union (freeVariables cond) (freeVariables body))) Set.empty (NonEmptyArray.toArray branches)
    in Set.union branchVars (freeVariables def)
  PrimOp (Op1 _ a) -> freeVariables a
  PrimOp (Op2 _ a b) -> Set.union (freeVariables a) (freeVariables b)
  PrimEffect operation -> foldMap freeVariables operation
  Accessor base _ -> freeVariables base
  EffectBind mbIdent lvl val body ->
    let name = localIdentOfPure mbIdent lvl
        bodyVars = Set.delete name (freeVariables body)
    in Set.union (freeVariables val) bodyVars
  EffectPure val -> freeVariables val
  LetRec _ binds body ->
    let bindsVars = Array.foldl (\acc (Tuple (Ident n) _) -> Set.insert (sanitizeIdentPure n) acc) Set.empty (NonEmptyArray.toArray binds)
        allValsVars = Array.foldl (\acc (Tuple _ v) -> Set.union acc (freeVariables v)) Set.empty (NonEmptyArray.toArray binds)
    in Set.difference (Set.union allValsVars (freeVariables body)) bindsVars
  Abs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdentPure n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty (NonEmptyArray.toArray params)
    in Set.difference (freeVariables body) paramsVars
  UncurriedAbs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdentPure n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty params
    in Set.difference (freeVariables body) paramsVars
  UncurriedEffectAbs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdentPure n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty params
    in Set.difference (freeVariables body) paramsVars
  UncurriedApp fn args ->
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) args
  UncurriedEffectApp fn args ->
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) args
  Fail _ -> Set.empty
  EffectDefer inner -> freeVariables inner
  Lit (LitArray arr) -> Array.foldl (\acc a -> Set.union acc (freeVariables a)) Set.empty arr
  Lit (LitRecord props) -> Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty props
  CtorSaturated _ _ _ _ fields -> Array.foldl (\acc (Tuple _ v) -> Set.union acc (freeVariables v)) Set.empty fields
  _ -> Set.empty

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
        _ -> if Set.member targetName (freeVariables e) then Nothing else Just e
    matchIsTag ctorNm cond = case stripCodegenWrappers cond of
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
        | cn == ctorNm && localVarName scrut == Just targetName -> true
      _ -> false
  in case stripCodegenWrappers body of
    NeutralExpr (Branch pairs def) ->
      case NonEmptyArray.toArray pairs of
        [ Pair c1 a1, Pair c2 a2 ]
          | matchIsTag "Nothing" c1 && matchIsTag "Just" c2
          , not (Set.member targetName (freeVariables a1))
          , not (Set.member targetName (freeVariables def)) ->
              map (\j' -> { justArm: j', nothingArm: a1 }) (rewriteJust a2)
          | matchIsTag "Just" c1 && matchIsTag "Nothing" c2
          , not (Set.member targetName (freeVariables a2))
          , not (Set.member targetName (freeVariables def)) ->
              map (\j' -> { justArm: j', nothingArm: a2 }) (rewriteJust a1)
        _ -> Nothing
    _ -> Nothing
