-- | Mode/type inference, traverse matchers, and identity-let helpers for catamorphism rewriting.
module Purust.Opt.CatamorphismFusion.RewriteEnv
  ( ExprMode(..)
  , EnvEntry
  , TravArrayCall
  , isInputMode
  , mkOutEntry
  , mkInEntry
  , bindParamsWithModes
  , bindParamsOut
  , inferModeAndType
  , matchTravArrayPartial
  , matchTravArrayCall
  , matchArrayMapCall
  , exprTouchesTarget
  , mkWrapperCtorSaturated
  , refineEnvForTagCond
  , isTailCalledIn
  , refineFnType
  , collapseIdentityLet
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (any, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..), snd)
import PureScript.Backend.Optimizer.CoreFn (ConstructorType(..), ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(Typed, Branch, UncurriedAbs, Abs, LetRec, Let, Local, Accessor, PrimOp, UncurriedApp, App, Var, CtorSaturated, Lit), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.CatamorphismFusion.Analysis (CandidateInfo, Consumer, ParamMode(..), Ref, Shape, abstractions, annotation, application, deleteLevel, isLocal, isWrapperCtor, mentionsShape, normalizeShapeTy, peelArrow, projectWrapperField, refineWithExpected, strip)

data ExprMode = ModeOutput | ModeInput

isInputMode :: ExprMode -> Boolean
isInputMode ModeInput = true
isInputMode ModeOutput = false

type EnvEntry =
  { ty :: ExprType
  , mode :: ExprMode
  , knownCtor :: Maybe (Qualified Ident)
  , travDict :: Maybe NeutralExpr
  }

mkOutEntry :: ExprType -> EnvEntry
mkOutEntry ty = { ty, mode: ModeOutput, knownCtor: Nothing, travDict: Nothing }

mkInEntry :: ExprType -> EnvEntry
mkInEntry ty = { ty, mode: ModeInput, knownCtor: Nothing, travDict: Nothing }

bindParamsWithModes :: Map Ref EnvEntry -> Array Ref -> Array ExprType -> Array ParamMode -> Map Ref EnvEntry
bindParamsWithModes env params types modes =
  foldl
    (\m (Tuple ref@(Tuple _ lvl) (Tuple ty pm)) ->
      let entry = case pm of
            ParamInput -> mkInEntry ty
            _ -> mkOutEntry ty
      in Map.insert ref entry (deleteLevel lvl m))
    env
    (Array.zip params (Array.zip types modes))

bindParamsOut :: Map Ref EnvEntry -> Array Ref -> Array ExprType -> Map Ref EnvEntry
bindParamsOut env params types =
  foldl
    (\m (Tuple ref@(Tuple _ lvl) ty) -> Map.insert ref (mkOutEntry ty) (deleteLevel lvl m))
    env
    (Array.zip params types)

type TravArrayCall =
  { appDict :: NeutralExpr
  , stepArg :: NeutralExpr
  , arrArg :: NeutralExpr
  , extraArgs :: Array NeutralExpr
  }

isTravArrayHead :: NeutralExpr -> Boolean
isTravArrayHead e = case strip e of
  Accessor dictBase (GetProp "traverse") -> case strip dictBase of
    Var (Qualified (Just (ModuleName "Data.Traversable")) (Ident "traversableArray")) -> true
    _ -> false
  _ -> false

matchTravArrayPartial :: NeutralExpr -> Maybe NeutralExpr
matchTravArrayPartial e =
  let call = application e
  in if isTravArrayHead call.head then case call.args of
    [ appDict ] -> Just appDict
    _ -> Nothing
  else Nothing

matchTravArrayCall :: Map Ref EnvEntry -> { head :: NeutralExpr, args :: Array NeutralExpr } -> Maybe TravArrayCall
matchTravArrayCall env call =
  if isTravArrayHead call.head then case call.args of
    [ appDict, stepArg, arrArg ] -> Just { appDict, stepArg, arrArg, extraArgs: [] }
    [ appDict, stepArg, arrArg, stArg ] -> Just { appDict, stepArg, arrArg, extraArgs: [ stArg ] }
    _ -> Nothing
  else case strip call.head of
    Local mb lvl -> do
      entry <- Map.lookup (Tuple mb lvl) env
      appDict <- entry.travDict
      case call.args of
        [ stepArg, arrArg ] -> Just { appDict, stepArg, arrArg, extraArgs: [] }
        [ stepArg, arrArg, stArg ] -> Just { appDict, stepArg, arrArg, extraArgs: [ stArg ] }
        _ -> Nothing
    _ -> Nothing

matchArrayMapCall :: { head :: NeutralExpr, args :: Array NeutralExpr } -> Maybe { stepArg :: NeutralExpr, arrArg :: NeutralExpr }
matchArrayMapCall call = case strip call.head, call.args of
  Var (Qualified (Just (ModuleName "Data.Functor")) (Ident "arrayMap")), [ stepArg, arrArg ] ->
    Just { stepArg, arrArg }
  _, _ -> Nothing

inferModeAndType :: ModuleName -> Consumer -> Map Ident CandidateInfo -> Map Ref EnvEntry -> NeutralExpr -> EnvEntry
inferModeAndType modName consumer cands env = go
  where
  shape = consumer.shape
  isUnknownTy = case _ of
    Any -> true
    TypeVar _ -> true
    CoreFn.TypeApp _ _ -> true
    _ -> false
  mergeTyped outer inner = case outer, inner of
    Any, t -> t
    TypeVar _, t -> t
    CoreFn.TypeApp _ _, t | not (isUnknownTy t) -> t
    Array a, Array b -> Array (mergeTyped a b)
    ADT "Data.Tuple.Tuple" p1 [ a1, a2 ], ADT "Data.Tuple.Tuple" _ [ b1, b2 ] ->
      ADT "Data.Tuple.Tuple" p1 [ mergeTyped a1 b1, mergeTyped a2 b2 ]
    t, _ -> t
  go (NeutralExpr syntax) = case syntax of
    Typed ty inner ->
      let innerRes = go inner
      in innerRes { ty = mergeTyped ty innerRes.ty }
    Syn.TypeApp inner _ -> go inner
    Local mb lvl -> fromMaybe (mkOutEntry Any) (Map.lookup (Tuple mb lvl) env)
    Var (Qualified mbOwner name) | mbOwner == Just modName || mbOwner == Nothing ->
      case Map.lookup name cands of
        Just info -> mkOutEntry info.origType
        Nothing -> mkOutEntry Any
    CtorSaturated ctor _ _ _ fields ->
      inferCtorRes ctor (map snd fields)
    Accessor src (GetCtorField ctor _ _ _ _ idx) ->
      let sr = go src
      in if isInputMode sr.mode then
        case Map.lookup ctor shape.constructors of
          Just fTys ->
            let fTy = fromMaybe Any (Array.index fTys idx)
            in { ty: fTy, mode: if mentionsShape shape fTy then ModeInput else ModeOutput, knownCtor: Nothing, travDict: Nothing }
          Nothing ->
            let fTy = fromMaybe Any (projectWrapperField ctor idx (normalizeShapeTy shape sr.ty))
            in { ty: fTy, mode: if mentionsShape shape fTy then ModeInput else ModeOutput, knownCtor: Nothing, travDict: Nothing }
      else
        mkOutEntry (fromMaybe Any (projectWrapperField ctor idx (normalizeShapeTy shape sr.ty)))
    App _ _ -> inferAppRes (NeutralExpr syntax)
    UncurriedApp _ _ -> inferAppRes (NeutralExpr syntax)
    Branch pairs _ ->
      go (case NEA.head pairs of Pair _ body -> body)
    Let mb lvl rhs body ->
      let rhsInfo = go rhs
      in inferModeAndType modName consumer cands (Map.insert (Tuple mb lvl) rhsInfo (deleteLevel lvl env)) body
    Lit (LitInt _) -> mkOutEntry Int
    Lit (LitBoolean _) -> mkOutEntry Boolean
    Lit (LitString _) -> mkOutEntry String
    Lit (LitChar _) -> mkOutEntry Char
    Lit (LitNumber _) -> mkOutEntry Number
    _ -> mkOutEntry Any

  inferCtorRes ctor argExprs =
    if Map.member ctor consumer.cases then
      mkOutEntry shape.ty
    else case ctor, argExprs of
      Qualified (Just (ModuleName "Data.Tuple")) (Ident "Tuple"), [ a, b ] ->
        mkOutEntry (ADT "Data.Tuple.Tuple" [ "Data", "Tuple", "Tuple" ] [ (go a).ty, (go b).ty ])
      Qualified (Just (ModuleName "Data.Maybe")) (Ident "Just"), [ a ] ->
        mkOutEntry (ADT "Data.Maybe.Maybe" [ "Data", "Maybe", "Maybe" ] [ (go a).ty ])
      Qualified (Just (ModuleName "Data.Either")) (Ident "Right"), [ a ] ->
        mkOutEntry (ADT "Data.Either.Either" [ "Data", "Either", "Either" ] [ Any, (go a).ty ])
      Qualified (Just (ModuleName "Data.Either")) (Ident "Left"), [ a ] ->
        mkOutEntry (ADT "Data.Either.Either" [ "Data", "Either", "Either" ] [ (go a).ty, Any ])
      _, _ -> mkOutEntry Any

  inferAppRes e =
    let call = application e
    in case matchTravArrayCall env call of
      Just tc ->
        let
          arrInfo = go tc.arrArg
          elemInTy = case normalizeShapeTy shape arrInfo.ty of
            Array el -> el
            _ -> Any
          stepRetTy = inferStepRetTy elemInTy tc.stepArg
        in case tc.extraArgs of
          [ stArg ] ->
            let
              stRet = case stepRetTy of
                Func [ _ ] r -> r
                other -> other
              outTy = case stRet of
                ADT "Data.Tuple.Tuple" p [ elOut, stOut ] ->
                  ADT "Data.Tuple.Tuple" p [ Array elOut, if isUnknownTy stOut then (go stArg).ty else stOut ]
                _ -> ADT "Data.Tuple.Tuple" [ "Data", "Tuple", "Tuple" ] [ Array Any, (go stArg).ty ]
            in mkOutEntry outTy
          [] ->
            case stepRetTy of
              ADT "Data.Maybe.Maybe" p [ elOut ] -> mkOutEntry (ADT "Data.Maybe.Maybe" p [ Array elOut ])
              ADT "Data.Either.Either" p [ l, elOut ] -> mkOutEntry (ADT "Data.Either.Either" p [ l, Array elOut ])
              Func [ stIn ] (ADT "Data.Tuple.Tuple" p [ elOut, stOut ]) ->
                mkOutEntry (Func [ stIn ] (ADT "Data.Tuple.Tuple" p [ Array elOut, stOut ]))
              _ -> mkOutEntry Any
          _ -> mkOutEntry Any
      Nothing -> case matchArrayMapCall call of
        Just mc ->
          let
            arrInfo = go mc.arrArg
            elemInTy = case normalizeShapeTy shape arrInfo.ty of
              Array el -> el
              _ -> Any
            outEl = inferStepRetTy elemInTy mc.stepArg
          in mkOutEntry (Array outEl)
        Nothing -> case strip call.head of
          Var ctor | Map.member ctor consumer.cases || isWrapperCtor ctor ->
            inferCtorRes ctor call.args
          _ ->
            mkOutEntry (peelArrow (Array.length call.args) (go call.head).ty).result

  inferStepRetTy elemInTy stepExpr = case strip stepExpr of
    Var (Qualified mbOwner fnNm) | mbOwner == Just modName || mbOwner == Nothing ->
      case Map.lookup fnNm cands of
        Just info -> (peelArrow 1 info.origType).result
        Nothing -> (peelArrow 1 (go stepExpr).ty).result
    _ ->
      let lam = abstractions stepExpr
      in case Array.uncons lam.args of
        Just { head: elRef@(Tuple _ elLvl), tail: restRefs } ->
          let
            sig = peelArrow (Array.length lam.args) (fromMaybe Any (annotation stepExpr))
            env1 = Map.insert elRef (mkInEntry elemInTy) (deleteLevel elLvl env)
            env2 = bindParamsOut env1 restRefs (Array.drop 1 sig.args)
            bodyTy = (inferModeAndType modName consumer cands env2 lam.body).ty
          in if Array.null restRefs then bodyTy else Func (Array.drop 1 sig.args) bodyTy
        Nothing -> (peelArrow 1 (go stepExpr).ty).result

exprTouchesTarget :: ModuleName -> Consumer -> Map Ident CandidateInfo -> Map Ref EnvEntry -> NeutralExpr -> Boolean
exprTouchesTarget modName consumer cands env = go
  where
  shape = consumer.shape
  go (NeutralExpr syntax) = case syntax of
    Typed ty inner -> mentionsShape shape ty || go inner
    Syn.TypeApp inner ty -> mentionsShape shape ty || go inner
    Local mb lvl -> case Map.lookup (Tuple mb lvl) env of
      Just entry -> mentionsShape shape entry.ty
      Nothing -> false
    Var (Qualified mbOwner name) | mbOwner == Just modName || mbOwner == Nothing ->
      Map.member name cands || name == consumer.name
    CtorSaturated ctor _ _ _ fields ->
      Map.member ctor consumer.cases || any (go <<< snd) fields
    Accessor src (GetCtorField ctor _ _ _ _ _) ->
      Map.member ctor consumer.cases || go src
    PrimOp (Op1 (OpIsTag ctor) src) ->
      Map.member ctor consumer.cases || go src
    Let mb lvl rhs body ->
      let
        rhsInfo = inferModeAndType modName consumer cands env rhs
        env' = Map.insert (Tuple mb lvl) rhsInfo (deleteLevel lvl env)
      in go rhs || exprTouchesTarget modName consumer cands env' body
    LetRec lvl binds body ->
      let
        env' = foldl
          (\m (Tuple n rhs) -> Map.insert (Tuple (Just n) lvl) (mkOutEntry (fromMaybe Any (annotation rhs))) m)
          (deleteLevel lvl env)
          (NEA.toArray binds)
      in any (exprTouchesTarget modName consumer cands env' <<< snd) (NEA.toArray binds)
        || exprTouchesTarget modName consumer cands env' body
    Abs params body ->
      let env' = foldl (\m (Tuple _ l) -> deleteLevel l m) env (NEA.toArray params)
      in exprTouchesTarget modName consumer cands env' body
    UncurriedAbs params body ->
      let env' = foldl (\m (Tuple _ l) -> deleteLevel l m) env params
      in exprTouchesTarget modName consumer cands env' body
    other -> any go other

mkWrapperCtorSaturated :: Qualified Ident -> Array NeutralExpr -> Maybe NeutralExpr
mkWrapperCtorSaturated ctor@(Qualified (Just (ModuleName m)) (Ident n)) args =
  let
    fields = Array.mapWithIndex (\i e -> Tuple ("value" <> show i) e) args
  in case m, n of
    "Data.Tuple", "Tuple" | Array.length args == 2 ->
      Just (NeutralExpr (CtorSaturated ctor ProductType (ProperName "Tuple") (Ident "Tuple") fields))
    "Data.Maybe", "Just" | Array.length args == 1 ->
      Just (NeutralExpr (CtorSaturated ctor SumType (ProperName "Maybe") (Ident "Just") fields))
    "Data.Maybe", "Nothing" | Array.null args ->
      Just (NeutralExpr (CtorSaturated ctor SumType (ProperName "Maybe") (Ident "Nothing") []))
    "Data.Either", "Left" | Array.length args == 1 ->
      Just (NeutralExpr (CtorSaturated ctor SumType (ProperName "Either") (Ident "Left") fields))
    "Data.Either", "Right" | Array.length args == 1 ->
      Just (NeutralExpr (CtorSaturated ctor SumType (ProperName "Either") (Ident "Right") fields))
    _, _ -> Nothing
mkWrapperCtorSaturated _ _ = Nothing

refineEnvForTagCond :: Shape -> NeutralExpr -> Map Ref EnvEntry -> Map Ref EnvEntry
refineEnvForTagCond shape cond env = case strip cond of
  PrimOp (Op1 (OpIsTag ctor) src) | Map.member ctor shape.constructors ->
    case strip src of
      Local mb lvl -> case Map.lookup (Tuple mb lvl) env of
        Just entry | isInputMode entry.mode ->
          Map.insert (Tuple mb lvl) (entry { knownCtor = Just ctor }) env
        _ -> env
      _ -> env
  _ -> env

isTailCalledIn :: Ident -> Level -> NeutralExpr -> Boolean
isTailCalledIn name lvl = go
  where
  go expr = case strip expr of
    App _ _ -> isSelfCall expr
    UncurriedApp _ _ -> isSelfCall expr
    Let _ l _ b -> l /= lvl && go b
    Branch pairs fallback -> any (\(Pair _ arm) -> go arm) pairs || go fallback
    _ -> false
  isSelfCall e = case strip (application e).head of
    Local (Just n) l -> n == name && l == lvl
    _ -> false

refineFnType :: Shape -> Maybe ExprType -> ExprType -> ExprType
refineFnType shape mbExp ty = case mbExp of
  Nothing -> ty
  Just expected -> go expected ty
  where
  go exp t = case exp, t of
    Func a1 r1, Func a2 r2 | Array.length a1 == Array.length a2 ->
      Func (Array.zipWith (\e x -> refineWithExpected shape.ty (Just e) x) a1 a2) (go r1 r2)
    Func _ r1, _ -> go r1 t
    _, Func a2 r2 -> Func a2 (go exp r2)
    _, _ -> refineWithExpected shape.ty (Just exp) t

collapseIdentityLet :: Ref -> NeutralExpr -> NeutralExpr -> NeutralExpr
collapseIdentityLet ref@(Tuple mb lvl) rhs body =
  if isIdentityReconstruct ref body then rhs
  else NeutralExpr (Let mb lvl rhs body)
  where
  unwrapLocal :: Map Ref NeutralExpr -> NeutralExpr -> NeutralExpr
  unwrapLocal aliases e = case strip e of
    Local m l -> case Map.lookup (Tuple m l) aliases of
      Just target -> unwrapLocal aliases target
      Nothing -> e
    _ -> e
  isFieldOf :: Map Ref NeutralExpr -> Qualified Ident -> Int -> NeutralExpr -> NeutralExpr -> Boolean
  isFieldOf aliases ctor idx target expr = case strip (unwrapLocal aliases expr) of
    Accessor src (GetCtorField c _ _ _ _ i) ->
      c == ctor && i == idx && sameLocalOrField aliases target src
    _ -> false
  sameLocalOrField :: Map Ref NeutralExpr -> NeutralExpr -> NeutralExpr -> Boolean
  sameLocalOrField aliases a b = case strip (unwrapLocal aliases a), strip (unwrapLocal aliases b) of
    Local m1 l1, Local m2 l2 -> m1 == m2 && l1 == l2
    Accessor s1 (GetCtorField c1 _ _ _ _ i1), Accessor s2 (GetCtorField c2 _ _ _ _ i2) ->
      c1 == c2 && i1 == i2 && sameLocalOrField aliases s1 s2
    _, _ -> false
  peelAliases :: Map Ref NeutralExpr -> NeutralExpr -> { aliases :: Map Ref NeutralExpr, inner :: NeutralExpr }
  peelAliases aliases e = case strip e of
    Let m l r b -> peelAliases (Map.insert (Tuple m l) r aliases) b
    _ -> { aliases, inner: e }
  reconstructs :: Map Ref NeutralExpr -> Qualified Ident -> NeutralExpr -> NeutralExpr -> Boolean
  reconstructs aliases ctor src armExpr =
    let peeled = peelAliases aliases armExpr
    in case strip peeled.inner of
      CtorSaturated c _ _ _ []
        | c == ctor && c == Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing") ->
            true
      CtorSaturated c _ _ _ [ Tuple _ f0 ] | c == ctor ->
        isFieldOf peeled.aliases ctor 0 src f0
          || case strip (unwrapLocal peeled.aliases f0) of
               CtorSaturated tc _ _ _ [ Tuple _ t0, Tuple _ t1 ]
                 | tc == Qualified (Just (ModuleName "Data.Tuple")) (Ident "Tuple") ->
                     let innerSrc = NeutralExpr (Accessor src (GetCtorField ctor SumType (ProperName "") (Ident "") "value0" 0))
                     in isFieldOf peeled.aliases tc 0 innerSrc t0
                       && isFieldOf peeled.aliases tc 1 innerSrc t1
               _ -> false
      _ -> false
  wrapperComplement :: Qualified Ident -> Maybe (Qualified Ident)
  wrapperComplement (Qualified (Just (ModuleName m)) (Ident n)) = case m, n of
    "Data.Either", "Right" -> Just (Qualified (Just (ModuleName "Data.Either")) (Ident "Left"))
    "Data.Either", "Left" -> Just (Qualified (Just (ModuleName "Data.Either")) (Ident "Right"))
    "Data.Maybe", "Just" -> Just (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing"))
    "Data.Maybe", "Nothing" -> Just (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Just"))
    _, _ -> Nothing
  wrapperComplement _ = Nothing
  preservesArm :: Ref -> Qualified Ident -> NeutralExpr -> NeutralExpr -> Boolean
  preservesArm vRef ctor src arm = isLocal vRef arm || reconstructs Map.empty ctor src arm
  isIdentityReconstruct :: Ref -> NeutralExpr -> Boolean
  isIdentityReconstruct vRef e = case strip e of
    Branch pairs fallback -> case NEA.toArray pairs of
      [ Pair cond arm ] -> case strip cond of
        PrimOp (Op1 (OpIsTag ctor) src) | isLocal vRef src -> case wrapperComplement ctor of
          Just otherCtor -> preservesArm vRef ctor src arm && preservesArm vRef otherCtor src fallback
          Nothing -> false
        _ -> false
      [ Pair cond1 arm1, Pair cond2 arm2 ] -> case strip cond1, strip cond2 of
        PrimOp (Op1 (OpIsTag c1) s1), PrimOp (Op1 (OpIsTag c2) s2)
          | isLocal vRef s1 && isLocal vRef s2 && wrapperComplement c1 == Just c2 ->
              preservesArm vRef c1 s1 arm1 && preservesArm vRef c2 s2 arm2
        _, _ -> false
      _ -> false
    _ -> false
