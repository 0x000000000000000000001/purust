-- | Recognizes tail-recursive Cons-accumulator producers and List-destructuring consumers for fusion.
module Purust.ListIntrinsics.TcoAnalysis
  ( analyzeTcoListProducer
  , analyzeTcoListConsumer
  , matchListProducerExpr
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import Purust.ListIntrinsics.Match (MatchedListProducer, TcoListConsumer, TcoListProducer, matchAnyListCons, matchAnyListNil, peelConsSeedFor, resolveModUnder, stripWrappers)

extractAllLeadingParams :: NeutralExpr -> Tuple (Array String) NeutralExpr
extractAllLeadingParams = go []
  where
  paramName (Tuple mbId lvl) = case mbId of
    Just (Ident n) -> n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go acc expr = case stripWrappers expr of
    NeutralExpr (Abs ps body) ->
      go (acc <> map paramName (NEA.toArray ps)) body
    NeutralExpr (UncurriedAbs ps body) | not (Array.null ps) ->
      go (acc <> map paramName ps) body
    _ -> Tuple acc expr

exprMentionsLocal :: String -> NeutralExpr -> Boolean
exprMentionsLocal target = go
  where
  go (NeutralExpr syn) = case syn of
    Local (Just (Ident n)) _ -> n == target
    Local Nothing lvl -> ("lvl_" <> show (unwrap lvl)) == target
    Typed _ inner -> go inner
    TypeApp inner _ -> go inner
    App f args -> go f || Array.any go (NEA.toArray args)
    UncurriedApp f args -> go f || Array.any go args
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 _ a b) -> go a || go b
    Branch brs def -> Array.any (\(Pair c b) -> go c || go b) (NEA.toArray brs) || go def
    Let mbId _ v b ->
      let nm = fromMaybe "" (map unwrap mbId)
      in go v || (nm /= target && go b)
    LetRec _ bs b ->
      let shadowed = Array.any (\(Tuple (Ident n) _) -> n == target) (NEA.toArray bs)
      in not shadowed && (Array.any (\(Tuple _ v) -> go v) (NEA.toArray bs) || go b)
    Abs ps b ->
      let shadowed = Array.any (\(Tuple mbId _) -> map unwrap mbId == Just target) (NEA.toArray ps)
      in not shadowed && go b
    UncurriedAbs ps b ->
      let shadowed = Array.any (\(Tuple mbId _) -> map unwrap mbId == Just target) ps
      in not shadowed && go b
    CtorSaturated _ _ _ _ fs -> Array.any (\(Tuple _ v) -> go v) fs
    Lit (LitArray xs) -> Array.any go xs
    Lit (LitRecord fs) -> Array.any (\(Prop _ v) -> go v) fs
    Accessor base _ -> go base
    Update base fs -> go base || Array.any (\(Prop _ v) -> go v) fs
    EffectPure a -> go a
    EffectBind mbId _ v b ->
      let nm = fromMaybe "" (map unwrap mbId)
      in go v || (nm /= target && go b)
    EffectDefer a -> go a
    _ -> false

localRawName :: NeutralExpr -> Maybe String
localRawName expr = case stripWrappers expr of
  NeutralExpr (Local (Just (Ident n)) _) -> Just n
  NeutralExpr (Local Nothing lvl) -> Just ("lvl_" <> show (unwrap lvl))
  _ -> Nothing

matchDirectSelfCall :: String -> String -> Int -> NeutralExpr -> Maybe (Array NeutralExpr)
matchDirectSelfCall currentMod rawName arity expr = case stripWrappers expr of
  NeutralExpr (App fn args) | NEA.length args == arity ->
    let argsArr = NEA.toArray args
    in case stripWrappers fn of
      NeutralExpr (Var (Qualified mbMod (Ident nm)))
        | nm == rawName -> case mbMod of
            Nothing -> Just argsArr
            Just (ModuleName mn) | String.replaceAll (Pattern ".") (Replacement "_") mn == currentMod -> Just argsArr
            _ -> Nothing
      _ -> Nothing
  _ -> Nothing

analyzeTcoListProducer :: String -> String -> NeutralExpr -> Maybe TcoListProducer
analyzeTcoListProducer currentMod rawName expr =
  let
    Tuple params body = extractAllLeadingParams expr
    arity = Array.length params
    fullName = currentMod <> "_" <> rawName
  in if arity < 2 || Array.length (Array.nub params) /= arity then Nothing
     else case stripWrappers body of
       NeutralExpr (Branch brs def) -> case NEA.toArray brs of
         [ Pair cond arm1 ] ->
           let
             tryArm stopWhenTrue baseArm recArm = do
               accParam <- localRawName baseArm
               accIndex <- Array.findIndex (_ == accParam) params
               recArgs <- matchDirectSelfCall currentMod rawName arity recArm
               accNext <- Array.index recArgs accIndex
               cInfo <- matchAnyListCons currentMod accNext
               if localRawName cInfo.tail /= Just accParam then Nothing
               else
                 let
                   statePairs = Array.mapMaybe (\(Tuple idx p) -> if idx == accIndex then Nothing else Just (Tuple idx p)) (Array.mapWithIndex Tuple params)
                   stateIndices = map (\(Tuple idx _) -> idx) statePairs
                   stateParams = map (\(Tuple _ p) -> p) statePairs
                   nextStates = Array.mapMaybe (\idx -> Array.index recArgs idx) stateIndices
                 in if Array.length nextStates /= Array.length stateParams
                     || exprMentionsLocal accParam cond
                     || exprMentionsLocal accParam cInfo.head
                     || Array.any (exprMentionsLocal accParam) nextStates
                    then Nothing
                    else Just { fullName, adtMod: cInfo.adtMod, adtType: cInfo.adtType, consCtor: cInfo.consCtor, stateParams, stateIndices, accIndex, accParam, cond, stopWhenTrue, elemExpr: cInfo.head, nextStates }
           in case tryArm true arm1 def of
             Just p -> Just p
             Nothing -> tryArm false def arm1
         _ -> Nothing
       _ -> Nothing

analyzeTcoListConsumer :: String -> String -> NeutralExpr -> Maybe TcoListConsumer
analyzeTcoListConsumer currentMod rawName expr =
  let
    Tuple params body = extractAllLeadingParams expr
    arity = Array.length params
    fullName = currentMod <> "_" <> rawName
    extractTag expr' = case stripWrappers expr' of
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbMod (Ident c))) t)) ->
        localRawName t <#> \target -> { adtMod: resolveModUnder currentMod mbMod, ctor: c, target }
      _ -> Nothing
    extractListField fi target expr' = case stripWrappers expr' of
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident cNm) _ idx))
        | idx == fi && localRawName base == Just target ->
            Just { adtMod: resolveModUnder currentMod mbMod, adtType: tyNm, consCtor: cNm }
      _ -> Nothing
    isListField adtMod adtType consCtor fi target expr' = case extractListField fi target expr' of
      Just f -> f.adtMod == adtMod && f.adtType == adtType && f.consCtor == consCtor
      Nothing -> false
    headVar = "__defor_hd"
    rewriteHead adtMod adtType consCtor target = go
      where
      go e@(NeutralExpr syn) = case syn of
        Typed ty inner
          | isListField adtMod adtType consCtor 0 target inner -> NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident headVar)) (Level (-1)))))
          | otherwise -> NeutralExpr (Typed ty (go inner))
        TypeApp inner ty -> NeutralExpr (TypeApp (go inner) ty)
        Accessor _ (GetCtorField _ _ _ _ _ _)
          | isListField adtMod adtType consCtor 0 target e -> NeutralExpr (Local (Just (Ident headVar)) (Level (-1)))
        App f args -> NeutralExpr (App (go f) (map go args))
        UncurriedApp f args -> NeutralExpr (UncurriedApp (go f) (map go args))
        PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (go a)))
        PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (go a) (go b)))
        Branch brs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (go c) (go b)) brs) (go def))
        Let mbId lvl v b ->
          let nm = fromMaybe "" (map unwrap mbId)
          in if nm == target then NeutralExpr (Let mbId lvl (go v) b)
             else NeutralExpr (Let mbId lvl (go v) (go b))
        CtorSaturated q t p c fs -> NeutralExpr (CtorSaturated q t p c (map (\(Tuple k v) -> Tuple k (go v)) fs))
        Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map go xs)))
        Lit (LitRecord fs) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (go v)) fs)))
        Accessor base acc -> NeutralExpr (Accessor (go base) acc)
        _ -> e
  in if arity < 1 || Array.length (Array.nub params) /= arity then Nothing
     else case stripWrappers body of
       NeutralExpr (Branch brs _) -> case NEA.toArray brs of
         [ Pair c1 b1, Pair c2 b2 ] ->
           let
             tryOrder nilCond nilArm consCond consArm = do
               nilTag <- extractTag nilCond
               consTag <- extractTag consCond
               if nilTag.target /= consTag.target || nilTag.adtMod /= consTag.adtMod || nilTag.ctor == consTag.ctor then Nothing else do
                 let listParam = nilTag.target
                 listIndex <- Array.findIndex (_ == listParam) params
                 if exprMentionsLocal listParam nilArm then Nothing else do
                   recArgs <- matchDirectSelfCall currentMod rawName arity consArm
                   tailArg <- Array.index recArgs listIndex
                   tailField <- extractListField 1 listParam tailArg
                   if tailField.adtMod /= consTag.adtMod || tailField.consCtor /= consTag.ctor then Nothing else
                     let
                       accPairs = Array.mapMaybe (\(Tuple idx p) -> if idx == listIndex then Nothing else Just (Tuple idx p)) (Array.mapWithIndex Tuple params)
                       accIndices = map (\(Tuple idx _) -> idx) accPairs
                       accParams = map (\(Tuple _ p) -> p) accPairs
                       rawNextAccs = Array.mapMaybe (\idx -> Array.index recArgs idx) accIndices
                       nextAccs = map (rewriteHead tailField.adtMod tailField.adtType tailField.consCtor listParam) rawNextAccs
                     in if Array.length nextAccs /= Array.length accParams
                         || Array.any (exprMentionsLocal listParam) nextAccs
                        then Nothing
                        else Just { fullName, adtMod: tailField.adtMod, adtType: tailField.adtType, nilCtor: nilTag.ctor, consCtor: tailField.consCtor, accParams, accIndices, listIndex, listParam, nilExpr: nilArm, headVar, nextAccs }
           in case tryOrder c1 b1 c2 b2 of
             Just c -> Just c
             Nothing -> tryOrder c2 b2 c1 b1
         _ -> Nothing
       _ -> Nothing

matchListProducerExpr :: String -> Map String TcoListProducer -> NeutralExpr -> Maybe MatchedListProducer
matchListProducerExpr currentMod producers = go
  where
  matchCall expr = case stripWrappers expr of
    NeutralExpr (App fn args) -> case stripWrappers fn of
      NeutralExpr (Var (Qualified mbMod (Ident nm))) ->
        let
          modUnder = resolveModUnder currentMod mbMod
          fullName = modUnder <> "_" <> nm
          argsArr = NEA.toArray args
        in do
          prod <- Map.lookup fullName producers
          if Array.length argsArr /= Array.length prod.stateParams + 1 then Nothing else do
            accArg <- Array.index argsArr prod.accIndex
            seed <- peelConsSeedFor currentMod prod.adtMod prod.adtType prod.consCtor accArg
            let initStates = Array.mapMaybe (\idx -> Array.index argsArr idx) prod.stateIndices
            if Array.length initStates /= Array.length prod.stateParams then Nothing
            else Just { producer: prod, nilCtor: seed.nilCtor, initStates, seedElems: seed.elems, skipCond: Nothing }
      _ -> Nothing
    _ -> Nothing
  go expr = case matchCall expr of
    Just m -> Just m
    Nothing -> case stripWrappers expr of
      NeutralExpr (Branch brs def) -> case NEA.toArray brs of
        [ Pair cond arm1 ]
          | Just m <- matchCall def
          , matchAnyListNil currentMod m.producer.adtMod m.producer.adtType arm1 == Just m.nilCtor ->
              Just (m { skipCond = Just { cond, skipWhenTrue: true } })
          | Just m <- matchCall arm1
          , matchAnyListNil currentMod m.producer.adtMod m.producer.adtType def == Just m.nilCtor ->
              Just (m { skipCond = Just { cond, skipWhenTrue: false } })
        _ -> Nothing
      _ -> Nothing
