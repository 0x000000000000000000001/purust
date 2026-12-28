-- | Recognizers for Maybe/Either/ST/Try/Alt-join trees, stack-string eligibility, and balanced slab calls.
module Purust.CodeGen.Ir.AltJoin
  ( annotateScopedResult
  , isMaybeNothing
  , extractPeekImplCall
  , extractPopImplCall
  , extractPartialPeekCall
  , extractPartialPokeCall
  , effectResultType
  , isMaybeTagTest
  , extractTryImplCall
  , isEitherTagTest
  , matchAltJoinBody
  , checkAltJoinTree
  , extractStateValueBody
  , isSTType
  , unwrapEffectResultTy
  , isClassDictType
  , isPureClosedExpr
  , shouldUseStackStr
  , matchBalancedSlabCall
  , isKnownMonadRec
  , directSelfCallsOnly
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, directCallName, exprChildren, exprMentionsVar, extractDirectAbsParams, extractFoldStep2, freeVariables, getTyPrefix, inlineJoinThunk, isEffectNode, localIdentOf, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..))
import Purust.Opt.BalancedLoop (BalancedSlabPair)

annotateScopedResult :: ExprType -> NeutralExpr -> NeutralExpr
annotateScopedResult ty expr@(NeutralExpr syn) = case syn of
  Let ident level value body -> NeutralExpr (Let ident level value (annotateScopedResult ty body))
  LetRec level bindings body -> NeutralExpr (LetRec level bindings (annotateScopedResult ty body))
  Typed _ inner -> annotateScopedResult ty inner
  Syn.TypeApp inner argument -> NeutralExpr (Syn.TypeApp (annotateScopedResult ty inner) argument)
  _ -> NeutralExpr (Typed ty expr)

isMaybeNothing :: String -> NeutralExpr -> Boolean
isMaybeNothing currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
  _ -> directCallName currentMod expr == Just "Data_Maybe_Nothing"

extractPeekImplCall :: String -> NeutralExpr -> Maybe { idx :: NeutralExpr, arr :: NeutralExpr }
extractPeekImplCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedEffectApp fn [ justArg, nothingArg, idx, arr ])
    | directCallName currentMod fn == Just "Data_Array_ST_peekImpl"
    , directCallName currentMod justArg == Just "Data_Maybe_Just"
    , isMaybeNothing currentMod nothingArg ->
        Just { idx, arr }
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_ST_peek"
    , [ idx, arr ] <- NonEmptyArray.toArray args ->
        Just { idx, arr }
  _ -> Nothing

extractPopImplCall :: String -> NeutralExpr -> Maybe { arr :: NeutralExpr }
extractPopImplCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedEffectApp fn [ justArg, nothingArg, arr ])
    | directCallName currentMod fn == Just "Data_Array_ST_popImpl"
    , directCallName currentMod justArg == Just "Data_Maybe_Just"
    , isMaybeNothing currentMod nothingArg ->
        Just { arr }
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_ST_pop"
    , [ arr ] <- NonEmptyArray.toArray args ->
        Just { arr }
  _ -> Nothing

extractPartialPeekCall :: String -> NeutralExpr -> Maybe { idx :: NeutralExpr, arr :: NeutralExpr }
extractPartialPeekCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedEffectApp fn [ idx, arr ])
    | directCallName currentMod fn == Just "Data_Array_ST_Partial_peekImpl" ->
        Just { idx, arr }
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_ST_Partial_peek" ->
        case NonEmptyArray.toArray args of
          [ _, idx, arr ] -> Just { idx, arr }
          [ idx, arr ] -> Just { idx, arr }
          _ -> Nothing
  _ -> Nothing

extractPartialPokeCall :: String -> NeutralExpr -> Maybe { idx :: NeutralExpr, val :: NeutralExpr, arr :: NeutralExpr }
extractPartialPokeCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedEffectApp fn [ idx, val, arr ])
    | directCallName currentMod fn == Just "Data_Array_ST_Partial_pokeImpl" ->
        Just { idx, val, arr }
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_ST_Partial_poke" ->
        case NonEmptyArray.toArray args of
          [ _, idx, val, arr ] -> Just { idx, val, arr }
          [ idx, val, arr ] -> Just { idx, val, arr }
          _ -> Nothing
  _ -> Nothing

effectResultType :: ExprType -> ExprType
effectResultType = case _ of
  ForAll _ t -> effectResultType t
  CoreFn.TypeApp f args -> case unwrapType f of
    ADT n fqn _
      | n == "Effect" || n == "ST" || Array.last fqn == Just "Effect" || Array.last fqn == Just "ST" ->
          fromMaybe Any (Array.last args)
    _ -> effectResultType f
  ADT _ _ [ t ] -> t
  ADT n fqn [ _, t ]
    | n == "ST" || Array.last fqn == Just "ST" -> t
  _ -> Any

isMaybeTagTest :: String -> String -> NeutralExpr -> Boolean
isMaybeTagTest expectedCtor varName cond = case stripCodegenWrappers cond of
  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident ctor))) base)) ->
    ctor == expectedCtor && localVarName base == Just varName
  _ -> false

extractTryImplCall :: String -> NeutralExpr -> Maybe NeutralExpr
extractTryImplCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Effect_Exception_try"
    , [ action ] <- NonEmptyArray.toArray args -> Just action
  NeutralExpr (UncurriedApp fn [ action ])
    | directCallName currentMod fn == Just "Effect_Exception_try" -> Just action
  _ -> Nothing

isEitherTagTest :: String -> String -> NeutralExpr -> Boolean
isEitherTagTest ctorNm bName cond = case stripCodegenWrappers cond of
  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified (Just (ModuleName "Data.Either")) (Ident cn))) subj)) ->
    sanitizeIdent cn == ctorNm && localVarName subj == Just bName
  _ -> false

matchAltJoinBody :: String -> String -> NeutralExpr -> Maybe { okCtor :: String, failCtor :: String, fb :: NeutralExpr }
matchAltJoinBody currentMod name body = case stripCodegenWrappers body of
  NeutralExpr (Branch branches def) ->
    let
      modOf mbM = case mbM of
        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
        Nothing -> currentMod
      isTag m c cond = case stripCodegenWrappers cond of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) subj)) ->
          modOf mbM == m && sanitizeIdent cn == c && localVarName subj == Just name
        _ -> false
      isFail e = case stripCodegenWrappers e of
        NeutralExpr (Fail _) -> true
        _ -> false
      isOkIdentity m okC arm =
        localVarName arm == Just name || case stripCodegenWrappers arm of
          NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ inner ])
            | modOf mbM == m && sanitizeIdent cn == okC -> case stripCodegenWrappers inner of
                NeutralExpr (Accessor subj (GetCtorField _ _ _ (Ident cn2) _ 0)) ->
                  sanitizeIdent cn2 == okC && localVarName subj == Just name
                _ -> false
          _ -> false
      tryKind m okC failC = case NonEmptyArray.toArray branches of
        [ Pair c1 a1, Pair c2 a2 ] | isFail def ->
          if isTag m okC c1 && isOkIdentity m okC a1 && isTag m failC c2 && not (Set.member name (freeVariables a2)) then
            Just { okCtor: okC, failCtor: failC, fb: a2 }
          else if isTag m failC c1 && isTag m okC c2 && isOkIdentity m okC a2 && not (Set.member name (freeVariables a1)) then
            Just { okCtor: okC, failCtor: failC, fb: a1 }
          else Nothing
        [ Pair c1 a1 ] ->
          if isTag m okC c1 && isOkIdentity m okC a1 && not (Set.member name (freeVariables def)) then
            Just { okCtor: okC, failCtor: failC, fb: def }
          else if isTag m failC c1 && isOkIdentity m okC def && not (Set.member name (freeVariables a1)) then
            Just { okCtor: okC, failCtor: failC, fb: a1 }
          else Nothing
        _ -> Nothing
    in case tryKind "Data_Either" "Right" "Left" of
      Just hit -> Just hit
      Nothing -> tryKind "Data_Maybe" "Just" "Nothing"
  _ -> Nothing

checkAltJoinTree :: String -> String -> Int -> String -> String -> NeutralExpr -> Boolean
checkAltJoinTree currentMod loopName loopArity okCtor failCtor expr =
  case go expr of
    Just hasSelf -> hasSelf
    Nothing -> false
  where
  expectedMod = if okCtor == "Right" then "Data_Either" else "Data_Maybe"
  modOf mbM = case mbM of
    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
    Nothing -> currentMod
  callee e = case stripCodegenWrappers e of
    NeutralExpr (Var q@(Qualified _ (Ident n))) -> Just (getTyPrefix currentMod q <> sanitizeIdent n)
    NeutralExpr (Local (Just (Ident n)) _) -> Just (sanitizeIdent n)
    _ -> Nothing
  isSafePureFailArg e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> true
    NeutralExpr (Var _) -> true
    NeutralExpr (Lit (LitInt _)) -> true
    NeutralExpr (Lit (LitNumber _)) -> true
    NeutralExpr (Lit (LitBoolean _)) -> true
    NeutralExpr (Lit (LitChar _)) -> true
    NeutralExpr (Lit (LitString _)) -> true
    NeutralExpr (Accessor base _) -> isSafePureFailArg base
    NeutralExpr (PrimOp (Op1 _ a)) -> isSafePureFailArg a
    NeutralExpr (PrimOp (Op2 _ a b)) -> isSafePureFailArg a && isSafePureFailArg b
    NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.all (\(Tuple _ v) -> isSafePureFailArg v) fs
    _ -> false
  go e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) fs)
      | modOf mbM == expectedMod && sanitizeIdent cn == failCtor ->
          if Array.all (\(Tuple _ v) -> isSafePureFailArg v) fs then Just false else Nothing
      | modOf mbM == expectedMod && sanitizeIdent cn == okCtor -> Just false
      | otherwise -> Nothing
    NeutralExpr (App fn args)
      | callee fn == Just loopName && NonEmptyArray.length args == loopArity -> Just true
      | otherwise -> Nothing
    NeutralExpr (UncurriedApp fn args)
      | callee fn == Just loopName && Array.length args == loopArity -> Just true
      | otherwise -> Nothing
    NeutralExpr (Let mbId lvl _ b) ->
      let nm = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
      in if nm == loopName then Nothing else go b
    NeutralExpr (Branch bs def) -> do
      armRes <- traverse (\(Pair _ b) -> go b) (NonEmptyArray.toArray bs)
      defRes <- go def
      pure (defRes || Array.any identity armRes)
    NeutralExpr (Fail _) -> Just false
    _ -> Nothing

extractStateValueBody :: NeutralExpr -> Maybe { lets :: Array { name :: String, val :: NeutralExpr }, stateExpr :: NeutralExpr, valueExpr :: NeutralExpr }
extractStateValueBody = go []
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl v b) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in go (Array.snoc acc { name: nm, val: v }) b
    NeutralExpr (Lit (LitRecord props))
      | Array.length props == 2 -> do
          Prop _ stateExpr <- Array.find (\(Prop k _) -> k == "state") props
          Prop _ valueExpr <- Array.find (\(Prop k _) -> k == "value") props
          pure { lets: acc, stateExpr, valueExpr }
    _ -> Nothing

isSTType :: ExprType -> Boolean
isSTType ty = case unwrapType ty of
  ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] _ -> true
  _ -> false

unwrapEffectResultTy :: ExprType -> ExprType
unwrapEffectResultTy ty = case unwrapType ty of
  ADT _ [ "Control", "Monad", "ST", "Internal", "ST" ] [ _, t ] -> t
  ADT _ _ [ t ] -> t
  _ -> Any

isClassDictType :: Map.Map String (Array (Tuple String ExprType)) -> ExprType -> Boolean
isClassDictType globalClassFields ty = case unwrapType ty of
  ADT _ fqn _ ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        clsName = sanitizeIdent (fromMaybe "" (Array.last fqn))
    in Map.member (modName <> "_" <> clsName) globalClassFields
  _ -> false

isPureClosedExpr :: Map.Map String ExprType -> Set.Set String -> Map.Map String ExprType -> NeutralExpr -> Boolean
isPureClosedExpr aritiesMap allZeroArity bound root =
  let fvs = Array.fromFoldable (freeVariables root)
      closedVars = Array.all (\v -> not (Map.member v bound) && (Map.member v aritiesMap || Set.member v allZeroArity)) fvs
      noEffects (NeutralExpr syn) = case syn of
        EffectBind _ _ _ _ -> false
        PrimEffect _ -> false
        UncurriedEffectApp _ _ -> false
        LetRec _ _ _ -> false
        Fail _ -> false
        App f as -> noEffects f && Array.all noEffects (NonEmptyArray.toArray as)
        UncurriedApp f as -> noEffects f && Array.all noEffects as
        Accessor b _ -> noEffects b
        Update b ps -> noEffects b && Array.all (\(Prop _ v) -> noEffects v) ps
        CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> noEffects v) fs
        PrimOp (Op1 _ a) -> noEffects a
        PrimOp (Op2 _ a b) -> noEffects a && noEffects b
        Branch bs d -> Array.all (\(Pair c b) -> noEffects c && noEffects b) (NonEmptyArray.toArray bs) && noEffects d
        Let _ _ v b -> noEffects v && noEffects b
        Typed _ inner -> noEffects inner
        Syn.TypeApp inner _ -> noEffects inner
        EffectDefer inner -> noEffects inner
        EffectPure inner -> noEffects inner
        Lit (LitArray xs) -> Array.all noEffects xs
        Lit (LitRecord ps) -> Array.all (\(Prop _ v) -> noEffects v) ps
        Abs _ b -> noEffects b
        UncurriedAbs _ b -> noEffects b
        UncurriedEffectAbs _ _ -> false
        _ -> true
  in closedVars && noEffects root

shouldUseStackStr :: String -> Map.Map String ExprType -> Map.Map String (Set.Set Int) -> String -> NeutralExpr -> Boolean
shouldUseStackStr currentMod aritiesMap strFns name body =
  let checkFn mbExtracted fE = case mbExtracted of
        Just (Tuple ps b) -> not (Array.elem name ps) && capturedByClosure b
        Nothing -> exprMentionsVar name fE
      checkIntr = case _ of
        MapArray { fn: fE, arr: arE } -> capturedByClosure arE || checkFn (extractDirectAbsParams 1 fE) fE
        FilterArray { pred: fE, arr: arE } -> capturedByClosure arE || checkFn (extractDirectAbsParams 1 fE) fE
        MapMaybeArray { fn: fE, arr: arE } -> capturedByClosure arE || checkFn (extractDirectAbsParams 1 fE) fE
        ArrayBindArray { fn: fE, arr: arE } -> capturedByClosure arE || checkFn (extractDirectAbsParams 1 fE) fE
        FoldArray { fn: fE, init: iE, arr: arE } -> capturedByClosure iE || capturedByClosure arE || checkFn (extractFoldStep2 fE) fE
        _ -> false
      capturedByClosure e =
        if isEffectNode e then exprMentionsVar name e
        else case stripCodegenWrappers e of
          NeutralExpr (App aFn aArgs) ->
            let arr = NonEmptyArray.toArray aArgs
            in case arrayIntrinsicCall currentMod false aFn arr of
              Just intr@(MapArray _) -> checkIntr intr
              Just intr@(FilterArray _) -> checkIntr intr
              Just intr@(MapMaybeArray _) -> checkIntr intr
              Just intr@(ArrayBindArray _) -> checkIntr intr
              Just intr@(FoldArray _) -> checkIntr intr
              _ -> capturedByClosure aFn || Array.any capturedByClosure arr
          NeutralExpr (UncurriedApp aFn aArgs) ->
            case arrayIntrinsicCall currentMod false aFn aArgs of
              Just intr@(MapArray _) -> checkIntr intr
              Just intr@(FilterArray _) -> checkIntr intr
              Just intr@(MapMaybeArray _) -> checkIntr intr
              Just intr@(ArrayBindArray _) -> checkIntr intr
              Just intr@(FoldArray _) -> checkIntr intr
              _ -> capturedByClosure aFn || Array.any capturedByClosure aArgs
          NeutralExpr (Let mbId lvl v b) ->
            capturedByClosure v || (localIdentOf mbId lvl /= name && capturedByClosure b)
          NeutralExpr (Abs _ _) -> exprMentionsVar name e
          NeutralExpr (UncurriedAbs _ _) -> exprMentionsVar name e
          NeutralExpr (UncurriedEffectAbs _ _) -> exprMentionsVar name e
          NeutralExpr (LetRec _ _ _) -> exprMentionsVar name e
          _ -> Array.any capturedByClosure (exprChildren e)
  in if capturedByClosure body then false
     else if strVarIsBorrowSafe currentMod aritiesMap strFns Nothing name body then true
     else case stripCodegenWrappers body of
       NeutralExpr (Branch pairs def) ->
         let pArr = NonEmptyArray.toArray pairs
             condsBorrowSafe = Array.all (\(Pair c _) -> strVarIsBorrowSafe currentMod aritiesMap strFns Nothing name c) pArr
             someArmDiscards = not (Set.member name (freeVariables def))
               || Array.any (\(Pair _ b) -> not (Set.member name (freeVariables b))) pArr
         in condsBorrowSafe && someArmDiscards
       _ -> false

matchBalancedSlabCall
  :: Array BalancedSlabPair
  -> String
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe { pair :: BalancedSlabPair, builderScalarArgs :: Array NeutralExpr, consumerOtherArgs :: Array NeutralExpr }
matchBalancedSlabCall pairs currentMod fn argsArr = do
  guard (not (Array.null pairs))
  consName <- directCallName currentMod fn
  Array.findMap (\pair -> do
    guard (pair.consumer == consName)
    guard (Array.length argsArr == Array.length pair.consumerOtherArgTypes + 1)
    treeArg <- Array.index argsArr pair.consumerTreeArgIdx
    case stripCodegenWrappers treeArg of
      NeutralExpr (App bFn bArgs) -> do
        bName <- directCallName currentMod bFn
        guard (bName == pair.builder)
        let bArgsArr = NonEmptyArray.toArray bArgs
        guard (Array.length bArgsArr == Array.length pair.builderScalarArgTypes + 1)
        initTree <- Array.index bArgsArr pair.builderTreeArgIdx
        let isEmpty = case stripCodegenWrappers initTree of
              NeutralExpr (CtorSaturated _ _ (ProperName tn) (Ident cn) []) ->
                tn == pair.treeTypeName && cn == pair.emptyCtorName
              NeutralExpr (Var (Qualified _ (Ident cn))) -> cn == pair.emptyCtorName
              _ -> false
        guard isEmpty
        let builderScalarArgs = Array.mapMaybe (\(Tuple i a) -> if i == pair.builderTreeArgIdx then Nothing else Just a) (Array.mapWithIndex Tuple bArgsArr)
            consumerOtherArgs = Array.mapMaybe (\(Tuple i a) -> if i == pair.consumerTreeArgIdx then Nothing else Just a) (Array.mapWithIndex Tuple argsArr)
        pure { pair, builderScalarArgs, consumerOtherArgs }
      _ -> Nothing
  ) pairs

isKnownMonadRec :: String -> NeutralExpr -> Boolean
isKnownMonadRec currentMod expr = case directCallName currentMod expr of
  Just "Control_Monad_Rec_Class_monadRecEffect" -> true
  Just "Control_Monad_ST_Internal_monadRecST" -> true
  _ -> false

-- Only descend through forms whose printer preserves the worker context.
-- Closures, effects, aggregate literals and specialized traversals can reset
-- it. Those forms, partial applications and first-class references still need
-- a recursive Value binding, reconstructed for singleton function groups or
-- retained as a capture for other recursive groups.
directSelfCallsOnly :: String -> Int -> NeutralExpr -> Boolean
directSelfCallsOnly name arity = go
  where
  isSelf expr = case stripCodegenWrappers expr of
    NeutralExpr (Local (Just (Ident ident)) _) -> sanitizeIdent ident == name
    _ -> false

  go expr@(NeutralExpr syn)
    | isEffectNode expr = not (Set.member name (freeVariables expr))
    | otherwise = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    App fn args | isSelf fn && NonEmptyArray.length args == arity ->
      Array.all go (NonEmptyArray.toArray args)
    App fn args -> go fn && Array.all go (NonEmptyArray.toArray args)
    UncurriedApp fn args | isSelf fn && Array.length args == arity -> Array.all go args
    UncurriedApp fn args -> go fn && Array.all go args
    Branch _ _ -> Array.all go (Array.fromFoldable syn)
    Let mbId lvl value body ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in case inlineJoinThunk nm value body of
        Just inlined -> go inlined
        Nothing -> go value && (nm == name || go body)
    CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> go v) fs
    Accessor base _ -> go base
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 OpArrayIndex _ _) -> not (Set.member name (freeVariables expr))
    PrimOp (Op2 _ a b) -> go a && go b
    _ -> not (Set.member name (freeVariables expr))
