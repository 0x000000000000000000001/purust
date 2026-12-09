-- | Pure IR analyses: throw/purity checks, loop variance, invariant hoisting, and scalar record queries.
module Purust.CodeGen.IrAnalysis
  ( uniqueRecordShapeForField
  , continuesLoop
  , paramIsInvariantInSelfCalls
  , loopInt32Vars
  , argLoopContext
  , selectInt32LoopVars
  , wrapInt32LoopBodies
  , smallAdditiveModFactor
  , emitFastRemEuclidI32
  , bindOwnedFields
  , ownedFieldsPattern
  , copyScalarType
  , directNowEffectCall
  , directUncurriedEffectCall
  , stripEffectWrappers
  , stripEffectLambda
  , varyingLoopParams
  , resolveCountedOffsetWith
  , resolveCountedOffset
  , countedUsizeExpr
  , replaceJustField
  , extractFusedPeekBranch
  , replaceEitherField
  , extractFusedTryBranch
  , allNonRecLeavesHaveCtor
  , canHitFailCtor
  , extractFusedPeekLet
  , extractFusedPeekBranchGuarded
  , isEffectType
  , isEffectOrSTType
  , expandSmallDirectEffCalls
  , mergePayload
  , evalEffectCode
  , tailRecEffectCall
  , extractTailRecCallback
  , matchFusedOptCall
  , extractTupleCtorArgs
  , computeLocalCtorHelpers
  , matchUnboxedAdtCtorExpr
  , onlyCtorFieldOrTagReads
  , varUsesTagOrField
  , matchUnboxedVarAccess
  , unboxedAccessFieldTy
  , computeLocalRecordHelpers
  , analyzeTcoScalarRecordParam
  , disjointTupleMoveVars
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendEffect(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.OwnedFields (OwnedFields)
import Purust.RecordLayouts (TypedRecordLayouts, fieldKindBoxExpr, fieldKindExprType, lookupRecordFieldKind)
import Purust.DataLayout (ValueEnums, isValueEnum)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (StackUnboxedCtor, StackUnboxedAdt, UnboxedRetKind(..), CountedOffset, CountedLoopBounds, DirectEffFnInfo, LoopContext, PayloadGuess(..), FusedOptCall(..))
import Purust.CodeGen.TypeRepr (recordStructName, closedRecordStruct, unwrapType, exprMentionsVar, extractAllArgTypes, extractAbsParams, getTyPrefix, exprChildren, boundNames, stripCodegenWrappers, directCallName, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent)
import Purust.CodeGen.IrCore (exprSizeWithin, bodyUsesInt32Ops, unsafeInt32Vars, bodyTooLargeOrNestedForInt32, isMaybeTagTest, isEitherTagTest, isSTType, isKnownMonadRec, inferTypeExpr, dedupArgs, substLocalVar)

uniqueRecordShapeForField :: Map.Map String String -> Set.Set String -> String -> Maybe { structName :: String }
uniqueRecordShapeForField renames knownShapes prop =
  let matching = Array.filter (\shapeKey -> Array.elem prop (String.split (Pattern ",") shapeKey)) (Array.fromFoldable knownShapes)
  in case matching of
    [ shapeKey ] ->
      let labels = String.split (Pattern ",") shapeKey
          structName = recordStructName renames labels
      in if structName /= "Record_a" then Just { structName } else Nothing
    _ -> Nothing

continuesLoop :: String -> Maybe LoopContext -> NeutralExpr -> Boolean
continuesLoop currentMod mbLoop = go
  where
  callee (NeutralExpr (Typed _ inner)) = callee inner
  callee (NeutralExpr (Syn.TypeApp inner _)) = callee inner
  callee (NeutralExpr (Var qualified@(Qualified _ (Ident name)))) =
    Just (getTyPrefix currentMod qualified <> sanitizeIdent name)
  callee (NeutralExpr (Local (Just (Ident name)) _)) = Just (sanitizeIdent name)
  callee _ = Nothing

  go (NeutralExpr syntax) = case syntax of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    EffectDefer inner -> go inner
    Let _ _ _ body -> go body
    LetRec _ _ body -> go body
    Branch branches fallback -> go fallback && Array.all (\(Pair _ body) -> go body) (NonEmptyArray.toArray branches)
    App fn args -> case mbLoop, callee fn of
      Just loop, Just name -> loop.tco && name == loop.name && NonEmptyArray.length args == Array.length loop.params
      _, _ -> false
    UncurriedApp fn args -> case mbLoop, callee fn of
      Just loop, Just name -> loop.tco && name == loop.name && Array.length args == Array.length loop.params
      _, _ -> false
    _ -> false

paramIsInvariantInSelfCalls :: String -> String -> Int -> String -> NeutralExpr -> Boolean
paramIsInvariantInSelfCalls currentMod fnName pIdx pName = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (App fn args)
      | directCallName currentMod fn == Just fnName || localVarName fn == Just fnName ->
          let argsArr = NonEmptyArray.toArray args
              okArg = case Array.index argsArr pIdx of
                Just a -> localVarName a == Just pName
                Nothing -> true
          in okArg && Array.all go argsArr
    NeutralExpr (UncurriedApp fn args)
      | directCallName currentMod fn == Just fnName || localVarName fn == Just fnName ->
          let okArg = case Array.index args pIdx of
                Just a -> localVarName a == Just pName
                Nothing -> true
          in okArg && Array.all go args
    _ -> Array.all go (exprChildren e)

loopInt32Vars :: Maybe LoopContext -> Set.Set String
loopInt32Vars = case _ of
  Just l -> l.int32Vars
  Nothing -> Set.empty

-- The same loop context with the tail-call rewrite disabled. Index reads still
-- see the borrowed array view and narrowed `i32` loop variables.
argLoopContext :: Maybe LoopContext -> Maybe LoopContext
argLoopContext = map \loop -> loop { tco = false }

selectInt32LoopVars
  :: String
  -> String
  -> Array (Tuple String ExprType)
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Array String
selectInt32LoopVars currentMod loopName paramPairs capPairs body =
  if bodyTooLargeOrNestedForInt32 body || not (bodyUsesInt32Ops currentMod body) then []
  else
    let shadowed = boundNames body
        unsafe = unsafeInt32Vars currentMod loopName body
        isCandidate (Tuple nm ty) =
          let san = sanitizeIdent nm
          in san /= "_"
            && unwrapType ty == Int
            && not (Set.member san shadowed)
            && not (Set.member san unsafe)
        allVars = Array.nub (Array.mapMaybe (\p@(Tuple nm _) -> if isCandidate p then Just (sanitizeIdent nm) else Nothing) (capPairs <> paramPairs))
        hasIntParam = Array.any isCandidate paramPairs
    in if hasIntParam then allVars else []

wrapInt32LoopBodies :: Array String -> String -> String -> String
wrapInt32LoopBodies i32Names i32Block i64Block =
  if Array.null i32Names then
    i64Block
  else
    let guardCond = String.joinWith " && " (map (\v -> "((" <> v <> " as i32) as i64) == " <> v) i32Names)
        narrowDecls = String.joinWith "\n            " (map (\v -> "let mut " <> v <> ": i32 = " <> v <> " as i32;") i32Names)
    in "if " <> guardCond <> " {\n            " <> narrowDecls <> "\n            " <> i32Block <> "\n        } else {\n            " <> i64Block <> "\n        }"

-- | Upper bound on constant multiplicative factor inside an additive/subtractive
-- | modular reduction LHS (`a + b`, `a * 3 + b`, etc.). Returns `Nothing` for
-- | non-additive expressions, dynamic products, or constant factors > 5.
smallAdditiveModFactor :: NeutralExpr -> Maybe Int
smallAdditiveModFactor expr =
  let litAbs e = case stripCodegenWrappers e of
        NeutralExpr (Lit (LitInt n)) -> Just (if n == bottom then 100 else if n < 0 then -n else n)
        _ -> Nothing
      go e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) l r)) ->
          max <$> go l <*> go r
        NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) l r)) ->
          max <$> go l <*> go r
        NeutralExpr (PrimOp (Op1 OpIntNegate x)) ->
          go x
        NeutralExpr (PrimOp (Op2 (OpIntNum OpMultiply) l r)) ->
          case litAbs l, litAbs r of
            Just n, _ | n <= 5 -> do
              m <- go r
              let p = if m == 0 then n else n * m
              if p <= 5 then Just p else Nothing
            _, Just n | n <= 5 -> do
              m <- go l
              let p = if m == 0 then n else n * m
              if p <= 5 then Just p else Nothing
            _, _ -> Nothing
        _ -> Just 0
  in case stripCodegenWrappers expr of
    NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) _ _)) -> go expr
    NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) _ _)) -> go expr
    _ -> Nothing

-- | Emit exact i32 Euclidean remainder by positive constant `k` with a
-- | branchless conditional-subtract fast path for small-range additive
-- | modular accumulations, falling back to `rem_euclid` for out-of-range
-- | or negative values.
emitFastRemEuclidI32 :: NeutralExpr -> Int -> String -> String
emitFastRemEuclidI32 lhs k xCode =
  if k < 256 then "(" <> xCode <> ").rem_euclid(" <> show k <> "_i32)"
  else case smallAdditiveModFactor lhs of
    Just 0 | k <= 1073741823 ->
      "{ let __rm_x: i32 = " <> xCode <> "; if (__rm_x as u32) < " <> show (2 * k) <> "_u32 { let __rm_d = __rm_x.wrapping_sub(" <> show k <> "_i32); if __rm_d >= 0 { __rm_d } else { __rm_x } } else { purust_core::rem_euclid_i32_slow(__rm_x, " <> show k <> "_i32) } }"
    Just m | m >= 1 && m <= 5 && k <= 536870911 ->
      "{ let __rm_x: i32 = " <> xCode <> "; if (__rm_x as u32) < " <> show (4 * k) <> "_u32 { let __rm_d2 = __rm_x.wrapping_sub(" <> show (2 * k) <> "_i32); let __rm_t = if __rm_d2 >= 0 { __rm_d2 } else { __rm_x }; let __rm_d1 = __rm_t.wrapping_sub(" <> show k <> "_i32); if __rm_d1 >= 0 { __rm_d1 } else { __rm_t } } else { purust_core::rem_euclid_i32_slow(__rm_x, " <> show k <> "_i32) } }"
    _ -> "(" <> xCode <> ").rem_euclid(" <> show k <> "_i32)"

bindOwnedFields :: OwnedFields -> Map.Map String ExprType -> Map.Map String ExprType
bindOwnedFields fields bound = Array.foldl (\acc (Tuple name ty) -> Map.insert name ty acc)
  bound (Array.zip fields.names fields.types)

ownedFieldsPattern :: OwnedFields -> String
ownedFieldsPattern fields = fields.constructor <> "(" <> String.joinWith ", " (map ("mut " <> _) fields.names) <> ")"

copyScalarType :: ValueEnums -> String -> ExprType -> Boolean
copyScalarType enums current ty = case unwrapType ty of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  ADT _ fqn _ -> case Array.last fqn of
    Just name -> isValueEnum enums (if Array.length fqn < 2 then current else String.joinWith "_" (Array.dropEnd 1 fqn)) name
    Nothing -> false
  _ -> false

directNowEffectCall :: Map String { cellVar :: String, isST :: Boolean } -> String -> NeutralExpr -> Array NeutralExpr -> Maybe { target :: String, paramTypes :: Maybe (Array ExprType), borrowLast :: Boolean, hoistedCell :: Maybe String }
directNowEffectCall hoistedRefs currentMod fn args = do
  name <- directCallName currentMod fn
  let stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
      refPrefix = if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::"
      arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
      exnPrefix = if currentMod == "Effect_Exception" then "crate::" else "Purs_Effect_Exception::"
      objPrefix = if currentMod == "Foreign_Object" then "crate::" else "Purs_Foreign_Object::"
      objStPrefix = if currentMod == "Foreign_Object_ST" then "crate::" else "Purs_Foreign_Object_ST::"
      stObjTy = ADT "STObject" [ "Foreign", "Object", "ST", "STObject" ] []
      fn1Any = Func [ Any ] Any
      owned target paramTypes = Just { target, paramTypes, borrowLast: false, hoistedCell: Nothing }
      borrowed target paramTypes = Just { target, paramTypes, borrowLast: true, hoistedCell: Nothing }
      refCall isST baseName paramTypes =
        let prefix = if isST then stPrefix else refPrefix
            hoisted = case Array.last args >>= localVarName of
              Just nm -> case Map.lookup nm hoistedRefs of
                Just h | h.isST == isST -> Just h.cellVar
                _ -> Nothing
              Nothing -> Nothing
        in case hoisted of
          Just cellVar -> Just { target: prefix <> baseName <> "_cell_now", paramTypes, borrowLast: true, hoistedCell: Just cellVar }
          Nothing -> Just { target: prefix <> baseName <> "_ref_now", paramTypes, borrowLast: true, hoistedCell: Nothing }
  case name, Array.length args of
    "Control_Monad_ST_Internal_new", 1 -> owned (stPrefix <> "Control_Monad_ST_Internal_new_now") Nothing
    "Control_Monad_ST_Internal_read", 1 -> refCall true "Control_Monad_ST_Internal_read" Nothing
    "Control_Monad_ST_Internal_write", 2 -> refCall true "Control_Monad_ST_Internal_write" Nothing
    "Control_Monad_ST_Internal_modifyImpl", 2 -> owned (stPrefix <> "Control_Monad_ST_Internal_modifyImpl_now") (Just [ fn1Any, Any ])
    "Effect_Ref__new", 1 -> owned (refPrefix <> "Effect_Ref__new_now") Nothing
    "Effect_Ref_new", 1 -> owned (refPrefix <> "Effect_Ref__new_now") Nothing
    "Effect_Ref_read", 1 -> refCall false "Effect_Ref_read" Nothing
    "Effect_Ref_write", 2 -> refCall false "Effect_Ref_write" Nothing
    "Effect_Ref_modifyImpl", 2 -> owned (refPrefix <> "Effect_Ref_modifyImpl_now") (Just [ fn1Any, Any ])
    "Effect_Exception_throwException", 1 -> owned (exnPrefix <> "Effect_Exception_throwException_now") (Just [ Any ])
    "Effect_Exception_catchException", 2 -> owned (exnPrefix <> "Effect_Exception_catchException_now") (Just [ fn1Any, Any ])
    "Foreign_Object__copyST", 1 -> owned (objPrefix <> "Foreign_Object__copyST_now") (Just [ Any ])
    "Foreign_Object_thawST", 1 -> owned (objPrefix <> "Foreign_Object__copyST_now") (Just [ Any ])
    "Foreign_Object_freezeST", 1 -> owned (objPrefix <> "Foreign_Object__copyST_now") (Just [ Any ])
    "Foreign_Object_ST_poke", 3 -> owned (objStPrefix <> "Foreign_Object_ST_poke_now") (Just [ String, Any, stObjTy ])
    "Foreign_Object_ST_delete", 2 -> owned (objStPrefix <> "Foreign_Object_ST_delete_now") (Just [ String, stObjTy ])
    "Foreign_Object_ST_peekImpl", 4 -> owned (objStPrefix <> "Foreign_Object_ST_peekImpl_now") (Just [ fn1Any, Any, String, stObjTy ])
    "Data_Array_ST_unsafeFreeze", 1 -> owned (arrStPrefix <> "Data_Array_ST_unsafeFreeze_now") Nothing
    "Data_Array_ST_unsafeThaw", 1 -> owned (arrStPrefix <> "Data_Array_ST_unsafeThaw_now") Nothing
    "Data_Array_ST_freeze", 1 -> owned (arrStPrefix <> "Data_Array_ST_freeze_now") Nothing
    "Data_Array_ST_thaw", 1 -> owned (arrStPrefix <> "Data_Array_ST_thaw_now") Nothing
    "Data_Array_ST_clone", 1 -> owned (arrStPrefix <> "Data_Array_ST_clone_now") Nothing
    "Data_Array_ST_length", 1 -> owned (arrStPrefix <> "Data_Array_ST_length_now") Nothing
    "Data_Array_ST_poke", 3 -> borrowed (arrStPrefix <> "Data_Array_ST_poke_ref_now") (Just [ Int, Any, Any ])
    "Data_Array_ST_push", 2 -> borrowed (arrStPrefix <> "Data_Array_ST_push_ref_now") Nothing
    "Data_Array_ST_pushAll", 2 -> owned (arrStPrefix <> "Data_Array_ST_pushAll_now") Nothing
    "Data_Array_ST_splice", 4 -> owned (arrStPrefix <> "Data_Array_ST_splice_now") (Just [ Int, Int, Any, Any ])
    _, _ -> Nothing

directUncurriedEffectCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { target :: String, paramTypes :: Maybe (Array ExprType), borrowLast :: Boolean }
directUncurriedEffectCall currentMod fn args = do
  name <- directCallName currentMod fn
  let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
      owned target paramTypes = Just { target, paramTypes, borrowLast: false }
      borrowed target paramTypes = Just { target, paramTypes, borrowLast: true }
  case name, Array.length args of
    "Data_Array_ST_new", 0 -> owned (arrStPrefix <> "Data_Array_ST_new_now") Nothing
    "Data_Array_ST_unsafeFreezeImpl", 1 -> owned (arrStPrefix <> "Data_Array_ST_unsafeFreeze_now") Nothing
    "Data_Array_ST_unsafeThawImpl", 1 -> owned (arrStPrefix <> "Data_Array_ST_unsafeThaw_now") Nothing
    "Data_Array_ST_freezeImpl", 1 -> owned (arrStPrefix <> "Data_Array_ST_freeze_now") Nothing
    "Data_Array_ST_thawImpl", 1 -> owned (arrStPrefix <> "Data_Array_ST_thaw_now") Nothing
    "Data_Array_ST_cloneImpl", 1 -> owned (arrStPrefix <> "Data_Array_ST_clone_now") Nothing
    "Data_Array_ST_lengthImpl", 1 -> borrowed (arrStPrefix <> "Data_Array_ST_length_ref_now") Nothing
    "Data_Array_ST_pokeImpl", 3 -> borrowed (arrStPrefix <> "Data_Array_ST_poke_ref_now") (Just [ Int, Any, Any ])
    "Data_Array_ST_pushImpl", 2 -> borrowed (arrStPrefix <> "Data_Array_ST_push_ref_now") Nothing
    "Data_Array_ST_pushAllImpl", 2 -> owned (arrStPrefix <> "Data_Array_ST_pushAll_now") Nothing
    "Data_Array_ST_spliceImpl", 4 -> owned (arrStPrefix <> "Data_Array_ST_splice_now") (Just [ Int, Int, Any, Any ])
    _, _ -> Nothing

stripEffectWrappers :: NeutralExpr -> NeutralExpr
stripEffectWrappers e@(NeutralExpr syntax) = case syntax of
  EffectDefer inner -> stripEffectWrappers inner
  Typed _ inner -> stripEffectWrappers inner
  Syn.TypeApp inner _ -> stripEffectWrappers inner
  _ -> e

stripEffectLambda :: NeutralExpr -> NeutralExpr
stripEffectLambda e@(NeutralExpr syntax) = case syntax of
  EffectDefer inner -> stripEffectLambda inner
  Abs _ inner -> stripEffectLambda inner
  UncurriedEffectAbs _ inner -> stripEffectLambda inner
  Let ident l v innerBody -> NeutralExpr (Let ident l v (stripEffectLambda innerBody))
  LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripEffectLambda innerBody))
  Typed ty inner -> NeutralExpr (Typed ty (stripEffectLambda inner))
  _ -> e

varyingLoopParams :: String -> String -> Array String -> NeutralExpr -> Set.Set String
varyingLoopParams currentMod loopName params rootBody =
  let
    sanParams = map sanitizeIdent params
    go e@(NeutralExpr syn) = case syn of
      App fn args
        | directCallName currentMod fn == Just loopName || localVarName fn == Just loopName ->
            let argsArr = NonEmptyArray.toArray args
                here = Set.fromFoldable $ Array.mapMaybe (\(Tuple i p) ->
                  if p == "_" then Nothing
                  else if (Array.index argsArr i >>= localVarName) == Just p then Nothing
                  else Just p
                ) (Array.mapWithIndex Tuple sanParams)
            in Array.foldl (\s a -> Set.union s (go a)) here argsArr
      UncurriedApp fn args
        | directCallName currentMod fn == Just loopName || localVarName fn == Just loopName ->
            let here = Set.fromFoldable $ Array.mapMaybe (\(Tuple i p) ->
                  if p == "_" then Nothing
                  else if (Array.index args i >>= localVarName) == Just p then Nothing
                  else Just p
                ) (Array.mapWithIndex Tuple sanParams)
            in Array.foldl (\s a -> Set.union s (go a)) here args
      _ -> Array.foldl (\s ch -> Set.union s (go ch)) Set.empty (exprChildren e)
  in go rootBody

resolveCountedOffsetWith :: String -> Set.Set String -> Map.Map String CountedOffset -> NeutralExpr -> Maybe CountedOffset
resolveCountedOffsetWith idxVar invariantIntVars idxAliases expr =
  let checkRange n = if n >= (-4) && n <= 4 then Just n else Nothing
      go e = case stripCodegenWrappers e of
        NeutralExpr (Local _ _) -> case localVarName e of
          Just nm | nm == idxVar -> Just { base: Nothing, off: 0 }
          Just nm -> Map.lookup nm idxAliases
          Nothing -> Nothing
        NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
          case go a, stripCodegenWrappers b of
            Just ra, NeutralExpr (Lit (LitInt k)) -> map (\o -> ra { off = o }) (checkRange (ra.off + k))
            Just ra, _ | isNothing ra.base -> case localVarName b of
              Just bv | Set.member bv invariantIntVars -> Just (ra { base = Just bv })
              _ -> Nothing
            _, _ -> case stripCodegenWrappers a, go b of
              NeutralExpr (Lit (LitInt k)), Just rb -> map (\o -> rb { off = o }) (checkRange (k + rb.off))
              _, Just rb | isNothing rb.base -> case localVarName a of
                Just bv | Set.member bv invariantIntVars -> Just (rb { base = Just bv })
                _ -> Nothing
              _, _ -> Nothing
        NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) ->
          case go a, stripCodegenWrappers b of
            Just ra, NeutralExpr (Lit (LitInt k)) -> map (\o -> ra { off = o }) (checkRange (ra.off - k))
            _, _ -> Nothing
        _ -> Nothing
  in go expr

resolveCountedOffset :: CountedLoopBounds -> NeutralExpr -> Maybe CountedOffset
resolveCountedOffset clb = resolveCountedOffsetWith clb.idxVar clb.invariantIntVars clb.idxAliases

countedUsizeExpr :: CountedLoopBounds -> Int -> String
countedUsizeExpr clb off
  | off == 0 = clb.usizeVar
  | off > 0 = clb.usizeVar <> " + " <> show off
  | otherwise = clb.usizeVar <> " - " <> show (-off)

replaceJustField :: String -> String -> NeutralExpr -> Maybe NeutralExpr
replaceJustField targetVar replacementVar = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  go (NeutralExpr syntax) = case syntax of
    Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0)
      | localVarName base == Just targetVar ->
          Just (NeutralExpr (Local (Just (Ident replacementVar)) (Level (-1))))
    Local mbId lvl ->
      if identNameOf mbId lvl == targetVar then Nothing
      else Just (NeutralExpr (Local mbId lvl))
    Var q -> Just (NeutralExpr (Var q))
    Lit lit -> case lit of
      LitArray xs -> NeutralExpr <<< Lit <<< LitArray <$> traverse go xs
      LitRecord ps -> NeutralExpr <<< Lit <<< LitRecord <$> traverse (\(Prop k v) -> Prop k <$> go v) ps
      _ -> Just (NeutralExpr (Lit lit))
    App fn args -> (\f as -> NeutralExpr (App f as)) <$> go fn <*> traverse go args
    UncurriedApp fn args -> (\f as -> NeutralExpr (UncurriedApp f as)) <$> go fn <*> traverse go args
    UncurriedEffectApp fn args -> (\f as -> NeutralExpr (UncurriedEffectApp f as)) <$> go fn <*> traverse go args
    Accessor base acc -> (\b -> NeutralExpr (Accessor b acc)) <$> go base
    Update base props -> (\b ps -> NeutralExpr (Update b ps)) <$> go base <*> traverse (\(Prop k v) -> Prop k <$> go v) props
    CtorSaturated q ct tn cn fields ->
      (\fs -> NeutralExpr (CtorSaturated q ct tn cn fs)) <$> traverse (\(Tuple k v) -> Tuple k <$> go v) fields
    CtorDef ct tn cn fields -> Just (NeutralExpr (CtorDef ct tn cn fields))
    PrimOp op -> case op of
      Op1 op1 a -> (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) <$> go a
      Op2 op2 a b -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> go a <*> go b
    PrimEffect eff -> case eff of
      EffectRefNew a -> (\a' -> NeutralExpr (PrimEffect (EffectRefNew a'))) <$> go a
      EffectRefRead a -> (\a' -> NeutralExpr (PrimEffect (EffectRefRead a'))) <$> go a
      EffectRefWrite a b -> (\a' b' -> NeutralExpr (PrimEffect (EffectRefWrite a' b'))) <$> go a <*> go b
    PrimUndefined -> Just (NeutralExpr PrimUndefined)
    Branch branches def ->
      (\bs d -> NeutralExpr (Branch bs d)) <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) branches <*> go def
    Fail msg -> Just (NeutralExpr (Fail msg))
    Typed ty inner -> NeutralExpr <<< Typed ty <$> go inner
    Syn.TypeApp inner tys -> (\i -> NeutralExpr (Syn.TypeApp i tys)) <$> go inner
    EffectDefer inner -> NeutralExpr <<< EffectDefer <$> go inner
    EffectPure inner -> NeutralExpr <<< EffectPure <$> go inner
    EffectBind mbId lvl v b -> do
      v' <- go v
      let bName = identNameOf mbId lvl
      b' <- if bName == targetVar then Just b else go b
      pure (NeutralExpr (EffectBind mbId lvl v' b'))
    Let mbId lvl v b -> do
      v' <- go v
      let bName = identNameOf mbId lvl
      b' <- if bName == targetVar then Just b else go b
      pure (NeutralExpr (Let mbId lvl v' b'))
    LetRec lvl binds b ->
      if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) (NonEmptyArray.toArray binds) then
        Just (NeutralExpr (LetRec lvl binds b))
      else
        (\bs b' -> NeutralExpr (LetRec lvl bs b')) <$> traverse (\(Tuple i v) -> Tuple i <$> go v) binds <*> go b
    Abs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) (NonEmptyArray.toArray params) then
        Just (NeutralExpr (Abs params b))
      else NeutralExpr <<< Abs params <$> go b
    UncurriedAbs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) params then
        Just (NeutralExpr (UncurriedAbs params b))
      else NeutralExpr <<< UncurriedAbs params <$> go b
    UncurriedEffectAbs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) params then
        Just (NeutralExpr (UncurriedEffectAbs params b))
      else NeutralExpr <<< UncurriedEffectAbs params <$> go b

extractFusedPeekBranch :: String -> String -> NeutralExpr -> Maybe { justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedPeekBranch bName fieldVar cont =
  let
    nothingCtor = NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing")) CoreFn.SumType (ProperName "Maybe") (Ident "Nothing") [])
    resolveNothingArm arm =
      if not (exprMentionsVar bName arm) then Just arm
      else if localVarName arm == Just bName then Just nothingCtor
      else Nothing
  in case stripCodegenWrappers cont of
  NeutralExpr (EffectPure inner) ->
    map (\r -> { justArm: NeutralExpr (EffectPure r.justArm), nothingArm: NeutralExpr (EffectPure r.nothingArm) })
      (extractFusedPeekBranch bName fieldVar inner)
  NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
    [ Pair c1 a1, Pair c2 a2 ]
      | isMaybeTagTest "Just" bName c1 && isMaybeTagTest "Nothing" bName c2 -> do
          justArm <- replaceJustField bName fieldVar a1
          nothingArm <- resolveNothingArm a2
          pure { justArm, nothingArm }
      | isMaybeTagTest "Nothing" bName c1 && isMaybeTagTest "Just" bName c2 -> do
          justArm <- replaceJustField bName fieldVar a2
          nothingArm <- resolveNothingArm a1
          pure { justArm, nothingArm }
    [ Pair c1 a1 ]
      | isMaybeTagTest "Just" bName c1 -> do
          justArm <- replaceJustField bName fieldVar a1
          nothingArm <- resolveNothingArm def
          pure { justArm, nothingArm }
      | isMaybeTagTest "Nothing" bName c1 -> do
          justArm <- replaceJustField bName fieldVar def
          nothingArm <- resolveNothingArm a1
          pure { justArm, nothingArm }
      | NeutralExpr (PrimOp (Op2 OpBooleanAnd tagTest guardCond)) <- stripCodegenWrappers c1
      , isMaybeTagTest "Just" bName tagTest
      , exprSizeWithin 32 def -> do
          guardRewritten <- replaceJustField bName fieldVar guardCond
          a1Rewritten <- replaceJustField bName fieldVar a1
          nothingArm <- resolveNothingArm def
          pure { justArm: NeutralExpr (Branch (NonEmptyArray.singleton (Pair guardRewritten a1Rewritten)) nothingArm), nothingArm }
    _ -> Nothing
  _ -> Nothing

replaceEitherField :: String -> String -> String -> NeutralExpr -> Maybe NeutralExpr
replaceEitherField ctorNm bName fieldVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn)
    | not (exprMentionsVar bName e) = Just e
    | otherwise = case syn of
        Accessor subj (GetCtorField _ _ (ProperName "Either") (Ident cn) _ 0)
          | sanitizeIdent cn == ctorNm && localVarName subj == Just bName ->
              Just (NeutralExpr (Local (Just (Ident fieldVar)) (Level (-952))))
        Local mbId lvl
          | identOf mbId lvl == bName -> Nothing
          | otherwise -> Just e
        Typed ty inner -> map (NeutralExpr <<< Typed ty) (go inner)
        Syn.TypeApp inner t -> map (\i -> NeutralExpr (Syn.TypeApp i t)) (go inner)
        Accessor base acc -> map (\b -> NeutralExpr (Accessor b acc)) (go base)
        Update base props -> do
          b' <- go base
          ps' <- traverse (\(Prop k v) -> map (Prop k) (go v)) props
          pure (NeutralExpr (Update b' ps'))
        App fn args -> NeutralExpr <$> (App <$> go fn <*> traverse go args)
        UncurriedApp fn args -> NeutralExpr <$> (UncurriedApp <$> go fn <*> traverse go args)
        UncurriedEffectApp fn args -> NeutralExpr <$> (UncurriedEffectApp <$> go fn <*> traverse go args)
        CtorSaturated q ct tn cn fs ->
          map (NeutralExpr <<< CtorSaturated q ct tn cn) (traverse (\(Tuple k v) -> map (Tuple k) (go v)) fs)
        PrimOp (Op1 op a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op a'))) (go a)
        PrimOp (Op2 op a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> go a <*> go b
        PrimEffect pe -> map (NeutralExpr <<< PrimEffect) (traverse go pe)
        Lit (LitArray xs) -> map (NeutralExpr <<< Lit <<< LitArray) (traverse go xs)
        Lit (LitRecord ps) -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (go v)) ps)
        Branch bs def -> do
          bs' <- traverse (\(Pair c b) -> Pair <$> go c <*> go b) bs
          def' <- go def
          pure (NeutralExpr (Branch bs' def'))
        Let mbId lvl v b -> do
          v' <- go v
          b' <- if identOf mbId lvl == bName then Just b else go b
          pure (NeutralExpr (Let mbId lvl v' b'))
        EffectBind mbId lvl v b -> do
          v' <- go v
          b' <- if identOf mbId lvl == bName then Just b else go b
          pure (NeutralExpr (EffectBind mbId lvl v' b'))
        EffectPure v -> map (NeutralExpr <<< EffectPure) (go v)
        EffectDefer v -> map (NeutralExpr <<< EffectDefer) (go v)
        Abs ps b ->
          if Array.any (\(Tuple m l) -> identOf m l == bName) (NonEmptyArray.toArray ps) then Just e
          else map (NeutralExpr <<< Abs ps) (go b)
        UncurriedAbs ps b ->
          if Array.any (\(Tuple m l) -> identOf m l == bName) ps then Just e
          else map (NeutralExpr <<< UncurriedAbs ps) (go b)
        UncurriedEffectAbs ps b ->
          if Array.any (\(Tuple m l) -> identOf m l == bName) ps then Just e
          else map (NeutralExpr <<< UncurriedEffectAbs ps) (go b)
        _ -> Nothing

extractFusedTryBranch :: String -> String -> String -> NeutralExpr -> Maybe { rightArm :: NeutralExpr, leftArm :: NeutralExpr }
extractFusedTryBranch bName rightVar leftVar cont = case stripCodegenWrappers cont of
  NeutralExpr (EffectPure inner) ->
    map (\r -> { rightArm: NeutralExpr (EffectPure r.rightArm), leftArm: NeutralExpr (EffectPure r.leftArm) })
      (extractFusedTryBranch bName rightVar leftVar inner)
  NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
    [ Pair c1 a1, Pair c2 a2 ]
      | isEitherTagTest "Right" bName c1 && isEitherTagTest "Left" bName c2 -> do
          rightArm <- replaceEitherField "Right" bName rightVar a1
          leftArm <- replaceEitherField "Left" bName leftVar a2
          pure { rightArm, leftArm }
      | isEitherTagTest "Left" bName c1 && isEitherTagTest "Right" bName c2 -> do
          rightArm <- replaceEitherField "Right" bName rightVar a2
          leftArm <- replaceEitherField "Left" bName leftVar a1
          pure { rightArm, leftArm }
    [ Pair c1 a1 ]
      | isEitherTagTest "Right" bName c1 -> do
          rightArm <- replaceEitherField "Right" bName rightVar a1
          leftArm <- replaceEitherField "Left" bName leftVar def
          pure { rightArm, leftArm }
      | isEitherTagTest "Left" bName c1 -> do
          rightArm <- replaceEitherField "Right" bName rightVar def
          leftArm <- replaceEitherField "Left" bName leftVar a1
          pure { rightArm, leftArm }
    _ -> Nothing
  _ -> Nothing

allNonRecLeavesHaveCtor :: String -> String -> Int -> String -> NeutralExpr -> Boolean
allNonRecLeavesHaveCtor currentMod loopName loopArity okCtor = go Set.empty
  where
  okMod = if okCtor == "Right" then "Data_Either" else "Data_Maybe"
  modOf mbM = case mbM of
    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
    Nothing -> currentMod
  isOkTagCond cond = case stripCodegenWrappers cond of
    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) subj))
      | modOf mbM == okMod && sanitizeIdent cn == okCtor -> localVarName subj
    _ -> Nothing
  callee e = case stripCodegenWrappers e of
    NeutralExpr (Var q@(Qualified _ (Ident n))) -> Just (getTyPrefix currentMod q <> sanitizeIdent n)
    NeutralExpr (Local (Just (Ident n)) _) -> Just (sanitizeIdent n)
    _ -> Nothing
  go knownOk e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) _) ->
      modOf mbM == okMod && sanitizeIdent cn == okCtor
    NeutralExpr (Local _ _) -> case localVarName e of
      Just nm -> Set.member nm knownOk
      Nothing -> false
    NeutralExpr (App fn args) ->
      callee fn == Just loopName && NonEmptyArray.length args == loopArity
    NeutralExpr (UncurriedApp fn args) ->
      callee fn == Just loopName && Array.length args == loopArity
    NeutralExpr (Let mbId lvl _ b) ->
      let nm = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
      in nm /= loopName && go (Set.delete nm knownOk) b
    NeutralExpr (Branch bs def) ->
      Array.all (\(Pair c b) ->
        let nextKnown = case isOkTagCond c of
              Just v -> Set.insert v knownOk
              Nothing -> knownOk
        in go nextKnown b
      ) (NonEmptyArray.toArray bs) && go knownOk def
    NeutralExpr (Fail _) -> true
    _ -> false

canHitFailCtor :: String -> NeutralExpr -> Boolean
canHitFailCtor failCtor = go
  where
  expectedMod = if failCtor == "Left" then "Data_Either" else "Data_Maybe"
  go e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) _) ->
      let m = case mbM of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> ""
      in (m == "" || m == expectedMod) && sanitizeIdent cn == failCtor
    NeutralExpr (App _ _) -> false
    NeutralExpr (UncurriedApp _ _) -> false
    NeutralExpr (Let _ _ _ b) -> go b
    NeutralExpr (Branch bs def) ->
      Array.any (\(Pair _ b) -> go b) (NonEmptyArray.toArray bs) || go def
    NeutralExpr (Fail _) -> false
    _ -> true

extractFusedPeekLet :: String -> String -> NeutralExpr -> Maybe { letName :: String, justVal :: NeutralExpr, nothingVal :: NeutralExpr, rest :: NeutralExpr }
extractFusedPeekLet bName fieldVar cont = case stripCodegenWrappers cont of
  NeutralExpr (Let lMbId lLvl lVal lBody) ->
    let letName = case lMbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lLvl)
    in if letName == bName || exprMentionsVar bName lBody then Nothing
       else map (\br -> { letName, justVal: br.justArm, nothingVal: br.nothingArm, rest: lBody })
              (extractFusedPeekBranch bName fieldVar lVal)
  _ -> Nothing

extractFusedPeekBranchGuarded :: String -> String -> NeutralExpr -> Maybe { guard :: Maybe NeutralExpr, justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedPeekBranchGuarded bName fieldVar cont =
  case extractFusedPeekBranch bName fieldVar cont of
    Just r -> Just { guard: Nothing, justArm: r.justArm, nothingArm: r.nothingArm }
    Nothing ->
      let nothingCtor = NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.Maybe")) (Ident "Nothing")) CoreFn.SumType (ProperName "Maybe") (Ident "Nothing") [])
          resolveNothingArm arm =
            if not (exprMentionsVar bName arm) then Just arm
            else if localVarName arm == Just bName then Just nothingCtor
            else Nothing
      in case stripCodegenWrappers cont of
        NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
          [ Pair c1 a1 ]
            | NeutralExpr (PrimOp (Op2 OpBooleanAnd tagTest guardCond)) <- stripCodegenWrappers c1
            , isMaybeTagTest "Just" bName tagTest -> do
                guardRewritten <- replaceJustField bName fieldVar guardCond
                a1Rewritten <- replaceJustField bName fieldVar a1
                nothingArm <- resolveNothingArm def
                pure { guard: Just guardRewritten, justArm: a1Rewritten, nothingArm }
          [ Pair c1 a1 ]
            | isMaybeTagTest "Nothing" bName c1
            , NeutralExpr (PrimOp (Op2 OpBooleanAnd tagTest guardCond)) <- stripCodegenWrappers def
            , isMaybeTagTest "Just" bName tagTest -> do
                guardRewritten <- replaceJustField bName fieldVar guardCond
                nothingArm <- resolveNothingArm a1
                pure { guard: Nothing, justArm: guardRewritten, nothingArm }
          _ -> Nothing
        _ -> Nothing

isEffectType :: ExprType -> Boolean
isEffectType ty = case unwrapType ty of
  ADT _ [ "Effect", "Effect" ] _ -> true
  _ -> false

isEffectOrSTType :: ExprType -> Boolean
isEffectOrSTType ty = isSTType ty || isEffectType ty

expandSmallDirectEffCalls
  :: String
  -> Map.Map String DirectEffFnInfo
  -> NeutralExpr
  -> NeutralExpr
expandSmallDirectEffCalls currentMod effFns =
  let
    hasInlinable = Array.any (isJust <<< _.inlineSpec) (Array.fromFoldable (Map.values effFns))
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    freshenBinders tag renameMap e@(NeutralExpr syn) = case syn of
      Local mbId lvl ->
        let nm = identOf mbId lvl
        in case Map.lookup nm renameMap of
          Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-970)))
          Nothing -> e
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = "__eff_in_" <> tag <> "_" <> nm
            v' = freshenBinders tag renameMap v
            b' = freshenBinders tag (Map.insert nm fresh renameMap) b
        in NeutralExpr (Let (Just (Ident fresh)) (Level (-970)) v' b')
      EffectBind mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = "__eff_in_" <> tag <> "_" <> nm
            v' = freshenBinders tag renameMap v
            b' = freshenBinders tag (Map.insert nm fresh renameMap) b
        in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-970)) v' b')
      _ -> NeutralExpr (map (freshenBinders tag renameMap) syn)
    bindEffFlat mbId lvl val cont = case stripCodegenWrappers val of
      NeutralExpr (EffectDefer inner) -> bindEffFlat mbId lvl inner cont
      NeutralExpr (EffectPure pureVal) -> NeutralExpr (Let mbId lvl pureVal cont)
      NeutralExpr (EffectBind iMbId iLvl iVal iCont) ->
        NeutralExpr (EffectBind iMbId iLvl iVal (bindEffFlat mbId lvl iCont cont))
      NeutralExpr (Let lMbId lLvl lVal lBody) ->
        NeutralExpr (Let lMbId lLvl lVal (bindEffFlat mbId lvl lBody cont))
      _ -> NeutralExpr (EffectBind mbId lvl val cont)
    inlineCall tag fn argsArr = do
      nm <- directCallName currentMod fn
      info <- Map.lookup nm effFns
      spec <- info.inlineSpec
      if Array.length argsArr /= Array.length spec.params then Nothing
      else
        let freshParams = Array.mapWithIndex (\i p -> Tuple p ("__eff_p_" <> tag <> "_" <> show i)) spec.params
            initRename = Map.fromFoldable freshParams
            freshBody = freshenBinders tag initRename spec.body
            applyParam (Tuple i (Tuple (Tuple _ fp) argE)) acc =
              case stripCodegenWrappers argE of
                NeutralExpr (Local _ _) -> substLocalVar fp argE acc
                NeutralExpr (Lit (LitInt _)) -> substLocalVar fp argE acc
                NeutralExpr (Lit (LitNumber _)) -> substLocalVar fp argE acc
                NeutralExpr (Lit (LitBoolean _)) -> substLocalVar fp argE acc
                NeutralExpr (Lit (LitChar _)) -> substLocalVar fp argE acc
                _ ->
                  let argNm = "__eff_arg_" <> tag <> "_" <> show i
                      argLocal = NeutralExpr (Local (Just (Ident argNm)) (Level (-975)))
                  in NeutralExpr (Let (Just (Ident argNm)) (Level (-975)) argE (substLocalVar fp argLocal acc))
            substituted = Array.foldr applyParam freshBody (Array.mapWithIndex Tuple (Array.zip freshParams argsArr))
        in Just substituted
    inlineEffBindTarget bName repl = goT
      where
      replFvs = freeVariables repl
      goT e@(NeutralExpr syn) =
        if not (Set.member bName (freeVariables e)) then Just { count: 0, expr: e }
        else case syn of
          Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (goT inner)
          Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (goT inner)
          EffectDefer inner -> map (\r -> r { expr = NeutralExpr (EffectDefer r.expr) }) (goT inner)
          EffectBind ebMbId ebLvl ebVal ebCont ->
            let ebNm = identOf ebMbId ebLvl
            in if localVarName (stripEffectWrappers ebVal) == Just bName && not (Set.member bName (freeVariables ebCont)) then
                 Just { count: 1, expr: bindEffFlat ebMbId ebLvl repl ebCont }
               else do
                 rv <- goT ebVal
                 if ebNm == bName then Just { count: rv.count, expr: NeutralExpr (EffectBind ebMbId ebLvl rv.expr ebCont) }
                 else do
                   guard (not (Set.member ebNm replFvs && Set.member bName (freeVariables ebCont)))
                   rc <- goT ebCont
                   guard (rv.count + rc.count <= 1)
                   Just { count: rv.count + rc.count, expr: NeutralExpr (EffectBind ebMbId ebLvl rv.expr rc.expr) }
          Let lMbId lLvl lVal lBody ->
            let lNm = identOf lMbId lLvl
            in if Set.member bName (freeVariables lVal) then Nothing
               else if lNm == bName then Just { count: 0, expr: e }
               else do
                 guard (not (Set.member lNm replFvs))
                 rb <- goT lBody
                 Just { count: rb.count, expr: NeutralExpr (Let lMbId lLvl lVal rb.expr) }
          Branch bs def -> do
            guard (not (Array.any (\(Pair c _) -> Set.member bName (freeVariables c)) (NonEmptyArray.toArray bs)))
            rbs <- traverse (\(Pair c b) -> map (\r -> { c, r }) (goT b)) bs
            rd <- goT def
            let total = rd.count + Array.foldl (\s x -> s + x.r.count) 0 (NonEmptyArray.toArray rbs)
            guard (total <= 1)
            Just { count: total, expr: NeutralExpr (Branch (map (\x -> Pair x.c x.r.expr) rbs) rd.expr) }
          _ -> Nothing
    go depth tag e@(NeutralExpr syn)
      | depth >= 2 = e
      | otherwise = case syn of
          Let mbId lvl val body ->
            let bName = identOf mbId lvl
            in case stripCodegenWrappers val of
              NeutralExpr (App fn args) ->
                let args' = Array.mapWithIndex (\i a -> go depth (tag <> "a" <> show i) a) (NonEmptyArray.toArray args)
                in case inlineCall (tag <> "l") fn args' of
                  Just inl ->
                    let inlExp = go (depth + 1) (tag <> "i") inl
                    in case stripEffectWrappers body of
                      NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                        | localVarName (stripEffectWrappers ebVal) == Just bName
                        , not (Set.member bName (freeVariables ebCont)) ->
                            bindEffFlat ebMbId ebLvl inlExp (go depth (tag <> "c") ebCont)
                      _ | localVarName body == Just bName -> inlExp
                      _ -> case inlineEffBindTarget bName inlExp body of
                        Just r | r.count == 1 -> go depth (tag <> "b") r.expr
                        _ -> NeutralExpr (Let mbId lvl (go depth (tag <> "v") val) (go depth (tag <> "b") body))
                  Nothing -> NeutralExpr (Let mbId lvl (go depth (tag <> "v") val) (go depth (tag <> "b") body))
              _ -> NeutralExpr (Let mbId lvl (go depth (tag <> "v") val) (go depth (tag <> "b") body))
          EffectBind mbId lvl val cont ->
            let cont' = go depth (tag <> "c") cont
            in case stripCodegenWrappers val of
              NeutralExpr (App fn args) ->
                let args' = Array.mapWithIndex (\i a -> go depth (tag <> "a" <> show i) a) (NonEmptyArray.toArray args)
                in case inlineCall (tag <> "e") fn args' of
                  Just inl -> bindEffFlat mbId lvl (go (depth + 1) (tag <> "i") inl) cont'
                  Nothing -> NeutralExpr (EffectBind mbId lvl (go depth (tag <> "v") val) cont')
              _ -> NeutralExpr (EffectBind mbId lvl (go depth (tag <> "v") val) cont')
          App fn args ->
            let args' = Array.mapWithIndex (\i a -> go depth (tag <> "a" <> show i) a) (NonEmptyArray.toArray args)
            in case inlineCall (tag <> "x") fn args' of
              Just inl -> go (depth + 1) (tag <> "i") inl
              Nothing -> NeutralExpr (App (go depth (tag <> "f") fn) (NonEmptyArray.mapWithIndex (\i a -> go depth (tag <> "p" <> show i) a) args))
          Branch bs def ->
            NeutralExpr (Branch (NonEmptyArray.mapWithIndex (\i (Pair c b) -> Pair (go depth (tag <> "g" <> show i) c) (go depth (tag <> "r" <> show i) b)) bs) (go depth (tag <> "d") def))
          Typed ty inner -> NeutralExpr (Typed ty (go depth tag inner))
          Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (go depth tag inner) t)
          EffectDefer inner -> NeutralExpr (EffectDefer (go depth tag inner))
          _ -> e
  in if hasInlinable then go 0 "0" else identity

mergePayload :: PayloadGuess -> PayloadGuess -> PayloadGuess
mergePayload PayloadEmpty x = x
mergePayload x PayloadEmpty = x
mergePayload (PayloadType a) (PayloadType b) | a == b = PayloadType a
mergePayload _ _ = PayloadOpaque

evalEffectCode :: String -> String
evalEffectCode raw =
  "{\n" <>
  "        let _val_eval: purust_core::Value = " <> raw <> ";\n" <>
  "        if let purust_core::Value::Func1(f) = _val_eval.resolve() {\n" <>
  "            f(purust_core::Value::Unit)\n" <>
  "        } else if let purust_core::Value::TypedFunc(b) = _val_eval.resolve() {\n" <>
  "            if let purust_core::Value::Func1(f) = b.dynamic.resolve() {\n" <>
  "                f(purust_core::Value::Unit)\n" <>
  "            } else {\n" <>
  "                _val_eval\n" <>
  "            }\n" <>
  "        } else if let purust_core::Value::Record_a(r) = _val_eval.resolve() {\n" <>
  "            if r.call.is_some() {\n" <>
  "                r.call.clone().unwrap()(purust_core::Value::Unit)\n" <>
  "            } else {\n" <>
  "                _val_eval\n" <>
  "            }\n" <>
  "        } else {\n" <>
  "            _val_eval\n" <>
  "        }\n" <>
  "    }"

tailRecEffectCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { callback :: NeutralExpr, seed :: NeutralExpr }
tailRecEffectCall currentMod fn args = case stripCodegenWrappers fn, args of
  NeutralExpr (Accessor dict (GetProp "tailRecM")), [ callback, seed ]
    | isKnownMonadRec currentMod dict -> Just { callback, seed }
  _, [ dict, callback, seed ]
    | directCallName currentMod fn == Just "Control_Monad_Rec_Class_tailRecM"
    , isKnownMonadRec currentMod dict -> Just { callback, seed }
  _, _ -> Nothing

extractTailRecCallback
  :: String
  -> Map.Map String DirectEffFnInfo
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Maybe { trParamName :: String, paramTy :: ExprType, stepBody :: NeutralExpr, preludeLets :: Array { name :: String, val :: NeutralExpr, ty :: ExprType }, innerBound :: Map.Map String ExprType }
extractTailRecCallback currentMod directEffFns aritiesMap globalClassFields bound cbExpr =
  let
    cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound cbExpr
    paramTy = case extractAllArgTypes cbTy of
      arr | Just t <- Array.head arr -> t
      _ -> Any
    identOf mbId lvl = case mbId of
      Just (Ident nm) -> sanitizeIdent nm
      Nothing -> "lvl_" <> show (unwrap lvl)
    alphaRenameSpec spec =
      let freshen renameMap e@(NeutralExpr syn) = case syn of
            Local mbId lvl ->
              let nm = identOf mbId lvl
              in case Map.lookup nm renameMap of
                Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-975)))
                Nothing -> e
            Let mbId lvl v b ->
              let nm = identOf mbId lvl
                  fresh = "__tr_in_" <> nm
              in NeutralExpr (Let (Just (Ident fresh)) (Level (-975)) (freshen renameMap v) (freshen (Map.insert nm fresh renameMap) b))
            EffectBind mbId lvl v b ->
              let nm = identOf mbId lvl
                  fresh = "__tr_in_" <> nm
              in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-975)) (freshen renameMap v) (freshen (Map.insert nm fresh renameMap) b))
            LetRec lvl bs b ->
              let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs)
                  r' = Array.foldl (\m n -> Map.insert n ("__tr_in_" <> n) m) renameMap names
                  bs' = map (\(Tuple (Ident n) v) -> Tuple (Ident ("__tr_in_" <> sanitizeIdent n)) (freshen r' v)) bs
              in NeutralExpr (LetRec lvl bs' (freshen r' b))
            Abs ps b ->
              let psArr = NonEmptyArray.toArray ps
                  r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n ("__tr_in_" <> n) m) renameMap psArr
                  ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident ("__tr_in_" <> n))) (Level (-975))) ps
              in NeutralExpr (Abs ps' (freshen r' b))
            UncurriedAbs ps b ->
              let r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n ("__tr_in_" <> n) m) renameMap ps
                  ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident ("__tr_in_" <> n))) (Level (-975))) ps
              in NeutralExpr (UncurriedAbs ps' (freshen r' b))
            UncurriedEffectAbs ps b ->
              let r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n ("__tr_in_" <> n) m) renameMap ps
                  ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident ("__tr_in_" <> n))) (Level (-975))) ps
              in NeutralExpr (UncurriedEffectAbs ps' (freshen r' b))
            App f as -> NeutralExpr (App (freshen renameMap f) (map (freshen renameMap) as))
            UncurriedApp f as -> NeutralExpr (UncurriedApp (freshen renameMap f) (map (freshen renameMap) as))
            UncurriedEffectApp f as -> NeutralExpr (UncurriedEffectApp (freshen renameMap f) (map (freshen renameMap) as))
            Accessor b acc -> NeutralExpr (Accessor (freshen renameMap b) acc)
            Update b ps -> NeutralExpr (Update (freshen renameMap b) (map (\(Prop k v) -> Prop k (freshen renameMap v)) ps))
            CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (freshen renameMap v)) fs))
            Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map (freshen renameMap) xs)))
            Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (freshen renameMap v)) ps)))
            PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (freshen renameMap a)))
            PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (freshen renameMap a) (freshen renameMap b)))
            PrimEffect pe -> NeutralExpr (PrimEffect (map (freshen renameMap) pe))
            Branch pairs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (freshen renameMap c) (freshen renameMap b)) pairs) (freshen renameMap def))
            Typed ty inner -> NeutralExpr (Typed ty (freshen renameMap inner))
            Syn.TypeApp inner ts -> NeutralExpr (Syn.TypeApp (freshen renameMap inner) ts)
            EffectPure inner -> NeutralExpr (EffectPure (freshen renameMap inner))
            EffectDefer inner -> NeutralExpr (EffectDefer (freshen renameMap inner))
            _ -> e
          initMap = Map.fromFoldable (map (\p -> Tuple p ("__tr_in_" <> p)) spec.params)
          freshParams = map (\p -> Tuple (Just (Ident ("__tr_in_" <> p))) (Level (-975))) spec.params
      in case NonEmptyArray.fromArray freshParams of
        Just ne -> Just (NeutralExpr (Abs ne (NeutralExpr (EffectDefer (freshen initMap spec.body)))))
        Nothing -> Nothing
    bindsVar target (NeutralExpr syn) = case syn of
      Let mbId lvl v b -> identOf mbId lvl == target || bindsVar target v || bindsVar target b
      EffectBind mbId lvl v b -> identOf mbId lvl == target || bindsVar target v || bindsVar target b
      LetRec _ bs b -> Array.any (\(Tuple (Ident n) v) -> sanitizeIdent n == target || bindsVar target v) (NonEmptyArray.toArray bs) || bindsVar target b
      Abs ps b -> Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == target) (NonEmptyArray.toArray ps) || bindsVar target b
      UncurriedAbs ps b -> Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == target) ps || bindsVar target b
      UncurriedEffectAbs ps b -> Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == target) ps || bindsVar target b
      _ -> Array.any (bindsVar target) (exprChildren (NeutralExpr syn))
    collectApps e = case stripCodegenWrappers e of
      NeutralExpr (App f as) ->
        let Tuple h prev = collectApps f
        in Tuple h (prev <> NonEmptyArray.toArray as)
      other -> Tuple other []
    go fuel curBound accLets e
      | fuel <= 0 = Nothing
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (Abs params stepBody)
            | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                let trParamName = identOf mbId lvl
                in if trParamName == "_" then Nothing
                   else Just { trParamName, paramTy, stepBody, preludeLets: accLets, innerBound: curBound }
          NeutralExpr (Let mbId lvl v b) ->
            let bName = identOf mbId lvl
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
            in if bName == "_" || Map.member bName curBound then Nothing
               else go (fuel - 1) (Map.insert bName vTy curBound) (Array.snoc accLets { name: bName, val: v, ty: vTy }) b
          NeutralExpr (App _ _) ->
            let Tuple headFn allArgs = collectApps e
            in case stripCodegenWrappers headFn of
              NeutralExpr (Abs params body) ->
                let pArr = NonEmptyArray.toArray params
                    k = min (Array.length pArr) (Array.length allArgs)
                in if k < 1 then Nothing
                   else
                     let usedPs = Array.take k pArr
                         usedAs = Array.take k allArgs
                         remPs = Array.drop k pArr
                         remAs = Array.drop k allArgs
                         afterAbs = case NonEmptyArray.fromArray remPs of
                           Just ne -> NeutralExpr (Abs ne body)
                           Nothing -> body
                         usedParamNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) usedPs
                         stepOne i st = case Array.index usedPs i, Array.index usedAs i of
                           Just (Tuple mbId lvl), Just argE ->
                             let pName = identOf mbId lvl
                                 laterPs = Array.drop (i + 1) usedParamNames
                                 argTy = inferTypeExpr currentMod aritiesMap globalClassFields st.b argE
                             in if pName == "_" then
                                  case stripCodegenWrappers argE of
                                    NeutralExpr (Local _ _) -> Just st
                                    NeutralExpr (Lit (LitInt _)) -> Just st
                                    NeutralExpr (Lit (LitNumber _)) -> Just st
                                    NeutralExpr (Lit (LitBoolean _)) -> Just st
                                    NeutralExpr (Lit (LitChar _)) -> Just st
                                    _ -> Nothing
                                else case stripCodegenWrappers argE of
                                  NeutralExpr (Local _ _)
                                    | Just argNm <- localVarName argE
                                    , argNm /= pName
                                    , not (Array.elem argNm laterPs)
                                    , not (bindsVar argNm st.expr)
                                    , unwrapType argTy == unwrapType (fromMaybe Any (Map.lookup argNm st.b)) ->
                                        Just (st { expr = substLocalVar pName argE st.expr })
                                  NeutralExpr (Lit (LitInt _)) ->
                                    Just (st { expr = substLocalVar pName argE st.expr })
                                  NeutralExpr (Lit (LitNumber _)) ->
                                    Just (st { expr = substLocalVar pName argE st.expr })
                                  NeutralExpr (Lit (LitBoolean _)) ->
                                    Just (st { expr = substLocalVar pName argE st.expr })
                                  NeutralExpr (Lit (LitChar _)) ->
                                    Just (st { expr = substLocalVar pName argE st.expr })
                                  _ ->
                                    if Map.member pName st.b || bindsVar pName st.expr then Nothing
                                    else Just { b: Map.insert pName argTy st.b, lets: Array.snoc st.lets { name: pName, val: argE, ty: argTy }, expr: st.expr }
                           _, _ -> Just st
                         initSt = { b: curBound, lets: accLets, expr: afterAbs }
                         finalSt = Array.foldl (\mb i -> mb >>= stepOne i) (Just initSt) (Array.range 0 (k - 1))
                     in finalSt >>= \st ->
                          let nextE = case NonEmptyArray.fromArray remAs of
                                Just ne -> NeutralExpr (App st.expr ne)
                                Nothing -> st.expr
                          in go (fuel - 1) st.b st.lets nextE
              _ -> case directCallName currentMod headFn >>= \nm -> Map.lookup nm directEffFns of
                Just info
                  | Just spec <- info.tailRecSpec
                  , Array.length allArgs + 1 == Array.length spec.params
                  , Just absSpec <- alphaRenameSpec spec ->
                      let typedArgs = Array.mapWithIndex (\i a ->
                            case Array.index info.argTypes i of
                              Just expTy | unwrapType expTy /= Any -> NeutralExpr (Typed expTy a)
                              _ -> a
                          ) allArgs
                      in case NonEmptyArray.fromArray typedArgs of
                        Just neArgs -> go (fuel - 1) curBound accLets (NeutralExpr (App absSpec neArgs))
                        Nothing -> Nothing
                _ -> Nothing
          NeutralExpr (Var _) -> case directCallName currentMod e >>= \nm -> Map.lookup nm directEffFns of
            Just info
              | Just spec <- info.tailRecSpec
              , Array.length spec.params == 1
              , Just absSpec <- alphaRenameSpec spec ->
                  go (fuel - 1) curBound accLets absSpec
            _ -> Nothing
          _ -> Nothing
  in go 12 bound [] cbExpr

matchFusedOptCall :: String -> NeutralExpr -> Maybe FusedOptCall
matchFusedOptCall currentMod val =
  let isJustFn e = directCallName currentMod e == Just "Data_Maybe_Just"
      isNothingVal e = case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
        _ -> directCallName currentMod e == Just "Data_Maybe_Nothing"
      matchFnArgs fn args = case directCallName currentMod fn, args of
        Just "Data_Number_fromStringImpl", [ sArg, finArg, jArg, nArg ]
          | directCallName currentMod finArg == Just "Data_Number_isFinite"
          , isJustFn jArg
          , isNothingVal nArg -> Just (OptFromString sArg)
        Just "Data_Int_fromString", [ sArg ] ->
          Just (OptIntFromString (NeutralExpr (Lit (LitInt 10))) sArg)
        Just "Data_Int_fromStringAsImpl", [ jArg, nArg, rArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptIntFromString rArg sArg)
        Just "Data_String_CodeUnits_indexOf", [ patArg, sArg ] ->
          Just (OptStrIndexOf patArg sArg)
        Just "Data_String_CodeUnits__indexOf", [ jArg, nArg, patArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptStrIndexOf patArg sArg)
        Just "Data_Enum_charToEnum", [ nArg ] ->
          Just (OptCharToEnum nArg)
        Just "Data_String_CodeUnits_charAt", [ idxArg, sArg ] ->
          Just (OptCharAt idxArg sArg)
        Just "Data_String_CodeUnits__charAt", [ jArg, nArg, idxArg, sArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptCharAt idxArg sArg)
        Just "Data_Array_indexImpl", [ jArg, nArg, arrArg, idxArg ]
          | isJustFn jArg && isNothingVal nArg -> Just (OptArrayIndex arrArg idxArg)
        Just "Foreign_Object__lookup", [ nArg, jArg, keyArg, objArg ]
          | isNothingVal nArg && isJustFn jArg -> Just (OptForeignObjectLookup keyArg objArg)
        Just "Foreign_Object_lookup", [ keyArg, objArg ] ->
          Just (OptForeignObjectLookup keyArg objArg)
        _, _ -> Nothing
  in case stripCodegenWrappers val of
    NeutralExpr (App fn args) -> matchFnArgs fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> matchFnArgs fn args
    _ -> Nothing

extractTupleCtorArgs :: String -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
extractTupleCtorArgs currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident "Tuple") [ Tuple _ e0, Tuple _ e1 ])
    | (case mbMod of
        Just (ModuleName "Data.Tuple") -> true
        Nothing -> currentMod == "Data_Tuple"
        _ -> false) -> Just (Tuple e0 e1)
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Tuple_Tuple"
    , [ e0, e1 ] <- NonEmptyArray.toArray args -> Just (Tuple e0 e1)
  _ -> Nothing

-- | Collect small non-recursive same-module functions whose every leaf builds a
-- | saturated ADT constructor (e.g., `Either`/`Maybe`/`Tuple` step helpers) so
-- | `let x = helper args in branchOnTag(x)` can inline and eliminate intermediate
-- | ADT allocations via `inlineCtorBranchLet`.
computeLocalCtorHelpers
  :: String
  -> Map.Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
computeLocalCtorHelpers modNameStr aritiesMap groups =
  let
    allLeavesCtor depth e
      | depth <= 0 = false
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated _ _ _ _ _) -> true
          NeutralExpr (Fail _) -> true
          NeutralExpr (Let _ _ _ b) -> allLeavesCtor (depth - 1) b
          NeutralExpr (Branch pairs def) ->
            Array.all (\(Pair _ b) -> allLeavesCtor (depth - 1) b) (NonEmptyArray.toArray pairs)
              && allLeavesCtor (depth - 1) def
          _ -> false
    extractOne g =
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in case Map.lookup identName aritiesMap of
          Nothing -> Nothing
          Just fnTy ->
            let argTypes = extractAllArgTypes fnTy
                arity = Array.length argTypes
            in if rawNm == "main" || arity == 0 || not (exprSizeWithin 450 expr) then Nothing
               else case extractAbsParams arity expr of
                 Just (Tuple params body)
                   | allLeavesCtor 12 body ->
                       Just (Tuple identName { params: map sanitizeIdent (dedupArgs params), argTypes, body })
                 _ -> Nothing
      ) g.bindings
  in Map.fromFoldable (Array.concatMap extractOne groups)

matchUnboxedAdtCtorExpr :: String -> StackUnboxedAdt -> NeutralExpr -> Maybe { ctor :: StackUnboxedCtor, arg :: Maybe NeutralExpr }
matchUnboxedAdtCtorExpr currentMod ua expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident ctorNm) fields) ->
    let modName = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        ctorFqn = modName <> "_" <> sanitizeIdent ctorNm
    in Array.find (\c -> c.ctorFqn == ctorFqn && c.arity == Array.length fields) ua.ctors
         <#> \c -> { ctor: c, arg: map (\(Tuple _ v) -> v) (Array.index fields 0) }
  NeutralExpr (App fn args) -> do
    fnNm <- directCallName currentMod fn
    let as = NonEmptyArray.toArray args
    c <- Array.find (\x -> x.ctorFqn == fnNm && x.arity == Array.length as) ua.ctors
    pure { ctor: c, arg: Array.index as 0 }
  NeutralExpr (UncurriedApp fn args) -> do
    fnNm <- directCallName currentMod fn
    c <- Array.find (\x -> x.ctorFqn == fnNm && x.arity == Array.length args) ua.ctors
    pure { ctor: c, arg: Array.index args 0 }
  NeutralExpr (Var (Qualified mbMod (Ident ctorNm))) ->
    let modName = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        ctorFqn = modName <> "_" <> sanitizeIdent ctorNm
    in Array.find (\c -> c.ctorFqn == ctorFqn && c.arity == 0) ua.ctors
         <#> \c -> { ctor: c, arg: Nothing }
  _ -> Nothing

onlyCtorFieldOrTagReads :: String -> NeutralExpr -> Boolean
onlyCtorFieldOrTagReads targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident nm) -> sanitizeIdent nm
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) =
    if not (Set.member targetVar (freeVariables e)) then true
    else case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just targetVar -> true
      Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just targetVar -> true
      Local _ _ -> false
      Let mbId lvl v b -> go v && (identOf mbId lvl == targetVar || go b)
      _ -> Array.all go (exprChildren e)

varUsesTagOrField :: String -> NeutralExpr -> Boolean
varUsesTagOrField targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident nm) -> sanitizeIdent nm
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e@(NeutralExpr syn) =
    if not (Set.member targetVar (freeVariables e)) then false
    else case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just targetVar -> true
      Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just targetVar -> true
      Let mbId lvl v b -> go v || (identOf mbId lvl /= targetVar && go b)
      _ -> Array.any go (exprChildren e)

matchUnboxedVarAccess :: String -> Map String UnboxedRetKind -> NeutralExpr -> Maybe { varName :: String, kind :: UnboxedRetKind, path :: String }
matchUnboxedVarAccess currentMod unboxedVars expr = case stripCodegenWrappers expr of
  NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ idx)) ->
    let m = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        c = sanitizeIdent cn
    in case localVarName base >>= \nm -> map (Tuple nm) (Map.lookup nm unboxedVars) of
      Just (Tuple nm uk@(UnboxedTuple _ _)) | m == "Data_Tuple" && c == "Tuple" && (idx == 0 || idx == 1) ->
        Just { varName: nm, kind: uk, path: if idx == 0 then "t0" else "t1" }
      Just (Tuple nm uk@(UnboxedMaybe _)) | m == "Data_Maybe" && c == "Just" && idx == 0 ->
        Just { varName: nm, kind: uk, path: "some" }
      Just (Tuple nm UnboxedMaybeRef) | m == "Data_Maybe" && c == "Just" && idx == 0 ->
        Just { varName: nm, kind: UnboxedMaybeRef, path: "some" }
      Just (Tuple nm uk@(UnboxedMaybeAdtRef _)) | m == "Data_Maybe" && c == "Just" && idx == 0 ->
        Just { varName: nm, kind: uk, path: "some" }
      Just (Tuple nm uk) | (case uk of
            UnboxedEither _ _ -> true
            UnboxedEitherTuple _ _ _ -> true
            _ -> false) && m == "Data_Either" && c == "Left" && idx == 0 ->
        Just { varName: nm, kind: uk, path: "left" }
      Just (Tuple nm uk) | (case uk of
            UnboxedEither _ _ -> true
            UnboxedEitherTuple _ _ _ -> true
            _ -> false) && m == "Data_Either" && c == "Right" && idx == 0 ->
        Just { varName: nm, kind: uk, path: "right" }
      _ ->
        if m == "Data_Tuple" && c == "Tuple" && (idx == 0 || idx == 1) then
          case stripCodegenWrappers base of
            NeutralExpr (Accessor innerBase (GetCtorField (Qualified iMbMod _) _ _ (Ident iCn) _ 0)) ->
              let im = case iMbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
              in if im == "Data_Either" && sanitizeIdent iCn == "Right" then
                   case localVarName innerBase >>= \nm -> map (Tuple nm) (Map.lookup nm unboxedVars) of
                     Just (Tuple nm uk@(UnboxedEitherTuple _ _ _)) ->
                       Just { varName: nm, kind: uk, path: if idx == 0 then "rt0" else "rt1" }
                     Just (Tuple nm uk@(UnboxedRightTupleUnpacked _ _ _)) ->
                       Just { varName: nm, kind: uk, path: if idx == 0 then "t0" else "t1" }
                     _ -> Nothing
                 else Nothing
            _ -> Nothing
        else Nothing
  _ -> Nothing

unboxedAccessFieldTy :: { varName :: String, kind :: UnboxedRetKind, path :: String } -> Maybe ExprType
unboxedAccessFieldTy acc = case acc.kind, acc.path of
  UnboxedTuple t0 _, "t0" -> Just t0
  UnboxedTuple _ t1, "t1" -> Just t1
  UnboxedRightTupleUnpacked _ t0 _, "t0" -> Just t0
  UnboxedRightTupleUnpacked _ _ t1, "t1" -> Just t1
  UnboxedEither lTy _, "left" -> Just lTy
  UnboxedEither _ rTy, "right" -> Just rTy
  UnboxedEitherTuple lTy _ _, "left" -> Just lTy
  UnboxedEitherTuple _ t0 _, "rt0" -> Just t0
  UnboxedEitherTuple _ _ t1, "rt1" -> Just t1
  UnboxedMaybe t, "some" -> Just t
  UnboxedMaybeRef, "some" -> Just Any
  _, _ -> Nothing

-- | Collect small same-module non-recursive helpers returning a record literal
-- | so `(helper args).field` can project directly without allocating a heap
-- | record (or closure when a lambda argument is applied inside the field).
computeLocalRecordHelpers
  :: String
  -> Map.Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String { params :: Array String, argTypes :: Array ExprType, props :: Map.Map String NeutralExpr }
computeLocalRecordHelpers modNameStr aritiesMap groups =
  let
    isPureFieldVal (NeutralExpr syn) = case syn of
      Typed _ inner -> isPureFieldVal inner
      Syn.TypeApp inner _ -> isPureFieldVal inner
      Local _ _ -> true
      Var _ -> true
      Lit (LitArray xs) -> Array.all isPureFieldVal xs
      Lit (LitRecord ps) -> Array.all (\(Prop _ v) -> isPureFieldVal v) ps
      Lit _ -> true
      PrimUndefined -> true
      CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> isPureFieldVal v) fs
      Accessor b _ -> isPureFieldVal b
      PrimOp (Op1 _ a) -> isPureFieldVal a
      PrimOp (Op2 _ a b) -> isPureFieldVal a && isPureFieldVal b
      App fn args -> isJust (localVarName fn) && Array.all isPureFieldVal (NonEmptyArray.toArray args)
      _ -> false
    extractOne g =
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in case Map.lookup identName aritiesMap of
          Nothing -> Nothing
          Just fnTy ->
            let argTypes = extractAllArgTypes fnTy
                arity = Array.length argTypes
            in if rawNm == "main" || arity == 0 || not (exprSizeWithin 200 expr) then Nothing
               else case extractAbsParams arity expr of
                 Just (Tuple params body) -> case stripCodegenWrappers body of
                   NeutralExpr (Lit (LitRecord ps))
                     | not (Array.null ps)
                     , Array.all (\(Prop _ v) -> isPureFieldVal v) ps ->
                         Just (Tuple identName
                           { params: map sanitizeIdent (dedupArgs params)
                           , argTypes
                           , props: Map.fromFoldable (map (\(Prop k v) -> Tuple k v) ps)
                           })
                   _ -> Nothing
                 Nothing -> Nothing
      ) g.bindings
  in Map.fromFoldable (Array.concatMap extractOne groups)

-- | Scalarize a mutated `Int`-field record parameter of a top-level TCO loop
-- | (e.g. a StateT record updated on every step via `Update`) into scalar `i64`
-- | loop variables + a dirty flag, reconstructing the record only on loop exit.
analyzeTcoScalarRecordParam
  :: TypedRecordLayouts
  -> Map String String
  -> String
  -> Set.Set String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe
       { param :: String
       , dirtyVar :: String
       , structName :: Maybe String
       , exitFields :: Array { prop :: String, varName :: String, ty :: ExprType }
       , readOnlyBound :: Array (Tuple String ExprType)
       , extraParams :: Array String
       , extraParamPairs :: Array (Tuple String ExprType)
       , initCode :: String
       , body :: NeutralExpr
       }
analyzeTcoScalarRecordParam typedLayouts renames currentMod knownRecordShapes aritiesMap globalClassFields bound fnName paramPairs body =
  let
    arity = Array.length paramPairs
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    matchesSelfHead h = directCallName currentMod h == Just fnName || localVarName h == Just fnName
    isSupportedScalarTy t = case unwrapType t of
      Int -> true
      Number -> true
      Boolean -> true
      _ -> false
    tryParam (Tuple pIdx (Tuple pNm pTy)) =
      let p = sanitizeIdent pNm
          isRecLike = case unwrapType pTy of
            Any -> true
            Record _ -> true
            _ -> false
          recFieldTy k = case unwrapType pTy of
            Record (Row fs _) -> case Array.find (\(Tuple fk _) -> fk == k) fs of
              Just (Tuple _ ft) | isSupportedScalarTy ft -> Just (unwrapType ft)
              _ -> Nothing
            _ -> Nothing
          mbStruct = map _.structName (closedRecordStruct renames knownRecordShapes pTy)
      in if p == "_" || not isRecLike || Set.member p (boundNames body) then Nothing
         else
           let
             emptySt = { fieldTys: Map.empty, updF: Set.empty, anyF: Set.empty, conflict: false, sawUpdate: false }
             mergeFieldTys m1 m2 =
               Array.foldl (\st (Tuple k t) -> case Map.lookup k st.m of
                 Nothing -> st { m = Map.insert k t st.m }
                 Just t0 -> if t0 == t then st else st { conflict = true }
               ) { m: m1, conflict: false } (Map.toUnfoldable m2 :: Array (Tuple String ExprType))
             mergeSt a b =
               let mf = mergeFieldTys a.fieldTys b.fieldTys
               in { fieldTys: mf.m, updF: Set.union a.updF b.updF, anyF: Set.union a.anyF b.anyF, conflict: a.conflict || b.conflict || mf.conflict, sawUpdate: a.sawUpdate || b.sawUpdate }
             addFieldTy k t st = case Map.lookup k st.fieldTys of
               Nothing -> st { fieldTys = Map.insert k t st.fieldTys }
               Just t0 -> if t0 == t then st else st { conflict = true }
             op1Exp op = case op of
               OpIntNegate -> Int
               OpIntBitNot -> Int
               OpNumberNegate -> Number
               OpBooleanNot -> Boolean
               _ -> Any
             op2Exp op = case op of
               OpIntNum _ -> Int
               OpIntOrd _ -> Int
               OpIntBitAnd -> Int
               OpIntBitOr -> Int
               OpIntBitXor -> Int
               OpIntBitShiftLeft -> Int
               OpIntBitShiftRight -> Int
               OpIntBitZeroFillShiftRight -> Int
               OpNumberNum _ -> Number
               OpNumberOrd _ -> Number
               OpBooleanOrd _ -> Boolean
               OpBooleanAnd -> Boolean
               OpBooleanOr -> Boolean
               _ -> Any
             checkExpr aliases isTail expTy curBound e@(NeutralExpr syn) = case syn of
               Typed ty inner ->
                 let nextExp = case unwrapType ty of
                       Any -> expTy
                       other -> other
                 in case stripCodegenWrappers inner of
                   NeutralExpr (Accessor base (GetProp k))
                     | Just v <- localVarName base, Set.member v aliases ->
                         let effT = if isSupportedScalarTy nextExp then nextExp else fromMaybe Any (recFieldTy k)
                         in if isSupportedScalarTy effT then Just (addFieldTy k effT emptySt)
                            else if effT == Any then Just (emptySt { anyF = Set.singleton k })
                            else Nothing
                   _ -> checkExpr aliases isTail nextExp curBound inner
               Syn.TypeApp inner _ -> checkExpr aliases isTail expTy curBound inner
               Accessor base (GetProp k)
                 | Just v <- localVarName base, Set.member v aliases ->
                     let fTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)
                         effTy = if isSupportedScalarTy fTy then fTy
                                 else if isSupportedScalarTy (unwrapType expTy) then unwrapType expTy
                                 else fromMaybe Any (recFieldTy k)
                     in if isSupportedScalarTy effTy then Just (addFieldTy k effTy emptySt)
                        else if effTy == Any then Just (emptySt { anyF = Set.singleton k })
                        else Nothing
               PrimOp (Op1 op a) ->
                 checkExpr aliases false (op1Exp op) curBound a
               PrimOp (Op2 op a b) -> do
                 let oExp = op2Exp op
                 ra <- checkExpr aliases false oExp curBound a
                 rb <- checkExpr aliases false oExp curBound b
                 pure (mergeSt ra rb)
               Local mbId lvl ->
                 let nm = identOf mbId lvl
                 in if Set.member nm aliases then
                      if isTail then Just emptySt else Nothing
                    else Just emptySt
               Let mbId lvl v b ->
                 let nm = identOf mbId lvl
                 in case localVarName v of
                   Just src | Set.member src aliases ->
                     checkExpr (Set.insert nm aliases) isTail expTy curBound b
                   _ -> do
                     rv <- checkExpr aliases false Any curBound v
                     let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                     rb <- checkExpr (Set.delete nm aliases) isTail expTy (Map.insert nm vTy curBound) b
                     pure (mergeSt rv rb)
               EffectPure v ->
                 checkExpr aliases isTail expTy curBound v
               EffectBind mbId lvl v b ->
                 let nm = identOf mbId lvl
                 in do
                   rv <- checkExpr aliases false Any curBound v
                   let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                   rb <- checkExpr (Set.delete nm aliases) isTail expTy (Map.insert nm vTy curBound) b
                   pure (mergeSt rv rb)
               Branch bs def -> do
                 rConds <- traverse (\(Pair c _) -> checkExpr aliases false Boolean curBound c) (NonEmptyArray.toArray bs)
                 rArms <- traverse (\(Pair _ b) -> checkExpr aliases isTail expTy curBound b) (NonEmptyArray.toArray bs)
                 rDef <- checkExpr aliases isTail expTy curBound def
                 pure (Array.foldl mergeSt rDef (rConds <> rArms))
               App _ _ ->
                 let peelApp expr = case stripCodegenWrappers expr of
                       NeutralExpr (App f as) ->
                         let inner = peelApp f
                         in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
                       other -> { head: other, args: [] }
                     pa = peelApp e
                     isCtorHead h = case stripCodegenWrappers h of
                       NeutralExpr (CtorDef _ _ _ _) -> true
                       NeutralExpr (Var (Qualified _ (Ident nm))) ->
                         case SCU.charAt 0 nm of
                           Just ch -> ch >= 'A' && ch <= 'Z'
                           Nothing -> false
                       _ -> false
                 in if matchesSelfHead pa.head && Array.length pa.args == arity then
                      if not isTail then Nothing
                      else
                        Array.foldl (\mbAcc (Tuple i a) -> do
                          acc <- mbAcc
                          if i == pIdx then
                            case stripCodegenWrappers a of
                              NeutralExpr (Local _ _) | Just v <- localVarName a, Set.member v aliases ->
                                pure acc
                              NeutralExpr (Update uBase props)
                                | Just v <- localVarName uBase, Set.member v aliases ->
                                    Array.foldl (\mbP (Prop k pv) -> do
                                      pAcc <- mbP
                                      let pvInf = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound pv)
                                          pvTy = if isSupportedScalarTy pvInf then pvInf else fromMaybe pvInf (recFieldTy k)
                                          isAliasFieldCopy = case stripCodegenWrappers pv of
                                            NeutralExpr (Accessor ab (GetProp _)) ->
                                              case localVarName ab of
                                                Just av -> Set.member av aliases
                                                Nothing -> false
                                            _ -> false
                                      guard (isSupportedScalarTy pvTy || (pvTy == Any && isAliasFieldCopy))
                                      rPv <- checkExpr aliases false (if isSupportedScalarTy pvTy then pvTy else Any) curBound pv
                                      let st1 = if isSupportedScalarTy pvTy
                                            then addFieldTy k pvTy (rPv { updF = Set.insert k rPv.updF, sawUpdate = true })
                                            else rPv { anyF = Set.insert k rPv.anyF, updF = Set.insert k rPv.updF, sawUpdate = true }
                                      pure (mergeSt pAcc st1)
                                    ) (Just acc) props
                              _ -> Nothing
                          else do
                            ra <- checkExpr aliases false Any curBound a
                            pure (mergeSt acc ra)
                        ) (Just emptySt) (Array.mapWithIndex Tuple pa.args)
                    else if isTail && isCtorHead pa.head then
                      Array.foldl (\mbAcc a -> do
                        acc <- mbAcc
                        ra <- checkExpr aliases true Any curBound a
                        pure (mergeSt acc ra)
                      ) (Just emptySt) pa.args
                    else
                      Array.foldl (\mbAcc ch -> do
                        acc <- mbAcc
                        rc <- checkExpr aliases false Any curBound ch
                        pure (mergeSt acc rc)
                      ) (Just emptySt) (exprChildren e)
               Lit (LitRecord props) ->
                 Array.foldl (\mbAcc (Prop _ fv) -> do
                   acc <- mbAcc
                   rf <- checkExpr aliases isTail Any curBound fv
                   pure (mergeSt acc rf)
                 ) (Just emptySt) props
               CtorSaturated _ _ _ _ fs ->
                 Array.foldl (\mbAcc (Tuple _ fv) -> do
                   acc <- mbAcc
                   rf <- checkExpr aliases isTail Any curBound fv
                   pure (mergeSt acc rf)
                 ) (Just emptySt) fs
               Abs _ _ -> if Set.isEmpty (Set.intersection aliases (freeVariables e)) then Just emptySt else Nothing
               UncurriedAbs _ _ -> if Set.isEmpty (Set.intersection aliases (freeVariables e)) then Just emptySt else Nothing
               UncurriedEffectAbs _ _ -> if Set.isEmpty (Set.intersection aliases (freeVariables e)) then Just emptySt else Nothing
               LetRec _ _ _ -> if Set.isEmpty (Set.intersection aliases (freeVariables e)) then Just emptySt else Nothing
               Update uBase props ->
                 if Set.isEmpty (Set.intersection aliases (freeVariables uBase)) then
                   Array.foldl (\mbAcc (Prop _ pv) -> do
                     acc <- mbAcc
                     rp <- checkExpr aliases false Any curBound pv
                     pure (mergeSt acc rp)
                   ) (Just emptySt) props
                 else Nothing
               _ ->
                 Array.foldl (\mbAcc ch -> do
                   acc <- mbAcc
                   rc <- checkExpr aliases false Any curBound ch
                   pure (mergeSt acc rc)
                 ) (Just emptySt) (exprChildren e)
           in case checkExpr (Set.singleton p) true Any bound body of
             Just st | st.sawUpdate && not st.conflict && Set.isEmpty (Set.difference st.anyF (Set.fromFoldable (Map.keys st.fieldTys))) ->
               let allFields = Array.sort (Array.fromFoldable (Map.keys st.fieldTys))
                   usedNms = Set.union (boundNames body) (Set.fromFoldable (map (sanitizeIdent <<< (\(Tuple n _) -> n)) paramPairs))
                   dirtyVar = "__tsr_dirty_" <> p
                   fieldSpecs = Array.mapWithIndex (\i k ->
                     { prop: k
                     , varName: "__tsr_" <> p <> "_" <> fieldBase renames k
                     , ty: fromMaybe Int (Map.lookup k st.fieldTys)
                     , updated: Set.member k st.updF
                     , lvl: Level (-700 - i)
                     }
                   ) allFields
                   updatedSpecs = Array.filter _.updated fieldSpecs
                   readOnlySpecs = Array.filter (not <<< _.updated) fieldSpecs
                   fieldMap = Map.fromFoldable (map (\f -> Tuple f.prop f) fieldSpecs)
                   noClash = not (Set.member dirtyVar usedNms) && Array.all (\f -> not (Set.member f.varName usedNms)) fieldSpecs
               in if Array.length allFields >= 1 && Array.length allFields <= 10 && not (Array.null updatedSpecs) && noClash then
                    let
                      dirtyLvl = Level (-749)
                      dirtyExpr = NeutralExpr (Typed Boolean (NeutralExpr (Local (Just (Ident dirtyVar)) dirtyLvl)))
                      pLocalExpr = NeutralExpr (Typed pTy (NeutralExpr (Local (Just (Ident p)) (Level (-1)))))
                      rewrite aliases e@(NeutralExpr syn) = case syn of
                        Typed ty inner -> case stripCodegenWrappers inner of
                          NeutralExpr (Accessor base (GetProp k))
                            | Just v <- localVarName base, Set.member v aliases, Just f <- Map.lookup k fieldMap ->
                                NeutralExpr (Typed ty (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))))
                          _ -> NeutralExpr (Typed ty (rewrite aliases inner))
                        Accessor base (GetProp k)
                          | Just v <- localVarName base, Set.member v aliases, Just f <- Map.lookup k fieldMap ->
                              NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))
                        Local mbId lvl ->
                          let nm = identOf mbId lvl
                          in if Set.member nm aliases then pLocalExpr else e
                        Let mbId lvl v b ->
                          let nm = identOf mbId lvl
                          in case localVarName v of
                            Just src | Set.member src aliases ->
                              rewrite (Set.insert nm aliases) b
                            _ -> NeutralExpr (Let mbId lvl (rewrite aliases v) (rewrite (Set.delete nm aliases) b))
                        EffectPure v -> NeutralExpr (EffectPure (rewrite aliases v))
                        EffectBind mbId lvl v b ->
                          let nm = identOf mbId lvl
                          in NeutralExpr (EffectBind mbId lvl (rewrite aliases v) (rewrite (Set.delete nm aliases) b))
                        App _ _ ->
                          let peelApp expr = case stripCodegenWrappers expr of
                                NeutralExpr (App f as) ->
                                  let inner = peelApp f
                                  in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
                                other -> { head: other, args: [] }
                              pa = peelApp e
                          in if matchesSelfHead pa.head && Array.length pa.args == arity then
                               let updInfo = case Array.index pa.args pIdx >>= (Just <<< stripCodegenWrappers) of
                                     Just (NeutralExpr (Update _ props)) ->
                                       let pm = Map.fromFoldable (map (\(Prop k pv) -> Tuple k (rewrite aliases pv)) props)
                                       in { isUpd: true, propMap: pm }
                                     _ -> { isUpd: false, propMap: Map.empty }
                                   baseArgs = Array.mapWithIndex (\i a -> if i == pIdx then pLocalExpr else rewrite aliases a) pa.args
                                   extraArgs = map (\f ->
                                     fromMaybe (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))) (Map.lookup f.prop updInfo.propMap)
                                   ) updatedSpecs <> [ if updInfo.isUpd then NeutralExpr (Typed Boolean (NeutralExpr (Lit (LitBoolean true)))) else dirtyExpr ]
                               in case NonEmptyArray.fromArray (baseArgs <> extraArgs) of
                                 Just nea -> NeutralExpr (App pa.head nea)
                                 Nothing -> e
                             else NeutralExpr (map (rewrite aliases) syn)
                        _ -> NeutralExpr (map (rewrite aliases) syn)
                      rustTyOf t = case unwrapType t of
                        Number -> "f64"
                        Boolean -> "bool"
                        _ -> "i64"
                      unwrapOf t = case unwrapType t of
                        Number -> "unwrap_number()"
                        Boolean -> "unwrap_bool()"
                        _ -> "unwrap_int()"
                      initField f =
                        let mutKw = if f.updated then "mut " else ""
                            readExpr = case mbStruct of
                              Just sn ->
                                let directVal = case lookupRecordFieldKind typedLayouts sn f.prop of
                                      Just fk ->
                                        if fieldKindExprType fk == unwrapType f.ty then "__rr." <> recordFieldIdent renames f.prop
                                        else fieldKindBoxExpr fk ("__rr." <> recordFieldIdent renames f.prop) <> "." <> unwrapOf f.ty
                                      Nothing -> "__rr." <> recordFieldIdent renames f.prop <> ".as_ref().unwrap()." <> unwrapOf f.ty
                                in "match &" <> p <> " { purust_core::Value::" <> sn <> "(ref __rr) => " <> directVal <> ", __rb => (__rb.__purust_borrow_" <> fieldBase renames f.prop <> "())." <> unwrapOf f.ty <> " }"
                              Nothing -> "((&" <> p <> ").__purust_borrow_" <> fieldBase renames f.prop <> "())." <> unwrapOf f.ty
                        in "let " <> mutKw <> f.varName <> ": " <> rustTyOf f.ty <> " = " <> readExpr <> ";\n    "
                      initCode =
                        String.joinWith "" (map initField fieldSpecs) <> "let mut " <> dirtyVar <> ": bool = false;\n    "
                      readOnlyBound = map (\f -> Tuple f.varName f.ty) readOnlySpecs
                      extraParams = map _.varName updatedSpecs <> [ dirtyVar ]
                      extraParamPairs = map (\f -> Tuple f.varName f.ty) updatedSpecs <> [ Tuple dirtyVar Boolean ]
                      exitFields = map (\f -> { prop: f.prop, varName: f.varName, ty: f.ty }) updatedSpecs
                    in Just
                         { param: p
                         , dirtyVar
                         , structName: mbStruct
                         , exitFields
                         , readOnlyBound
                         , extraParams
                         , extraParamPairs
                         , initCode
                         , body: rewrite (Set.singleton p) body
                         }
                  else Nothing
             _ -> Nothing
  in Array.findMap tryParam (Array.mapWithIndex Tuple paramPairs)

disjointTupleMoveVars :: ValueEnums -> String -> Map String UnboxedRetKind -> Set String -> NeutralExpr -> Array NeutralExpr -> Set String
disjointTupleMoveVars valueEnums currentMod unboxedVars outerAlive curExpr laterExprs =
  if Map.isEmpty unboxedVars || Array.null laterExprs then Set.empty
  else
    let identOf mbId lvl = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        usage isRightUnpacked targetVar e@(NeutralExpr syn) = case syn of
          Typed _ inner -> usage isRightUnpacked targetVar inner
          Syn.TypeApp inner _ -> usage isRightUnpacked targetVar inner
          Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ idx)
            | not isRightUnpacked
            , localVarName base == Just targetVar
            , modName <- case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
            , modName == "Data_Tuple" && sanitizeIdent cn == "Tuple" && (idx == 0 || idx == 1) ->
                Just { count: 1, fields: Set.singleton idx }
            | isRightUnpacked
            , modName <- case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
            , modName == "Data_Tuple" && sanitizeIdent cn == "Tuple" && (idx == 0 || idx == 1)
            , NeutralExpr (Accessor innerBase (GetCtorField (Qualified rMbMod _) _ _ (Ident rCn) _ 0)) <- stripCodegenWrappers base
            , rModName <- case rMbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
            , rModName == "Data_Either" && sanitizeIdent rCn == "Right"
            , localVarName innerBase == Just targetVar ->
                Just { count: 1, fields: Set.singleton idx }
          Local mbId lvl ->
            if identOf mbId lvl == targetVar then Nothing
            else Just { count: 0, fields: Set.empty }
          Abs _ _ ->
            if Set.member targetVar (freeVariables e) then Nothing else Just { count: 0, fields: Set.empty }
          UncurriedAbs _ _ ->
            if Set.member targetVar (freeVariables e) then Nothing else Just { count: 0, fields: Set.empty }
          UncurriedEffectAbs _ _ ->
            if Set.member targetVar (freeVariables e) then Nothing else Just { count: 0, fields: Set.empty }
          LetRec _ bs b ->
            let bsArr = NonEmptyArray.toArray bs
                shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) bsArr
            in if Array.any (\(Tuple _ v) -> Set.member targetVar (freeVariables v)) bsArr then Nothing
               else if shadowed then Just { count: 0, fields: Set.empty }
               else usage isRightUnpacked targetVar b
          Let mbId lvl v b -> do
            uv <- usage isRightUnpacked targetVar v
            if identOf mbId lvl == targetVar then Just uv
            else do
              ub <- usage isRightUnpacked targetVar b
              Just { count: uv.count + ub.count, fields: Set.union uv.fields ub.fields }
          EffectBind mbId lvl v b -> do
            uv <- usage isRightUnpacked targetVar v
            if identOf mbId lvl == targetVar then Just uv
            else do
              ub <- usage isRightUnpacked targetVar b
              Just { count: uv.count + ub.count, fields: Set.union uv.fields ub.fields }
          _ ->
            Array.foldl (\mbAcc ch -> do
              acc <- mbAcc
              u <- usage isRightUnpacked targetVar ch
              pure { count: acc.count + u.count, fields: Set.union acc.fields u.fields }
            ) (Just { count: 0, fields: Set.empty }) (exprChildren e)
        checkCandidate v isRightUnpacked t0 t1 =
          if Set.member v outerAlive then Nothing
          else do
            uCur <- usage isRightUnpacked v curExpr
            guard (uCur.count > 0)
            uLaters <- traverse (usage isRightUnpacked v) laterExprs
            let laterFields = Array.foldl (\s u -> Set.union s u.fields) Set.empty uLaters
                copy0 = copyScalarType valueEnums currentMod t0
                copy1 = copyScalarType valueEnums currentMod t1
            guard (copy0 || not (Set.member 0 uCur.fields && Set.member 0 laterFields))
            guard (copy1 || not (Set.member 1 uCur.fields && Set.member 1 laterFields))
            pure v
        candidates = Array.mapMaybe (\(Tuple v uk) -> case uk of
          UnboxedTuple t0 t1 -> checkCandidate v false t0 t1
          UnboxedRightTupleUnpacked _ t0 t1 -> checkCandidate v true t0 t1
          _ -> Nothing
        ) (Map.toUnfoldable unboxedVars :: Array (Tuple String UnboxedRetKind))
    in Set.fromFoldable candidates
