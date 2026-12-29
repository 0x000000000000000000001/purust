-- | Pure IR analyses: loop continuation, Int32 selection, owned fields, direct effect calls, and re-export hub.
module Purust.CodeGen.Ir.Analysis
  ( uniqueRecordShapeForField
  , continuesLoop
  , paramIsInvariantInSelfCalls
  , loopInt32Vars
  , activeInt32Vars
  , argLoopContext
  , selectInt32LoopVars
  , wrapColdFallback
  , wrapOutlineBranch
  , wrapInt32LoopBodies
  , smallAdditiveModFactor
  , emitFastRemEuclidI32
  , bindOwnedFields
  , ownedFieldsPattern
  , directNowEffectCall
  , directUncurriedEffectCall
  , module CountedLoopReExport
  , module FusedBranchesReExport
  , module EffTailRecReExport
  , module UnboxedVarsReExport
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.OwnedFields (OwnedFields)
import Purust.CodeGen.Ir.Core (bodyTooLargeOrNestedForInt32, bodyUsesInt32Ops, unsafeInt32Vars, varsUsedInInt32Ops)
import Purust.CodeGen.Ir.CountedLoop (countedUsizeExpr, matchBoundedLocalExpr, resolveAffineOffset, resolveAffineOffsetWith, resolveBoundedRoIdx, resolveBoundedRoIdxWith, resolveCountedOffset, resolveCountedOffsetWith, resolveInvariantOffsetWith, varyingLoopParams) as CountedLoopReExport
import Purust.CodeGen.Ir.EffTailRec (InlineEffectLetRecInfo, evalEffectCode, expandSmallDirectEffCalls, extractSelfCallArgsEff, extractTailRecCallback, inlineLocalNonEscapingEffectLets, isEffectOrSTType, isEffectType, matchInlineEffectLetRec, mergePayload, onlyTailSelfCallsEff, stripEffectLambda, stripEffectWrappers, tailRecEffectCall) as EffTailRecReExport
import Purust.CodeGen.Ir.FusedBranches (allNonRecLeavesHaveCtor, canHitFailCtor, extractFusedPeekBranch, extractFusedPeekBranchGuarded, extractFusedPeekLet, extractFusedTryBranch, replaceEitherField, replaceJustField) as FusedBranchesReExport
import Purust.CodeGen.Ir.UnboxedVars (computeLocalCtorHelpers, computeLocalRecordHelpers, copyScalarType, disjointTupleMoveVars, extractTupleCtorArgs, matchFusedOptCall, matchUnboxedAdtCtorExpr, matchUnboxedVarAccess, onlyCtorFieldOrTagReads, unboxedAccessFieldTy, unboxedVarRefValExpr, unboxedVarStrRefExpr, varUsesTagOrField) as UnboxedVarsReExport
import Purust.CodeGen.TypeRepr (boundNames, directCallName, exprChildren, getTyPrefix, localIdentOf, localVarName, recordStructName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (LoopContext, ReuseContext)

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
continuesLoop currentMod mbLoop expr = go Set.empty expr == 2
  where
  -- 0 = may return a value, 1 = always diverges (Fail), 2 = diverges and continues loop
  combine a b
    | a == 0 || b == 0 = 0
    | a == 2 || b == 2 = 2
    | otherwise = 1

  callee (NeutralExpr (Typed _ inner)) = callee inner
  callee (NeutralExpr (Syn.TypeApp inner _)) = callee inner
  callee (NeutralExpr (Var qualified@(Qualified _ (Ident name)))) =
    Just (getTyPrefix currentMod qualified <> sanitizeIdent name)
  callee (NeutralExpr (Local mbId lvl)) = Just (localIdentOf mbId lvl)
  callee _ = Nothing

  unitJoinBody (NeutralExpr syn) = case syn of
    Typed _ inner -> unitJoinBody inner
    Syn.TypeApp inner _ -> unitJoinBody inner
    Abs ps b | NonEmptyArray.length ps == 1 -> Just b
    UncurriedAbs ps b | Array.length ps == 1 -> Just b
    _ -> Nothing

  go joins (NeutralExpr syntax) = case syntax of
    Fail _ -> 1
    Typed _ inner -> go joins inner
    Syn.TypeApp inner _ -> go joins inner
    EffectDefer inner -> go joins inner
    EffectBind _ _ _ body -> go joins body
    Let mbId lvl val body ->
      let nm = localIdentOf mbId lvl
          joins' = case unitJoinBody val of
            Just jb | go joins jb == 2 -> Set.insert nm joins
            _ -> Set.delete nm joins
      in go joins' body
    LetRec _ _ body -> go joins body
    Branch branches fallback ->
      Array.foldl
        (\acc (Pair _ body) -> if acc == 0 then 0 else combine acc (go joins body))
        (go joins fallback)
        (NonEmptyArray.toArray branches)
    App fn args ->
      if (NonEmptyArray.length args == 1 && maybe false (\ln -> Set.member ln joins) (localVarName fn))
        || case mbLoop, callee fn of
          Just loop, Just name -> loop.tco && name == loop.name && NonEmptyArray.length args == Array.length loop.params
          _, _ -> false
      then 2 else 0
    UncurriedApp fn args ->
      if (Array.length args == 1 && maybe false (\ln -> Set.member ln joins) (localVarName fn))
        || case mbLoop, callee fn of
          Just loop, Just name -> loop.tco && name == loop.name && Array.length args == Array.length loop.params
          _, _ -> false
      then 2 else 0
    _ -> 0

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

activeInt32Vars :: ReuseContext -> Maybe LoopContext -> Set.Set String
activeInt32Vars reuseContext mbLoop =
  if Set.isEmpty reuseContext.localInt32Vars then loopInt32Vars mbLoop
  else Set.union reuseContext.localInt32Vars (loopInt32Vars mbLoop)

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
        usedI32 = varsUsedInInt32Ops currentMod body
        isCandidate (Tuple nm ty) =
          let san = sanitizeIdent nm
          in san /= "_"
            && unwrapType ty == Int
            && Set.member san usedI32
            && not (Set.member san shadowed)
            && not (Set.member san unsafe)
        allVars = Array.nub (Array.mapMaybe (\p@(Tuple nm _) -> if isCandidate p then Just (sanitizeIdent nm) else Nothing) (capPairs <> paramPairs))
        hasIntParam = Array.any isCandidate paramPairs
    in if hasIntParam then allVars else []

wrapColdFallback :: String -> String
wrapColdFallback blk =
  if String.contains (Pattern "return ") blk
    || String.contains (Pattern "break '") blk
    || String.contains (Pattern "continue '") blk
  then blk
  else if String.contains (Pattern "__purust_lref_") blk
    || String.contains (Pattern "__purust_starr_") blk
    || String.contains (Pattern "__purust_sb_") blk
  then "{\n            purust_core::cold_hint();\n            " <> blk <> "\n        }"
  else "purust_core::cold_call(|| {\n            " <> blk <> "\n        })"

wrapOutlineBranch :: String -> String
wrapOutlineBranch blk =
  if String.contains (Pattern "return ") blk
    || String.contains (Pattern "break '") blk
    || String.contains (Pattern "continue '") blk
    || String.contains (Pattern "__purust_lref_") blk
    || String.contains (Pattern "__purust_starr_") blk
    || String.contains (Pattern "__purust_sb_") blk
  then blk
  else "purust_core::outline_call(|| {\n            " <> blk <> "\n        })"

wrapInt32LoopBodies :: Array String -> String -> String -> String
wrapInt32LoopBodies i32Names i32Block i64Block =
  if Array.null i32Names then
    i64Block
  else
    let guardCond = String.joinWith " && " (map (\v -> "((" <> v <> " as i32) as i64) == " <> v) i32Names)
        narrowDecls = String.joinWith "\n            " (map (\v -> "let mut " <> v <> ": i32 = " <> v <> " as i32;") i32Names)
    in "if " <> guardCond <> " {\n            " <> narrowDecls <> "\n            " <> i32Block <> "\n        } else {\n            " <> wrapColdFallback i64Block <> "\n        }"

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

directNowEffectCall :: Map String { cellVar :: String, isST :: Boolean } -> String -> NeutralExpr -> Array NeutralExpr -> Maybe { target :: String, paramTypes :: Maybe (Array ExprType), borrowLast :: Boolean, hoistedCell :: Maybe String }
directNowEffectCall hoistedRefs currentMod fn args = do
  name <- directCallName currentMod fn
  let stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
      refPrefix = if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::"
      arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
      arrStPartialPrefix = if currentMod == "Data_Array_ST_Partial" then "crate::" else "Purs_Data_Array_ST_Partial::"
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
    "Data_Array_ST_length", 1 -> borrowed (arrStPrefix <> "Data_Array_ST_length_ref_now") Nothing
    "Data_Array_ST_poke", 3 -> borrowed (arrStPrefix <> "Data_Array_ST_poke_ref_now") (Just [ Int, Any, Any ])
    "Data_Array_ST_Partial_peek", 2 -> borrowed (arrStPartialPrefix <> "Data_Array_ST_Partial_peek_ref_now") (Just [ Int, Any ])
    "Data_Array_ST_Partial_peek", 3 -> borrowed (arrStPartialPrefix <> "Data_Array_ST_Partial_peek_dict_ref_now") (Just [ Any, Int, Any ])
    "Data_Array_ST_Partial_poke", 3 -> borrowed (arrStPartialPrefix <> "Data_Array_ST_Partial_poke_ref_now") (Just [ Int, Any, Any ])
    "Data_Array_ST_Partial_poke", 4 -> borrowed (arrStPartialPrefix <> "Data_Array_ST_Partial_poke_dict_ref_now") (Just [ Any, Int, Any, Any ])
    "Data_Array_ST_push", 2 -> borrowed (arrStPrefix <> "Data_Array_ST_push_ref_now") Nothing
    "Data_Array_ST_pushAll", 2 -> owned (arrStPrefix <> "Data_Array_ST_pushAll_now") Nothing
    "Data_Array_ST_splice", 4 -> owned (arrStPrefix <> "Data_Array_ST_splice_now") (Just [ Int, Int, Any, Any ])
    _, _ -> Nothing

directUncurriedEffectCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { target :: String, paramTypes :: Maybe (Array ExprType), borrowLast :: Boolean }
directUncurriedEffectCall currentMod fn args = do
  name <- directCallName currentMod fn
  let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
      arrStPartialPrefix = if currentMod == "Data_Array_ST_Partial" then "crate::" else "Purs_Data_Array_ST_Partial::"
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
    "Data_Array_ST_Partial_peekImpl", 2 -> borrowed (arrStPartialPrefix <> "Data_Array_ST_Partial_peek_ref_now") (Just [ Int, Any ])
    "Data_Array_ST_Partial_pokeImpl", 3 -> borrowed (arrStPartialPrefix <> "Data_Array_ST_Partial_poke_ref_now") (Just [ Int, Any, Any ])
    "Data_Array_ST_pushImpl", 2 -> borrowed (arrStPrefix <> "Data_Array_ST_push_ref_now") Nothing
    "Data_Array_ST_pushAllImpl", 2 -> owned (arrStPrefix <> "Data_Array_ST_pushAll_now") Nothing
    "Data_Array_ST_spliceImpl", 4 -> owned (arrStPrefix <> "Data_Array_ST_splice_now") (Just [ Int, Int, Any, Any ])
    _, _ -> Nothing
