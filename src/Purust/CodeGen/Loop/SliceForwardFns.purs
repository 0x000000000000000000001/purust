-- | Intra-module `&[u8]`/`&[i32]`/`&[f64]` slice parameter forwarding analysis
-- | (`__sl` generic companions via `purust_core::PurustIntSlice` and `&[f64]`).
module Purust.CodeGen.Loop.SliceForwardFns
  ( computeSliceForwardFns
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..))
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall, paramIsInvariantInSelfCalls)
import Purust.CodeGen.Ir.Core (dedupArgs)
import Purust.CodeGen.TypeRepr (boundNames, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, freeVariables, localVarName, sanitizeIdent, unwrapType)
import Purust.CodeGen.Types (FusedOptCall(..), SliceForwardParam)
import Purust.DataLayout (ValueEnums)

hasAnyLetRec :: NeutralExpr -> Boolean
hasAnyLetRec e@(NeutralExpr syn) = case syn of
  LetRec _ _ _ -> true
  _ -> Array.any hasAnyLetRec (exprChildren e)

-- | Compute module-local `valBorrowFns` that index-read or forward up to 2
-- | `Array Int` / `Array Number` parameters, so callers already holding hoisted
-- | slices (`&[u8]`/`&[i32]`/`&[f64]`) can call `<fn>__sl` directly with zero
-- | redundant `byte_array_slice_now()` / `number_array_slice_now()` dispatches.
computeSliceForwardFns
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Set Int)
  -> Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String (Array SliceForwardParam)
computeSliceForwardFns valueEnums modNameStr aritiesMap valBorrowFns excluded namedGroups =
  let
    directIdxVars :: NeutralExpr -> Set String
    directIdxVars = go
      where
      go e@(NeutralExpr syn) =
        let self = case matchFusedOptCall modNameStr e of
              Just (OptArrayIndex arrE _) -> maybe Set.empty Set.singleton (localVarName arrE)
              _ -> case syn of
                PrimOp (Op2 OpArrayIndex arrE _) -> maybe Set.empty Set.singleton (localVarName arrE)
                Accessor arrE (GetIndex idx) | idx >= 0 -> maybe Set.empty Set.singleton (localVarName arrE)
                App fn args
                  | directCallName modNameStr fn == Just "Data_Array_unsafeIndexImpl" || directCallName modNameStr fn == Just "Data_Array_indexImpl"
                  , [ arrE, _ ] <- NonEmptyArray.toArray args -> maybe Set.empty Set.singleton (localVarName arrE)
                UncurriedApp fn [ arrE, _ ]
                  | directCallName modNameStr fn == Just "Data_Array_unsafeIndexImpl" || directCallName modNameStr fn == Just "Data_Array_indexImpl" ->
                      maybe Set.empty Set.singleton (localVarName arrE)
                _ -> Set.empty
        in Array.foldl (\acc ch -> Set.union acc (go ch)) self (exprChildren e)

    collectCalls :: NeutralExpr -> Array { callee :: String, args :: Array (Maybe String) }
    collectCalls = go
      where
      go e@(NeutralExpr syn) =
        let self = case syn of
              App fn args -> case directCallName modNameStr fn of
                Just cNm -> [ { callee: cNm, args: map localVarName (NonEmptyArray.toArray args) } ]
                Nothing -> []
              UncurriedApp fn args -> case directCallName modNameStr fn of
                Just cNm -> [ { callee: cNm, args: map localVarName args } ]
                Nothing -> []
              _ -> []
        in self <> Array.concatMap go (exprChildren e)

    decls = Array.concatMap (\g ->
      let isSelfRecGroup = g.recursive && Array.length g.bindings == 1
      in Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in do
          guard (rawNm /= "main" && not (Set.member identName excluded))
          vIdxs <- Map.lookup identName valBorrowFns
          fnTy <- Map.lookup identName aritiesMap
          let argTypes = extractAllArgTypes fnTy
              arity = Array.length argTypes
              innerExpr = case expr of
                NeutralExpr (Typed _ inner) -> inner
                _ -> expr
          guard (arity > 0)
          Tuple rawParams body <- extractAbsParams arity innerExpr
          guard (not (hasAnyLetRec body))
          let deduped = map sanitizeIdent (dedupArgs rawParams)
              shadowed = boundNames body
              fvs = freeVariables body
              cands = Array.mapMaybe (\i -> do
                guard (Set.member i vIdxs)
                pNm <- Array.index deduped i
                pTy <- Array.index argTypes i
                guard (pNm /= "_" && not (Set.member pNm shadowed) && Set.member pNm fvs)
                guard (codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == "crate::UnknownType")
                guard (not isSelfRecGroup || paramIsInvariantInSelfCalls modNameStr identName i pNm body)
                case unwrapType pTy of
                  Array Int -> Just { paramIdx: i, pNm, isNum: false }
                  Array Number -> Just { paramIdx: i, pNm, isNum: true }
                  _ -> Nothing
              ) (Array.range 0 (arity - 1))
          guard (not (Array.null cands))
          pure
            { name: identName
            , arity
            , cands
            , idxVars: directIdxVars body
            , calls: collectCalls body
            }
      ) g.bindings
    ) namedGroups

    declArity = Map.fromFoldable (map (\d -> Tuple d.name d.arity) decls)

    step cur = Array.foldl (\acc d ->
      let active = Array.take 2 $ Array.mapMaybe (\c ->
            let direct = Set.member c.pNm d.idxVars
                forwarded = Array.any (\call ->
                  call.callee /= d.name
                    && maybe false (_ == Array.length call.args) (Map.lookup call.callee declArity)
                    && case Map.lookup call.callee cur of
                         Just cParams ->
                           Array.any (\cp ->
                             cp.isNum == c.isNum
                               && fromMaybe Nothing (Array.index call.args cp.paramIdx) == Just c.pNm
                           ) cParams
                         Nothing -> false
                ) d.calls
            in if direct || forwarded then Just { paramIdx: c.paramIdx, isNum: c.isNum } else Nothing
          ) d.cands
      in if Array.null active then acc else Map.insert d.name active acc
    ) Map.empty decls

    sameMap m1 m2 =
      Map.size m1 == Map.size m2
        && Array.all (\(Tuple k v1) -> Map.lookup k m2 == Just v1) (Map.toUnfoldable m1 :: Array _)

    fix fuel cur =
      if fuel <= 0 then cur
      else let next = step cur in if sameMap cur next then cur else fix (fuel - 1) next
  in fix 6 Map.empty
