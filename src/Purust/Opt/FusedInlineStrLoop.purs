-- | Detect pure TCO loops that accumulate a `StackStr` parameter directly into
-- | an `InlineStrArray` (`Array String`) parameter, allowing a register-held
-- | inline byte buffer fast loop with zero double-copy and cold spill fallback.
module Purust.Opt.FusedInlineStrLoop
  ( analyzeFusedInlineStr
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (FusedInlineStrSpec, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.LoopVecOpt (matchArraySnoc, matchStackStrAppend)

analyzeFusedInlineStr
  :: ValueEnums
  -> String
  -> String
  -> Array (Tuple String ExprType)
  -> Set Int
  -> Map String { paramIdx :: Int, vecVar :: String }
  -> Set String
  -> Maybe UnboxedRetKind
  -> NeutralExpr
  -> Maybe FusedInlineStrSpec
analyzeFusedInlineStr valueEnums currentMod fnName paramPairs strBorrowIdxs snocStrParamsMap stackStrAccSet localUnboxedRet body = do
  guard (localUnboxedRet == Just UnboxedStrArray)
  Tuple accParam { paramIdx: accIdx } <- case (Map.toUnfoldable snocStrParamsMap :: Array (Tuple String { paramIdx :: Int, vecVar :: String })) of
    [ pair ] -> Just pair
    _ -> Nothing
  curParam <- case (Set.toUnfoldable stackStrAccSet :: Array String) of
    [ c ] -> Just c
    _ -> Nothing
  curIdx <- Array.findIndex (\(Tuple p _) -> sanitizeIdent p == curParam) paramPairs
  guard (curIdx /= accIdx)
  let
    isCopyParam i (Tuple _ ty) =
      if Set.member i strBorrowIdxs then true
      else
        let rTy = codegenExprTypeWithValueEnums valueEnums currentMod false ty
        in rTy == "i64" || rTy == "f64" || rTy == "bool" || rTy == "char" || rTy == "()"
    otherParams = Array.mapWithIndex Tuple paramPairs
      # Array.filter (\(Tuple i _) -> i /= accIdx && i /= curIdx)
  guard (Array.all (\(Tuple i pt) -> isCopyParam i pt) otherParams)
  let
    mentionsEither e =
      let fvs = freeVariables e
      in Set.member curParam fvs || Set.member accParam fvs
    isEmptyStrLit e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitString "")) -> true
      _ -> false
    isSnocAccCur e = case matchArraySnoc currentMod accParam e of
      Just elE -> localVarName elE == Just curParam
      Nothing -> false
    arity = Array.length paramPairs
    checkTailCall args =
      if Array.length args /= arity then false
      else
        let othersOk = Array.all (\(Tuple i a) -> i == accIdx || i == curIdx || not (mentionsEither a)) (Array.mapWithIndex Tuple args)
        in if not othersOk then false
           else case Array.index args accIdx, Array.index args curIdx of
             Just accArg, Just curArg ->
               if localVarName accArg == Just accParam then
                 if localVarName curArg == Just curParam then true
                 else case matchStackStrAppend currentMod curParam curArg of
                   Just app -> not (mentionsEither app.rhs)
                   Nothing -> false
               else
                 isSnocAccCur accArg && isEmptyStrLit curArg
             _, _ -> false
    checkTail e = case stripCodegenWrappers e of
      NeutralExpr (Branch bs def) ->
        Array.all (\(Pair c b) -> not (mentionsEither c) && checkTail b) (NonEmptyArray.toArray bs)
          && checkTail def
      NeutralExpr (Let mbId lvl v b) ->
        let nm = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in nm /= curParam && nm /= accParam && not (mentionsEither v) && checkTail b
      NeutralExpr (App fn args) | localVarName fn == Just fnName ->
        checkTailCall (NonEmptyArray.toArray args)
      NeutralExpr (UncurriedApp fn args) | localVarName fn == Just fnName ->
        checkTailCall args
      _ ->
        isSnocAccCur e || localVarName e == Just accParam || not (mentionsEither e)
  guard (checkTail body)
  let shadowParams = map (\(Tuple _ (Tuple p _)) -> sanitizeIdent p) otherParams
  pure
    { curParam
    , accParam
    , spillLabel: "__fia_fast_" <> fnName
    , shadowParams
    }
