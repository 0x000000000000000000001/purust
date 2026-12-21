-- | Root-level granularity guards for `ForkJoinRec` divide-and-conquer functions.
-- | Prevents thread-pool wakeup on shallow or right-skewed trees while costing
-- | O(1) (unit-decrement Int depth) or O(minDepth) (~15 ns spine walk) once at the root.
module Purust.CodeGen.Loop.ForkJoinRecGuard
  ( RootGuardSpec
  , RootGuardResult
  , buildRootDepthGuard
  ) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendSyntax(..), Level)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, exprChildren, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.DataLayout (ValueEnums)

type RootGuardSpec =
  { modNameStr :: String
  , valueEnums :: ValueEnums
  , isHeavyLeaf :: Boolean
  , paramPairs :: Array (Tuple String ExprType)
  , mbAdtBorrow :: Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  , roBorrowParamNm :: Maybe String
  , ctorFieldRepr :: Maybe ModuleName -> String -> Int -> String
  , extractSite :: NeutralExpr -> Maybe { calls :: Array (Array NeutralExpr), preLets :: Array { mbId :: Maybe Ident, lvl :: Level, val :: NeutralExpr } }
  }

type RootGuardResult =
  { helper :: String
  , cond :: String
  }

buildRootDepthGuard :: RootGuardSpec -> NeutralExpr -> RootGuardResult
buildRootDepthGuard spec body =
  case intDepthParam of
    Just dp ->
      let minD = if spec.isHeavyLeaf then "8i64" else "15i64"
      in { helper: "", cond: " || " <> dp <> " < " <> minD }
    Nothing -> case adtSpineTarget of
      Just tgt ->
        let ctors = collectRecCtors tgt
        in if Array.null ctors then { helper: "", cond: "" }
           else
             let minL = if spec.isHeavyLeaf then "13u32" else "15u32"
                 minR = if spec.isHeavyLeaf then "6u32" else "14u32"
                 lArms = String.joinWith "" (map (mkArm Array.head) ctors)
                 rArms = String.joinWith "" (map (mkArm Array.last) ctors)
                 helper =
                   "    #[inline]\n"
                     <> "    fn __fj_spine_ok(__r: &" <> tgt.innerAdt <> ") -> bool {\n"
                     <> "        let mut __c = __r;\n"
                     <> "        for _ in 0u32.." <> minL <> " {\n"
                     <> "            match __c {\n" <> lArms <> "                _ => return false,\n            }\n"
                     <> "        }\n"
                     <> "        let mut __c = __r;\n"
                     <> "        for _ in 0u32.." <> minR <> " {\n"
                     <> "            match __c {\n" <> rArms <> "                _ => return false,\n            }\n"
                     <> "        }\n"
                     <> "        true\n"
                     <> "    }\n"
             in { helper, cond: " || !__fj_spine_ok(" <> tgt.rootRef <> ")" }
      Nothing -> { helper: "", cond: "" }
  where
  decSrcOf :: Map String String -> NeutralExpr -> Maybe String
  decSrcOf decMap e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp op) -> case op of
      Op2 (OpIntNum OpSubtract) lhs rhs -> case stripCodegenWrappers rhs of
        NeutralExpr (Lit (LitInt 1)) -> localVarName lhs
        _ -> Nothing
      Op2 (OpIntNum OpAdd) lhs rhs -> case stripCodegenWrappers rhs of
        NeutralExpr (Lit (LitInt (-1))) -> localVarName lhs
        _ -> case stripCodegenWrappers lhs of
          NeutralExpr (Lit (LitInt (-1))) -> localVarName rhs
          _ -> Nothing
      _ -> Nothing
    _ -> localVarName e >>= flip Map.lookup decMap

  collectCalls :: Map String String -> NeutralExpr -> Array (Tuple (Map String String) (Array NeutralExpr))
  collectCalls decMap e = case spec.extractSite e of
    Just site ->
      let dm' = Array.foldl (\dm l ->
            let nm = localIdentOf l.mbId l.lvl
            in case decSrcOf dm l.val of
              Just src | nm /= "_" -> Map.insert nm src dm
              _ -> dm
          ) decMap site.preLets
      in map (Tuple dm') site.calls
    Nothing -> case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl val inner) ->
        let nm = localIdentOf mbId lvl
            dm' = case decSrcOf decMap val of
              Just src | nm /= "_" -> Map.insert nm src decMap
              _ -> decMap
        in collectCalls dm' inner
      _ -> Array.concatMap (collectCalls decMap) (exprChildren e)

  fjCalls = collectCalls Map.empty body

  intDepthParam :: Maybe String
  intDepthParam =
    if Array.null fjCalls then Nothing
    else Array.findMap (\(Tuple i (Tuple pName ty)) ->
      let p = sanitizeIdent pName
      in if p /= "_" && unwrapType ty == Int
            && Array.all (\(Tuple dm args) -> maybe false (\a -> decSrcOf dm a == Just p) (Array.index args i)) fjCalls
         then Just p
         else Nothing
    ) (Array.mapWithIndex Tuple spec.paramPairs)

  stripPtr :: String -> Maybe String
  stripPtr repr =
    let inner0 = fromMaybe repr (String.stripPrefix (Pattern "std::rc::Rc<") repr)
        inner1 = fromMaybe inner0 (String.stripPrefix (Pattern "std::sync::Arc<") inner0)
    in if inner1 /= repr then String.stripSuffix (Pattern ">") inner1 else Nothing

  adtSpineTarget = case spec.mbAdtBorrow, spec.roBorrowParamNm of
    Just ab, Just pNm ->
      Just { paramNm: pNm, innerAdt: ab.innerAdt, adtRepr: ab.adtRepr, rootRef: if ab.rcBorrow then pNm <> ".as_ref()" else pNm }
    _, _ -> Array.findMap (\(Tuple pName ty) ->
      let p = sanitizeIdent pName
          repr = codegenExprTypeWithValueEnums spec.valueEnums spec.modNameStr false ty
      in if p == "_" then Nothing
         else case stripPtr repr of
           Just inner -> Just { paramNm: p, innerAdt: inner, adtRepr: repr, rootRef: p <> ".as_ref()" }
           Nothing -> Nothing
    ) spec.paramPairs

  collectRecCtors tgt =
    let
      goC acc e =
        let acc1 = case stripCodegenWrappers e of
              NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
                | localVarName base == Just tgt.paramNm
                , spec.ctorFieldRepr mbMod bCn fIdx == tgt.adtRepr ->
                    let bMod = case mbMod of
                          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                          Nothing -> spec.modNameStr
                        bEnum = if bMod == spec.modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                        k = bEnum <> "::" <> sanitizeIdent bCn
                        cur = fromMaybe [] (Map.lookup k acc)
                    in if Array.elem fIdx cur then acc else Map.insert k (Array.sort (Array.snoc cur fIdx)) acc
              _ -> acc
        in Array.foldl goC acc1 (exprChildren e)
    in Array.filter (\(Tuple _ fs) -> Array.length fs >= 2) (Map.toUnfoldable (goC Map.empty body) :: Array (Tuple String (Array Int)))

  mkArm pick (Tuple ctorPath fs) =
    let fIdx = fromMaybe 0 (pick fs)
        pats = String.joinWith ", " (map (\i -> if i == fIdx then "ref __n" else "_") (Array.range 0 fIdx)) <> ", .."
    in "                " <> ctorPath <> "(" <> pats <> ") => __c = __n.as_ref(),\n"
