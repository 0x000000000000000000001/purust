-- | Let-binding arm dispatcher orchestrating fused lookup/branch/chain/unboxed let lowering.
module Purust.CodeGen.Expr.Let
  ( emitLetArm
  ) where

import Prelude
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import PureScript.Backend.Optimizer.CoreFn (Ident)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level)
import Purust.CodeGen.Array.Analysis (inlineEffectLetWith)
import Purust.CodeGen.Effect.Emit (emitTailRecEffect)
import Purust.CodeGen.Expr.LetFlatChain (tryEmitAltJoinTco, tryEmitFlatLetChain, tryEmitFlatMapLet, tryEmitFusedListOrScalarRecLet, tryEmitTwoListPopLet)
import Purust.CodeGen.Expr.LetFusedBranches (tryEmitFusedMapFindMinMax, tryEmitFusedRegexMatchLenBranch, tryEmitFusedSplitFold, tryEmitFusedUnconsBranch)
import Purust.CodeGen.Expr.LetMapLookup (tryEmitFusedMapLookup)
import Purust.CodeGen.Expr.LetOptBranch (tryEmitFusedOptBranch)
import Purust.CodeGen.Expr.LetUnboxed (shadowLetReuseContext, tryEmitBorrowedRefOrAdtLet, tryEmitCuSliceOrStackStrLet, tryEmitDeadCellTransfer, tryEmitDeferredDirectEffLet, tryEmitLinearOrQueueLet, tryEmitRecDeltaOrDirectRecLet, tryEmitUnboxedFieldLet, tryEmitUnboxedLet)
import Purust.CodeGen.Ir.Analysis (argLoopContext, canHitFailCtor, continuesLoop, extractTailRecCallback, tailRecEffectCall)
import Purust.CodeGen.Ir.Core (alwaysDiverges, boxedTyForUnboxed, inferTypeExpr, isDeadPureNullary, unboxRet)
import Purust.CodeGen.Ir.Simplify (inlineLocalCtorHelperLet, inlineSingleStateTraverseLet, inlineSingleUseLazyLet, inlineVirtualRecordLet)
import Purust.CodeGen.ReuseContextOps (firstLazyOr)
import Purust.CodeGen.TypeRepr (boxUnbox, freeVariables, inlineCtorBranchLet, inlineJoinThunk, inlinePartialAppLet, localIdentOf, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (ExprCtx)

emitLetArm :: ExprCtx -> Maybe Ident -> Level -> NeutralExpr -> NeutralExpr -> String
emitLetArm exprCtx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } mbId lvl val body =
  let
    name = localIdentOf mbId lvl
    bodyVars = freeVariables body
    aliveForVal = Set.union alive (case reuseContext.altFailJoin of
      Just aj | canHitFailCtor aj.failCtor body -> Set.union bodyVars aj.fbAlive
      _ -> bodyVars)
    valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
    newBound = Map.insert name valTy bound
    deadCode = if Set.member name bodyVars then "" else "    drop(" <> name <> ");\n"
    newMbLoop = case mbLoop of
      Just l | l.name == name -> Nothing
      _ -> mbLoop
    noUnboxedOrPush = not (isJust reuseContext.targetUnboxedRet || isJust reuseContext.targetArrayPush)
    reEmitInCtx = emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock
    inlineTailRecInLet _ =
      if isJust reuseContext.targetArrayPush then Nothing
      else case stripCodegenWrappers body of
        NeutralExpr (App fn args)
          | Just trCall <- tailRecEffectCall currentMod fn (NonEmptyArray.toArray args)
          , localVarName trCall.callback == Just name
          , not (Set.member name (freeVariables trCall.seed))
          , not (Set.member name (freeVariables val))
          , isJust (extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields bound val) ->
              let trCode = emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive inEffectBlock val trCall.seed
              in Just $ case reuseContext.targetUnboxedRet of
                Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) trCode)
                Nothing -> trCode
        _ -> Nothing
    tryInlinePartialApp _ = map (\inlinedPartial ->
      let origTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
          inlinedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inlinedPartial
          raw = reEmitInCtx inlinedPartial
      in if inEffectBlock || isJust reuseContext.targetUnboxedRet || continuesLoop currentMod newMbLoop inlinedPartial || alwaysDiverges inlinedPartial
         then raw
         else boxUnbox renames valueEnums globalClassFields currentMod origTy inlinedTy raw
    ) (inlinePartialAppLet currentMod aritiesMap name val body)
    emitAfterBodyReuse _ =
      let bodyReuse = shadowLetReuseContext currentMod name val newMbLoop reuseContext
          emitPlainFallback _ =
            "{\n    let mut " <> name <> " = " <> emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val <> ";\n" <>
            deadCode <>
            "    " <> emitExpr renames valueEnums currentMod allZeroArity bodyReuse newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n}"
      in firstLazyOr
        [ \_ -> tryEmitUnboxedLet exprCtx bodyReuse name newBound newMbLoop aliveForVal deadCode val body
        , \_ -> tryEmitUnboxedFieldLet exprCtx bodyReuse name newBound newMbLoop bodyVars aliveForVal val body
        , \_ -> tryEmitDeferredDirectEffLet exprCtx bodyReuse name newBound newMbLoop aliveForVal val body
        , \_ -> tryEmitBorrowedRefOrAdtLet exprCtx bodyReuse name newBound newMbLoop bodyVars val body
        , \_ -> tryEmitRecDeltaOrDirectRecLet exprCtx bodyReuse name newBound newMbLoop bodyVars aliveForVal val body
        , \_ -> tryEmitFlatLetChain exprCtx newBound
        ] emitPlainFallback
  in firstLazyOr
    [ inlineTailRecInLet
    , \_ -> tryEmitFusedMapLookup exprCtx name newBound newMbLoop val body
    , \_ -> if isJust reuseContext.targetArrayPush then Nothing else tryEmitFusedMapFindMinMax exprCtx name newBound newMbLoop val body
    , \_ -> if isJust reuseContext.targetArrayPush then Nothing else tryEmitFusedOptBranch exprCtx name newBound newMbLoop val body
    , \_ -> if noUnboxedOrPush then tryEmitFusedUnconsBranch exprCtx name newBound newMbLoop val body else Nothing
    , \_ -> if noUnboxedOrPush then tryEmitFusedRegexMatchLenBranch exprCtx name newBound newMbLoop val body else Nothing
    , \_ -> if noUnboxedOrPush then tryEmitFusedSplitFold exprCtx name newBound val body else Nothing
    , \_ -> tryEmitFlatMapLet exprCtx name newBound newMbLoop aliveForVal val body
    , \_ -> tryEmitFusedListOrScalarRecLet exprCtx name newBound newMbLoop val body
    , \_ -> if inEffectBlock then map (emitExpr renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive true) (inlineEffectLetWith reuseContext currentMod name val body) else Nothing
    , \_ -> map reEmitInCtx (inlineJoinThunk name val body)
    , tryInlinePartialApp
    , \_ -> map reEmitInCtx (inlineSingleStateTraverseLet currentMod reuseContext name val body)
    , \_ -> map reEmitInCtx (inlineVirtualRecordLet currentMod name val body)
    , \_ -> map reEmitInCtx (inlineSingleUseLazyLet currentMod name val body)
    , \_ -> tryEmitTwoListPopLet exprCtx name newBound newMbLoop val body
    , \_ -> map reEmitInCtx (inlineLocalCtorHelperLet currentMod reuseContext.localCtorHelpers name mbId lvl val body)
    , \_ -> map reEmitInCtx (inlineCtorBranchLet name mbId lvl val body)
    , \_ -> tryEmitAltJoinTco exprCtx name lvl newBound newMbLoop val body
    , \_ -> tryEmitDeadCellTransfer exprCtx val
    , \_ -> tryEmitLinearOrQueueLet exprCtx name newBound newMbLoop aliveForVal deadCode val body
    , \_ -> tryEmitCuSliceOrStackStrLet exprCtx name newMbLoop bodyVars aliveForVal val body
    , \_ -> if not (Set.member name bodyVars) && isDeadPureNullary val then Just (reEmitInCtx body) else Nothing
    , \_ -> if isJust reuseContext.targetUnboxedRet && localVarName body == Just name then Just (reEmitInCtx val) else Nothing
    ] emitAfterBodyReuse
