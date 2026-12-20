-- | Zero-cost labeled-block lowering for tail-only unit join-point thunks.
-- | Replaces boxed `Arc::new(move |_| ...)` fallback thunks emitted for pattern
-- | guards with structured `'__jp_r: { '__jp_f: { ... }; <joinBody> }` blocks,
-- | avoiding heap allocation, capture cloning, code duplication, and preserving TCO.
module Purust.CodeGen.Expr.LetTailJoin
  ( tryEmitTailJoinBlock
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, evalEffectCode)
import Purust.CodeGen.Ir.Core (alwaysDiverges, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)
import Purust.CodeGen.Expr.LetFlatChain (sinkShortCircuitLets)
import Purust.CodeGen.Ir.TailJoin (extractUnitJoinBody, isTailOnlyJoinSpine, matchTailUnitJoin)
import Purust.CodeGen.ReuseContextOps (clearBranchTargets, shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, exprMentionsVar, freeVariables, isEffectNode, localIdentOf, localVarName)
import Purust.CodeGen.Types (ExprCtx, LoopContext)

labelSuffix :: String -> Level -> String
labelSuffix nm lvl =
  let raw = unwrap lvl
      lvlTag = if raw >= 0 then show raw else "n" <> show (negate raw)
  in nm <> "_" <> lvlTag

tryEmitTailJoinBlock
  :: ExprCtx
  -> String
  -> Level
  -> Map.Map String ExprType
  -> Maybe LoopContext
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitTailJoinBlock
  { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, alive, inEffectBlock }
  name lvl newBound newMbLoop val body = do
  guard (isNothing reuseContext.altFailJoin
    && isNothing reuseContext.targetArrayPush
    && isNothing reuseContext.targetUnboxedEffScalar
    && isNothing reuseContext.targetStrOut
    && not reuseContext.targetCowStr)
  joinBody <- matchTailUnitJoin name val body
  let
    suffix = labelSuffix name lvl
    retLabel = "'__jp_r_" <> suffix
    fallLabel = "'__jp_f_" <> suffix
    expectedTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
    expandFvs rCtx e = expandLocalFnCaptures rCtx.localDirectFns (freeVariables e)
    joinFvs = expandFvs reuseContext joinBody

    activeFvs activeMap e =
      Array.foldl (\acc (Tuple nm info) -> if exprMentionsVar nm e then Set.union acc info.fvs else acc) Set.empty (Map.toUnfoldable activeMap :: Array (Tuple String { label :: String, fvs :: Set.Set String }))

    emitResultExpr curReuse curBound curAlive e =
      if continuesLoop currentMod newMbLoop e || alwaysDiverges e || isJust curReuse.targetUnboxedRet then
        emitExpr renames valueEnums currentMod allZeroArity curReuse newMbLoop aritiesMap globalClassFields curBound curAlive inEffectBlock e
      else if inEffectBlock then
        if executesInEffectBlockWith curReuse currentMod e then
          emitExpr renames valueEnums currentMod allZeroArity curReuse newMbLoop aritiesMap globalClassFields curBound curAlive true e
        else
          let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse newMbLoop aritiesMap globalClassFields curBound curAlive false e
              ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound e
          in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any ty raw)
      else
        let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse newMbLoop aritiesMap globalClassFields curBound curAlive false e
            ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound e
        in boxUnbox renames valueEnums globalClassFields currentMod expectedTy ty raw

    mentionsAnyActive activeMap e =
      Array.any (\nm -> exprMentionsVar nm e) (Array.fromFoldable (Map.keys activeMap))

    emitSpine activeMap curReuse curBound outerAlive e =
      if not (mentionsAnyActive activeMap e) then
        let leafCode = emitResultExpr curReuse curBound outerAlive e
        in if continuesLoop currentMod newMbLoop e || alwaysDiverges e then leafCode
           else "break " <> retLabel <> " " <> leafCode <> ";"
      else case e of
        NeutralExpr (Typed _ inner) -> emitSpine activeMap curReuse curBound outerAlive inner
        NeutralExpr (Syn.TypeApp inner _) -> emitSpine activeMap curReuse curBound outerAlive inner
        NeutralExpr (App fn _)
          | Just nm <- localVarName fn
          , Just info <- Map.lookup nm activeMap ->
              "break " <> info.label <> ";"
        NeutralExpr (UncurriedApp fn _)
          | Just nm <- localVarName fn
          , Just info <- Map.lookup nm activeMap ->
              "break " <> info.label <> ";"
        NeutralExpr (Branch branches def) ->
          let bsArr = NonEmptyArray.toArray branches
              condBoxCtx = clearBranchTargets curReuse
              defFvs = Set.union (expandFvs curReuse def) (activeFvs activeMap def)
              armFvsArr = map (\(Pair c arm) -> Set.unions [ expandFvs curReuse c, expandFvs curReuse arm, activeFvs activeMap arm ]) bsArr
              nBs = Array.length bsArr
              subseqFvs idx =
                Array.foldl Set.union defFvs (Array.slice (idx + 1) nBs armFvsArr)
              emitBranch idx (Pair cond arm) =
                let armFvs = Set.union (expandFvs curReuse arm) (activeFvs activeMap arm)
                    condAlive = Set.unions [ outerAlive, armFvs, subseqFvs idx ]
                    condTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                    condRaw = emitExpr renames valueEnums currentMod allZeroArity condBoxCtx (argLoopContext newMbLoop) aritiesMap globalClassFields curBound condAlive false cond
                    condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
                    armCode = emitSpine activeMap curReuse curBound outerAlive arm
                in "if (" <> condCode <> ") {\n        " <> armCode <> "\n    }"
              bsCode = Array.mapWithIndex emitBranch bsArr
              defCode = "{\n        " <> emitSpine activeMap curReuse curBound outerAlive def <> "\n    }"
          in String.joinWith " else " bsCode <> " else " <> defCode
        NeutralExpr (Let lId lLvl lVal lBody) ->
          case if inEffectBlock || mentionsAnyActive activeMap lVal then Nothing else sinkShortCircuitLets lId lLvl lVal lBody of
            Just sunkExpr -> emitSpine activeMap curReuse curBound outerAlive sunkExpr
            Nothing ->
              let lNm = localIdentOf lId lLvl
                  nestedJoinMb =
                    if Map.member lNm activeMap then Nothing
                    else case extractUnitJoinBody lNm lVal of
                      Just jb2 | not (isEffectNode jb2) ->
                        case isTailOnlyJoinSpine lNm (Set.singleton lNm) lBody of
                          Just c2 | c2 >= 1 -> Just jb2
                          _ -> Nothing
                      _ -> Nothing
              in case nestedJoinMb of
                Just jb2 ->
                  let fall2 = "'__jp_f_" <> labelSuffix lNm lLvl
                      jb2Fvs = Set.union (expandFvs curReuse jb2) (activeFvs activeMap jb2)
                      activeMap2 = Map.insert lNm { label: fall2, fvs: jb2Fvs } activeMap
                      bodyCode2 = emitSpine activeMap2 curReuse curBound outerAlive lBody
                      jb2Code = emitSpine activeMap curReuse curBound outerAlive jb2
                  in "{\n    " <> fall2 <> ": {\n        " <> bodyCode2 <> "\n    };\n    " <> jb2Code <> "\n}"
                Nothing ->
                  let lValTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                      lActive = Map.delete lNm activeMap
                      lBodyFvs = Set.union (Set.delete lNm (expandFvs curReuse lBody)) (activeFvs lActive lBody)
                      lValAlive = Set.union outerAlive lBodyFvs
                      lValCode = emitExpr renames valueEnums currentMod allZeroArity (clearBranchTargets curReuse) (argLoopContext newMbLoop) aritiesMap globalClassFields curBound lValAlive false lVal
                      lReuse = shadowReuseVars [ lNm ] curReuse
                      lBound = Map.insert lNm lValTy curBound
                      bindStmt = if lNm == "_" then "let _ = " <> lValCode <> ";\n" else "let mut " <> lNm <> " = " <> lValCode <> ";\n"
                  in "{\n    " <> bindStmt <> "    " <> emitSpine lActive lReuse lBound outerAlive lBody <> "\n}"
        _ ->
          let leafCode = emitResultExpr curReuse curBound (Set.union outerAlive (activeFvs activeMap e)) e
          in if continuesLoop currentMod newMbLoop e || alwaysDiverges e then leafCode
             else "break " <> retLabel <> " " <> leafCode <> ";"

    loopLabelMb = case newMbLoop of
      Just lp | lp.tco -> Just ("'__purust_tco_" <> lp.name)
      _ -> reuseContext.tcoLoopLabel
    spineReuse = reuseContext
      { deadCellCandidates = Map.empty
      , tcoLoopLabel = loopLabelMb
      , tailLocalFnCaps = Map.mapMaybe (\cs -> let cs' = Set.difference cs joinFvs in if Set.isEmpty cs' then Nothing else Just cs') reuseContext.tailLocalFnCaps
      }
    joinReuse = reuseContext { tcoLoopLabel = loopLabelMb }
    spineCode = emitSpine (Map.singleton name { label: fallLabel, fvs: joinFvs }) spineReuse bound alive body
    joinCode = emitResultExpr joinReuse bound alive joinBody
    usesRet = String.contains (Pattern ("break " <> retLabel)) spineCode
    innerBlock = fallLabel <> ": {\n        " <> spineCode <> "\n    };\n    " <> joinCode
  pure $
    if usesRet then
      "(" <> retLabel <> ": {\n    " <> innerBlock <> "\n})"
    else
      "{\n    " <> innerBlock <> "\n}"
