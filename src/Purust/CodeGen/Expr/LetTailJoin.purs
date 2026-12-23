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
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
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
import Purust.CodeGen.Expr.LetFlatChain (sinkShortCircuitLetsWith)
import Purust.CodeGen.Expr.PrimEmit (emitFusedOptExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, evalEffectCode, extractFusedPeekBranch, matchFusedOptCall)
import Purust.CodeGen.Ir.Core (alwaysDiverges, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)
import Purust.CodeGen.Ir.TailJoin (extractUnitJoinBody, isTailOnlyJoinSpine, matchTailUnitJoin)
import Purust.CodeGen.ReuseContextOps (clearBranchTargets, shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, exprMentionsVar, freeVariables, isEffectNode, localIdentOf, localVarName, stripCodegenWrappers)
import Purust.CodeGen.Types (ExprCtx, FusedOptCall(..), LoopContext)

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

    emitSpine curRetLabel activeMap curReuse curBound curAlive e =
      if not (mentionsAnyActive activeMap e) then
        let leafCode = emitResultExpr curReuse curBound curAlive e
        in if continuesLoop currentMod newMbLoop e || alwaysDiverges e then leafCode
           else "break " <> curRetLabel <> " " <> leafCode <> ";"
      else case e of
        NeutralExpr (Typed _ inner) -> emitSpine curRetLabel activeMap curReuse curBound curAlive inner
        NeutralExpr (Syn.TypeApp inner _) -> emitSpine curRetLabel activeMap curReuse curBound curAlive inner
        NeutralExpr (App fn _)
          | Just nm <- localVarName fn
          , Just lbl <- Map.lookup nm activeMap ->
              "break " <> lbl <> ";"
        NeutralExpr (UncurriedApp fn _)
          | Just nm <- localVarName fn
          , Just lbl <- Map.lookup nm activeMap ->
              "break " <> lbl <> ";"
        NeutralExpr (Branch branches def) ->
          let bsArr = NonEmptyArray.toArray branches
              condBoxCtx = clearBranchTargets curReuse
              defFvs = expandFvs curReuse def
              armFvsArr = map (\(Pair c arm) -> Set.union (expandFvs curReuse c) (expandFvs curReuse arm)) bsArr
              nBs = Array.length bsArr
              subseqFvs idx =
                Array.foldl Set.union defFvs (Array.slice (idx + 1) nBs armFvsArr)
              emitBranch idx (Pair cond arm) =
                let armFvs = expandFvs curReuse arm
                    condAlive = Set.unions [ curAlive, armFvs, subseqFvs idx ]
                    condTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                    condRaw = emitExpr renames valueEnums currentMod allZeroArity condBoxCtx (argLoopContext newMbLoop) aritiesMap globalClassFields curBound condAlive false cond
                    condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
                    armCode = emitSpine curRetLabel activeMap curReuse curBound curAlive arm
                in "if (" <> condCode <> ") {\n        " <> armCode <> "\n    }"
              bsCode = Array.mapWithIndex emitBranch bsArr
              defCode = "{\n        " <> emitSpine curRetLabel activeMap curReuse curBound curAlive def <> "\n    }"
          in String.joinWith " else " bsCode <> " else " <> defCode
        NeutralExpr (Let lId lLvl lVal lBody) ->
          case if mentionsAnyActive activeMap lVal then Nothing else sinkShortCircuitLetsWith (maybe Set.empty (\lp -> Set.singleton lp.name) newMbLoop) lId lLvl lVal lBody of
            Just sunkExpr -> emitSpine curRetLabel activeMap curReuse curBound curAlive sunkExpr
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
                      jb2Fvs = expandFvs curReuse jb2
                      bodyCode2 = emitSpine curRetLabel (Map.insert lNm fall2 activeMap) curReuse curBound (Set.union curAlive jb2Fvs) lBody
                      jb2Code = emitSpine curRetLabel activeMap curReuse curBound curAlive jb2
                  in "{\n    " <> fall2 <> ": {\n        " <> bodyCode2 <> "\n    };\n    " <> jb2Code <> "\n}"
                Nothing ->
                  let fusedOptMb =
                        if curReuse.devMode || mentionsAnyActive activeMap lVal then Nothing
                        else do
                          optCall <- matchFusedOptCall currentMod lVal
                          let fieldVar = "__purust_opt_" <> labelSuffix lNm lLvl
                          br <- extractFusedPeekBranch lNm fieldVar lBody
                          pure { optCall, fieldVar, justArm: br.justArm, nothingArm: br.nothingArm }
                  in case fusedOptMb of
                    Just fo ->
                      let optAlive = Set.unions [ curAlive, expandFvs curReuse fo.justArm, expandFvs curReuse fo.nothingArm ]
                          Tuple optBind optExpr = emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity (clearBranchTargets curReuse) (argLoopContext newMbLoop) aritiesMap globalClassFields curBound optAlive fo.optCall
                          fieldTy = case fo.optCall of
                            OptIntFromString _ _ -> Int
                            OptStrIndexOf _ _ -> Int
                            OptStrIndexOfStartingAt _ _ _ -> Int
                            OptStrLastIndexOf _ _ -> Int
                            OptStrLastIndexOfStartingAt _ _ _ -> Int
                            OptArrayFindIndex _ _ -> Int
                            OptCharToEnum _ -> Char
                            OptCharAt _ _ -> Char
                            _ -> Any
                          somePat = case fo.optCall of
                            OptArrayIndex _ _ -> "mut " <> fo.fieldVar
                            OptArrayUpdateAt _ _ _ -> "mut " <> fo.fieldVar
                            OptForeignObjectLookup _ _ -> "mut " <> fo.fieldVar
                            _ -> "__purust_opt_raw"
                          valBind = case fo.optCall of
                            OptFromString _ -> "let mut " <> fo.fieldVar <> " = crate::mk_number(__purust_opt_raw);\n        "
                            OptIntFromString _ _ -> "let mut " <> fo.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                            OptStrIndexOf _ _ -> "let mut " <> fo.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                            OptStrIndexOfStartingAt _ _ _ -> "let mut " <> fo.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                            OptStrLastIndexOf _ _ -> "let mut " <> fo.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                            OptStrLastIndexOfStartingAt _ _ _ -> "let mut " <> fo.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                            OptArrayFindIndex _ _ -> "let mut " <> fo.fieldVar <> ": i64 = __purust_opt_raw;\n        "
                            OptCharToEnum _ -> "let mut " <> fo.fieldVar <> ": char = __purust_opt_raw;\n        "
                            OptCharAt _ _ -> "let mut " <> fo.fieldVar <> ": char = __purust_opt_raw;\n        "
                            OptArrayIndex _ _ -> ""
                            OptArrayUpdateAt _ _ _ -> ""
                            OptForeignObjectLookup _ _ -> ""
                          justReuse = shadowReuseVars [ fo.fieldVar, lNm ] curReuse
                          justBound = Map.insert fo.fieldVar fieldTy curBound
                          justActive = Map.delete fo.fieldVar (Map.delete lNm activeMap)
                          nothingReuse = shadowReuseVars [ lNm ] curReuse
                          nothingActive = Map.delete lNm activeMap
                          justCode = emitSpine curRetLabel justActive justReuse justBound curAlive fo.justArm
                          nothingCode = emitSpine curRetLabel nothingActive nothingReuse curBound curAlive fo.nothingArm
                      in "{\n    " <> optBind <> "if let std::option::Option::Some(" <> somePat <> ") = " <> optExpr <> " {\n        " <> valBind <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    }\n}"
                    Nothing ->
                      let lValTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                          lBodyFvs = Set.delete lNm (expandFvs curReuse lBody)
                          lValAlive = Set.union curAlive lBodyFvs
                          lValCode = emitExpr renames valueEnums currentMod allZeroArity (clearBranchTargets curReuse) (argLoopContext newMbLoop) aritiesMap globalClassFields curBound lValAlive false lVal
                          lReuse = shadowReuseVars [ lNm ] curReuse
                          lBound = Map.insert lNm lValTy curBound
                          lActive = Map.delete lNm activeMap
                          bindStmt = if lNm == "_" then "let _ = " <> lValCode <> ";\n" else "let mut " <> lNm <> " = " <> lValCode <> ";\n"
                      in "{\n    " <> bindStmt <> "    " <> emitSpine curRetLabel lActive lReuse lBound curAlive lBody <> "\n}"
        _ ->
          let leafCode = emitResultExpr curReuse curBound curAlive e
          in if continuesLoop currentMod newMbLoop e || alwaysDiverges e then leafCode
             else "break " <> curRetLabel <> " " <> leafCode <> ";"

    -- Flatten consecutive chained tail-only unit join points onto the single
    -- outer `retLabel` so multi-clause pattern-guard functions stay flat (depth 1)
    -- instead of nesting O(N) labeled blocks.
    collectChain acc curJoin = case stripCodegenWrappers curJoin of
      NeutralExpr (Let nextId nextLvl nextVal nextBody)
        | nextNm <- localIdentOf nextId nextLvl
        , maybe true (\lp -> nextNm /= lp.name) newMbLoop
        , Just nextJoin <- matchTailUnitJoin nextNm nextVal nextBody ->
            collectChain (Array.snoc acc { jName: nextNm, jLvl: nextLvl, jBody: nextBody }) nextJoin
      _ -> { clauses: acc, finalJoin: curJoin }
    chain = collectChain [ { jName: name, jLvl: lvl, jBody: body } ] joinBody
    loopLabelMb = case newMbLoop of
      Just lp | lp.tco -> Just ("'__purust_tco_" <> lp.name)
      _ -> reuseContext.tcoLoopLabel
    joinReuse = reuseContext { tcoLoopLabel = loopLabelMb }
    nClauses = Array.length chain.clauses
    outlineClauses =
      nClauses > 16
        && isNothing loopLabelMb
        && not inEffectBlock
        && isNothing reuseContext.targetUnboxedRet
        && not (Array.any (\cl -> continuesLoop currentMod newMbLoop cl.jBody) chain.clauses)
    finalJoinFvs = expandFvs reuseContext chain.finalJoin
    clauseFvsArr = map (\cl -> Set.delete cl.jName (expandFvs reuseContext cl.jBody)) chain.clauses
    suffixFvs idx =
      Array.foldl Set.union finalJoinFvs (Array.slice (idx + 1) nClauses clauseFvsArr)
    clauseBlocks = Array.mapWithIndex (\idx cl ->
      let fLabel = if idx == 0 then fallLabel else "'__jp_f_" <> labelSuffix cl.jName cl.jLvl <> "_" <> show idx
          restFvs = suffixFvs idx
          clAlive = Set.union alive restFvs
          clReuse = reuseContext
            { deadCellCandidates = Map.empty
            , tcoLoopLabel = loopLabelMb
            , tailLocalFnCaps = Map.mapMaybe (\cs -> let cs' = Set.difference cs restFvs in if Set.isEmpty cs' then Nothing else Just cs') reuseContext.tailLocalFnCaps
            }
      in if outlineClauses then
           let stepRet = "'__jp_sr_" <> show idx
               clCode = emitSpine stepRet (Map.singleton cl.jName fLabel) clReuse bound clAlive cl.jBody
           in if String.contains (Pattern ("break " <> stepRet)) clCode then
                "if let std::option::Option::Some(__jp_v) = __jp_step(|| {\n        let __jp_res = " <> stepRet <> ": {\n            " <> fLabel <> ": {\n                " <> clCode <> "\n            };\n            return std::option::Option::None;\n        };\n        std::option::Option::Some(__jp_res)\n    }) { break " <> retLabel <> " __jp_v; }\n"
              else
                fLabel <> ": {\n        " <> clCode <> "\n    };\n"
         else
           let clCode = emitSpine retLabel (Map.singleton cl.jName fLabel) clReuse bound clAlive cl.jBody
           in fLabel <> ": {\n        " <> clCode <> "\n    };\n"
    ) chain.clauses
    stepHelperDecl =
      if outlineClauses then
        "#[inline(never)] fn __jp_step<R, F: FnOnce() -> std::option::Option<R>>(f: F) -> std::option::Option<R> { f() }\n    "
      else ""
    allClausesCode = stepHelperDecl <> String.joinWith "    " clauseBlocks
    joinCode = emitResultExpr joinReuse bound alive chain.finalJoin
    usesRet = String.contains (Pattern ("break " <> retLabel)) allClausesCode
    innerBlock = allClausesCode <> "    " <> joinCode
  pure $
    if usesRet then
      "(" <> retLabel <> ": {\n    " <> innerBlock <> "\n})"
    else
      "{\n    " <> innerBlock <> "\n}"
