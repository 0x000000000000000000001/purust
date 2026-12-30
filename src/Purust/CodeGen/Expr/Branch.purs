-- | Conditional branch and boxed ADT switch emission.
module Purust.CodeGen.Expr.Branch
  ( emitBranchArm
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.List (List(..))
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, exprChildren, exprMentionsVar, extractAllArgTypes, extractFinalRetType, freeVariables, localVarName, sanitizeIdent, sharedAdtUnboxInner, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (alwaysDiverges, exprSizeWithin, inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext, canHitFailCtor, continuesLoop, copyScalarType, evalEffectCode)
import Purust.CodeGen.Ir.Simplify (detectBoxedAdtSwitch, hoistBranchCtorFields)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, onlyBorrowedRefValUses)
import Purust.CodeGen.Loop.Analysis (reuseTestedNullaries)
import Purust.CodeGen.Loop.SliceBceAnalysis (refineSliceBceForCond)
import Purust.CodeGen.Expr.BitPatternOpt (tryEmitBceMismatch8Branch)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.CodeGen.ReuseContextOps (hasOutlineBlockingContext, isArenaRcInVar, isSpecialLocalVar)
import Purust.Opt.UnboxedRecState (clearMovableRecStateVars)
import Purust.DataLayout (isValueEnum)
import Purust.Opt.MapCowHelpers (InlinedMapSizeMatch(..), hasStandardMapIn, isStandardMapAdtIn, matchInlinedMapSizeOrEmptyExpr)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

emitBranchArm :: ExprCtx -> NonEmptyArray.NonEmptyArray (Pair NeutralExpr) -> NeutralExpr -> String
emitBranchArm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } branches def =
    let
      branchTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      mkMapSizeExpr mExpr =
        NeutralExpr (Typed Int (NeutralExpr (App (NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "size")))) (NonEmptyArray.singleton mExpr))))
      mkMapEmptyExpr mExpr =
        NeutralExpr (Typed Boolean (NeutralExpr (App (NeutralExpr (Var (Qualified (Just (ModuleName "Data.Map.Internal")) (Ident "isEmpty")))) (NonEmptyArray.singleton mExpr))))
      isFlatOrStd mExpr =
        -- In dev mode ordinary calls bypass map intrinsics. Synthesizing
        -- size/isEmpty there can turn their own definitions into self-calls.
        -- Keep the branch and its representation-aware tag/field reads.
        (not reuseContext.devMode && hasStandardMapIn aritiesMap)
          || fromMaybe false (map (\v -> Map.member v reuseContext.flatMapVars || Map.member v reuseContext.linearLoopMaps) (localVarName mExpr))
      mm8Mb = tryEmitBceMismatch8Branch ctx branches def
    in case mm8Mb, matchInlinedMapSizeOrEmptyExpr currentMod expr of
      Just mm8Code, _ -> mm8Code
      Nothing, Just (InlinedMapSize mExpr) | not inEffectBlock && isFlatOrStd mExpr ->
        let rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false (mkMapSizeExpr mExpr)
        in boxUnbox renames valueEnums globalClassFields currentMod branchTy Int rawCode
      Nothing, Just (InlinedMapIsEmpty mExpr negated) | not inEffectBlock && isFlatOrStd mExpr ->
        let emptyRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false (mkMapEmptyExpr mExpr)
            rawCode = if negated then "!(" <> emptyRaw <> ")" else emptyRaw
        in boxUnbox renames valueEnums globalClassFields currentMod branchTy Boolean rawCode
      Nothing, Just (InlinedMapSizeOp2Left op mExpr rhs) | not inEffectBlock && isFlatOrStd mExpr ->
        let synth = NeutralExpr (Let (Just (Ident "__purust_msz")) (Level (-950)) (mkMapSizeExpr mExpr)
              (NeutralExpr (PrimOp (Op2 op (NeutralExpr (Local (Just (Ident "__purust_msz")) (Level (-950)))) rhs))))
            rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false synth
        in boxUnbox renames valueEnums globalClassFields currentMod branchTy (inferTypeExpr currentMod aritiesMap globalClassFields bound synth) rawCode
      Nothing, Just (InlinedMapSizeOp2Right op lhs mExpr) | not inEffectBlock && isFlatOrStd mExpr ->
        let synth = NeutralExpr (Let (Just (Ident "__purust_msz")) (Level (-950)) (mkMapSizeExpr mExpr)
              (NeutralExpr (PrimOp (Op2 op lhs (NeutralExpr (Local (Just (Ident "__purust_msz")) (Level (-950))))))))
            rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false synth
        in boxUnbox renames valueEnums globalClassFields currentMod branchTy (inferTypeExpr currentMod aritiesMap globalClassFields bound synth) rawCode
      _, _ ->
        let
          arenaNonRcVars = case reuseContext.activeArena of
            Just ar -> Set.union ar.localArenaVars ar.rcInParams
            Nothing -> Set.empty
          nonRcNullaryVars = Set.unions [ reuseContext.borrowedAdtVars, Map.keys reuseContext.unboxedVars, arenaNonRcVars ]
          rawBranchesArr = map (\(Pair cond body) -> Pair cond
            (reuseTestedNullaries valueEnums currentMod nonRcNullaryVars aritiesMap globalClassFields bound cond body))
            (NonEmptyArray.toArray branches)
          collapseExhaustiveIntOrd brs fb = case stripCodegenWrappers fb of
            NeutralExpr (Fail _) ->
              let pureIntKey e = case stripCodegenWrappers e of
                    NeutralExpr (Local mbI lv) -> Just ("L:" <> case mbI of
                      Just (Ident s) -> sanitizeIdent s
                      Nothing -> "lvl_" <> show (unwrap lv))
                    NeutralExpr (Lit (LitInt n)) -> Just ("I:" <> show n)
                    NeutralExpr (Accessor base (GetProp k)) -> map (\bk -> "P:" <> bk <> "." <> k) (pureIntKey base)
                    _ -> Nothing
                  flipOrd = case _ of
                    OpLt -> OpGt
                    OpGt -> OpLt
                    OpLte -> OpGte
                    OpGte -> OpLte
                    OpEq -> OpEq
                    OpNotEq -> OpNotEq
                  extractOrd e = case stripCodegenWrappers e of
                    NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b)) -> do
                      ak <- pureIntKey a
                      bk <- pureIntKey b
                      guard (ak /= bk)
                      pure { op, a, ak, b, bk }
                    _ -> Nothing
                  normOrd aK bK e = do
                    o <- extractOrd e
                    if o.ak == aK && o.bk == bK then Just o.op
                    else if o.ak == bK && o.bk == aK then Just (flipOrd o.op)
                    else Nothing
                  sameOpNum o1 o2 = case o1, o2 of
                    OpAdd, OpAdd -> true
                    OpSubtract, OpSubtract -> true
                    OpMultiply, OpMultiply -> true
                    OpDivide, OpDivide -> true
                    _, _ -> false
                  sameExpr e1 e2 = case stripCodegenWrappers e1, stripCodegenWrappers e2 of
                    NeutralExpr (Local i1 l1), NeutralExpr (Local i2 l2) ->
                      (case i1 of
                        Just (Ident s) -> sanitizeIdent s
                        Nothing -> "lvl_" <> show (unwrap l1)) ==
                      (case i2 of
                        Just (Ident s) -> sanitizeIdent s
                        Nothing -> "lvl_" <> show (unwrap l2))
                    NeutralExpr (Var q1), NeutralExpr (Var q2) -> q1 == q2
                    NeutralExpr (Lit (LitInt n1)), NeutralExpr (Lit (LitInt n2)) -> n1 == n2
                    NeutralExpr (Lit (LitNumber n1)), NeutralExpr (Lit (LitNumber n2)) -> n1 == n2
                    NeutralExpr (Lit (LitString s1)), NeutralExpr (Lit (LitString s2)) -> s1 == s2
                    NeutralExpr (Lit (LitChar c1)), NeutralExpr (Lit (LitChar c2)) -> c1 == c2
                    NeutralExpr (Lit (LitBoolean b1)), NeutralExpr (Lit (LitBoolean b2)) -> b1 == b2
                    NeutralExpr (PrimOp (Op2 (OpIntNum o1) x1 y1)), NeutralExpr (PrimOp (Op2 (OpIntNum o2) x2 y2)) ->
                      sameOpNum o1 o2 && sameExpr x1 x2 && sameExpr y1 y2
                    NeutralExpr (PrimOp (Op1 OpIntNegate x1)), NeutralExpr (PrimOp (Op1 OpIntNegate x2)) ->
                      sameExpr x1 x2
                    NeutralExpr (Accessor b1 (GetProp k1)), NeutralExpr (Accessor b2 (GetProp k2)) ->
                      k1 == k2 && sameExpr b1 b2
                    _, _ -> false
                  mkOrdCond op a b = NeutralExpr (PrimOp (Op2 (OpIntOrd op) a b))
              in case brs of
                [ Pair c0 b0, Pair c1 b1, Pair c2 b2 ] -> case extractOrd c0 of
                  Just o0 -> case normOrd o0.ak o0.bk c1, normOrd o0.ak o0.bk c2 of
                    Just op1, Just op2 ->
                      let triples = [ Tuple o0.op b0, Tuple op1 b1, Tuple op2 b2 ]
                          findOp target = map (\(Tuple _ body) -> body) (Array.find (\(Tuple o _) -> o == target) triples)
                      in case findOp OpLt, findOp OpEq, findOp OpGt of
                        Just armLt, Just armEq, Just armGt ->
                          if sameExpr armLt armEq then
                            Tuple [ Pair (mkOrdCond OpLte o0.a o0.b) armLt ] armGt
                          else if sameExpr armGt armEq then
                            Tuple [ Pair (mkOrdCond OpLt o0.a o0.b) armLt ] armGt
                          else if sameExpr armLt armGt then
                            Tuple [ Pair (mkOrdCond OpEq o0.a o0.b) armEq ] armLt
                          else
                            Tuple [ Pair c0 b0, Pair c1 b1 ] b2
                        _, _, _ -> Tuple brs fb
                    _, _ -> Tuple brs fb
                  Nothing -> Tuple brs fb
                [ Pair c0 b0, Pair c1 b1 ] -> case extractOrd c0 of
                  Just o0 -> case normOrd o0.ak o0.bk c1 of
                    Just op1 ->
                      let isComp = case o0.op, op1 of
                            OpLt, OpGte -> true
                            OpGte, OpLt -> true
                            OpLte, OpGt -> true
                            OpGt, OpLte -> true
                            OpEq, OpNotEq -> true
                            OpNotEq, OpEq -> true
                            _, _ -> false
                      in if isComp then Tuple [ Pair c0 b0 ] b1 else Tuple brs fb
                    Nothing -> Tuple brs fb
                  Nothing -> Tuple brs fb
                _ -> Tuple brs fb
            _ -> Tuple brs fb
          Tuple branchesArr effDef = collapseExhaustiveIntOrd rawBranchesArr def
          firstUncondIsTag e = case stripCodegenWrappers e of
            NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cNm))) subj)) -> Just { mbM, cNm, subj }
            NeutralExpr (PrimOp (Op2 OpBooleanAnd l _)) -> firstUncondIsTag l
            _ -> Nothing
          loopProtectedVars = case mbLoop of
            Just l -> Set.fromFoldable (Array.cons l.name (l.params <> l.captures))
            Nothing -> Set.empty
          effBranchAlive = Set.union alive (fromMaybe Set.empty (map _.fbAlive reuseContext.altFailJoin))
          mbDeadBoxedAdt = do
            Pair firstCond _ <- Array.head branchesArr
            { mbM, cNm, subj } <- firstUncondIsTag firstCond
            xNm <- localVarName subj
            guard (Map.member xNm bound)
            guard (not (Set.member xNm effBranchAlive))
            guard (not (Set.member xNm loopProtectedVars))
            guard (not (Set.member xNm reuseContext.borrowedRefValVars))
            guard (not (Set.member xNm reuseContext.borrowedAdtVars))
            guard (not (Set.member xNm reuseContext.borrowedRcAdtVars))
            guard (not (Map.member xNm reuseContext.downcastAdtVars))
            guard (not (Map.member xNm reuseContext.unboxedVars))
            guard (not (Map.member xNm reuseContext.stackListParams))
            guard (not (Map.member xNm reuseContext.borrowedTupleVars))
            guard (not (Map.member xNm reuseContext.unboxedRecStateVars))
            guard (not (Map.member xNm reuseContext.directRecPtrVars))
            guard (not (Map.member xNm reuseContext.deferredDirectEffVars))
            guard (not (Map.member xNm reuseContext.flatMapVars))
            guard (not (Map.member xNm reuseContext.linearLoopMaps))
            guard (not (Set.member xNm reuseContext.borrowedStrVars))
            guard (not (Set.member xNm reuseContext.stackStrVars))
            guard (not (Array.any (\fn -> Array.elem xNm fn.captures) (Array.fromFoldable (Map.values reuseContext.localDirectFns))))
            guard (not (Array.any (\k -> String.indexOf (Pattern (xNm <> ":")) k == Just 0) (Array.fromFoldable (Map.keys reuseContext.hoistedCtorFields))))
            guard (codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup xNm bound)) == "crate::UnknownType")
            let ctorMod = case mbM of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> currentMod
                cName = sanitizeIdent cNm
            guard (not (ctorMod == "Data_Map_Internal" && hasStandardMapIn aritiesMap))
            ctorTy <- Map.lookup (ctorMod <> "_" <> cName) aritiesMap
            let adtTy = extractFinalRetType ctorTy
            case unwrapType adtTy of
              ADT tyNameStr _ _ -> do
                guard (not (isValueEnum valueEnums ctorMod tyNameStr))
                guard (not (isStandardMapAdtIn aritiesMap ctorMod tyNameStr))
                case reuseContext.activeArena of
                  Just ar -> guard (not (ctorMod == currentMod && sanitizeIdent tyNameStr == ar.adt.rustEnumName))
                  Nothing -> pure unit
                innerAdt <- sharedAdtUnboxInner valueEnums currentMod globalClassFields adtTy
                guard (codegenExprTypeWithValueEnums valueEnums currentMod false adtTy == ("std::rc::Rc<" <> innerAdt <> ">"))
                pure
                  { bindStmt: "let mut " <> xNm <> ": std::rc::Rc<" <> innerAdt <> "> = (" <> xNm <> ").into_class_shared::<" <> innerAdt <> ">();\n    "
                  , nextBound: Map.insert xNm adtTy bound
                  , nextReuse: reuseContext { knownValPayloadTys = Map.delete xNm reuseContext.knownValPayloadTys }
                  }
              _ -> Nothing
          effBound = fromMaybe bound (map _.nextBound mbDeadBoxedAdt)
          effReuse0 = fromMaybe reuseContext (map _.nextReuse mbDeadBoxedAdt)
          mbAdtSwitch = detectBoxedAdtSwitch valueEnums currentMod effReuse0 aritiesMap globalClassFields effBound branchesArr effDef
          effReuse = case mbAdtSwitch of
            Just sw -> sw.nextReuse
            Nothing -> effReuse0
          effBoxCtx = effReuse { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, deadCellCandidates = Map.empty, targetArrayPush = Nothing, altFailJoin = Nothing }
          -- Collect Rc<Adt> locals that are only borrowed by OpIsTag / GetCtorField
          -- in a branch condition (so guaranteed unmoved upon entering the arm).
          onlyBorrowedInCond vName = goB
            where
            goB e@(NeutralExpr syn') = case syn' of
              Typed _ inner -> goB inner
              Syn.TypeApp inner _ -> goB inner
              PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just vName -> true
              Accessor a (GetCtorField _ _ _ _ _ _) | localVarName a == Just vName -> true
              Local mbId' lvl' ->
                let nm' = case mbId' of
                      Just (Ident s) -> sanitizeIdent s
                      Nothing -> "lvl_" <> show (unwrap lvl')
                in nm' /= vName
              Abs _ _ -> not (exprMentionsVar vName e)
              UncurriedAbs _ _ -> not (exprMentionsVar vName e)
              UncurriedEffectAbs _ _ -> not (exprMentionsVar vName e)
              LetRec _ _ _ -> not (exprMentionsVar vName e)
              _ -> Array.all goB (exprChildren e)
          testedRcAdtLocals condExpr = goT condExpr
            where
            goT (NeutralExpr syn') = case syn' of
              Typed _ inner -> goT inner
              Syn.TypeApp inner _ -> goT inner
              PrimOp (Op1 (OpIsTag _) a) -> case localVarName a of
                Just nm -> [ nm ]
                Nothing -> []
              Accessor a (GetCtorField _ _ _ _ _ _) -> case localVarName a of
                Just nm -> [ nm ]
                Nothing -> []
              PrimOp (Op1 _ a) -> goT a
              PrimOp (Op2 _ l r) -> goT l <> goT r
              _ -> []
          pruneTailLocalFnAlive rCtx rawArmFvs baseAlive =
            if Map.isEmpty rCtx.tailLocalFnCaps then Tuple rCtx baseAlive
            else
              let isReachable fnNm = Set.member fnNm rawArmFvs || Set.member fnNm baseAlive
                  kept = Map.filterKeys isReachable rCtx.tailLocalFnCaps
                  dropped = Map.filterKeys (not <<< isReachable) rCtx.tailLocalFnCaps
              in if Map.isEmpty dropped then Tuple rCtx baseAlive
                 else
                   let keptCaps = Array.foldl Set.union Set.empty (Array.fromFoldable (Map.values kept))
                       otherLiveCaps = Array.foldl (\acc (Tuple fnNm lf) ->
                         if not (Map.member fnNm rCtx.tailLocalFnCaps) && isReachable fnNm
                           then Set.union acc (Set.fromFoldable lf.captures)
                           else acc
                       ) Set.empty (Map.toUnfoldable rCtx.localDirectFns :: Array (Tuple String _))
                       loopLiveCaps = case mbLoop of
                         Just lp | isReachable lp.name -> Set.fromFoldable lp.captures
                         _ -> Set.empty
                       droppedCaps = Array.foldl Set.union Set.empty (Array.fromFoldable (Map.values dropped))
                       toRemove = Set.difference droppedCaps (Set.unions [ keptCaps, otherLiveCaps, loopLiveCaps ])
                   in Tuple (rCtx { tailLocalFnCaps = kept }) (Set.difference baseAlive toRemove)
          armAliveFor bodyFvs body =
            let base = case effReuse.altFailJoin of
                  Just aj | canHitFailCtor aj.failCtor body -> Set.union alive aj.fbAlive
                  _ -> alive
            in case pruneTailLocalFnAlive effReuse bodyFvs base of
              Tuple _ a' -> a'
          armDeadCellsFor condsSoFar bodyFvs body =
            let tested = Array.nub (Array.concatMap testedRcAdtLocals condsSoFar)
                effAlive = armAliveFor bodyFvs body
                addCand acc nm =
                  if Set.member nm effAlive
                    || Set.member nm bodyFvs
                    || Set.member nm effReuse.borrowedAdtVars
                    || Set.member nm effReuse.borrowedRcAdtVars
                    || Map.member nm effReuse.unboxedVars
                    || Map.member nm effReuse.stackListParams
                    || not (Array.all (onlyBorrowedInCond nm) condsSoFar) then acc
                  else case Map.lookup nm effBound of
                    Just ty ->
                      let repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                          isActiveArenaAdt = case effReuse.activeArena of
                            Just ar -> repr == ar.adt.rcRepr
                            Nothing -> false
                      in if not isActiveArenaAdt && (String.indexOf (Pattern "std::rc::Rc<crate::") repr == Just 0
                           || String.indexOf (Pattern "std::rc::Rc<Purs_") repr == Just 0)
                         then Map.insert repr nm acc
                         else acc
                    Nothing -> acc
                baseFiltered = Map.filter (\nm -> Array.all (onlyBorrowedInCond nm) condsSoFar) effReuse.deadCellCandidates
            in Array.foldl addCand baseFiltered tested
          isBinaryBranch e = case stripCodegenWrappers e of
            NeutralExpr (Branch bs _) -> NonEmptyArray.length bs <= 2
            _ -> false
          emitBranchBodyRaw armReuse armBound armAlive body =
            if continuesLoop currentMod mbLoop body || alwaysDiverges body || isJust armReuse.targetUnboxedRet || isJust armReuse.targetUnboxedEffScalar || isJust armReuse.targetArrayPush || isJust armReuse.altFailJoin then
              emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields armBound armAlive inEffectBlock body
            else if inEffectBlock then
              if executesInEffectBlockWith armReuse currentMod body then
                emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields armBound armAlive true body
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields armBound armAlive false body
                    boxed = boxUnbox renames valueEnums globalClassFields currentMod Any
                      (inferTypeExpr currentMod aritiesMap globalClassFields armBound body) raw
                in evalEffectCode boxed
            else
              let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields armBound armAlive false body
              in boxUnbox renames valueEnums globalClassFields currentMod branchTy
                (inferTypeExpr currentMod aritiesMap globalClassFields armBound body) raw
          genBranchBodyWith armReuse armBound armFvs body =
            let
              Tuple prunedReuse prunedAlive = pruneTailLocalFnAlive armReuse armFvs alive
              cleanReuse = prunedReuse { deadCellCandidates = Map.empty, provenIntCtorVars = Map.empty, tailLocalFnCaps = Map.empty }
              otherArmsLarge = Array.length branchesArr >= 2
                || (not (exprSizeWithin 120 effDef) && Array.all (\(Pair _ b) -> not (exprSizeWithin 120 b)) branchesArr)
              shouldTryOutline =
                isNothing mbLoop
                  && not (alwaysDiverges body)
                  && not (hasOutlineBlockingContext cleanReuse)
                  && ( (Array.length branchesArr >= 6 && not (exprSizeWithin 300 body))
                    || (otherArmsLarge && not (isBinaryBranch body) && not (exprSizeWithin 2400 body))
                     )
            in
              if not shouldTryOutline then
                emitBranchBodyRaw prunedReuse armBound prunedAlive body
              else
                let
                  inArr = Array.filter (_ /= "_") (Array.fromFoldable (freeVariables body))
                  allCapturable = Array.all (\v -> Map.member v armBound && not (isSpecialLocalVar cleanReuse v)) inArr
                  clones = Array.filter (\v -> Set.member v prunedAlive) inArr
                  skipForHotClones = not (Array.null clones) && exprSizeWithin 400 body
                in
                  if not allCapturable || skipForHotClones then
                    emitBranchBodyRaw prunedReuse armBound prunedAlive body
                  else
                    let
                      innerCode = emitBranchBodyRaw cleanReuse armBound Set.empty body
                    in
                      if Array.null clones then
                        "purust_core::__purust_outline_branch(move || {\n        " <> innerCode <> "\n    })"
                      else
                        "{\n        " <> String.joinWith "" (map (\v -> "let mut " <> v <> " = " <> v <> ".clone();\n        ") clones) <> "purust_core::__purust_outline_branch(move || {\n        " <> innerCode <> "\n    })\n    }"
          -- Single-pass O(N) suffix free-variable table so large multi-arm
          -- branches avoid O(N^2) AST traversals.
          condFvsArr = map (\(Pair c _) -> freeVariables c) branchesArr
          bodyFvsArr = map (\(Pair _ b) -> freeVariables b) branchesArr
          defFv = freeVariables effDef
          nBranches = Array.length branchesArr
          varsSubsequentArr = buildSuffix (nBranches - 1) defFv Nil
            where
            buildSuffix idx cur acc
              | idx < 0 = Array.fromFoldable acc
              | otherwise =
                  let cFv = fromMaybe Set.empty (Array.index condFvsArr idx)
                      bFv = fromMaybe Set.empty (Array.index bodyFvsArr idx)
                  in buildSuffix (idx - 1) (Set.union cFv (Set.union bFv cur)) (Cons cur acc)
          branchCode = Array.mapWithIndex (\i (Pair cond body) -> 
            let 
                condsSoFar = map (\(Pair c _) -> c) (Array.take (i + 1) branchesArr)
                bodyFv = fromMaybe Set.empty (Array.index bodyFvsArr i)
                varsSubsequent = fromMaybe defFv (Array.index varsSubsequentArr i)
                deadCands = armDeadCellsFor condsSoFar bodyFv body
                armReuse0 = effReuse { deadCellCandidates = deadCands }
                hoisted = hoistBranchCtorFields valueEnums currentMod armReuse0 aritiesMap globalClassFields effBound inEffectBlock cond body
                unpackedRightMb = case stripCodegenWrappers cond of
                  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cNm))) subj))
                    | (case mbM of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod) == "Data_Either"
                    , sanitizeIdent cNm == "Right"
                    , Just xNm <- localVarName subj
                    , not (Set.member xNm (armAliveFor bodyFv body))
                    , Just (UnboxedEitherTuple _ rt0 rt1) <- Map.lookup xNm hoisted.nextReuse.unboxedVars ->
                        let tupVar = "__purust_ut_" <> xNm
                            identOf' mbI lv = case mbI of
                              Just (Ident n) -> sanitizeIdent n
                              Nothing -> "lvl_" <> show (unwrap lv)
                            onlyRtUses e@(NeutralExpr syn') = case syn' of
                              Typed _ inn -> onlyRtUses inn
                              Syn.TypeApp inn _ -> onlyRtUses inn
                              Accessor inner (GetCtorField (Qualified tMbM _) _ _ (Ident tCn) _ tIdx)
                                | (case tMbM of
                                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                    Nothing -> currentMod) == "Data_Tuple"
                                , sanitizeIdent tCn == "Tuple"
                                , tIdx == 0 || tIdx == 1
                                , NeutralExpr (Accessor baseE (GetCtorField (Qualified rMbM _) _ _ (Ident rCn) _ 0)) <- stripCodegenWrappers inner
                                , (case rMbM of
                                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                    Nothing -> currentMod) == "Data_Either"
                                , sanitizeIdent rCn == "Right"
                                , localVarName baseE == Just xNm -> Just 1
                              Local mbI lv -> if identOf' mbI lv == xNm then Nothing else Just 0
                              Abs _ _ -> if exprMentionsVar xNm e then Nothing else Just 0
                              UncurriedAbs _ _ -> if exprMentionsVar xNm e then Nothing else Just 0
                              UncurriedEffectAbs _ _ -> if exprMentionsVar xNm e then Nothing else Just 0
                              EffectDefer _ -> if exprMentionsVar xNm e then Nothing else Just 0
                              LetRec _ bs b ->
                                let bsArr = NonEmptyArray.toArray bs
                                    shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == xNm) bsArr
                                in if Array.any (\(Tuple _ v) -> exprMentionsVar xNm v) bsArr then Nothing
                                   else if shadowed then Just 0
                                   else onlyRtUses b
                              Let mbI lv v b -> do
                                cv <- onlyRtUses v
                                if identOf' mbI lv == xNm then Just cv
                                else map (cv + _) (onlyRtUses b)
                              EffectBind mbI lv v b -> do
                                cv <- onlyRtUses v
                                if identOf' mbI lv == xNm then Just cv
                                else map (cv + _) (onlyRtUses b)
                              _ -> Array.foldl (\acc ch -> (+) <$> acc <*> onlyRtUses ch) (Just 0) (exprChildren e)
                        in case onlyRtUses body of
                          Just n
                            | n >= 2
                            , not (Set.member tupVar alive)
                            , not (Map.member tupVar effBound)
                            , not (Set.member tupVar bodyFv)
                            , not (Set.member tupVar (boundNames body)) ->
                            Just
                              { decl: "let " <> tupVar <> " = match " <> xNm <> " { std::result::Result::Ok(__ut) => __ut, _ => unreachable!() };\n        "
                              , nextReuse: hoisted.nextReuse { unboxedVars = Map.insert xNm (UnboxedRightTupleUnpacked tupVar rt0 rt1) hoisted.nextReuse.unboxedVars }
                              }
                          _ -> Nothing
                  _ -> Nothing
                armReuse0b = fromMaybe hoisted.nextReuse (map _.nextReuse unpackedRightMb)
                armDecls0 = hoisted.decls <> fromMaybe "" (map _.decl unpackedRightMb)
                hoistedUnboxedFieldMb = case isNothing unpackedRightMb, stripCodegenWrappers cond of
                  true, NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cNm))) subj))
                    | Just xNm <- localVarName subj ->
                        let modStr = case mbM of
                              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                              Nothing -> currentMod
                            cName = sanitizeIdent cNm
                            mbMatch = case modStr, cName, Map.lookup xNm armReuse0b.unboxedVars of
                              "Data_Either", "Right", Just (UnboxedEither _ rt) -> Just { isRc: false, pat: "std::result::Result::Ok", payloadTy: rt, rcEnum: "" }
                              "Data_Either", "Left", Just (UnboxedEither lt _) -> Just { isRc: false, pat: "std::result::Result::Err", payloadTy: lt, rcEnum: "" }
                              "Data_Maybe", "Just", Just (UnboxedMaybe t) -> Just { isRc: false, pat: "std::option::Option::Some", payloadTy: t, rcEnum: "" }
                              _, _, Nothing
                                | not (Set.member xNm armReuse0b.borrowedAdtVars)
                                , not (Set.member xNm armReuse0b.borrowedRcAdtVars)
                                , not (Map.member xNm armReuse0b.downcastAdtVars)
                                , not (Map.member xNm armReuse0b.stackListParams)
                                , not (Map.member xNm armReuse0b.borrowedTupleVars)
                                , not (Map.member (xNm <> ":" <> cName <> ":0") armReuse0b.hoistedCtorFields)
                                , Just ctorTy <- Map.lookup (modStr <> "_" <> cName) aritiesMap
                                , [ declFieldTy ] <- extractAllArgTypes ctorTy
                                , ADT tyNameStr _ _ <- unwrapType (extractFinalRetType ctorTy)
                                , not (isValueEnum valueEnums modStr tyNameStr)
                                , not (isStandardMapAdtIn aritiesMap modStr tyNameStr)
                                , lookupEnumFieldKindCtx armReuse0b renames valueEnums aritiesMap globalClassFields modStr tyNameStr cNm 0 == EnumFieldDefault
                                , (case armReuse0b.activeArena of
                                    Just ar -> not (modStr == currentMod && sanitizeIdent tyNameStr == ar.adt.rustEnumName)
                                    Nothing -> true)
                                , enumName <- if modStr == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modStr <> "::" <> sanitizeIdent tyNameStr
                                , Just xTy <- Map.lookup xNm effBound
                                , codegenExprTypeWithValueEnums valueEnums currentMod false xTy == ("std::rc::Rc<" <> enumName <> ">")
                                , isJust armReuse0b.targetUnboxedRet
                                    || codegenExprTypeWithValueEnums valueEnums currentMod false branchTy /= ("std::rc::Rc<" <> enumName <> ">") ->
                                    Just { isRc: true, pat: enumName <> "::" <> cName, payloadTy: declFieldTy, rcEnum: enumName }
                              _, _, _ -> Nothing
                            boundFromVar = case Map.lookup xNm effBound of
                              Just bTy -> case modStr, cName, unwrapType bTy of
                                "Data_Either", "Right", ADT _ _ [ _, rt ] -> Just rt
                                "Data_Either", "Left", ADT _ _ [ lt, _ ] -> Just lt
                                "Data_Maybe", "Just", ADT _ _ [ t ] -> Just t
                                "Data_Either", "Right", CoreFn.TypeApp _ [ _, rt ] -> Just rt
                                "Data_Either", "Left", CoreFn.TypeApp _ [ lt, _ ] -> Just lt
                                "Data_Maybe", "Just", CoreFn.TypeApp _ [ t ] -> Just t
                                _, _, _ -> Nothing
                              Nothing -> Nothing
                            ufVar = "__purust_uf_" <> xNm
                            identOf' mbI lv = case mbI of
                              Just (Ident n) -> sanitizeIdent n
                              Nothing -> "lvl_" <> show (unwrap lv)
                            isMatchingAcc e = case stripCodegenWrappers e of
                              NeutralExpr (Accessor base (GetCtorField (Qualified fMbM _) _ _ (Ident fCn) _ 0))
                                | localVarName base == Just xNm
                                , (case fMbM of
                                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                    Nothing -> currentMod) == modStr
                                , sanitizeIdent fCn == cName -> true
                              _ -> false
                            extractHintTy curHint e' = case e' of
                              NeutralExpr (Typed ty inn) ->
                                let nextHint = if isJust (closedRecordStruct armReuse0b.typedRecordLayouts renames armReuse0b.knownRecordShapes ty) then Just ty else curHint
                                in extractHintTy nextHint inn
                              NeutralExpr (Syn.TypeApp inn _) -> extractHintTy curHint inn
                              _ -> curHint
                            mergeUse a b = { count: a.count + b.count, hintTy: case a.hintTy of
                              Just _ -> a.hintTy
                              Nothing -> b.hintTy }
                            analyzeUses e@(NeutralExpr syn') =
                              if isMatchingAcc e then Just { count: 1, hintTy: extractHintTy Nothing e }
                              else case syn' of
                                Local mbI lv -> if identOf' mbI lv == xNm then Nothing else Just { count: 0, hintTy: Nothing }
                                Abs _ _ -> if exprMentionsVar xNm e then Nothing else Just { count: 0, hintTy: Nothing }
                                UncurriedAbs _ _ -> if exprMentionsVar xNm e then Nothing else Just { count: 0, hintTy: Nothing }
                                UncurriedEffectAbs _ _ -> if exprMentionsVar xNm e then Nothing else Just { count: 0, hintTy: Nothing }
                                EffectDefer _ -> if exprMentionsVar xNm e then Nothing else Just { count: 0, hintTy: Nothing }
                                LetRec _ bs b ->
                                  let bsArr = NonEmptyArray.toArray bs
                                      shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == xNm) bsArr
                                  in if Array.any (\(Tuple _ v) -> exprMentionsVar xNm v) bsArr then Nothing
                                     else if shadowed then Just { count: 0, hintTy: Nothing }
                                     else analyzeUses b
                                Let mbI lv v b -> do
                                  rv <- analyzeUses v
                                  if identOf' mbI lv == xNm then Just rv
                                  else map (mergeUse rv) (analyzeUses b)
                                EffectBind mbI lv v b -> do
                                  rv <- analyzeUses v
                                  if identOf' mbI lv == xNm then Just rv
                                  else map (mergeUse rv) (analyzeUses b)
                                _ -> Array.foldl (\acc ch -> mergeUse <$> acc <*> analyzeUses ch) (Just { count: 0, hintTy: Nothing }) (exprChildren e)
                            substUses = goS
                              where
                              rep = NeutralExpr (Local (Just (Ident ufVar)) (Level (-980)))
                              goS e@(NeutralExpr syn') = case syn' of
                                Accessor base (GetCtorField (Qualified fMbM _) _ _ (Ident fCn) _ 0)
                                  | localVarName base == Just xNm
                                  , (case fMbM of
                                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                      Nothing -> currentMod) == modStr
                                  , sanitizeIdent fCn == cName -> rep
                                Let mbI lv v b -> NeutralExpr (Let mbI lv (goS v) (if identOf' mbI lv == xNm then b else goS b))
                                EffectBind mbI lv v b -> NeutralExpr (EffectBind mbI lv (goS v) (if identOf' mbI lv == xNm then b else goS b))
                                Abs _ _ -> e
                                UncurriedAbs _ _ -> e
                                UncurriedEffectAbs _ _ -> e
                                EffectDefer _ -> e
                                LetRec l bs b ->
                                  let shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == xNm) (NonEmptyArray.toArray bs)
                                  in if shadowed then e else NeutralExpr (LetRec l bs (goS b))
                                _ -> NeutralExpr (map goS syn')
                        in do
                          m <- mbMatch
                          guard (not (Set.member ufVar alive))
                          guard (not (Map.member ufVar effBound))
                          guard (not (Set.member ufVar bodyFv))
                          guard (not (Set.member ufVar (boundNames body)))
                          uses <- analyzeUses body
                          guard (uses.count >= 1)
                          let effAlive = armAliveFor bodyFv body
                              xIsAlive = Set.member xNm effAlive
                              rustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false m.payloadTy
                              candBoundTy = case boundFromVar of
                                Just bt | codegenExprTypeWithValueEnums valueEnums currentMod false bt == rustRepr -> Just bt
                                _ -> case uses.hintTy of
                                  Just ht | codegenExprTypeWithValueEnums valueEnums currentMod false ht == rustRepr -> Just ht
                                  _ -> Nothing
                              boundPayloadTy = case unwrapType m.payloadTy, candBoundTy of
                                Any, Just bt -> bt
                                _, _ -> m.payloadTy
                              isCopy = copyScalarType valueEnums currentMod m.payloadTy
                              body' = substUses body
                              armBound' = Map.insert ufVar boundPayloadTy effBound
                          if m.isRc then
                            if not xIsAlive && not isCopy then
                              Just
                                { decl: "let mut " <> ufVar <> " = match std::rc::Rc::try_unwrap(" <> xNm <> ") { std::result::Result::Ok(" <> m.pat <> "(__uf)) => __uf, std::result::Result::Err(__rc) => match __rc.as_ref() { " <> m.pat <> "(ref __uf) => __uf.clone(), _ => unreachable!() }, _ => unreachable!() };\n        "
                                , nextReuse: armReuse0b
                                    { deadCellCandidates = Map.filter (_ /= xNm) armReuse0b.deadCellCandidates
                                    , provenIntCtorVars = Map.filter (\p -> p.varName /= xNm) armReuse0b.provenIntCtorVars
                                    }
                                , nextBound: armBound'
                                , nextBody: body'
                                }
                            else Nothing
                          else if not xIsAlive && not isCopy then
                            Just
                              { decl: "let mut " <> ufVar <> " = match " <> xNm <> " { " <> m.pat <> "(__uf) => __uf, _ => unreachable!() };\n        "
                              , nextReuse: armReuse0b
                              , nextBound: armBound'
                              , nextBody: body'
                              }
                          else if xIsAlive && rustRepr == "crate::UnknownType" && onlyBorrowedRefValUses currentMod armReuse0b.stWorkerSpecs ufVar body' then
                            Just
                              { decl: "let " <> ufVar <> ": &crate::UnknownType = match &" <> xNm <> " { " <> m.pat <> "(ref __uf) => __uf, _ => unreachable!() };\n        "
                              , nextReuse: armReuse0b { borrowedRefValVars = Set.insert ufVar armReuse0b.borrowedRefValVars }
                              , nextBound: armBound'
                              , nextBody: body'
                              }
                          else if xIsAlive && uses.count >= 2 && not isCopy then
                            Just
                              { decl: "let mut " <> ufVar <> " = match &" <> xNm <> " { " <> m.pat <> "(ref __uf) => __uf.clone(), _ => unreachable!() };\n        "
                              , nextReuse: armReuse0b
                              , nextBound: armBound'
                              , nextBody: body'
                              }
                          else Nothing
                  _, _ -> Nothing
                armReuse1 = fromMaybe armReuse0b (map _.nextReuse hoistedUnboxedFieldMb)
                armBound = fromMaybe effBound (map _.nextBound hoistedUnboxedFieldMb)
                armBody = fromMaybe body (map _.nextBody hoistedUnboxedFieldMb)
                armDecls = armDecls0 <> fromMaybe "" (map _.decl hoistedUnboxedFieldMb)
                extractProvenIntCtors cExpr = case stripCodegenWrappers cExpr of
                  NeutralExpr (PrimOp (Op2 OpBooleanAnd l r)) -> extractProvenIntCtors l <> extractProvenIntCtors r
                  NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) l r)) ->
                    let matchPair a b = case stripCodegenWrappers a, stripCodegenWrappers b of
                          NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ 0)), NeutralExpr (Lit (LitInt k)) ->
                            do
                              vNm <- localVarName base
                              let cMod = case mbM of
                                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                    Nothing -> currentMod
                                  ctorFqn = cMod <> "_" <> sanitizeIdent cn
                              ctorTy <- Map.lookup ctorFqn aritiesMap
                              guard (extractAllArgTypes ctorTy == [ Int ])
                              guard (not (Set.member vNm armReuse1.borrowedAdtVars))
                              guard (not (isArenaRcInVar armReuse1.activeArena vNm))
                              guard (not (Map.member vNm armReuse1.unboxedVars))
                              guard (not (Map.member vNm armReuse1.stackListParams))
                              guard (onlyBorrowedInCond vNm cond)
                              let isBorrowedRc = Set.member vNm armReuse1.borrowedRcAdtVars
                              guard (isBorrowedRc || not (Set.member vNm bodyFv))
                              ty <- Map.lookup vNm effBound
                              let repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                              guard (String.indexOf (Pattern "std::rc::Rc<crate::") repr == Just 0 || String.indexOf (Pattern "std::rc::Rc<Purs_") repr == Just 0)
                              pure (Tuple (Tuple ctorFqn k) { varName: vNm, isBorrowedRc })
                          _, _ -> Nothing
                    in case matchPair l r of
                      Just hit -> [ hit ]
                      Nothing -> case matchPair r l of
                        Just hit -> [ hit ]
                        Nothing -> []
                  _ -> []
                provenIntEntries = extractProvenIntCtors cond
                armReuse2 =
                  if Array.null provenIntEntries then armReuse1
                  else armReuse1 { provenIntCtorVars = Array.foldl (\m (Tuple key info) -> Map.insert key info m) armReuse1.provenIntCtorVars provenIntEntries }
                armReuse = armReuse2 { sliceBce = map (refineSliceBceForCond false cond) armReuse2.sliceBce }
                provenIntVars = Set.fromFoldable (map (\(Tuple _ info) -> info.varName) provenIntEntries)
                ajCondAlive = case effReuse.altFailJoin of
                  Just aj -> aj.fbAlive
                  Nothing -> Set.empty
                deadCandSet = Set.fromFoldable (Map.values deadCands)
                aliveForCond = Set.unions [ alive, bodyFv, varsSubsequent, deadCandSet, provenIntVars, ajCondAlive ]
                condTy = inferTypeExpr currentMod aritiesMap globalClassFields effBound cond
                condBoxCtx = clearMovableRecStateVars effBoxCtx
                condFinal = (mkExprHelpers (ctx { bound = effBound, reuseContext = clearMovableRecStateVars effReuse, alive = aliveForCond })).scalarOperand aliveForCond Boolean cond condTy (\_ -> emitExpr renames valueEnums currentMod allZeroArity condBoxCtx (argLoopContext mbLoop) aritiesMap globalClassFields effBound aliveForCond false cond)
            in "if " <> condFinal <> " {\n        " <> armDecls <> genBranchBodyWith armReuse armBound bodyFv armBody <> "\n    }") branchesArr
          allConds = map (\(Pair c _) -> c) branchesArr
          defDeadCands = armDeadCellsFor allConds defFv effDef
          defSliceBce = case branchesArr of
            [ Pair c0 _ ] -> map (refineSliceBceForCond true c0) effReuse.sliceBce
            _ -> effReuse.sliceBce
          defReuse = effReuse { deadCellCandidates = defDeadCands, sliceBce = defSliceBce }
          defCode = "{\n        " <> genBranchBodyWith defReuse effBound defFv effDef <> "\n    }"
          chainCode = String.joinWith " else " branchCode <> " else " <> defCode
          preludeBinds = fromMaybe "" (map _.bindStmt mbDeadBoxedAdt) <> fromMaybe "" (map _.bindStmt mbAdtSwitch)
        in if preludeBinds /= "" then "{\n    " <> preludeBinds <> chainCode <> "\n}"
           else chainCode
