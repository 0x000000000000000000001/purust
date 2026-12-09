-- | Record update, branch, primitive operator, and accessor arms for expression emission.
module Purust.CodeGen.Expr.Ops
  ( emitUpdateArm
  , emitBranchArm
  , emitPrimOp1Arm
  , emitPrimOp2Arm
  , emitAccessorPropArm
  , emitAccessorCtorFieldArm
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.RecordUpdates (RecordUpdate(..), RecordReplacement(..), recordUpdate)
import Purust.RecordLayouts (fieldKindBoxExpr, fieldKindExprType, fieldKindUnwrapMethod, lookupRecordFieldKind)
import Purust.DataLayout (isValueEnum)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx)
import Purust.CodeGen.TypeRepr (isUnboxedRecordScalarTy, emitRecordFieldMut, boxScalarForRecordSetter, closedRecordStruct, unwrapType, codegenExprTypeWithValueEnums, exprMentionsVar, boxUnbox, extractAllArgTypes, extractFinalRetType, exprChildren, boundNames, stripCodegenWrappers, directCallName, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent)
import Purust.CodeGen.IrCore (printType, alwaysDiverges, literalPowerOfTwoMask, literalPositiveInt32, isExactInt32Mul, isLargeIntMulLiteral, flattenLambda, isNativeInt32Expr, viewSliceOf, rangeApplication, isUnconvertedLocal, replaceIdentifier, printAST, inferTypeExpr, boxedTyForUnboxed, unboxRet, shadowReuseVars)
import Purust.CodeGen.IrAnalysis (continuesLoop, loopInt32Vars, argLoopContext, emitFastRemEuclidI32, copyScalarType, canHitFailCtor, evalEffectCode, matchUnboxedVarAccess)
import Purust.CodeGen.IrSimplify (detectBoxedAdtSwitch, hoistBranchCtorFields, rewriteDeadRecordBaseAccesses, inlineLocalRecordHelperProp)
import Purust.CodeGen.ArrayAnalysis (executesInEffectBlockWith)
import Purust.CodeGen.MapAnalysis (matchInlinedMapSizeOrEmptyBranch)
import Purust.CodeGen.ListAnalysis (matchStackListTagTest, matchStackListHeadAccess)
import Purust.CodeGen.LoopAnalysis (borrowedReadVars, isBorrowableLocal, reuseTestedNullaries, matchUnboxedVarTagTest, matchUnboxedVarField)
import Purust.CodeGen.AbsEmit (emitInt32Expr)
import Purust.CodeGen.PrimEmit (emitStringAppendChain)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)

emitUpdateArm :: ExprCtx -> NeutralExpr -> Array (Prop NeutralExpr) -> String
emitUpdateArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } base props =
    let
      propsArr = props
      baseVars = freeVariables base
      propVars = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty propsArr
      operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
        (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
      baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
      -- A local read has no evaluation to defer. Keep it alive while evaluating
      -- every RHS in order, then move it at last use. Retained aliases in those
      -- RHS values still make the ordinary setters take their copying path.
      moveAfterProps = case unwrapType baseTy of
        Record (Row _ (Just _)) -> false
        _ ->
          isUnconvertedLocal operandType base && operandType base == "crate::UnknownType"
            && Set.isEmpty (Set.intersection baseVars alive)
            && not (Set.isEmpty (Set.intersection baseVars propVars))
      mbClosedRec = closedRecordStruct renames reuseContext.knownRecordShapes baseTy
      -- Flatten replacements in source order before detaching any level. The
      -- source root remains alive throughout, including inside opaque callbacks.
      plan = recordUpdate baseTy operandType
        (\root -> isUnconvertedLocal operandType root && freeVariables root == baseVars) propsArr
      isFlatDirectClosed = case mbClosedRec, plan of
        Just rec, RecordUpdate reps ->
          Array.all (\(Prop k rep) -> case rep of
            RecordValue _ -> Set.member k rec.fieldSet
            RecordChild _ -> false) reps
        _, _ -> false
      childName depth = "_record_child" <> if depth == 0 then "" else "_" <> show depth
      valueName depth i = (if depth == 0 then "_record" else childName (depth - 1)) <> "_update_" <> show i
      stagedValues depth (RecordUpdate replacements) = Array.concat (Array.mapWithIndex (\i (Prop _ replacement) ->
        case replacement of
          RecordValue value -> [Tuple (valueName depth i) value]
          RecordChild child -> stagedValues (depth + 1) child) replacements)
      staged = stagedValues 0 plan
      -- When the dead record root is moved and an overwritten non-scalar field
      -- (e.g. a Map/Set/Array/Record) is only read via field projections in the
      -- RHS values, detach that field from `_base` first so its last RHS use
      -- observes strong_count == 1 and reuses/mutates in place (Perceus).
      detachPlan = case moveAfterProps, baseTy, localVarName base, plan of
        true, Record (Row rowFields Nothing), Just baseNm, RecordUpdate topReps ->
          let isScalarFieldTy t = case unwrapType t of
                Int -> true
                Number -> true
                Boolean -> true
                Char -> true
                Unit -> true
                _ -> false
              detachCandidates = Set.fromFoldable $ Array.mapMaybe (\(Prop k rep) -> case rep of
                RecordValue _ ->
                  case Array.find (\(Tuple fk _) -> fk == k) rowFields of
                    Just (Tuple _ ft) | isScalarFieldTy ft -> Nothing
                    _ -> Just k
                RecordChild _ -> Nothing) topReps
          in if Set.isEmpty detachCandidates then Nothing
             else case traverse (\(Tuple n v) -> map (\r -> { name: n, expr: r.expr, detached: r.detached }) (rewriteDeadRecordBaseAccesses renames baseNm detachCandidates v)) staged of
               Just rwItems ->
                 let detachedKeys = Array.foldl (\acc r -> Set.union acc r.detached) Set.empty rwItems
                     detachedList = Array.fromFoldable detachedKeys
                     detachedVarNames = map (\k -> "__purust_upd_" <> fieldBase renames k) detachedList
                     allBoundInStaged = Array.foldl (\acc (Tuple _ v) -> Set.union acc (boundNames v)) Set.empty staged
                     hygienic = not (Array.null detachedList)
                       && not (Set.member "_base" propVars)
                       && not (Set.member "_base" alive)
                       && not (Set.member "_base" allBoundInStaged)
                       && Array.all (\vn -> not (Set.member vn propVars) && not (Set.member vn alive) && not (Set.member vn allBoundInStaged)) detachedVarNames
                 in if hygienic then
                      Just { detachedList, detachedVarNames, rewrittenStaged: map (\r -> Tuple r.name r.expr) rwItems }
                    else Nothing
               Nothing -> Nothing
        _, _, _, _ -> Nothing
      boxedValueWith ctx curBound aliveForValue v =
        let valCode = emitExpr renames valueEnums currentMod allZeroArity ctx (argLoopContext mbLoop) aritiesMap globalClassFields curBound aliveForValue false v
            valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
        in boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
      stagedValueWith ctx curBound aliveForValue targetTy v =
        let valCode = emitExpr renames valueEnums currentMod allZeroArity ctx (argLoopContext mbLoop) aritiesMap globalClassFields curBound aliveForValue false v
            valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
        in boxUnbox renames valueEnums globalClassFields currentMod targetTy valTy valCode
      boxedValue = boxedValueWith reuseContext bound
      stageValues = moveAfterProps || isFlatDirectClosed
      stagedTargetTys =
        if not isFlatDirectClosed then []
        else case detachPlan of
          Just dp ->
            let stagedBound = Array.foldl (\b vn -> Map.insert vn Any b) (Map.insert "_base" baseTy bound) dp.detachedVarNames
            in map (\(Tuple _ v) ->
                 let vt = inferTypeExpr currentMod aritiesMap globalClassFields stagedBound v
                 in if isUnboxedRecordScalarTy vt then unwrapType vt else Any) dp.rewrittenStaged
          Nothing ->
            map (\(Tuple _ v) ->
              let vt = inferTypeExpr currentMod aritiesMap globalClassFields bound v
              in if isUnboxedRecordScalarTy vt then unwrapType vt else Any) staged
      propsCode = case detachPlan of
        Just dp ->
          let stagedBound = Array.foldl (\b vn -> Map.insert vn Any b) (Map.insert "_base" baseTy bound) dp.detachedVarNames
              stagedReuse = shadowReuseVars (Array.cons "_base" dp.detachedVarNames) reuseContext
          in Array.mapWithIndex (\i (Tuple name v) ->
            let laterVars = Array.foldl (\acc (Tuple _ sv) -> Set.union acc (freeVariables sv))
                  (Set.insert "_base" alive) (Array.drop (i + 1) dp.rewrittenStaged)
                tTy = fromMaybe Any (Array.index stagedTargetTys i)
            in "let " <> name <> " = " <> stagedValueWith stagedReuse stagedBound laterVars tTy v <> ";") dp.rewrittenStaged
        Nothing -> if stageValues then Array.mapWithIndex (\i (Tuple name v) ->
          let laterBase = if moveAfterProps then Set.union baseVars alive else alive
              laterVars = Array.foldl (\acc (Tuple _ sv) -> Set.union acc (freeVariables sv))
                laterBase (Array.drop (i + 1) staged)
              tTy = fromMaybe Any (Array.index stagedTargetTys i)
          in "let " <> name <> " = " <> stagedValueWith reuseContext bound laterVars tTy v <> ";") staged
          else Array.mapWithIndex (\i (Prop k v) ->
            let laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) alive (Array.drop (i + 1) propsArr)
            in "_base.set_" <> fieldBase renames k <> "(" <> boxedValue laterVars v <> ");") propsArr
      aliveForBase = if moveAfterProps then alive else Set.union alive propVars
      baseCode = "    let mut _base = " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base <> ";\n"
      detachCode = case detachPlan of
        Just dp ->
          let directDetach = case mbClosedRec of
                Just rec | Array.all (\k -> Set.member k rec.fieldSet) dp.detachedList ->
                  let lhs = case dp.detachedList of
                        [ k ] -> "let mut __purust_upd_" <> fieldBase renames k
                        ks -> "let (" <> String.joinWith ", " (map (\k -> "mut __purust_upd_" <> fieldBase renames k) ks) <> ")"
                      fastExprs = map (\k -> case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                        Just fk -> fieldKindBoxExpr fk ("__rm." <> recordFieldIdent renames k)
                        Nothing -> "std::mem::replace(&mut __rm." <> recordFieldIdent renames k <> ", std::option::Option::Some(purust_core::Value::Unit)).unwrap()") dp.detachedList
                      fastBody = case fastExprs of
                        [ e0 ] -> e0
                        es -> "(" <> String.joinWith ", " es <> ")"
                      slowBinds = Array.mapWithIndex (\i k ->
                        let fk = fieldBase renames k
                        in "let __d" <> show i <> " = _base.get_" <> fk <> "(); _base.set_" <> fk <> "(purust_core::Value::Unit);") dp.detachedList
                      slowRet = case dp.detachedList of
                        [ _ ] -> "__d0"
                        ks -> "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> "__d" <> show i) ks) <> ")"
                  in Just ("    " <> lhs <> " = if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base { let __rm = perceus_ptr::PerceusPtr::make_mut(__rr); " <> fastBody <> " } else { " <> String.joinWith " " slowBinds <> " " <> slowRet <> " };\n")
                _ -> Nothing
          in case directDetach of
            Just dd -> dd
            Nothing ->
              let stmts = Array.concatMap (\k ->
                    let fk = fieldBase renames k
                        vn = "__purust_upd_" <> fk
                    in [ "let mut " <> vn <> " = _base.get_" <> fk <> "();", "_base.set_" <> fk <> "(purust_core::Value::Unit);" ]) dp.detachedList
              in "    " <> String.joinWith "\n    " stmts <> "\n"
        Nothing -> ""
      valuesCode = "    " <> String.joinWith "\n    " propsCode <> "\n"
      -- One child per level makes depth-based temporary names unambiguous.
      -- Detach outside-in, restore inside-out; make_mut copies shared versions.
      setters depth parent (RecordUpdate replacements) = String.joinWith "\n    "
        (Array.mapWithIndex (\i (Prop k replacement) ->
          let setter = parent <> ".set_" <> fieldBase renames k
          in case replacement of
            RecordValue _ -> setter <> "(" <> valueName depth i <> ");"
            RecordChild child ->
              "let mut " <> childName depth <> " = " <> parent <> ".get_" <> fieldBase renames k <> "();\n    " <>
              setter <> "(purust_core::Value::Unit);\n    " <>
              setters (depth + 1) (childName depth) child <>
              "\n    " <> setter <> "(" <> childName depth <> ");") replacements)
      topSettersCode = case mbClosedRec, plan of
        Just rec, RecordUpdate reps | isFlatDirectClosed ->
          let fastAssigns = Array.mapWithIndex (\i (Prop k _) ->
                let tTy = fromMaybe Any (Array.index stagedTargetTys i)
                in emitRecordFieldMut (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k) "__rm" (recordFieldIdent renames k) tTy (valueName 0 i)) reps
              slowAssigns = Array.mapWithIndex (\i (Prop k _) ->
                let tTy = fromMaybe Any (Array.index stagedTargetTys i)
                in "_base.set_" <> fieldBase renames k <> "(" <> boxScalarForRecordSetter tTy (valueName 0 i) <> ");") reps
          in "if let purust_core::Value::" <> rec.structName <> "(ref mut __rr) = _base {\n        let __rm = perceus_ptr::PerceusPtr::make_mut(__rr);\n        " <>
             String.joinWith "\n        " fastAssigns <>
             "\n    } else {\n        " <>
             String.joinWith "\n        " slowAssigns <>
             "\n    }"
        _, _ -> setters 0 "_base" plan
    in
      "{\n" <>
      (case detachPlan of
        Just _ -> baseCode <> detachCode <> valuesCode <> "    " <> topSettersCode <> "\n"
        Nothing ->
          if moveAfterProps then valuesCode <> baseCode <> "    " <> topSettersCode <> "\n"
          else if isFlatDirectClosed then baseCode <> valuesCode <> "    " <> topSettersCode <> "\n"
          else baseCode <> valuesCode) <>
      "    _base\n" <>
      "}"

emitBranchArm :: ExprCtx -> NonEmptyArray.NonEmptyArray (Pair NeutralExpr) -> NeutralExpr -> String
emitBranchArm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } branches def =
  let { scalarOperand } = mkExprHelpers ctx
  in
    let
      branchTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
    in case matchInlinedMapSizeOrEmptyBranch currentMod expr of
      Just { isSize, mapVar } | Map.member mapVar reuseContext.flatMapVars ->
        let rawCode = if isSize then "(" <> mapVar <> ".len() as i64)" else "(" <> mapVar <> ".is_empty())"
        in boxUnbox renames valueEnums globalClassFields currentMod branchTy (if isSize then Int else Boolean) rawCode
      _ ->
        let
          nonRcNullaryVars = Set.union reuseContext.borrowedAdtVars (Map.keys reuseContext.unboxedVars)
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
          mbAdtSwitch = detectBoxedAdtSwitch valueEnums currentMod reuseContext aritiesMap globalClassFields bound branchesArr effDef
          effReuse = case mbAdtSwitch of
            Just sw -> sw.nextReuse
            Nothing -> reuseContext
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
          armAliveFor body = case effReuse.altFailJoin of
            Just aj | canHitFailCtor aj.failCtor body -> Set.union alive aj.fbAlive
            _ -> alive
          armDeadCellsFor condsSoFar body =
            let tested = Array.nub (Array.concatMap testedRcAdtLocals condsSoFar)
                bodyFvs = freeVariables body
                effAlive = armAliveFor body
                addCand acc nm =
                  if Set.member nm effAlive
                    || Set.member nm bodyFvs
                    || Set.member nm effReuse.borrowedAdtVars
                    || Set.member nm effReuse.borrowedRcAdtVars
                    || Map.member nm effReuse.unboxedVars
                    || Map.member nm effReuse.stackListParams
                    || not (Array.all (onlyBorrowedInCond nm) condsSoFar) then acc
                  else case Map.lookup nm bound of
                    Just ty ->
                      let repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                      in if String.indexOf (Pattern "std::rc::Rc<crate::") repr == Just 0
                           || String.indexOf (Pattern "std::rc::Rc<Purs_") repr == Just 0
                         then Map.insert repr nm acc
                         else acc
                    Nothing -> acc
                baseFiltered = Map.filter (\nm -> Array.all (onlyBorrowedInCond nm) condsSoFar) effReuse.deadCellCandidates
            in Array.foldl addCand baseFiltered tested
          genBranchBodyWith armReuse body =
            if continuesLoop currentMod mbLoop body || alwaysDiverges body || isJust armReuse.targetUnboxedRet || isJust armReuse.targetUnboxedEffScalar || isJust armReuse.targetArrayPush || isJust armReuse.altFailJoin then
              emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields bound alive inEffectBlock body
            else if inEffectBlock then
              if executesInEffectBlockWith armReuse currentMod body then
                emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields bound alive true body
              else
                let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields bound alive false body
                    boxed = boxUnbox renames valueEnums globalClassFields currentMod Any
                      (inferTypeExpr currentMod aritiesMap globalClassFields bound body) raw
                in evalEffectCode boxed
            else
              let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse mbLoop aritiesMap globalClassFields bound alive false body
              in boxUnbox renames valueEnums globalClassFields currentMod branchTy
                (inferTypeExpr currentMod aritiesMap globalClassFields bound body) raw
          branchCode = Array.mapWithIndex (\i (Pair cond body) -> 
            let 
                condsSoFar = map (\(Pair c _) -> c) (Array.take (i + 1) branchesArr)
                subsequentBranches = Array.drop (i + 1) branchesArr
                varsSubsequent = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) subsequentBranches
                deadCands = armDeadCellsFor condsSoFar body
                armReuse0 = effReuse { deadCellCandidates = deadCands }
                hoisted = hoistBranchCtorFields valueEnums currentMod armReuse0 aritiesMap globalClassFields bound inEffectBlock cond body
                unpackedRightMb = case stripCodegenWrappers cond of
                  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cNm))) subj))
                    | (case mbM of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod) == "Data_Either"
                    , sanitizeIdent cNm == "Right"
                    , Just xNm <- localVarName subj
                    , not (Set.member xNm alive)
                    , Just (UnboxedEitherTuple _ rt0 rt1) <- Map.lookup xNm hoisted.nextReuse.unboxedVars ->
                        let identOf' mbI lv = case mbI of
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
                              _ -> Array.foldl (\acc ch -> (+) <$> acc <*> onlyRtUses ch) (Just 0) (exprChildren e)
                        in case onlyRtUses body of
                          Just n | n >= 2 ->
                            let tupVar = "__purust_ut_" <> xNm
                            in Just
                              { decl: "let " <> tupVar <> " = match " <> xNm <> " { std::result::Result::Ok(__ut) => __ut, _ => unreachable!() };\n        "
                              , nextReuse: hoisted.nextReuse { unboxedVars = Map.insert xNm (UnboxedRightTupleUnpacked tupVar rt0 rt1) hoisted.nextReuse.unboxedVars }
                              }
                          _ -> Nothing
                  _ -> Nothing
                armReuse1 = fromMaybe hoisted.nextReuse (map _.nextReuse unpackedRightMb)
                armDecls = hoisted.decls <> fromMaybe "" (map _.decl unpackedRightMb)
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
                              guard (not (Map.member vNm armReuse1.unboxedVars))
                              guard (not (Map.member vNm armReuse1.stackListParams))
                              guard (onlyBorrowedInCond vNm cond)
                              let isBorrowedRc = Set.member vNm armReuse1.borrowedRcAdtVars
                              guard (isBorrowedRc || not (Set.member vNm (freeVariables body)))
                              ty <- Map.lookup vNm bound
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
                armReuse =
                  if Array.null provenIntEntries then armReuse1
                  else armReuse1 { provenIntCtorVars = Array.foldl (\m (Tuple key info) -> Map.insert key info m) armReuse1.provenIntCtorVars provenIntEntries }
                provenIntVars = Set.fromFoldable (map (\(Tuple _ info) -> info.varName) provenIntEntries)
                ajCondAlive = case effReuse.altFailJoin of
                  Just aj -> aj.fbAlive
                  Nothing -> Set.empty
                deadCandSet = Set.fromFoldable (Map.values deadCands)
                aliveForCond = Set.unions [ alive, freeVariables body, varsSubsequent, deadCandSet, provenIntVars, ajCondAlive ]
                condTy = inferTypeExpr currentMod aritiesMap globalClassFields bound cond
                condFinal = scalarOperand Boolean cond condTy (\_ -> emitExpr renames valueEnums currentMod allZeroArity effBoxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForCond false cond)
            in "if " <> condFinal <> " {\n        " <> armDecls <> genBranchBodyWith armReuse body <> "\n    }") branchesArr
          allConds = map (\(Pair c _) -> c) branchesArr
          defDeadCands = armDeadCellsFor allConds effDef
          defReuse = effReuse { deadCellCandidates = defDeadCands }
          defCode = "{\n        " <> genBranchBodyWith defReuse effDef <> "\n    }"
          chainCode = String.joinWith " else " branchCode <> " else " <> defCode
        in case mbAdtSwitch of
          Just sw -> "{\n    " <> sw.bindStmt <> chainCode <> "\n}"
          Nothing -> chainCode

emitPrimOp1Arm :: ExprCtx -> BackendOperator1 -> NeutralExpr -> String
emitPrimOp1Arm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } op a =
  let { emitBorrowedAdt, scalarOperand } = mkExprHelpers ctx
  in
    let aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
        operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
          (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
        aliveForA = case op, unwrapType aTy of
          OpIsTag _, ADT _ _ _
            | isBorrowableLocal operandType a -> Set.difference alive (freeVariables a)
          _, _ -> alive
        mkAStrRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForA false a
        -- `length (filter p xs)` counts matches without building the array.
        mkFilterCount _ = case stripCodegenWrappers a of
          NeutralExpr (UncurriedApp producer filterArgs)
            | Just "Data_Array_filterImpl" <- directCallName currentMod producer
            , [ predArg, innerXs ] <- filterArgs ->
                let
                  elementTy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound innerXs) of
                    Array el -> Just el
                    _ -> Nothing
                  predAt ty = case stripCodegenWrappers predArg of
                    NeutralExpr (Abs _ _) -> case flattenLambda predArg of
                      Just (Tuple [ name ] body) | not (String.null name) ->
                        let bound' = Map.insert name ty bound
                            bodyCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound' alive false body
                            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields bound' body
                            -- The closure is emitted inline: `move` captures would
                            -- consume outer locals that the surrounding expression
                            -- still uses. Capture clones instead and rewrite the
                            -- body to reference them.
                            captured = Array.fromFoldable (Set.difference
                              (Set.intersection (freeVariables body) (Set.fromFoldable (Map.keys bound)))
                              (Set.singleton name))
                            captureName capturedName = "__purust_cap_" <> capturedName
                            capturePrelude = Array.foldl (\acc capturedName ->
                              acc <> "let mut " <> captureName capturedName <> " = " <> capturedName <> ".clone(); ")
                              "" captured
                            substitutedBody = Array.foldl (\acc capturedName ->
                              replaceIdentifier capturedName (captureName capturedName) acc) bodyCode captured
                        in if bodyTy == Boolean
                             then Just ("{ " <> capturePrelude <> "move |" <> name <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty <> "| " <> boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy substitutedBody <> " }")
                             else Nothing
                      _ -> Nothing
                    _ -> Nothing
                in case rangeApplication currentMod innerXs of
                  Just (Tuple startArg endArg) -> case predAt Int of
                    Just predC ->
                      let startCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables endArg)) false startArg
                          endCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false endArg
                      in Just ("purust_core::typed::count_filter_range::<i64, _>(" <> startCode <> ", " <> endCode <> ", " <> predC <> ")")
                    Nothing -> Nothing
                  Nothing -> case elementTy of
                    Just elTy ->
                      let rustEl = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
                          -- Only the primitive representations have a Repr impl;
                          -- anything else counts through the boxed Value.
                          representable = Array.elem rustEl [ "i64", "f64", "bool", "char", "crate::UnknownType" ]
                          argTy = if representable then elTy else Any
                          argRust = if representable then rustEl else "crate::UnknownType"
                      in case predAt argTy of
                        Just predC ->
                          let xsCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false innerXs
                          in Just ("purust_core::typed::count_filter_array::<" <> argRust <> ", _>(" <> xsCode <> ", " <> predC <> ")")
                        Nothing -> Nothing
                    Nothing -> Nothing
          _ -> Nothing
    in case op of
      OpBooleanNot -> "!(" <> scalarOperand Boolean a aTy mkAStrRaw <> " /* aTy: " <> codegenExprTypeWithValueEnums valueEnums currentMod true aTy <> ", a is " <> printAST a <> ", fn ty is " <> (case a of
        NeutralExpr (App fn _) -> printType (inferTypeExpr currentMod aritiesMap globalClassFields bound fn) <> ", lvl_3 in bound: " <> (case Map.lookup "lvl_3" bound of
          Just t -> printType t
          Nothing -> "none") <> ", lvl_3 in arities: " <> (case Map.lookup "lvl_3" aritiesMap of
          Just t -> printType t
          Nothing -> "none")
        _ -> "not app") <> " */)"
      OpIntBitNot ->
        let int32s = loopInt32Vars mbLoop
        in if not (Set.isEmpty int32s) && isNativeInt32Expr int32s a
           then "((!(" <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive a <> ")) as i64)"
           else "((!(" <> scalarOperand Int a aTy mkAStrRaw <> " as i32)) as i64)"
      OpIntNegate ->
        let int32s = loopInt32Vars mbLoop
        in if not (Set.isEmpty int32s) && isNativeInt32Expr int32s a
           then "((" <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive a <> ").wrapping_neg() as i64)"
           else "((" <> scalarOperand Int a aTy mkAStrRaw <> " as i32).wrapping_neg() as i64)"
      OpNumberNegate -> "-(" <> scalarOperand Number a aTy mkAStrRaw <> ")"
      OpArrayLength -> case rangeApplication currentMod a of
        Just (Tuple startArg endArg) ->
          let startCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables endArg)) false startArg
              endCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false endArg
          in "purust_core::typed::length_range(" <> startCode <> ", " <> endCode <> ")"
        Nothing -> case mkFilterCount unit of
          Just code -> code
          Nothing -> case stripCodegenWrappers a of
            NeutralExpr (UncurriedApp producer args)
              | Just "Data_Array_replicateImpl" <- directCallName currentMod producer
              , [ countArg, valueArg ] <- args ->
                  let countCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valueArg)) false countArg
                      valueCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false valueArg
                  in "{ let _purust_replicated = " <> valueCode <> "; (" <> countCode <> ").max(0) }"
            _ ->
              let emitLenStrFn fnName sExpr =
                    case stripCodegenWrappers sExpr of
                      NeutralExpr (Lit (LitString lit)) -> fnName <> "(" <> rustStrLiteral lit <> ")"
                      _ -> case localVarName sExpr of
                        Just nm | Set.member nm reuseContext.borrowedStrVars -> fnName <> "(" <> nm <> ")"
                        Just nm -> case map unwrapType (Map.lookup nm bound) of
                          Just String -> fnName <> "(" <> nm <> ".as_str())"
                          Just Any -> fnName <> "((" <> nm <> ").unwrap_string_ref())"
                          _ ->
                            let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false sExpr
                                sTy = inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr
                            in "{ let __len_s = " <> boxUnbox renames valueEnums globalClassFields currentMod String sTy sRaw <> "; " <> fnName <> "(__len_s.as_str()) }"
                        Nothing ->
                          let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false sExpr
                              sTy = inferTypeExpr currentMod aritiesMap globalClassFields bound sExpr
                          in if unwrapType sTy == String then "{ let __len_s = " <> sRaw <> "; " <> fnName <> "(__len_s.as_str()) }"
                             else "{ let __len_s = " <> boxUnbox renames valueEnums globalClassFields currentMod Any sTy sRaw <> "; " <> fnName <> "(__len_s.unwrap_string_ref()) }"
                  strArrLenFn e = case stripCodegenWrappers e of
                    NeutralExpr (App pFn pArgs) -> case directCallName currentMod pFn, NonEmptyArray.toArray pArgs of
                      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just (Tuple "purust_core::str_cp_length" s)
                      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just (Tuple "purust_core::str_cp_length" s)
                      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just (Tuple "purust_core::str_cu_length" s)
                      _, _ -> Nothing
                    NeutralExpr (UncurriedApp pFn pArgs) -> case directCallName currentMod pFn, pArgs of
                      Just "Data_String_CodePoints_toCodePointArray", [ s ] -> Just (Tuple "purust_core::str_cp_length" s)
                      Just "Data_String_CodePoints__toCodePointArray", [ _, _, s ] -> Just (Tuple "purust_core::str_cp_length" s)
                      Just "Data_String_CodeUnits_toCharArray", [ s ] -> Just (Tuple "purust_core::str_cu_length" s)
                      _, _ -> Nothing
                    _ -> Nothing
              in case strArrLenFn a of
                Just (Tuple fnName sExpr) -> emitLenStrFn fnName sExpr
                Nothing -> "((" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy (mkAStrRaw unit) <> ").array_len() as i64)"
      OpIsTag (Qualified mbMod (Ident ctorName)) ->
        let ctorModule = case mbMod of
              Just (ModuleName name) -> String.replaceAll (Pattern ".") (Replacement "_") name
              Nothing -> currentMod
            -- An opaque FFI result still has the constructor's declared layout.
            tagTy = fromMaybe aTy (map extractFinalRetType
              (Map.lookup (ctorModule <> "_" <> sanitizeIdent ctorName) aritiesMap))
        in case matchStackListTagTest currentMod reuseContext.stackListParams ctorModule (sanitizeIdent ctorName) a, matchUnboxedVarTagTest reuseContext.unboxedVars ctorModule (sanitizeIdent ctorName) a of
          Just stkTagCode, _ -> stkTagCode
          Nothing, Just uTagCode -> uTagCode
          Nothing, Nothing -> case unwrapType tagTy of
            ADT className fqn _ -> 
               let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                   actualClassName = fromMaybe className (Array.last fqn)
                   enumName = if modName == currentMod then "crate::" <> sanitizeIdent actualClassName else "Purs_" <> modName <> "::" <> sanitizeIdent actualClassName
                   cName = sanitizeIdent ctorName
                   prefixedKey = modName <> "_" <> cName
                   lookupRes = Map.lookup prefixedKey aritiesMap
                   hasArgs = case map unwrapType lookupRes of
                     Just (Func _ _) -> true
                     _ -> false
                   suffix = if hasArgs then "(..)" else ""
                   debugComment = "/* OpIsTag Debug: " <> prefixedKey <> " -> " <> (case lookupRes of
                     Just t -> printType t
                     Nothing -> "Nothing") <> " */ "
               in if isValueEnum valueEnums modName actualClassName then
                    let boxedA = boxUnbox renames valueEnums globalClassFields currentMod (ADT className fqn []) aTy (mkAStrRaw unit)
                    in debugComment <> "matches!((" <> boxedA <> "), " <> enumName <> "::" <> cName <> suffix <> ")"
                  else
                    emitBorrowedAdt a modName actualClassName enumName alive (\refExpr ->
                      debugComment <> "matches!(" <> refExpr <> ", " <> enumName <> "::" <> cName <> suffix <> ")")
            _ -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy (mkAStrRaw unit) <> ".__purust_ctor_tag() == \"" <> ctorName <> "\")"

emitPrimOp2Arm :: ExprCtx -> BackendOperator2 -> NeutralExpr -> NeutralExpr -> String
emitPrimOp2Arm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } op a b =
  let { scalarOperand } = mkExprHelpers ctx
  in
    let aliveForA = Set.union alive (freeVariables b)
        aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
        bTy = inferTypeExpr currentMod aritiesMap globalClassFields bound b
        mkAStrRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForA false a
        -- The right operand of `&&`/`||` is the value of the whole expression
        -- when it is evaluated, so a tail-recursive call there is still a loop
        -- continuation. Everywhere else, an operand is not a tail position.
        bLoop = case op of
          OpBooleanAnd -> mbLoop
          OpBooleanOr -> mbLoop
          _ -> argLoopContext mbLoop
        mkBStrRaw _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext bLoop aritiesMap globalClassFields bound alive false b
        aStrInt _ = scalarOperand Int a aTy mkAStrRaw
        bStrInt _ = scalarOperand Int b bTy mkBStrRaw
        aStrBool _ = scalarOperand Boolean a aTy mkAStrRaw
        bStrBool _ = scalarOperand Boolean b bTy mkBStrRaw
        aStrNum _ = scalarOperand Number a aTy mkAStrRaw
        bStrNum _ = scalarOperand Number b bTy mkBStrRaw
        aStrChar _ = scalarOperand Char a aTy mkAStrRaw
        bStrChar _ = scalarOperand Char b bTy mkBStrRaw
        aStrStr _ = boxUnbox renames valueEnums globalClassFields currentMod String aTy (mkAStrRaw unit)
        bStrStr _ = boxUnbox renames valueEnums globalClassFields currentMod String bTy (mkBStrRaw unit)
        strOrdOperand canBorrow operand _ mkFallbackStr =
          let operandType opExpr = codegenExprTypeWithValueEnums valueEnums currentMod false
                (inferTypeExpr currentMod aritiesMap globalClassFields bound opExpr)
          in case stripCodegenWrappers operand of
          NeutralExpr (Lit (LitString s)) -> rustStrLiteral s
          NeutralExpr (Accessor rec (GetProp field))
            | Just nm <- localVarName rec
            , not (Map.member nm reuseContext.unboxedVars)
            , not (Array.elem field [ "", "unwrap", "clone", "as_ref", "vals", "call" ])
            , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound rec) == "crate::UnknownType"
            , canBorrow || Set.member nm alive || not (Set.member nm (freeVariables b)) ->
                "((&" <> nm <> ").__purust_borrow_" <> fieldBase renames field <> "()).unwrap_string_ref()"
          NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
            | isBorrowableLocal operandType base
            , Just nm <- localVarName base
            , canBorrow || Set.member nm alive || not (Set.member nm (freeVariables b)) ->
                let modName = case mbMod of
                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                      Nothing -> currentMod
                    cName = sanitizeIdent ctorName
                in case Map.lookup nm reuseContext.borrowedTupleVars of
                  Just tv | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                    "(" <> (if fieldIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_string_ref()"
                  _ ->
                    case Map.lookup nm reuseContext.unboxedVars of
                      Just (UnboxedEither _ rTy) | modName == "Data_Either" && cName == "Right" && fieldIdx == 0 ->
                        let fb = if unwrapType rTy == String then "__f.as_str()" else "__f.unwrap_string_ref()"
                        in "match " <> nm <> " { std::result::Result::Ok(ref __f) => " <> fb <> ", _ => unreachable!() }"
                      Just (UnboxedEither lTy _) | modName == "Data_Either" && cName == "Left" && fieldIdx == 0 ->
                        let fb = if unwrapType lTy == String then "__f.as_str()" else "__f.unwrap_string_ref()"
                        in "match " <> nm <> " { std::result::Result::Err(ref __f) => " <> fb <> ", _ => unreachable!() }"
                      Just (UnboxedTuple t0 t1) | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                        let fTy = if fieldIdx == 0 then t0 else t1
                            fb = if unwrapType fTy == String then ".as_str()" else ".unwrap_string_ref()"
                        in "(" <> nm <> ")." <> show fieldIdx <> fb
                      Just (UnboxedMaybe fTy) | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                        let fb = if unwrapType fTy == String then "__f.as_str()" else "__f.unwrap_string_ref()"
                        in "match " <> nm <> " { std::option::Option::Some(ref __f) => " <> fb <> ", _ => unreachable!() }"
                      Just UnboxedMaybeRef | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                        "match " <> nm <> " { std::option::Option::Some(__f) => __f.unwrap_string_ref(), _ => unreachable!() }"
                      Just (UnboxedMaybeAdtRef _) -> "(" <> mkFallbackStr unit <> ").as_str()"
                      Just _ -> "(" <> mkFallbackStr unit <> ").as_str()"
                      Nothing ->
                        let enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                            matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                            ctorFqn = modName <> "_" <> cName
                            declaredFieldTy = case Map.lookup ctorFqn aritiesMap of
                              Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) fieldIdx)
                              Nothing -> Any
                            fieldBorrow = if unwrapType declaredFieldTy == String then "__f.as_str()" else "__f.unwrap_string_ref()"
                            baseRef = if Set.member nm reuseContext.borrowedAdtVars then nm else "(" <> nm <> ").as_ref()"
                        in "match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() }"
          _ -> case localVarName operand of
            Just nm | Set.member nm reuseContext.borrowedStrVars -> nm
            Just nm | canBorrow -> case map unwrapType (Map.lookup nm bound) of
              Just String -> nm <> ".as_str()"
              Just Any -> nm <> ".unwrap_string_ref()"
              _ -> "(" <> mkFallbackStr unit <> ").as_str()"
            _ -> "(" <> mkFallbackStr unit <> ").as_str()"
        aCanBorrowStr = case localVarName a of
          Just nm -> Set.member nm alive || not (Set.member nm (freeVariables b))
          Nothing -> false
        int32s = loopInt32Vars mbLoop
        hasInt32 = not (Set.isEmpty int32s)
        emitI32 aAlive expr32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aAlive expr32
        intOrdCode sym =
          if hasInt32 && isNativeInt32Expr int32s a && isNativeInt32Expr int32s b then
            "(" <> emitI32 aliveForA a <> " " <> sym <> " " <> emitI32 alive b <> ")"
          else
            "(" <> aStrInt unit <> " " <> sym <> " " <> bStrInt unit <> ")"
        idxExprCode _ =
          if hasInt32 && isNativeInt32Expr int32s b then emitI32 alive b else bStrInt unit
    in case op of
      OpIntNum OpAdd ->
        if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
        then "((" <> emitI32 aliveForA a <> ").wrapping_add(" <> emitI32 alive b <> ") as i64)"
        else "(((" <> aStrInt unit <> ") as i32).wrapping_add((" <> bStrInt unit <> ") as i32) as i64)"
      OpIntNum OpSubtract ->
        if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
        then "((" <> emitI32 aliveForA a <> ").wrapping_sub(" <> emitI32 alive b <> ") as i64)"
        else "(((" <> aStrInt unit <> ") as i32).wrapping_sub((" <> bStrInt unit <> ") as i32) as i64)"
      OpIntNum OpMultiply ->
        if isExactInt32Mul a b then
          if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
          then "((" <> emitI32 aliveForA a <> ").wrapping_mul(" <> emitI32 alive b <> ") as i64)"
          else "(((" <> aStrInt unit <> ") as i32).wrapping_mul((" <> bStrInt unit <> ") as i32) as i64)"
        else if isLargeIntMulLiteral a || isLargeIntMulLiteral b then
          "(((((" <> aStrInt unit <> ") as i32 as f64) * ((" <> bStrInt unit <> ") as i32 as f64)) as i64) as i32 as i64)"
        else "purust_core::int_mul(" <> aStrInt unit <> ", " <> bStrInt unit <> ")"
      -- Prelude's Int division is Euclidean and returns zero for a zero
      -- divisor. Evaluate both operands once, also when the divisor is zero.
      OpIntNum OpDivide -> "{ let _div_l: i64 = " <> aStrInt unit <> "; let _div_r: i64 = " <> bStrInt unit <> "; _div_l.checked_div_euclid(_div_r).unwrap_or(0_i64) }"
      OpIntNum OpMod -> case literalPowerOfTwoMask b of
        -- Euclidean remainder of a positive power of two is the low-bit mask,
        -- which keeps the surrounding loops vectorizable.
        Just mask -> "((" <> aStrInt unit <> ") & " <> show mask <> ")"
        Nothing -> case literalPositiveInt32 b of
          Just k ->
            let xI32 =
                  if hasInt32 && isNativeInt32Expr int32s a
                  then emitI32 aliveForA a
                  else "((" <> aStrInt unit <> ") as i32)"
            in "(" <> emitFastRemEuclidI32 a k xI32 <> " as i64)"
          Nothing -> "{ let _mod_l: i64 = " <> aStrInt unit <> "; let _mod_r: i64 = " <> bStrInt unit <> "; if (_mod_l as u64) <= u32::MAX as u64 && (_mod_r.wrapping_sub(1) as u64) < u32::MAX as u64 { ((_mod_l as u32) % (_mod_r as u32)) as i64 } else { _mod_l.checked_rem_euclid(_mod_r).unwrap_or(0_i64) } }"
      OpIntBitAnd ->
        if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
        then "(((" <> emitI32 aliveForA a <> ") & (" <> emitI32 alive b <> ")) as i64)"
        else "(((" <> aStrInt unit <> " as i32) & (" <> bStrInt unit <> " as i32)) as i64)"
      OpIntBitOr ->
        if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
        then "(((" <> emitI32 aliveForA a <> ") | (" <> emitI32 alive b <> ")) as i64)"
        else "(((" <> aStrInt unit <> " as i32) | (" <> bStrInt unit <> " as i32)) as i64)"
      OpIntBitXor ->
        if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
        then "(((" <> emitI32 aliveForA a <> ") ^ (" <> emitI32 alive b <> ")) as i64)"
        else "(((" <> aStrInt unit <> " as i32) ^ (" <> bStrInt unit <> " as i32)) as i64)"
      OpIntBitShiftLeft ->
        if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
        then "((" <> emitI32 aliveForA a <> ").wrapping_shl(((" <> emitI32 alive b <> ") as u32) & 31) as i64)"
        else "((" <> aStrInt unit <> " as i32).wrapping_shl(((" <> bStrInt unit <> ") as u32) & 31) as i64)"
      OpIntBitShiftRight ->
        if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
        then "((" <> emitI32 aliveForA a <> ").wrapping_shr(((" <> emitI32 alive b <> ") as u32) & 31) as i64)"
        else "((" <> aStrInt unit <> " as i32).wrapping_shr(((" <> bStrInt unit <> ") as u32) & 31) as i64)"
      OpIntBitZeroFillShiftRight ->
        if hasInt32 && (isNativeInt32Expr int32s a || isNativeInt32Expr int32s b)
        then "(((" <> emitI32 aliveForA a <> ") as u32).wrapping_shr(((" <> emitI32 alive b <> ") as u32) & 31) as i32 as i64)"
        else "((" <> aStrInt unit <> " as u32).wrapping_shr(((" <> bStrInt unit <> ") as u32) & 31) as i32 as i64)"
      OpIntOrd ordOp ->
        let strLenArg e = case stripCodegenWrappers e of
              NeutralExpr (App lFn lArgs)
                | directCallName currentMod lFn == Just "Data_String_CodeUnits_length"
                , [ sArg ] <- NonEmptyArray.toArray lArgs -> Just sArg
              NeutralExpr (UncurriedApp lFn lArgs)
                | directCallName currentMod lFn == Just "Data_String_CodeUnits_length"
                , [ sArg ] <- lArgs -> Just sArg
              _ -> Nothing
            isZeroInt e = case stripCodegenWrappers e of
              NeutralExpr (Lit (LitInt 0)) -> true
              _ -> false
            emitEmptyCheck neg sArg =
              let pfx = if neg then "!" else ""
              in case localVarName sArg of
                Just nm | Set.member nm reuseContext.borrowedStrVars -> pfx <> "(" <> nm <> ").is_empty()"
                Just nm -> case map unwrapType (Map.lookup nm bound) of
                  Just String -> pfx <> "(" <> nm <> ").is_empty()"
                  Just Any -> pfx <> "(" <> nm <> ").unwrap_string_ref().is_empty()"
                  _ ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false sArg
                        ty = inferTypeExpr currentMod aritiesMap globalClassFields bound sArg
                    in pfx <> "(" <> boxUnbox renames valueEnums globalClassFields currentMod String ty raw <> ").is_empty()"
                Nothing ->
                  let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false sArg
                      ty = inferTypeExpr currentMod aritiesMap globalClassFields bound sArg
                  in pfx <> "(" <> boxUnbox renames valueEnums globalClassFields currentMod String ty raw <> ").is_empty()"
        in case ordOp, strLenArg a, isZeroInt b, isZeroInt a, strLenArg b of
          OpEq, Just sArg, true, _, _ -> emitEmptyCheck false sArg
          OpEq, _, _, true, Just sArg -> emitEmptyCheck false sArg
          OpLte, Just sArg, true, _, _ -> emitEmptyCheck false sArg
          OpGte, _, _, true, Just sArg -> emitEmptyCheck false sArg
          OpNotEq, Just sArg, true, _, _ -> emitEmptyCheck true sArg
          OpNotEq, _, _, true, Just sArg -> emitEmptyCheck true sArg
          OpGt, Just sArg, true, _, _ -> emitEmptyCheck true sArg
          OpLt, _, _, true, Just sArg -> emitEmptyCheck true sArg
          OpEq, _, _, _, _ -> intOrdCode "=="
          OpNotEq, _, _, _, _ -> intOrdCode "!="
          OpGt, _, _, _, _ -> intOrdCode ">"
          OpGte, _, _, _, _ -> intOrdCode ">="
          OpLt, _, _, _, _ -> intOrdCode "<"
          OpLte, _, _, _, _ -> intOrdCode "<="
      OpNumberOrd OpEq -> "(" <> aStrNum unit <> " == " <> bStrNum unit <> ")"
      OpNumberOrd OpNotEq -> "(" <> aStrNum unit <> " != " <> bStrNum unit <> ")"
      OpNumberOrd OpGt -> "(" <> aStrNum unit <> " > " <> bStrNum unit <> ")"
      OpNumberOrd OpGte -> "(" <> aStrNum unit <> " >= " <> bStrNum unit <> ")"
      OpNumberOrd OpLt -> "(" <> aStrNum unit <> " < " <> bStrNum unit <> ")"
      OpNumberOrd OpLte -> "(" <> aStrNum unit <> " <= " <> bStrNum unit <> ")"
      OpStringOrd OpEq ->
        let matchSlice e = case stripCodegenWrappers e of
              NeutralExpr (App sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice"
                , [ bArg, eArg, sArg ] <- NonEmptyArray.toArray sArgs -> Just { bArg, eArg, sArg }
              NeutralExpr (UncurriedApp sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice"
                , [ bArg, eArg, sArg ] <- sArgs -> Just { bArg, eArg, sArg }
              _ -> Nothing
            emitSliceEq sl other otherTy mkOther =
              let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
                  bAlive = Set.unions [ alive, freeVariables sl.eArg, freeVariables sl.sArg, freeVariables other ]
                  eAlive = Set.unions [ alive, freeVariables sl.sArg, freeVariables other ]
                  sAlive = Set.union alive (freeVariables other)
                  bRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound bAlive false sl.bArg
                  bCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.bArg) bRaw
                  eRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound eAlive false sl.eArg
                  eCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.eArg) eRaw
                  Tuple sBind sRef = case stripCodegenWrappers sl.sArg of
                    NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                    _ -> case localVarName sl.sArg of
                      Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                      Just nm | map unwrapType (Map.lookup nm bound) == Just String && (Set.member nm alive || not (Set.member nm (freeVariables other))) -> Tuple "" (nm <> ".as_str()")
                      _ ->
                        let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound sAlive false sl.sArg
                            sStr = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.sArg) sRaw
                        in Tuple ("let __sl_s: String = " <> sStr <> "; ") "__sl_s.as_str()"
                  nRef = strOrdOperand true other otherTy mkOther
              in case localVarName sl.sArg >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                Just av -> "{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_eq_ascii(__sl_b, __sl_e, " <> sRef <> ", " <> nRef <> ", " <> av <> ") }"
                Nothing -> "{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_eq(__sl_b, __sl_e, " <> sRef <> ", " <> nRef <> ") }"
        in case matchSlice a, matchSlice b of
          Just sl, Nothing -> emitSliceEq sl b bTy bStrStr
          Nothing, Just sl -> emitSliceEq sl a aTy aStrStr
          _, _ -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " == " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpNotEq ->
        let matchSlice e = case stripCodegenWrappers e of
              NeutralExpr (App sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice"
                , [ bArg, eArg, sArg ] <- NonEmptyArray.toArray sArgs -> Just { bArg, eArg, sArg }
              NeutralExpr (UncurriedApp sFn sArgs)
                | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice"
                , [ bArg, eArg, sArg ] <- sArgs -> Just { bArg, eArg, sArg }
              _ -> Nothing
            emitSliceNeq sl other otherTy mkOther =
              let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
                  bAlive = Set.unions [ alive, freeVariables sl.eArg, freeVariables sl.sArg, freeVariables other ]
                  eAlive = Set.unions [ alive, freeVariables sl.sArg, freeVariables other ]
                  sAlive = Set.union alive (freeVariables other)
                  bRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound bAlive false sl.bArg
                  bCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.bArg) bRaw
                  eRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound eAlive false sl.eArg
                  eCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.eArg) eRaw
                  Tuple sBind sRef = case stripCodegenWrappers sl.sArg of
                    NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                    _ -> case localVarName sl.sArg of
                      Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
                      Just nm | map unwrapType (Map.lookup nm bound) == Just String && (Set.member nm alive || not (Set.member nm (freeVariables other))) -> Tuple "" (nm <> ".as_str()")
                      _ ->
                        let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound sAlive false sl.sArg
                            sStr = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound sl.sArg) sRaw
                        in Tuple ("let __sl_s: String = " <> sStr <> "; ") "__sl_s.as_str()"
                  nRef = strOrdOperand true other otherTy mkOther
              in case localVarName sl.sArg >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars of
                Just av -> "(!{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_eq_ascii(__sl_b, __sl_e, " <> sRef <> ", " <> nRef <> ", " <> av <> ") })"
                Nothing -> "(!{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_eq(__sl_b, __sl_e, " <> sRef <> ", " <> nRef <> ") })"
        in case matchSlice a, matchSlice b of
          Just sl, Nothing -> emitSliceNeq sl b bTy bStrStr
          Nothing, Just sl -> emitSliceNeq sl a aTy aStrStr
          _, _ -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " != " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpGt -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " > " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpGte -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " >= " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpLt -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " < " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpLte -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " <= " <> strOrdOperand true b bTy bStrStr <> ")"
      OpCharOrd OpEq -> "(" <> aStrChar unit <> " == " <> bStrChar unit <> ")"
      OpCharOrd OpNotEq -> "(" <> aStrChar unit <> " != " <> bStrChar unit <> ")"
      OpCharOrd OpGt -> "(" <> aStrChar unit <> " > " <> bStrChar unit <> ")"
      OpCharOrd OpGte -> "(" <> aStrChar unit <> " >= " <> bStrChar unit <> ")"
      OpCharOrd OpLt -> "(" <> aStrChar unit <> " < " <> bStrChar unit <> ")"
      OpCharOrd OpLte -> "(" <> aStrChar unit <> " <= " <> bStrChar unit <> ")"
      OpBooleanOrd OpEq -> "(" <> aStrBool unit <> " == " <> bStrBool unit <> ")"
      OpBooleanOrd OpNotEq -> "(" <> aStrBool unit <> " != " <> bStrBool unit <> ")"
      OpBooleanOrd OpGt -> "(" <> aStrBool unit <> " > " <> bStrBool unit <> ")"
      OpBooleanOrd OpGte -> "(" <> aStrBool unit <> " >= " <> bStrBool unit <> ")"
      OpBooleanOrd OpLt -> "(" <> aStrBool unit <> " < " <> bStrBool unit <> ")"
      OpBooleanOrd OpLte -> "(" <> aStrBool unit <> " <= " <> bStrBool unit <> ")"
      OpBooleanAnd -> "(" <> aStrBool unit <> " && " <> bStrBool unit <> ")"
      OpBooleanOr -> "(" <> aStrBool unit <> " || " <> bStrBool unit <> ")"
      OpArrayIndex ->
        let idxCode = idxExprCode unit
        in case viewSliceOf mbLoop a of
          Just view -> case view.elemVar of
            Just ev | localVarName b == Just ev.idxVar ->
              if view.int32 then "(*" <> ev.elVar <> " as i64)"
              else if not view.boxed then "*" <> ev.elVar
              else case unwrapType aTy of
                Array Int -> "match " <> ev.elVar <> " { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
                _ -> ev.elVar <> ".clone()"
            _ ->
              let idxUsize = "(" <> idxCode <> ") as usize"
              in if view.int32 then "(" <> view.arg <> "[" <> idxUsize <> "] as i64)"
              else if not view.boxed then view.arg <> "[" <> idxUsize <> "]"
              else case unwrapType aTy of
                Array Int -> "match &" <> view.arg <> "[" <> idxUsize <> "] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
                _ -> view.arg <> "[" <> idxUsize <> "].clone()"
          Nothing -> case localVarName a >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars) of
            Just (Tuple nm sliceVar) ->
              if Set.member nm reuseContext.int32SliceVars then "(" <> sliceVar <> "[(" <> idxCode <> ") as usize] as i64)"
              else sliceVar <> "[(" <> idxCode <> ") as usize]"
            Nothing -> case localVarName a >>= \nm -> Map.lookup nm reuseContext.numArraySliceVars of
              Just sliceVar -> sliceVar <> "[(" <> idxCode <> ") as usize]"
              Nothing -> case localVarName a >>= \nm -> Map.lookup nm reuseContext.boxedArraySliceVars of
                Just sliceVar -> case unwrapType aTy of
                  Array Int -> "match &" <> sliceVar <> "[(" <> idxCode <> ") as usize] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int_slow() }"
                  Array Number -> "match &" <> sliceVar <> "[(" <> idxCode <> ") as usize] { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() }"
                  _ -> sliceVar <> "[(" <> idxCode <> ") as usize].clone()"
                Nothing ->
                  let aStrRawBorrowed = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.difference aliveForA (borrowedReadVars a)) false a
                      aStr = boxUnbox renames valueEnums globalClassFields currentMod Any aTy aStrRawBorrowed
                      indexed = "(" <> aStr <> ").array_get((" <> idxCode <> ") as usize)"
                  in case unwrapType aTy of
                    Array Int -> "(" <> aStr <> ").array_get_int((" <> idxCode <> ") as usize)"
                    Array Number -> "(" <> aStr <> ").array_get_number((" <> idxCode <> ") as usize)"
                    _ -> indexed
      OpNumberNum OpAdd -> "(" <> aStrNum unit <> " + " <> bStrNum unit <> ")"
      OpNumberNum OpSubtract -> "(" <> aStrNum unit <> " - " <> bStrNum unit <> ")"
      OpNumberNum OpMultiply -> "(" <> aStrNum unit <> " * " <> bStrNum unit <> ")"
      OpNumberNum OpDivide -> "(" <> aStrNum unit <> " / " <> bStrNum unit <> ")"
      -- EuclideanRing Number has a zero remainder, including in PBO's evaluator.
      OpNumberNum OpMod -> "{ let _ = " <> aStrNum unit <> "; let _ = " <> bStrNum unit <> "; 0.0_f64 }"
      OpStringAppend -> emitStringAppendChain emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive a b

emitAccessorPropArm :: ExprCtx -> NeutralExpr -> String -> String
emitAccessorPropArm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, expr } base k =
  let { emitBorrowedAdt } = mkExprHelpers ctx
  in
    case inlineLocalRecordHelperProp currentMod reuseContext.localRecordHelpers base k of
      Just inlinedField ->
        let resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
            fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false inlinedField
            fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inlinedField
        in boxUnbox renames valueEnums globalClassFields currentMod resultTy fTy fRaw
      Nothing ->
        let directUnboxedRecProj = case stripCodegenWrappers base of
              NeutralExpr (Local _ _)
                | Just bNm <- localVarName base
                , Just (UnboxedRecord fs) <- Map.lookup bNm reuseContext.unboxedVars
                , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                , Just (Tuple _ fTy) <- Array.index fs fIdx ->
                    let resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod resultTy fTy ("(" <> bNm <> "." <> show fIdx <> ")"))
              NeutralExpr (App uFn uArgs)
                | Just fnNm <- directCallName currentMod uFn
                , Just fnUk@(UnboxedRecord fs) <- Map.lookup fnNm reuseContext.unboxedRetFns
                , Just fnTy <- Map.lookup fnNm aritiesMap
                , NonEmptyArray.length uArgs == Array.length (extractAllArgTypes fnTy)
                , Just fIdx <- Array.findIndex (\(Tuple fk _) -> fk == k) fs
                , Just (Tuple _ fTy) <- Array.index fs fIdx ->
                    let resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                        rawProj = "(" <> emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just fnUk }) (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false base <> ")." <> show fIdx
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod resultTy fTy rawProj)
              _ -> Nothing
        in case directUnboxedRecProj of
          Just uRecProj -> uRecProj
          Nothing ->
            let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
                -- Opaque ADTs lowered to Value use dynamic fields even when their
                -- TAST annotation is nominal. Both access and unboxing must agree.
                nativeFields = case unwrapType baseTy of
                  ADT _ _ _ -> codegenExprTypeWithValueEnums valueEnums currentMod false baseTy /= "crate::UnknownType"
                  _ -> false
                operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
                  (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
                canBorrowBase = if nativeFields
                  then isBorrowableLocal operandType base
                  else isUnconvertedLocal operandType base && operandType base == "crate::UnknownType"
                aliveForBase = if canBorrowBase then Set.difference alive (freeVariables base) else alive
                borrowedRefBase = if not nativeFields then case localVarName base of
                    Just nm | Set.member nm reuseContext.borrowedRefValVars -> Just nm
                    _ -> Nothing
                  else Nothing
                resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                mbClosedBaseRec =
                  if nativeFields then Nothing
                  else case closedRecordStruct renames reuseContext.knownRecordShapes baseTy of
                    Just r -> Just r
                    Nothing -> case stripCodegenWrappers base of
                      NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ _ (Ident innerCtor) _ innerIdx))
                        | Just bNm <- localVarName innerBase
                        , Just payloadTy <- Map.lookup bNm reuseContext.knownValPayloadTys ->
                            let innerMod = case innerMbMod of
                                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                  Nothing -> currentMod
                                innerFqn = innerMod <> "_" <> sanitizeIdent innerCtor
                                innerElTy = case innerFqn, innerIdx, unwrapType payloadTy of
                                  "Data_Maybe_Just", 0, ADT _ _ [ t ] -> Just t
                                  "Data_Either_Left", 0, ADT _ _ [ l, _ ] -> Just l
                                  "Data_Either_Right", 0, ADT _ _ [ _, r ] -> Just r
                                  "Data_Tuple_Tuple", 0, ADT _ _ [ a, _ ] -> Just a
                                  "Data_Tuple_Tuple", 1, ADT _ _ [ _, b ] -> Just b
                                  "Data_List_Types_Cons", 0, ADT _ _ [ a ] -> Just a
                                  _, _, _ -> Nothing
                            in innerElTy >>= closedRecordStruct renames reuseContext.knownRecordShapes
                      _ -> Nothing
                emitDirectFieldRead refExpr = case mbClosedBaseRec of
                  Just rec | Set.member k rec.fieldSet ->
                    let fIdent = recordFieldIdent renames k
                        sf = fieldBase renames k
                    in case lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k of
                      Just fk ->
                        if unwrapType resultTy == fieldKindExprType fk then
                          "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => __rr." <> fIdent <> ", __rb => (__rb.get_" <> sf <> "())." <> fieldKindUnwrapMethod fk <> "() }"
                        else
                          let rawVal = "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => " <> fieldKindBoxExpr fk ("__rr." <> fIdent) <> ", __rb => __rb.get_" <> sf <> "() }"
                          in boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawVal
                      Nothing -> case unwrapType resultTy of
                        Int -> "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => __rr." <> fIdent <> ".as_ref().unwrap().unwrap_int(), __rb => (__rb.get_" <> sf <> "()).unwrap_int() }"
                        Number -> "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => __rr." <> fIdent <> ".as_ref().unwrap().unwrap_number(), __rb => (__rb.get_" <> sf <> "()).unwrap_number() }"
                        Boolean -> "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => __rr." <> fIdent <> ".as_ref().unwrap().unwrap_bool(), __rb => (__rb.get_" <> sf <> "()).unwrap_bool() }"
                        Char -> "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => __rr." <> fIdent <> ".as_ref().unwrap().unwrap_char(), __rb => (__rb.get_" <> sf <> "()).unwrap_char() }"
                        String -> "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => __rr." <> fIdent <> ".as_ref().unwrap().unwrap_string_ref().to_owned(), __rb => (__rb.get_" <> sf <> "()).into_string() }"
                        _ ->
                          let rawVal = "match " <> refExpr <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => __rr." <> fIdent <> ".as_ref().unwrap().clone(), __rb => __rb.get_" <> sf <> "() }"
                          in boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawVal
                  _ ->
                    boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("(" <> refExpr <> ").get_" <> fieldBase renames k <> "()")
                borrowedCtorFieldBase = if not nativeFields && operandType base == "crate::UnknownType" then
                    case stripCodegenWrappers base of
                      NeutralExpr (Accessor innerBase (GetCtorField (Qualified innerMbMod _) _ (ProperName innerTyStr) (Ident innerCtor) _ innerIdx))
                        | isNothing (matchStackListHeadAccess currentMod reuseContext.stackListParams base)
                        , isNothing (matchUnboxedVarField renames valueEnums currentMod globalClassFields reuseContext.unboxedVars alive base) ->
                            let innerMod = case innerMbMod of
                                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                  Nothing -> currentMod
                            in case localVarName innerBase >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars of
                              Just tv | innerMod == "Data_Tuple" && sanitizeIdent innerCtor == "Tuple" && (innerIdx == 0 || innerIdx == 1) ->
                                Just (emitDirectFieldRead (if innerIdx == 0 then tv.kVar else tv.vVar))
                              _ ->
                                if not (isValueEnum valueEnums innerMod innerTyStr) then
                                  let innerEnum = if innerMod == currentMod then "crate::" <> sanitizeIdent innerTyStr else "Purs_" <> innerMod <> "::" <> sanitizeIdent innerTyStr
                                      innerCtorFqn = innerMod <> "_" <> sanitizeIdent innerCtor
                                      innerFieldTy = case Map.lookup innerCtorFqn aritiesMap of
                                        Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) innerIdx)
                                        Nothing -> Any
                                      innerFieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false innerFieldTy
                                  in if innerFieldRepr == "crate::UnknownType" || innerFieldRepr == "purust_core::Value" then
                                       let innerMatchArgs = String.joinWith ", " (map (\i -> if i == innerIdx then "ref __rf" else "_") (Array.range 0 innerIdx)) <> (if innerIdx >= 0 then ", .." else "")
                                       in Just (emitBorrowedAdt innerBase innerMod innerTyStr innerEnum alive (\innerRef ->
                                            "{ match " <> innerRef <> " { " <> innerEnum <> "::" <> sanitizeIdent innerCtor <> "(" <> innerMatchArgs <> ") => " <> emitDirectFieldRead "__rf" <> ", _ => unreachable!() } }"))
                                     else Nothing
                                else Nothing
                      _ -> Nothing
                  else Nothing
            in case borrowedCtorFieldBase of
              Just cfb -> cfb
              Nothing ->
                if nativeFields then
                  let baseStr = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base
                  in "(" <> baseStr <> ")." <> recordFieldIdent renames k <> ".clone()"
                else case localVarName base >>= \nm -> Map.lookup nm reuseContext.directRecPtrVars of
                  Just dr | Set.member k dr.fieldSet ->
                    let fIdent = recordFieldIdent renames k
                    in case lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k of
                      Just fk ->
                        if unwrapType resultTy == fieldKindExprType fk then dr.ptrVar <> "." <> fIdent
                        else boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (fieldKindBoxExpr fk (dr.ptrVar <> "." <> fIdent))
                      Nothing -> case unwrapType resultTy of
                        Int -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_int()"
                        Number -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_number()"
                        Boolean -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_bool()"
                        Char -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_char()"
                        String -> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_string_ref().to_owned()"
                        _ -> boxUnbox renames valueEnums globalClassFields currentMod resultTy Any (dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().clone()")
                  _ -> case borrowedRefBase of
                    Just nm -> emitDirectFieldRead nm
                    Nothing ->
                      let declFieldIsCopy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound base) of
                            Record (Row fs _) -> case Array.find (\(Tuple fk _) -> fk == k) fs of
                              Just (Tuple _ fTy) -> copyScalarType valueEnums currentMod fTy
                              Nothing -> false
                            _ -> false
                          deadMoveRead = case canBorrowBase, localVarName base, mbClosedBaseRec of
                            true, Just recNm, Just rec
                              | not declFieldIsCopy
                              , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k)
                              , not (Set.member recNm alive)
                              , not (Map.member recNm reuseContext.scalarizedRecExitVars)
                              , Set.member k rec.fieldSet ->
                                  let fIdent = recordFieldIdent renames k
                                      sf = fieldBase renames k
                                  in case unwrapType resultTy of
                                    Int -> Nothing
                                    Number -> Nothing
                                    Boolean -> Nothing
                                    Char -> Nothing
                                    String ->
                                      let rawMoved = "{ let mut __purust_dm = " <> recNm <> "; match &mut __purust_dm { purust_core::Value::" <> rec.structName <> "(ref mut __rr) => if __rr.is_unique() { std::mem::replace(&mut perceus_ptr::PerceusPtr::make_mut(__rr)." <> fIdent <> ", std::option::Option::Some(purust_core::Value::Unit)).unwrap().into_string() } else { __rr." <> fIdent <> ".as_ref().unwrap().unwrap_string_ref().to_owned() }, __rb => (__rb.get_" <> sf <> "()).into_string() } }"
                                      in Just rawMoved
                                    _ ->
                                      let rawMoved = "{ let mut __purust_dm = " <> recNm <> "; match &mut __purust_dm { purust_core::Value::" <> rec.structName <> "(ref mut __rr) => if __rr.is_unique() { std::mem::replace(&mut perceus_ptr::PerceusPtr::make_mut(__rr)." <> fIdent <> ", std::option::Option::Some(purust_core::Value::Unit)).unwrap() } else { __rr." <> fIdent <> ".as_ref().unwrap().clone() }, __rb => __rb.get_" <> sf <> "() } }"
                                      in Just (boxUnbox renames valueEnums globalClassFields currentMod resultTy Any rawMoved)
                            _, _, _ -> Nothing
                      in case deadMoveRead of
                        Just dm -> dm
                        Nothing ->
                          let baseStr = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base
                          in if operandType base == "crate::UnknownType" && isJust mbClosedBaseRec then
                               emitDirectFieldRead ("&(" <> baseStr <> ")")
                             else
                               boxUnbox renames valueEnums globalClassFields currentMod resultTy Any ("(" <> baseStr <> ").get_" <> fieldBase renames k <> "()")

emitAccessorCtorFieldArm :: ExprCtx -> NeutralExpr -> Maybe ModuleName -> ProperName -> Ident -> Int -> String
emitAccessorCtorFieldArm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, expr } base mbMod (ProperName tyNameStr) (Ident ctorName) fieldIdx =
  let { emitBorrowedAdt } = mkExprHelpers ctx
  in
    let directUnboxedRightTuple = case reuseContext.targetUnboxedRet of
          Just (UnboxedTuple d0 d1) ->
            case matchUnboxedVarAccess currentMod reuseContext.unboxedVars expr of
              Just { varName, kind: UnboxedEitherTuple _ s0 s1, path: "right" } ->
                let c0 = boxUnbox renames valueEnums globalClassFields currentMod d0 s0
                    c1 = boxUnbox renames valueEnums globalClassFields currentMod d1 s1
                in if not (Set.member varName alive) then
                     Just ("{ match " <> varName <> " { std::result::Result::Ok((__u0, __u1)) => (" <> c0 "__u0" <> ", " <> c1 "__u1" <> "), _ => unreachable!() } }")
                   else
                     let v0 = if copyScalarType valueEnums currentMod s0 then "*__u0" else "__u0.clone()"
                         v1 = if copyScalarType valueEnums currentMod s1 then "*__u1" else "__u1.clone()"
                     in Just ("{ match " <> varName <> " { std::result::Result::Ok((ref __u0, ref __u1)) => (" <> c0 v0 <> ", " <> c1 v1 <> "), _ => unreachable!() } }")
              _ -> Nothing
          _ -> Nothing
        directUnboxedTupleProj =
          let m = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
          in if m == "Data_Tuple" && sanitizeIdent ctorName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) then
               case stripCodegenWrappers base of
                 NeutralExpr (App uFn uArgs)
                   | Just fnNm <- directCallName currentMod uFn
                   , Just fnUk@(UnboxedTuple t0 t1) <- Map.lookup fnNm reuseContext.unboxedRetFns
                   , Just fnTy <- Map.lookup fnNm aritiesMap
                   , NonEmptyArray.length uArgs == Array.length (extractAllArgTypes fnTy) ->
                       let fTy = if fieldIdx == 0 then t0 else t1
                           rawProj = "(" <> emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just fnUk }) (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false base <> ")." <> show fieldIdx
                       in Just (boxUnbox renames valueEnums globalClassFields currentMod Any fTy rawProj)
                 _ -> Nothing
             else Nothing
        wrapAcc code = case reuseContext.targetUnboxedRet of
          Just uk ->
            let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
            in unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) actualTy code)
          Nothing -> code
    in case directUnboxedRightTuple of
      Just uRightCode -> uRightCode
      Nothing -> wrapAcc $ case matchStackListHeadAccess currentMod reuseContext.stackListParams expr, matchUnboxedVarField renames valueEnums currentMod globalClassFields reuseContext.unboxedVars alive expr, directUnboxedTupleProj of
        Just sh, _, _ ->
          if sh.isInt then "crate::mk_int(" <> sh.sl.intValVar <> ")"
          else if not sh.sl.spec.payloadIsValue then
            let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
                rawHead =
                  if sh.sl.spec.payloadIsCopy then sh.sl.valVar <> ".unwrap()"
                  else if Set.member sh.sl.paramName alive then sh.sl.valVar <> ".as_ref().unwrap().clone()"
                  else sh.sl.valVar <> ".take().unwrap()"
            in boxUnbox renames valueEnums globalClassFields currentMod actualTy sh.sl.spec.payloadTy rawHead
          else if Set.member sh.sl.paramName alive || sh.sl.hasSame then sh.sl.valVar <> ".clone()" else sh.sl.valVar
        Nothing, Just uFieldCode, _ -> uFieldCode
        Nothing, Nothing, Just tupProjCode -> tupProjCode
        Nothing, Nothing, Nothing ->
          let modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
              cName = sanitizeIdent ctorName
              matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref f" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
          in case localVarName base >>= \nm -> Map.lookup (nm <> ":" <> cName <> ":" <> show fieldIdx) reuseContext.hoistedCtorFields of
            Just hf ->
              let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
              in boxUnbox renames valueEnums globalClassFields currentMod actualTy hf.fieldTy hf.varName
            Nothing -> case localVarName base >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars, localVarName base >>= \nm -> Map.lookup nm reuseContext.borrowedFlagTupleVars of
              Just tv, _ | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                "(" <> (if fieldIdx == 0 then tv.kVar else tv.vVar) <> ").clone()"
              _, Just ft | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                if fieldIdx == 0 then "crate::mk_bool(" <> ft.flagVar <> ")" else "(" <> ft.sndVar <> ").clone()"
              _, _ ->
                let ctorFqn = modName <> "_" <> cName
                    declFieldTy = case Map.lookup ctorFqn aritiesMap of
                      Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                      Nothing -> Any
                    deadRcMoveMb = case localVarName base of
                      Just bNm
                        | not (Set.member bNm alive)
                        , not (Set.member bNm reuseContext.borrowedAdtVars)
                        , not (Set.member bNm reuseContext.borrowedRcAdtVars)
                        , not (Map.member bNm reuseContext.unboxedVars)
                        , not (Map.member bNm reuseContext.downcastAdtVars)
                        , not (copyScalarType valueEnums currentMod declFieldTy)
                        , Just bTy <- Map.lookup bNm bound
                        , codegenExprTypeWithValueEnums valueEnums currentMod false bTy == ("std::rc::Rc<" <> enumName <> ">") ->
                            let moveArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "__mf" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
                            in Just ("{ match std::rc::Rc::try_unwrap(" <> bNm <> ") { std::result::Result::Ok(" <> enumName <> "::" <> cName <> "(" <> moveArgs <> ")) => __mf, std::result::Result::Err(__rc) => match __rc.as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => f.clone(), _ => unreachable!() }, _ => unreachable!() } }")
                      _ -> Nothing
                in case deadRcMoveMb of
                  Just moveCode -> moveCode
                  Nothing ->
                    -- Borrow `&Enum` directly via `unwrap_class` when `base` is boxed `Value`
                    -- (or a nested `GetCtorField` chain) to avoid transient `Rc::clone`s.
                    emitBorrowedAdt base modName tyNameStr enumName alive (\refExpr ->
                      "{ match " <> refExpr <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => f.clone(), _ => unreachable!() } }")
