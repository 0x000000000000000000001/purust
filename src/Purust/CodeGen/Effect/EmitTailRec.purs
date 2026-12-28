-- | Emits Effect and ST tailRecM loops with ref hoisting, scalarized record state, and monotonic range loops.
module Purust.CodeGen.Effect.EmitTailRec
  ( emitTailRecEffect
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendEffect(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (EmitExprFn, ReuseContext, STArrElemKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Ir.Core (extractPeekImplCall, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (evalEffectCode, expandSmallDirectEffCalls, extractFusedPeekBranch, extractTailRecCallback)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures, hoistLoopAsciiStrs)
import Purust.CodeGen.Array.Analysis (wrapHoistedLoopArraySlices)
import Purust.CodeGen.Loop.Analysis (analyzeClosedLoopCellWithSelf, analyzeScalarTailRecRecord, wrapClosedLoopCell)
import Purust.CodeGen.Effect.EmitTailRecStep (detectMonotonicRangeSpec, emitTailRecStepBody, stripTailRecBindDefer, stripTailRecDefer)

emitTailRecEffect ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  Boolean ->
  NeutralExpr ->
  NeutralExpr ->
  String
emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive inEffectBlock callback seed =
  let
    stepPrefix = if currentMod == "Control_Monad_Rec_Class" then "crate::" else "Purs_Control_Monad_Rec_Class::"
  in case extractTailRecCallback currentMod reuseContext.directEffFns aritiesMap globalClassFields bound callback of
    Just { trParamName, paramTy, stepBody: rawStepBody, preludeLets, innerBound } ->
      let
        stepBody = expandSmallDirectEffCalls currentMod reuseContext.directEffFns rawStepBody
        label = "'__purust_tr_" <> trParamName
        paramTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true paramTy
        scalarPlan = analyzeScalarTailRecRecord currentMod aritiesMap globalClassFields innerBound trParamName seed stepBody true
        effectiveBody = case scalarPlan of
          Just sp -> sp.rewrittenBody
          Nothing -> stepBody
        outerFree = Set.delete trParamName (freeVariables stepBody)
        seedAlive = Set.union alive outerFree
        preludeRes = Array.foldl (\acc (Tuple i pl) ->
          case localVarName pl.val >>= \orig -> Map.lookup orig acc.reuse.intSTArrVars of
            Just stInfo ->
              let shadowed = shadowReuseVars [ pl.name ] acc.reuse
              in { code: acc.code, bound: Map.insert pl.name pl.ty acc.bound, reuse: shadowed { intSTArrVars = Map.insert pl.name stInfo shadowed.intSTArrVars } }
            Nothing ->
              let remFree = Array.foldl (\s p -> Set.union s (freeVariables p.val)) (Set.union (freeVariables seed) outerFree) (Array.drop (i + 1) preludeLets)
                  plAlive = Set.union alive remFree
                  plRaw = emitExpr renames valueEnums currentMod allZeroArity acc.reuse Nothing aritiesMap globalClassFields acc.bound plAlive false pl.val
              in { code: acc.code <> "    let mut " <> pl.name <> " = " <> plRaw <> ";\n"
                 , bound: Map.insert pl.name pl.ty acc.bound
                 , reuse: shadowReuseVars [ pl.name ] acc.reuse
                 }
        ) { code: "", bound, reuse: reuseContext } (Array.mapWithIndex Tuple preludeLets)
        baseReuse = preludeRes.reuse
        preludeCode = preludeRes.code
        scalarFieldVars = case scalarPlan of
          Just sp -> Set.fromFoldable (map _.varName sp.fields)
          Nothing -> Set.empty
        loopBound = case scalarPlan of
          Just sp -> Array.foldl (\b f -> Map.insert f.varName f.ty b) innerBound sp.fields
          Nothing -> Map.insert trParamName paramTy innerBound
        loopAlive = Set.union scalarFieldVars (Set.delete trParamName (Set.union alive outerFree))

        -- Hoist loop-invariant STRef / Effect.Ref downcasts (`unwrap_cell`) out
        -- of the loop body so every iteration accesses `&PurustSTRef` / `&PurustRef`
        -- directly without cloning `Value::Class` or repeating `dyn Any` downcasts.
        collectLoopRefUses :: NeutralExpr -> { st :: Set String, eff :: Set String, shadowed :: Set String }
        collectLoopRefUses = go
          where
          emptyU = { st: Set.empty, eff: Set.empty, shadowed: Set.empty }
          mergeU a b = { st: Set.union a.st b.st, eff: Set.union a.eff b.eff, shadowed: Set.union a.shadowed b.shadowed }
          nameOf mbId lvl = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
          go e@(NeutralExpr syn) = case syn of
            PrimEffect (EffectRefRead ref) ->
              let base = go ref
              in case localVarName ref of
                Just nm -> base { st = Set.insert nm base.st }
                Nothing -> base
            PrimEffect (EffectRefWrite ref val) ->
              let base = mergeU (go ref) (go val)
              in case localVarName ref of
                Just nm -> base { st = Set.insert nm base.st }
                Nothing -> base
            App fn args ->
              let argsArr = NonEmptyArray.toArray args
                  base = Array.foldl (\acc a -> mergeU acc (go a)) (go fn) argsArr
              in case directCallName currentMod fn, Array.last argsArr >>= localVarName of
                Just nm, Just rVar
                  | nm == "Control_Monad_ST_Internal_read" || nm == "Control_Monad_ST_Internal_write"
                    || nm == "Control_Monad_ST_Internal_modifyImpl" || nm == "Control_Monad_ST_Internal_modify"
                    || nm == "Control_Monad_ST_Internal_modify_" ->
                      base { st = Set.insert rVar base.st }
                  | nm == "Effect_Ref_read" || nm == "Effect_Ref_write"
                    || nm == "Effect_Ref_modifyImpl" || nm == "Effect_Ref_modify"
                    || nm == "Effect_Ref_modify_" ->
                      base { eff = Set.insert rVar base.eff }
                _, _ -> base
            Let mbId lvl v b ->
              let m = mergeU (go v) (go b)
              in m { shadowed = Set.insert (nameOf mbId lvl) m.shadowed }
            EffectBind mbId lvl v b ->
              let m = mergeU (go v) (go b)
              in m { shadowed = Set.insert (nameOf mbId lvl) m.shadowed }
            LetRec _ binds b ->
              let m = Array.foldl (\acc (Tuple (Ident n) v) -> let r = mergeU acc (go v) in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (go b) (NonEmptyArray.toArray binds)
              in m
            _ -> Array.foldl (\acc child -> mergeU acc (go child)) emptyU (exprChildren e)

        refUses = collectLoopRefUses stepBody
        canHoistRef nm =
          nm /= trParamName
            && not (Set.member nm refUses.shadowed)
            && not (Map.member nm baseReuse.hoistedRefs)
            && not (Map.member nm baseReuse.intRefVars)
            && not (Map.member nm baseReuse.valRefVars)
            && case Map.lookup nm innerBound of
                 Just ty -> codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType"
                 Nothing -> false
        stHoistVars = Array.filter (\nm -> canHoistRef nm && not (Set.member nm refUses.eff)) (Array.fromFoldable refUses.st)
        effHoistVars = Array.filter (\nm -> canHoistRef nm && not (Set.member nm refUses.st)) (Array.fromFoldable refUses.eff)
        stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
        effRefPrefix = if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::"
        newHoistedEntries =
          map (\nm -> Tuple nm { cellVar: "__purust_cell_" <> nm, isST: true }) stHoistVars
          <> map (\nm -> Tuple nm { cellVar: "__purust_cell_" <> nm, isST: false }) effHoistVars
        loopReuseContext =
          let baseLoop = baseReuse { hoistedRefs = Map.union (Map.fromFoldable newHoistedEntries) baseReuse.hoistedRefs }
          in if inEffectBlock then baseLoop
             else baseLoop
               { borrowedRefValVars = Set.empty
               , borrowedRcAdtVars = Set.empty
               , borrowedFuncVars = Set.empty
               , borrowedPursStrVars = Set.empty
               , borrowedStrVars = Set.empty
               , lazySelfVars = Map.empty
               }
        refArgFor nm = if Set.member nm loopReuseContext.borrowedRefValVars then nm else "&" <> nm
        hoistDecls =
          String.joinWith "" (map (\nm -> "    let __purust_cell_" <> nm <> " = " <> stPrefix <> "Control_Monad_ST_Internal_unwrap_cell(" <> refArgFor nm <> ");\n") stHoistVars)
          <> String.joinWith "" (map (\nm -> "    let __purust_cell_" <> nm <> " = " <> effRefPrefix <> "Effect_Ref_unwrap_cell(" <> refArgFor nm <> ");\n") effHoistVars)

        genStepBody = emitTailRecStepBody
          { emitExpr
          , renames
          , valueEnums
          , currentMod
          , allZeroArity
          , aritiesMap
          , globalClassFields
          , stepPrefix
          , trParamName
          , paramTy
          , label
          , scalarPlan
          }
        monotonicRangeSpec = detectMonotonicRangeSpec currentMod trParamName paramTy (isJust scalarPlan) effectiveBody

        loopParamNames = Set.insert trParamName (case scalarPlan of
          Just sp -> Set.fromFoldable (map _.varName sp.fields)
          Nothing -> Set.empty)
        asciiHoist = hoistLoopAsciiStrs currentMod loopReuseContext loopBound loopParamNames effectiveBody
        hasClosedCell = isJust (analyzeClosedLoopCellWithSelf Nothing valueEnums currentMod asciiHoist.reuse aritiesMap globalClassFields loopBound loopParamNames effectiveBody)
        emitTailRecCore ctx =
          let fallbackLoop = label <> ": loop {\n        " <> genStepBody Nothing ctx loopBound loopAlive effectiveBody <> "\n    }"
          in case monotonicRangeSpec of
              Nothing -> fallbackLoop
              Just mr ->
                let bAlive = Set.union loopAlive (Set.union (freeVariables mr.exitArm) (freeVariables mr.contArm))
                    bRaw = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields loopBound bAlive false mr.boundExpr
                    bCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields loopBound mr.boundExpr) bRaw
                    rangeLabel = label <> "_r"
                    doneVar = "__purust_tr_done_" <> trParamName
                    upperGuard = if mr.inclusive then "__tr_bound < (i32::MAX as i64)" else "__tr_bound <= (i32::MAX as i64)"
                    endExclDecl = if mr.inclusive then "let __tr_end_excl: i32 = (__tr_bound + 1) as i32;" else "let __tr_end_excl: i32 = __tr_bound as i32;"
                    postParamExpr = "if __tr_start < __tr_end_excl { __tr_end_excl as i64 } else { " <> trParamName <> " }"
                    reserveCode =
                      let uniqArrs = Array.nub mr.uncondPushArrs
                          vecs = Array.mapMaybe (\a -> Map.lookup a ctx.intSTArrVars >>= \si -> if si.readOnly then Nothing else Just si.vecVar) uniqArrs
                      in if Array.null vecs then ""
                         else
                           "if __tr_start < __tr_end_excl { let __tr_cnt: usize = ((__tr_end_excl as i64) - (__tr_start as i64)) as usize; " <> String.joinWith " " (map (\v -> "let _ = " <> v <> ".try_reserve(__tr_cnt);") vecs) <> " }\n        "
                    onlySafePeekPoke arrVar = goPP
                      where
                      goPP e@(NeutralExpr syn) =
                        if not (Set.member arrVar (freeVariables e)) then true
                        else case syn of
                          Typed _ inner -> goPP inner
                          Syn.TypeApp inner _ -> goPP inner
                          EffectDefer inner -> goPP inner
                          App fn args -> case directCallName currentMod fn, NonEmptyArray.toArray args of
                            Just "Data_Array_ST_poke", [ idxE, valE, aE ] | localVarName aE == Just arrVar -> goPP idxE && goPP valE
                            Just "Data_Array_ST_peek", [ idxE, aE ] | localVarName aE == Just arrVar -> goPP idxE
                            _, _ -> false
                          UncurriedEffectApp fn args -> case directCallName currentMod fn, args of
                            Just "Data_Array_ST_pokeImpl", [ idxE, valE, aE ] | localVarName aE == Just arrVar -> goPP idxE && goPP valE
                            Just "Data_Array_ST_peekImpl", [ _, _, idxE, aE ] | localVarName aE == Just arrVar -> goPP idxE
                            _, _ -> false
                          Local _ _ -> false
                          Abs _ _ -> false
                          UncurriedAbs _ _ -> false
                          UncurriedEffectAbs _ _ -> false
                          LetRec _ _ _ -> false
                          _ -> Array.all goPP (exprChildren e)
                    peekSliceOpt = case stripTailRecDefer mr.contArm of
                      NeutralExpr (EffectBind mbId lvl val cont) ->
                        let bName = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
                            rv = stripTailRecBindDefer val
                        in do
                          peekCall <- extractPeekImplCall currentMod rv
                          _ <- extractFusedPeekBranch bName ("__purust_peek_" <> bName) cont
                          arrVar <- localVarName peekCall.arr
                          stInfo <- Map.lookup arrVar ctx.intSTArrVars
                          if (stInfo.elemKind == STArrInt || stInfo.elemKind == STArrByte) && localVarName peekCall.idx == Just trParamName && onlySafePeekPoke arrVar mr.contArm then
                            Just { arrVar, vecVar: stInfo.vecVar, readOnly: stInfo.readOnly, isByte: stInfo.elemKind == STArrByte }
                          else Nothing
                      _ -> Nothing
                    stepRangeCode = genStepBody (Just { rangeLabel, doneVar, inBoundsPeek: Nothing }) ctx loopBound loopAlive mr.contArm
                    normalForLoop =
                      rangeLabel <> ": for __tr_i32 in __tr_start..__tr_end_excl {\n        " <>
                      "        let mut " <> trParamName <> ": i64 = __tr_i32 as i64;\n        " <>
                      "        " <> stepRangeCode <> "\n        " <>
                      "    }"
                    rangeLoopCode = case peekSliceOpt of
                      Just { arrVar, vecVar, readOnly, isByte } ->
                        let fastStepCode = genStepBody (Just { rangeLabel, doneVar, inBoundsPeek: Just { arrVar, idxExpr: "__tr_u" } }) ctx loopBound loopAlive mr.contArm
                            elTy = if isByte then "u8" else "i32"
                            sliceBind = if readOnly
                              then "let " <> vecVar <> ": &[" <> elTy <> "] = &" <> vecVar <> "[..(__tr_end_excl as usize)];"
                              else "let " <> vecVar <> ": &mut [" <> elTy <> "] = &mut " <> vecVar <> "[..(__tr_end_excl as usize)];"
                        in "if __tr_start >= 0 && __tr_end_excl >= 0 && (__tr_end_excl as usize) <= " <> vecVar <> ".len() {\n        " <>
                           "        " <> sliceBind <> "\n        " <>
                           "        " <> rangeLabel <> ": for __tr_u in (__tr_start as usize)..(__tr_end_excl as usize) {\n        " <>
                           "            let mut " <> trParamName <> ": i64 = __tr_u as i64;\n        " <>
                           "            " <> fastStepCode <> "\n        " <>
                           "        }\n        " <>
                           "    } else {\n        " <>
                           "        " <> normalForLoop <> "\n        " <>
                           "    }"
                      Nothing -> normalForLoop
                    exitCode = case stripTailRecDefer mr.exitArm of
                      NeutralExpr (EffectPure sv) -> case stripCodegenWrappers sv of
                        NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
                          let doneRaw = emitExpr renames valueEnums currentMod allZeroArity ctx Nothing aritiesMap globalClassFields loopBound loopAlive false doneExpr
                              doneTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound doneExpr
                          in boxUnbox renames valueEnums globalClassFields currentMod Any doneTy doneRaw
                        _ -> label <> ": loop { " <> genStepBody Nothing ctx loopBound loopAlive mr.exitArm <> " }"
                      _ -> label <> ": loop { " <> genStepBody Nothing ctx loopBound loopAlive mr.exitArm <> " }"
                in "{\n        let __tr_bound: i64 = " <> bCode <> ";\n        " <>
                   "if " <> trParamName <> " >= (i32::MIN as i64) && " <> trParamName <> " <= (i32::MAX as i64) && __tr_bound >= (i32::MIN as i64) && " <> upperGuard <> " {\n        " <>
                   "    let __tr_start: i32 = " <> trParamName <> " as i32;\n        " <>
                   "    " <> endExclDecl <> "\n        " <>
                   "    " <> reserveCode <>
                   "    let mut " <> doneVar <> ": std::option::Option<crate::UnknownType> = std::option::Option::None;\n        " <>
                   "    " <> rangeLoopCode <> "\n        " <>
                   "    if let std::option::Option::Some(__tr_d) = " <> doneVar <> " { __tr_d } else { " <> trParamName <> " = " <> postParamExpr <> "; " <> exitCode <> " }\n        " <>
                   "} else {\n        " <>
                   "    " <> fallbackLoop <> "\n        " <>
                   "}\n    }"
        wrappedLoopCode = asciiHoist.decls <> wrapClosedLoopCell valueEnums currentMod asciiHoist.reuse aritiesMap globalClassFields loopBound loopParamNames effectiveBody
          (\ctx isFast ->
            if isFast || not hasClosedCell then
              wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields ctx loopBound loopParamNames effectiveBody emitTailRecCore
            else emitTailRecCore ctx)
        inBlockSeedDecls = case scalarPlan of
          Just sp ->
            String.joinWith "" (Array.mapWithIndex (\i f ->
              let subFree = Array.foldl (\acc nf -> Set.union acc (freeVariables nf.initExpr)) Set.empty (Array.drop (i + 1) sp.fields)
                  fAlive = Set.union seedAlive subFree
                  fRaw = emitExpr renames valueEnums currentMod allZeroArity baseReuse Nothing aritiesMap globalClassFields innerBound fAlive false f.initExpr
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod f.ty (inferTypeExpr currentMod aritiesMap globalClassFields innerBound f.initExpr) fRaw
                  fTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
              in "    let mut " <> f.varName <> ": " <> fTyStr <> " = " <> fCode <> ";\n"
            ) sp.fields)
          Nothing ->
            let seedRaw = emitExpr renames valueEnums currentMod allZeroArity baseReuse Nothing aritiesMap globalClassFields innerBound seedAlive false seed
                seedTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound seed
                seedCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy seedTy seedRaw
            in "    let mut " <> trParamName <> ": " <> paramTyStr <> " = " <> seedCode <> ";\n"
        deferredSeedDecls = case scalarPlan of
          Just sp ->
            let outside = String.joinWith "" (Array.mapWithIndex (\i f ->
                  let subFree = Array.foldl (\acc nf -> Set.union acc (freeVariables nf.initExpr)) Set.empty (Array.drop (i + 1) sp.fields)
                      fAlive = Set.union seedAlive subFree
                      fRaw = emitExpr renames valueEnums currentMod allZeroArity baseReuse Nothing aritiesMap globalClassFields innerBound fAlive false f.initExpr
                      fCode = boxUnbox renames valueEnums globalClassFields currentMod f.ty (inferTypeExpr currentMod aritiesMap globalClassFields innerBound f.initExpr) fRaw
                      fTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                  in "    let __purust_tr_seed_" <> show i <> ": " <> fTyStr <> " = " <> fCode <> ";\n"
                ) sp.fields)
                inside = String.joinWith "" (Array.mapWithIndex (\i f ->
                  let fTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
                  in "        let mut " <> f.varName <> ": " <> fTyStr <> " = __purust_tr_seed_" <> show i <> ".clone();\n"
                ) sp.fields)
            in { outside, inside }
          Nothing ->
            let seedRaw = emitExpr renames valueEnums currentMod allZeroArity baseReuse Nothing aritiesMap globalClassFields innerBound seedAlive false seed
                seedTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound seed
                seedCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy seedTy seedRaw
            in { outside: "    let __purust_tr_seed: " <> paramTyStr <> " = " <> seedCode <> ";\n"
               , inside: "        let mut " <> trParamName <> ": " <> paramTyStr <> " = __purust_tr_seed.clone();\n" }
      in
        if inEffectBlock then
          "{\n" <> preludeCode <> inBlockSeedDecls <> hoistDecls <> "    " <> wrappedLoopCode <> "\n}"
        else
          let
            expandedOuter = expandLocalFnCaptures baseReuse.localDirectFns outerFree
            captureVars = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable expandedOuter)
            mustOwnOutside v =
              Set.member v alive
                || Set.member v baseReuse.borrowedRefValVars
                || Set.member v baseReuse.borrowedRcAdtVars
                || Set.member v baseReuse.borrowedFuncVars
                || Set.member v baseReuse.borrowedPursStrVars
                || Set.member v baseReuse.borrowedStrVars
            toCloneOutside = Array.filter mustOwnOutside captureVars
            ownOutsideExpr v =
              let sv = sanitizeIdent v
              in if Set.member v baseReuse.borrowedRefValVars || Set.member v baseReuse.borrowedFuncVars || Set.member v baseReuse.borrowedPursStrVars then "(*" <> sv <> ").clone()"
                 else if Set.member v baseReuse.borrowedRcAdtVars then "std::rc::Rc::clone(" <> sv <> ")"
                 else if Set.member v baseReuse.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> sv <> ")"
                 else sv <> ".clone()"
            outsideClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> ownOutsideExpr v <> ";\n") toCloneOutside)
            insideClones = String.joinWith "" (map (\v -> "        let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") captureVars)
          in
            "{\n" <> preludeCode <> deferredSeedDecls.outside <>
            outsideClones <>
            "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
            "        _u.drop_fast();\n" <>
            insideClones <>
            hoistDecls <>
            deferredSeedDecls.inside <>
            "        " <> wrappedLoopCode <> "\n" <>
            "    })))\n}"
    Nothing ->
      let
        directEffMatch = case stripCodegenWrappers callback of
          NeutralExpr (App fn args) -> do
            fName <- directCallName currentMod fn
            info <- Map.lookup fName reuseContext.directEffFns
            let pArgs = NonEmptyArray.toArray args
            guard (Array.length pArgs + 1 == Array.length info.argTypes)
            pure { info, pArgs }
          NeutralExpr (Var _) -> do
            fName <- directCallName currentMod callback
            info <- Map.lookup fName reuseContext.directEffFns
            guard (Array.length info.argTypes == 1)
            pure { info, pArgs: [] }
          _ -> Nothing
        cbAlive = Set.union alive (freeVariables seed)
        seedRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false seed
        seedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound seed
        seedCode = boxUnbox renames valueEnums globalClassFields currentMod Any seedTy seedRaw
      in case directEffMatch of
        Just { info, pArgs } ->
          let
            lastArgTy = fromMaybe Any (Array.last info.argTypes)
            preDecls = String.joinWith "" (Array.mapWithIndex (\i aE ->
              let expTy = fromMaybe Any (Array.index info.argTypes i)
                  subFree = Array.foldl (\acc x -> Set.union acc (freeVariables x)) (freeVariables seed) (Array.drop (i + 1) pArgs)
                  aAlive = Set.union alive subFree
                  aRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aAlive false aE
                  aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound aE
                  aCode = boxUnbox renames valueEnums globalClassFields currentMod expTy aTy aRaw
                  expTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true expTy
              in "    let __tr_pre_" <> show i <> ": " <> expTyStr <> " = " <> aCode <> ";\n"
            ) pArgs)
            callArgs = Array.snoc (Array.mapWithIndex (\i _ -> "__tr_pre_" <> show i <> ".clone()") pArgs)
              (boxUnbox renames valueEnums globalClassFields currentMod lastArgTy Any "__tr_state")
            directLoopCore seedExpr =
              "let mut __tr_state: purust_core::Value = " <> seedExpr <> ";\n" <>
              "        loop {\n" <>
              "            let __tr_val: purust_core::Value = " <> info.effName <> "(" <> String.joinWith ", " callArgs <> ");\n" <>
              "            if purust_core::fast_exn::has_pending() { break purust_core::Value::Unit; }\n" <>
              "            let __tr_step = __tr_val.unwrap_class_shared::<" <> stepPrefix <> "Step>();\n" <>
              "            match __tr_step.as_ref() {\n" <>
              "                " <> stepPrefix <> "Step::Loop(__tr_next) => { __tr_state = __tr_next.clone(); }\n" <>
              "                " <> stepPrefix <> "Step::Done(__tr_done) => break __tr_done.clone(),\n" <>
              "            }\n" <>
              "        }"
          in if inEffectBlock then
            "{\n" <> preDecls <> "        " <> directLoopCore seedCode <> "\n    }"
          else
            "{\n" <> preDecls <>
            "    let __purust_tr_seed: purust_core::Value = " <> seedCode <> ";\n" <>
            "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
            "        _u.drop_fast();\n        " <> directLoopCore "__purust_tr_seed.clone()" <> "\n" <>
            "    })))\n}"
        Nothing ->
          let
            cbRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound cbAlive false callback
            cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound callback
            cbCode = boxUnbox renames valueEnums globalClassFields currentMod Any cbTy cbRaw
            loopCore cbExpr seedExpr =
              "let __tr_cb = (" <> cbExpr <> ").unwrap_func1();\n" <>
              "        let mut __tr_state: purust_core::Value = " <> seedExpr <> ";\n" <>
              "        loop {\n" <>
              "            let __tr_eff: purust_core::Value = __tr_cb(__tr_state);\n" <>
              "            let __tr_val: purust_core::Value = " <> evalEffectCode "__tr_eff" <> ";\n" <>
              "            if purust_core::fast_exn::has_pending() { break purust_core::Value::Unit; }\n" <>
              "            let __tr_step = __tr_val.unwrap_class_shared::<" <> stepPrefix <> "Step>();\n" <>
              "            match __tr_step.as_ref() {\n" <>
              "                " <> stepPrefix <> "Step::Loop(__tr_next) => { __tr_state = __tr_next.clone(); }\n" <>
              "                " <> stepPrefix <> "Step::Done(__tr_done) => break __tr_done.clone(),\n" <>
              "            }\n" <>
              "        }"
          in
            if inEffectBlock then
              "{\n        " <> loopCore cbCode seedCode <> "\n    }"
            else
              "{\n    let __purust_tr_cb: purust_core::Value = " <> cbCode <> ";\n" <>
              "    let __purust_tr_seed: purust_core::Value = " <> seedCode <> ";\n" <>
              "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
              "        _u.drop_fast();\n        " <> loopCore "__purust_tr_cb.clone()" "__purust_tr_seed.clone()" <> "\n" <>
              "    })))\n}"
