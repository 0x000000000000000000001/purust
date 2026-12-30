-- | Emits inline Ref/STRef modify operations, whileE/untilE/forE loops, scalar loop assignments, and pure TailRec loops.
module Purust.CodeGen.Effect.EmitLoops
  ( emitInlineRefModify
  , emitInlineEffectLoop
  , emitScalarLoopAssign
  , emitTailRecPure
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..), ProperName(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (CountedLoopBounds, EmitExprFn, InlineEffectLoop(..), PureTailRecKind(..), ReuseContext, STArrElemKind(..), ScalarFieldInfo)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, freeVariables, localIdentOf, localVarName, sanitizeIdent, stArrElemRustType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (extractPartialPeekCall, extractPartialPokeCall, extractPeekImplCall, extractStateValueBody, inferTypeExpr, matchScalarRefRead, shadowReuseVars)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr)
import Purust.CodeGen.Ir.Analysis (evalEffectCode, expandSmallDirectEffCalls, extractTailRecCallback, resolveCountedOffsetWith, stripEffectLambda)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, inferEffectScalarLeafTyWith, wrapHoistedLoopArraySlices, wrapHoistedLoopArraySlicesMulti)
import Purust.CodeGen.Loop.Analysis (analyzeClosedLoopCellWithSelf, analyzeClosedLoopCellWithSelfMany, analyzeScalarTailRecRecord, wrapClosedLoopCell, wrapClosedLoopCellMany)
import Purust.CodeGen.Loop.SliceBceByteCopy (tryWrapForByteCopy)
import Purust.CodeGen.Loop.SliceBceEffectEmit (tryWrapForSliceBce, tryWrapWhileSliceBce)
import Purust.CodeGen.Effect.EmitSTOps (emitDiscardedIntCellEffect)

emitInlineRefModify ::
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
  { kind :: String, fnPrefix :: String, cb :: NeutralExpr, ref :: NeutralExpr } ->
  String
emitInlineRefModify emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive spec =
  let
    isST = String.contains (Pattern "ST_Internal") spec.fnPrefix
    targetScalar = reuseContext.targetUnboxedEffScalar
    baseCtx = reuseContext { targetUnboxedEffScalar = Nothing }
    wrapScalar code = case targetScalar of
      Just sTy -> boxUnbox renames valueEnums globalClassFields currentMod sTy Any code
      Nothing -> code
    refMode = case localVarName spec.ref of
      Just nm -> case Map.lookup nm baseCtx.hoistedRefs of
        Just h | h.isST == isST -> { bind: "", arg: "&" <> h.cellVar, suffix: "cell_" }
        _ | codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) == "crate::UnknownType" ->
          { bind: "", arg: borrowValueLocalExpr baseCtx nm, suffix: "ref_" }
        _ -> { bind: "owned", arg: "__purust_ref", suffix: "" }
      Nothing -> { bind: "owned", arg: "__purust_ref", suffix: "" }
  in case stripCodegenWrappers spec.cb of
    NeutralExpr (Abs params cbBody)
      | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
          let pName = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
              cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound spec.cb
              pTy = fromMaybe Any (Array.head (extractAllArgTypes cbTy))
              intRefMatch = localVarName spec.ref >>= \nm -> case Map.lookup nm baseCtx.intRefVars of
                Just h | h.isST == isST -> Just h
                _ -> Nothing
          in case intRefMatch of
            Just h ->
              let markWr = case h.trackWritten of
                    Just wv -> wv <> " = true;\n    "
                    Nothing -> ""
                  effPTy = if unwrapType pTy == Int then Int else Any
                  cbBound = if pName == "_" then bound else Map.insert pName effPTy bound
                  paramBind =
                    if pName == "_" then ""
                    else if unwrapType pTy == Int then "let mut " <> pName <> ": i64 = " <> h.valVar <> ";\n    "
                    else "let mut " <> pName <> " = crate::mk_int(" <> h.valVar <> ");\n    "
              in case spec.kind, extractStateValueBody cbBody of
                "modifyImpl", Just sv ->
                  let
                    valTargetTy = fromMaybe Any targetScalar
                    renderLets st idx = case Array.index sv.lets idx of
                      Nothing ->
                        let stateAlive = Set.union alive (freeVariables sv.valueExpr)
                            stateRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound stateAlive false sv.stateExpr
                            stateInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.stateExpr) stateRaw
                            valRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound alive false sv.valueExpr
                            valCode = boxUnbox renames valueEnums globalClassFields currentMod valTargetTy (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.valueExpr) valRaw
                        in st.code <> "let __rm_s: i64 = " <> stateInt <> ";\n    let __rm_v = " <> valCode <> ";\n    " <> h.valVar <> " = __rm_s;\n    " <> markWr <> "__rm_v"
                      Just entry ->
                        let restVars = Array.foldl (\acc l -> Set.union acc (freeVariables l.val)) (Set.union (freeVariables sv.stateExpr) (freeVariables sv.valueExpr)) (Array.drop (idx + 1) sv.lets)
                            entryAlive = Set.union alive restVars
                            entryCode = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound entryAlive false entry.val
                            entryTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound entry.val
                            deadStmt = if Set.member entry.name restVars then "" else "    drop(" <> entry.name <> ");\n"
                        in renderLets { code: st.code <> "let mut " <> entry.name <> " = " <> entryCode <> ";\n" <> deadStmt <> "    ", bound: Map.insert entry.name entryTy st.bound } (idx + 1)
                    svBody = renderLets { code: paramBind, bound: cbBound } 0
                  in "{\n    " <> svBody <> "\n}"
                "modify_", _ ->
                  let bodyRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields cbBound alive false cbBody
                      nextInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields cbBound cbBody) bodyRaw
                  in "{\n    " <> paramBind <> h.valVar <> " = " <> nextInt <> ";\n    " <> markWr <> "purust_core::Value::Unit\n}"
                _, _ ->
                  let bodyRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields cbBound alive false cbBody
                      nextInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields cbBound cbBody) bodyRaw
                      retVal = case targetScalar of
                        Just sTy -> boxUnbox renames valueEnums globalClassFields currentMod sTy Int h.valVar
                        Nothing -> "crate::mk_int(" <> h.valVar <> ")"
                  in "{\n    " <> paramBind <> h.valVar <> " = " <> nextInt <> ";\n    " <> markWr <> retVal <> "\n}"
            Nothing ->
              let aliveForRef = Set.union alive (Set.delete pName (freeVariables cbBody))
                  refBind = if refMode.bind == "owned" then
                      let refRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields bound aliveForRef false spec.ref
                          refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) refRaw
                      in "    let __purust_ref = " <> refCode <> ";\n"
                    else ""
                  cbBound = if pName == "_" then bound else Map.insert pName pTy bound
                  paramBind = if pName == "_" then "let _ = __purust_ref_cur;\n" else "let mut " <> pName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "__purust_ref_cur" <> ";\n"
              in case spec.kind, extractStateValueBody cbBody of
                "modifyImpl", Just sv ->
                  let
                    renderLets st idx = case Array.index sv.lets idx of
                      Nothing ->
                        let stateAlive = Set.union alive (freeVariables sv.valueExpr)
                            stateRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound stateAlive false sv.stateExpr
                            stateCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.stateExpr) stateRaw
                            valRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound alive false sv.valueExpr
                            valCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.valueExpr) valRaw
                        in st.code <> "    (" <> stateCode <> ", " <> valCode <> ")"
                      Just entry ->
                        let restVars = Array.foldl (\acc l -> Set.union acc (freeVariables l.val)) (Set.union (freeVariables sv.stateExpr) (freeVariables sv.valueExpr)) (Array.drop (idx + 1) sv.lets)
                            entryAlive = Set.union alive restVars
                            entryCode = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields st.bound entryAlive false entry.val
                            entryTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound entry.val
                            deadStmt = if Set.member entry.name restVars then "" else "    drop(" <> entry.name <> ");\n"
                        in renderLets { code: st.code <> "    let mut " <> entry.name <> " = " <> entryCode <> ";\n" <> deadStmt, bound: Map.insert entry.name entryTy st.bound } (idx + 1)
                    svBody = renderLets { code: paramBind, bound: cbBound } 0
                  in wrapScalar ("{\n" <> refBind <> "    " <> spec.fnPrefix <> "modifyImpl_" <> refMode.suffix <> "sv(|mut __purust_ref_cur: crate::UnknownType| -> (crate::UnknownType, crate::UnknownType) {\n    " <> svBody <> "\n    }, " <> refMode.arg <> ")\n}")
                _, _ ->
                  let bodyRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields cbBound alive false cbBody
                      bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields cbBound cbBody) bodyRaw
                      helperName = case spec.kind of
                        "modify_" -> spec.fnPrefix <> "modify__" <> refMode.suffix <> "inline"
                        "modify" -> spec.fnPrefix <> "modify_" <> refMode.suffix <> "inline"
                        _ -> spec.fnPrefix <> "modifyImpl_" <> refMode.suffix <> "inline"
                  in wrapScalar ("{\n" <> refBind <> "    " <> helperName <> "(|mut __purust_ref_cur: crate::UnknownType| -> crate::UnknownType {\n    " <> paramBind <> "    " <> bodyCode <> "\n    }, " <> refMode.arg <> ")\n}")
    _ ->
      let aliveForCb = Set.union alive (freeVariables spec.ref)
          cbRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields bound aliveForCb false spec.cb
          cbCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.cb) cbRaw
          refBind = if refMode.bind == "owned" then
              let refRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields bound alive false spec.ref
                  refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) refRaw
              in "    let __purust_ref = " <> refCode <> ";\n"
            else ""
      in case spec.kind of
        "modify_" -> "{\n" <> refBind <> "    let __purust_ref_cb = " <> cbCode <> ";\n    " <> spec.fnPrefix <> "modify__" <> refMode.suffix <> "inline(|__purust_ref_cur| (__purust_ref_cb)(__purust_ref_cur), " <> refMode.arg <> ")\n}"
        "modify" -> wrapScalar ("{\n" <> refBind <> "    let __purust_ref_cb = " <> cbCode <> ";\n    " <> spec.fnPrefix <> "modify_" <> refMode.suffix <> "inline(|__purust_ref_cur| (__purust_ref_cb)(__purust_ref_cur), " <> refMode.arg <> ")\n}")
        _ ->
          let refRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx Nothing aritiesMap globalClassFields bound alive false spec.ref
              refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) refRaw
          in wrapScalar (spec.fnPrefix <> "modifyImpl_now(" <> cbCode <> ", " <> refCode <> ")")

emitInlineEffectLoop ::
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
  InlineEffectLoop ->
  String
emitInlineEffectLoop emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive loopSpec =
  let
    execEff effCtx effBound effAlive effExpr =
      let realEff = stripEffectLambda effExpr
      in if executesInEffectBlockWith effCtx currentMod realEff then
           emitExpr renames valueEnums currentMod allZeroArity effCtx Nothing aritiesMap globalClassFields effBound effAlive true realEff
         else
           evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any
             (inferTypeExpr currentMod aritiesMap globalClassFields effBound realEff)
             (emitExpr renames valueEnums currentMod allZeroArity effCtx Nothing aritiesMap globalClassFields effBound effAlive false realEff))
  in case loopSpec of
    InlineForLoop isEff lo hi body ->
      let aliveForLo = Set.union alive (Set.union (freeVariables hi) (freeVariables body))
          aliveForHi = Set.union alive (freeVariables body)
          loCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound lo)
            (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForLo false lo)
          hiCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound hi)
            (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForHi false hi)
          exnCheck = if isEff then "        if purust_core::fast_exn::has_pending() { break; }\n" else ""
      in case stripCodegenWrappers body of
        NeutralExpr (Abs params inner)
          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
              let idxName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  innerReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner)
                  loopAlive = Set.union alive (Set.delete idxName (freeVariables innerReal))
                  loopBound = if idxName == "_" then bound else Map.insert idxName Int bound
                  bindIdx = if idxName == "_" then "" else "        let mut " <> idxName <> ": i64 = __purust_for_i;\n"
                  loopParams = if idxName == "_" then Set.empty else Set.singleton idxName
                  hasCell = isJust (analyzeClosedLoopCellWithSelf Nothing valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams innerReal)
                  emitForLoop ctx isClosed =
                    let emitCore r =
                          let stepStmt = case if isClosed then emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity r aritiesMap globalClassFields loopBound loopAlive innerReal else Nothing of
                                Just s -> "        " <> s <> ";\n"
                                Nothing -> "        (" <> execEff r loopBound loopAlive innerReal <> ").drop_fast();\n"
                              chk = if isClosed then "" else exnCheck
                              plainLoop = "for __purust_for_i in __purust_for_lo..__purust_for_hi {\n" <> bindIdx <> stepStmt <> chk <> "    }\n    crate::Value::Unit"
                              mbProvenFor =
                                if isClosed || isEff || idxName == "_" || Map.isEmpty r.intSTArrVars || r.devMode || isJust r.countedLoopBounds then Nothing
                                else
                                  let
                                    extractPoke e' = case extractPartialPokeCall currentMod e' of
                                      Just pk -> Just pk
                                      Nothing -> case stripCodegenWrappers e' of
                                        NeutralExpr (App fn' args') -> case directCallName currentMod fn', NonEmptyArray.toArray args' of
                                          Just "Data_Array_ST_poke", [ idxE, valE, arrE ] -> Just { idx: idxE, val: valE, arr: arrE }
                                          _, _ -> Nothing
                                        NeutralExpr (UncurriedEffectApp fn' args') -> case directCallName currentMod fn', args' of
                                          Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ] -> Just { idx: idxE, val: valE, arr: arrE }
                                          _, _ -> Nothing
                                        _ -> Nothing
                                    extractAnyPeek e' = case extractPeekImplCall currentMod e' of
                                      Just pk -> Just pk
                                      Nothing -> extractPartialPeekCall currentMod e'
                                    markBad nm m = Map.insert nm { minOff: 0, maxOff: 0, written: true, ok: false } m
                                    recordAcc sh nm isWr idxE m =
                                      if Set.member idxName sh || Set.member nm (freeVariables idxE) then markBad nm m
                                      else case resolveCountedOffsetWith idxName Set.empty Map.empty idxE of
                                        Just { base: Nothing, off } | off >= -16 && off <= 16 ->
                                          case Map.lookup nm m of
                                            Nothing -> Map.insert nm { minOff: off, maxOff: off, written: isWr, ok: true } m
                                            Just prev ->
                                              if not prev.ok then m
                                              else Map.insert nm { minOff: min prev.minOff off, maxOff: max prev.maxOff off, written: prev.written || isWr, ok: true } m
                                        _ -> markBad nm m
                                    markAllFreeBad sh e' m =
                                      Array.foldl (\acc v -> if not (Set.member v sh) && Map.member v r.intSTArrVars then markBad v acc else acc) m (Array.fromFoldable (freeVariables e'))
                                    scan sh m e'@(NeutralExpr syn') = case extractAnyPeek e' of
                                      Just pk | Just arrNm <- localVarName pk.arr, not (Set.member arrNm sh), Map.member arrNm r.intSTArrVars ->
                                        recordAcc sh arrNm false pk.idx (scan sh m pk.idx)
                                      _ -> case extractPoke e' of
                                        Just pk | Just arrNm <- localVarName pk.arr, not (Set.member arrNm sh), Map.member arrNm r.intSTArrVars ->
                                          recordAcc sh arrNm true pk.idx (scan sh (scan sh m pk.idx) pk.val)
                                        _ -> case syn' of
                                          Local mId l ->
                                            let nm = localIdentOf mId l
                                            in if not (Set.member nm sh) && Map.member nm r.intSTArrVars then markBad nm m else m
                                          Let mId l v b ->
                                            let nm = localIdentOf mId l
                                                m1 = scan sh m v
                                            in scan (if nm == "_" then sh else Set.insert nm sh) m1 b
                                          EffectBind mId l v b ->
                                            let nm = localIdentOf mId l
                                                m1 = scan sh m v
                                            in scan (if nm == "_" then sh else Set.insert nm sh) m1 b
                                          Abs _ _ -> markAllFreeBad sh e' m
                                          UncurriedAbs _ _ -> markAllFreeBad sh e' m
                                          UncurriedEffectAbs ps b ->
                                            if Array.null ps then scan sh m b else markAllFreeBad sh e' m
                                          LetRec _ _ _ -> markAllFreeBad sh e' m
                                          _ -> Array.foldl (scan sh) m (exprChildren e')
                                    scanned = scan Set.empty Map.empty innerReal
                                    vecVarUseCounts = Array.foldl (\acc (Tuple arrNm info) ->
                                      case Map.lookup arrNm r.intSTArrVars of
                                        Just stI ->
                                          let prev = fromMaybe { count: 0, anyWrite: false } (Map.lookup stI.vecVar acc)
                                          in Map.insert stI.vecVar { count: prev.count + 1, anyWrite: prev.anyWrite || info.written } acc
                                        Nothing -> acc
                                    ) Map.empty (Map.toUnfoldable scanned :: Array (Tuple String { minOff :: Int, maxOff :: Int, written :: Boolean, ok :: Boolean }))
                                    provenList = Array.mapMaybe (\(Tuple arrNm info) ->
                                      if not info.ok then Nothing
                                      else case Map.lookup arrNm r.intSTArrVars of
                                        Just stI ->
                                          let conflict = case Map.lookup stI.vecVar vecVarUseCounts of
                                                Just u -> u.count > 1 && u.anyWrite
                                                Nothing -> false
                                          in if conflict || (info.written && stI.readOnly) || stI.elemKind == STArrByteGuard then Nothing
                                             else Just { arrNm, stI, minOff: info.minOff, maxOff: info.maxOff, readOnly: not info.written, sliceVar: "__cl_st_" <> arrNm }
                                        Nothing -> Nothing
                                    ) (Map.toUnfoldable scanned :: Array (Tuple String { minOff :: Int, maxOff :: Int, written :: Boolean, ok :: Boolean }))
                                  in if Array.null provenList then Nothing
                                     else
                                       let
                                         minStart = Array.foldl (\acc p -> max acc (-p.minOff)) 0 provenList
                                         usizeVar = "__rng_" <> idxName
                                         endExprFor maxOff =
                                           if maxOff == 0 then "(__purust_for_hi as usize)"
                                           else if maxOff > 0 then "((__purust_for_hi + " <> show maxOff <> "_i64) as usize)"
                                           else "((__purust_for_hi - " <> show (-maxOff) <> "_i64) as usize)"
                                         lenGuards = map (\p -> endExprFor p.maxOff <> " <= " <> p.stI.vecVar <> ".len()") provenList
                                         guardExpr = "__purust_for_lo >= " <> show minStart <> "_i64 && __purust_for_hi > __purust_for_lo && __purust_for_hi < 2147483640_i64" <> foldMap (\g -> " && " <> g) lenGuards
                                         sliceDecls = foldMap (\p ->
                                           let elemTy = stArrElemRustType p.stI.elemKind
                                               endE = endExprFor p.maxOff
                                           in if p.readOnly then
                                                "        let " <> p.sliceVar <> ": &[" <> elemTy <> "] = &" <> p.stI.vecVar <> "[.." <> endE <> "];\n"
                                              else
                                                "        let " <> p.sliceVar <> ": &mut [" <> elemTy <> "] = &mut " <> p.stI.vecVar <> "[.." <> endE <> "];\n"
                                         ) provenList
                                         clb :: CountedLoopBounds
                                         clb =
                                           { idxVar: idxName
                                           , usizeVar
                                           , invariantIntVars: Set.empty
                                           , idxAliases: Map.empty
                                           , affineAliases: Map.empty
                                           , provenIntSlices: Map.empty
                                           , provenNumSlices: Map.empty
                                           , provenSTArrs: Map.fromFoldable (map (\p -> Tuple p.arrNm { sliceVar: p.sliceVar, base: Nothing, elemKind: p.stI.elemKind, readOnly: p.readOnly, minOff: p.minOff, maxOff: p.maxOff }) provenList)
                                           , provenSTRoSlices: Map.empty
                                           , provenSTAffine: Map.empty
                                           , provenInvIntReads: Map.empty
                                           , guardedInvIntReads: Set.empty
                                           , provenInvNumReads: Map.empty
                                           , boundedRoVars: Set.empty
                                           , boundedRoIdxAliases: Map.empty
                                           }
                                         provenIntSTArrs = Array.foldl (\acc p ->
                                           Map.insert p.arrNm (p.stI { vecVar = p.sliceVar }) acc
                                         ) r.intSTArrVars provenList
                                         fastCtx = r { countedLoopBounds = Just clb, intSTArrVars = provenIntSTArrs }
                                         fastStep = "            (" <> execEff fastCtx loopBound loopAlive innerReal <> ").drop_fast();\n"
                                         fastLoop =
                                           "if " <> guardExpr <> " {\n"
                                             <> sliceDecls
                                             <> "        for " <> usizeVar <> " in (__purust_for_lo as usize)..(__purust_for_hi as usize) {\n"
                                             <> "            let mut " <> idxName <> ": i64 = " <> usizeVar <> " as i64;\n"
                                             <> fastStep
                                             <> "        }\n"
                                             <> "    } else {\n"
                                             <> "        for __purust_for_i in __purust_for_lo..__purust_for_hi {\n" <> bindIdx <> stepStmt <> chk <> "        }\n"
                                             <> "    }\n    crate::Value::Unit"
                                       in Just fastLoop
                          in let baseFor = fromMaybe plainLoop mbProvenFor
                                 emitForWithCtx fCtx =
                                   let fStep = case if isClosed then emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity fCtx aritiesMap globalClassFields loopBound loopAlive innerReal else Nothing of
                                         Just s -> "        " <> s <> ";\n"
                                         Nothing -> "        (" <> execEff fCtx loopBound loopAlive innerReal <> ").drop_fast();\n"
                                   in "for __purust_for_i in __purust_for_lo..__purust_for_hi {\n" <> bindIdx <> fStep <> chk <> "    }\n    crate::Value::Unit"
                             in if isEff || isJust mbProvenFor then baseFor
                                else case tryWrapForByteCopy currentMod r loopBound idxName innerReal baseFor of
                                  Just cpCode -> cpCode
                                  Nothing -> fromMaybe baseFor (tryWrapForSliceBce currentMod r loopBound idxName innerReal emitForWithCtx baseFor)
                    in if isClosed || not hasCell then
                         wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields ctx loopBound loopParams innerReal emitCore
                       else emitCore ctx
                  wrappedFor = wrapClosedLoopCell valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams innerReal emitForLoop
              in "{\n    let __purust_for_lo: i64 = " <> loCode <> ";\n    let __purust_for_hi: i64 = " <> hiCode <> ";\n    " <> wrappedFor <> "\n}"
        _ ->
          let fnRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false body
              fnCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Int ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound body) fnRaw
          in "{\n    let __purust_for_lo: i64 = " <> loCode <> ";\n    let __purust_for_hi: i64 = " <> hiCode <> ";\n    let __purust_for_fn = " <> fnCode <> ";\n    for __purust_for_i in __purust_for_lo..__purust_for_hi {\n        (" <> evalEffectCode "(__purust_for_fn)(__purust_for_i)" <> ").drop_fast();\n" <> exnCheck <> "    }\n    crate::Value::Unit\n}"
    InlineWhileLoop isEff cond body ->
      let condReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda cond)
          bodyReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda body)
          loopAlive = Set.union alive (Set.union (freeVariables condReal) (freeVariables bodyReal))
          emitWhileCore r =
            let mbDirectBoolCond = case matchScalarRefRead currentMod r condReal of
                  Just { valVar, scalarTy: Boolean } -> Just valVar
                  _ ->
                    if not isEff
                      && executesInEffectBlockWith r currentMod condReal
                      && inferEffectScalarLeafTyWith valueEnums currentMod r aritiesMap globalClassFields bound condReal == Just Boolean
                    then Just (emitExpr renames valueEnums currentMod allZeroArity (r { targetUnboxedEffScalar = Just Boolean, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields bound loopAlive true condReal)
                    else Nothing
                bodyStmt = case if not isEff then emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity r aritiesMap globalClassFields bound loopAlive bodyReal else Nothing of
                  Just s -> s <> ";"
                  Nothing -> "(" <> execEff r bound loopAlive bodyReal <> ").drop_fast();"
            in if isEff then
              let condCheck = case matchScalarRefRead currentMod r condReal of
                    Just { valVar, scalarTy: Boolean } ->
                      "if purust_core::fast_exn::has_pending() || !" <> valVar <> " { break; }"
                    _ ->
                      "let __purust_w_cond = " <> execEff r bound loopAlive condReal <> ";\n        if purust_core::fast_exn::has_pending() || !__purust_w_cond.unwrap_bool() { break; }"
              in "{\n    loop {\n        " <> condCheck <> "\n        " <> bodyStmt <> "\n        if purust_core::fast_exn::has_pending() { break; }\n    }\n    crate::Value::Unit\n}"
            else
              let emitCondFor cCtx = case matchScalarRefRead currentMod cCtx condReal of
                    Just { valVar, scalarTy: Boolean } -> valVar
                    _ ->
                      if executesInEffectBlockWith cCtx currentMod condReal
                        && inferEffectScalarLeafTyWith valueEnums currentMod cCtx aritiesMap globalClassFields bound condReal == Just Boolean
                      then emitExpr renames valueEnums currentMod allZeroArity (cCtx { targetUnboxedEffScalar = Just Boolean, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields bound loopAlive true condReal
                      else "(" <> execEff cCtx bound loopAlive condReal <> ").unwrap_bool()"
                  condExpr = case mbDirectBoolCond of
                    Just b -> b
                    Nothing -> "(" <> execEff r bound loopAlive condReal <> ").unwrap_bool()"
                  plainWhile = "{\n    while " <> condExpr <> " {\n        " <> bodyStmt <> "\n    }\n    crate::Value::Unit\n}"
                  emitBodyFor bCtx = case emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity bCtx aritiesMap globalClassFields bound loopAlive bodyReal of
                    Just s -> s <> ";"
                    Nothing -> "(" <> execEff bCtx bound loopAlive bodyReal <> ").drop_fast();"
              in fromMaybe plainWhile (tryWrapWhileSliceBce { emitExpr, renames, valueEnums, currentMod, allZeroArity, r, aritiesMap, globalClassFields, bound, loopAlive, condReal, bodyReal, emitCondExpr: emitCondFor, emitBodyStmt: emitBodyFor, fallbackWhile: plainWhile })
      in if isEff then
           wrapHoistedLoopArraySlicesMulti valueEnums currentMod globalClassFields reuseContext bound Set.empty [ condReal, bodyReal ] emitWhileCore
         else
           let hasCell = isJust (analyzeClosedLoopCellWithSelfMany Nothing valueEnums currentMod reuseContext aritiesMap globalClassFields bound Set.empty [ condReal, bodyReal ])
               emitWhileCtx ctx isClosed =
                 if isClosed || not hasCell then
                   wrapHoistedLoopArraySlicesMulti valueEnums currentMod globalClassFields ctx bound Set.empty [ condReal, bodyReal ] emitWhileCore
                 else emitWhileCore ctx
           in wrapClosedLoopCellMany valueEnums currentMod reuseContext aritiesMap globalClassFields bound Set.empty [ condReal, bodyReal ] emitWhileCtx
    InlineUntilLoop isEff cond ->
      let condReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda cond)
          loopAlive = Set.union alive (freeVariables condReal)
          emitUntilLoop r =
            let mbDirectBoolCond = case matchScalarRefRead currentMod r condReal of
                  Just { valVar, scalarTy: Boolean } -> Just valVar
                  _ ->
                    if not isEff
                      && executesInEffectBlockWith r currentMod condReal
                      && inferEffectScalarLeafTyWith valueEnums currentMod r aritiesMap globalClassFields bound condReal == Just Boolean
                    then Just (emitExpr renames valueEnums currentMod allZeroArity (r { targetUnboxedEffScalar = Just Boolean, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields bound loopAlive true condReal)
                    else Nothing
            in if isEff then
              let condCode = execEff r bound loopAlive condReal
              in "{\n    loop {\n        let __purust_u_cond = " <> condCode <> ";\n        if purust_core::fast_exn::has_pending() || __purust_u_cond.unwrap_bool() { break; }\n    }\n    crate::Value::Unit\n}"
            else
              let condExpr = case mbDirectBoolCond of
                    Just b -> b
                    Nothing -> "(" <> execEff r bound loopAlive condReal <> ").unwrap_bool()"
              in "{\n    while !(" <> condExpr <> ") {}\n    crate::Value::Unit\n}"
      in wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields reuseContext bound Set.empty condReal emitUntilLoop
    InlineForeachLoop isEff arr body ->
      let aliveForArr = Set.union alive (freeVariables body)
          arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForArr false arr
          arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) arrRaw
          exnCheck = if isEff then "            if purust_core::fast_exn::has_pending() { break; }\n" else ""
      in case stripCodegenWrappers body of
        NeutralExpr (Abs params inner)
          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
              let elName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound body
                  elTy = fromMaybe Any (Array.head (extractAllArgTypes cbTy))
                  innerReal = expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner)
                  loopAlive = Set.union alive (Set.delete elName (freeVariables innerReal))
                  loopBound = if elName == "_" then bound else Map.insert elName elTy bound
                  bindElBoxed = if elName == "_" then "" else "            let mut " <> elName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__purust_fe_el" <> ";\n"
                  bindElInt = if elName == "_" then "" else if unwrapType elTy == Int then "            let mut " <> elName <> ": i64 = __purust_fe_el;\n" else "            let mut " <> elName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__purust_fe_el)" <> ";\n"
                  loopParams = if elName == "_" then Set.empty else Set.singleton elName
                  hasCell = isJust (analyzeClosedLoopCellWithSelf Nothing valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams innerReal)
                  emitForeach ctx isClosed =
                    let emitCore r =
                          let stepStmt = case if isClosed then emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity r aritiesMap globalClassFields loopBound loopAlive innerReal else Nothing of
                                Just s -> "            " <> s <> ";\n"
                                Nothing -> "            (" <> execEff r loopBound loopAlive innerReal <> ").drop_fast();\n"
                              chk = if isClosed then "" else exnCheck
                          in "match purust_core::IntItemsRef::from(&__purust_fe_arr) {\n        purust_core::IntItemsRef::Bytes(__purust_fe_ints) => {\n            for &__purust_fe_el8 in __purust_fe_ints.iter() {\n                let __purust_fe_el: i64 = __purust_fe_el8 as i64;\n" <> bindElInt <> stepStmt <> chk <> "            }\n        }\n        purust_core::IntItemsRef::Ints32(__purust_fe_ints) => {\n            for &__purust_fe_el32 in __purust_fe_ints.iter() {\n                let __purust_fe_el: i64 = __purust_fe_el32 as i64;\n" <> bindElInt <> stepStmt <> chk <> "            }\n        }\n        purust_core::IntItemsRef::Ints(__purust_fe_ints) => {\n            for &__purust_fe_el in __purust_fe_ints.iter() {\n" <> bindElInt <> stepStmt <> chk <> "            }\n        }\n        _ => {\n            for __purust_fe_el in __purust_fe_arr.array_iter() {\n" <> bindElBoxed <> stepStmt <> chk <> "            }\n        }\n    }\n    crate::Value::Unit"
                    in if isClosed || not hasCell then
                         wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields ctx loopBound loopParams innerReal emitCore
                       else emitCore ctx
                  wrappedFe = wrapClosedLoopCell valueEnums currentMod reuseContext aritiesMap globalClassFields loopBound loopParams innerReal emitForeach
              in "{\n    let __purust_fe_arr = " <> arrCode <> ";\n    " <> wrappedFe <> "\n}"
        _ ->
          let fnRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false body
              fnCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound body) fnRaw
          in "{\n    let __purust_fe_arr = " <> arrCode <> ";\n    let __purust_fe_fn = " <> fnCode <> ";\n    for __purust_fe_el in __purust_fe_arr.array_iter() {\n        (" <> evalEffectCode "(__purust_fe_fn)(__purust_fe_el)" <> ").drop_fast();\n" <> exnCheck <> "    }\n    crate::Value::Unit\n}"

emitScalarLoopAssign
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Map.Map String ScalarFieldInfo
  -> String
  -> NeutralExpr
  -> String
emitScalarLoopAssign emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound curAlive fieldMap label nextExpr =
  let props = case stripCodegenWrappers nextExpr of
        NeutralExpr (Lit (LitRecord ps)) -> ps
        NeutralExpr (Update _ ps) -> ps
        _ -> []
      evalProps = Array.mapWithIndex (\i (Prop k v) ->
        let subFree = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty (Array.drop (i + 1) props)
            vAlive = Set.union curAlive subFree
            fInfo = fromMaybe { key: k, varName: "__trf_missing", ty: Any, initExpr: v } (Map.lookup k fieldMap)
            vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound vAlive false v
            vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
            vCode = boxUnbox renames valueEnums globalClassFields currentMod fInfo.ty vTy vRaw
            tyStr = codegenExprTypeWithValueEnums valueEnums currentMod true fInfo.ty
            tmpName = "__trn_" <> show i
        in { tmpDecl: "let " <> tmpName <> ": " <> tyStr <> " = " <> vCode <> "; ", assignStmt: fInfo.varName <> " = " <> tmpName <> "; " }
      ) props
  in "{ " <> foldMap _.tmpDecl evalProps <> foldMap _.assignStmt evalProps <> "continue " <> label <> "; }"

emitTailRecPure ::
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
  ExprType ->
  { kind :: PureTailRecKind, callback :: NeutralExpr, seed :: NeutralExpr } ->
  String
emitTailRecPure emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy { kind, callback, seed } =
  let
    stepPrefix = if currentMod == "Control_Monad_Rec_Class" then "crate::" else "Purs_Control_Monad_Rec_Class::"
    eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    eitherAdt = ADT "Either" [ "Data", "Either", "Either" ] []
    maybeAdt = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  in case extractTailRecCallback currentMod Map.empty aritiesMap globalClassFields bound callback of
    Nothing -> "unimplemented!()"
    Just { trParamName, paramTy, stepBody, preludeLets, innerBound } ->
      let
        label = "'__purust_trp_" <> trParamName
        paramTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true paramTy
        scalarPlan = analyzeScalarTailRecRecord currentMod aritiesMap globalClassFields innerBound trParamName seed stepBody false
        effectiveBody = case scalarPlan of
          Just sp -> sp.rewrittenBody
          Nothing -> stepBody
        outerFree = Set.delete trParamName (freeVariables stepBody)
        seedAlive = Set.union alive outerFree
        preludeNames = map _.name preludeLets
        bodyReuse = if Array.null preludeNames then reuseContext else shadowReuseVars preludeNames reuseContext
        preludeCode =
          let emitPre i accBound = case Array.index preludeLets i of
                Nothing -> ""
                Just pl ->
                  let remFree = Array.foldl (\s p -> Set.union s (freeVariables p.val)) (Set.union (freeVariables seed) outerFree) (Array.drop (i + 1) preludeLets)
                      plAlive = Set.union alive remFree
                      plRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields accBound plAlive false pl.val
                  in "    let mut " <> pl.name <> " = " <> plRaw <> ";\n" <> emitPre (i + 1) (Map.insert pl.name pl.ty accBound)
          in emitPre 0 bound
        scalarFieldVars = case scalarPlan of
          Just sp -> Set.fromFoldable (map _.varName sp.fields)
          Nothing -> Set.empty
        seedDecls = case scalarPlan of
          Just sp ->
            String.joinWith "" (Array.mapWithIndex (\i f ->
              let subFree = Array.foldl (\acc nf -> Set.union acc (freeVariables nf.initExpr)) Set.empty (Array.drop (i + 1) sp.fields)
                  fAlive = Set.union seedAlive subFree
                  fRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields innerBound fAlive false f.initExpr
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod f.ty (inferTypeExpr currentMod aritiesMap globalClassFields innerBound f.initExpr) fRaw
                  fTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true f.ty
              in "    let mut " <> f.varName <> ": " <> fTyStr <> " = " <> fCode <> ";\n"
            ) sp.fields)
          Nothing ->
            let seedRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields innerBound seedAlive false seed
                seedCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy (inferTypeExpr currentMod aritiesMap globalClassFields innerBound seed) seedRaw
            in "    let mut " <> trParamName <> ": " <> paramTyStr <> " = " <> seedCode <> ";\n"
        loopBound = case scalarPlan of
          Just sp -> Array.foldl (\b f -> Map.insert f.varName f.ty b) innerBound sp.fields
          Nothing -> Map.insert trParamName paramTy innerBound
        loopAlive = Set.union scalarFieldVars (Set.delete trParamName (Set.union alive outerFree))

        matchStepForDone stepValCode wrapDone =
          "{ let __tr_step = (" <> stepValCode <> ").unwrap_class_shared::<" <> stepPrefix <> "Step>(); match __tr_step.as_ref() { " <>
          stepPrefix <> "Step::Loop(__tr_next) => { " <> trParamName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod paramTy Any "__tr_next.clone()" <> "; continue " <> label <> "; } " <>
          stepPrefix <> "Step::Done(__tr_done) => break " <> label <> " " <> wrapDone "__tr_done.clone()" <> ", } }"

        emitLoopUpdate curBound curAlive nextExpr = case scalarPlan of
          Just sp -> emitScalarLoopAssign emitExpr renames valueEnums currentMod allZeroArity bodyReuse aritiesMap globalClassFields curBound curAlive sp.fieldMap label nextExpr
          Nothing ->
            let nextRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false nextExpr
                nextCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound nextExpr) nextRaw
            in "{ " <> trParamName <> " = " <> nextCode <> "; continue " <> label <> "; }"

        genPureStep curBound curAlive e = case stripCodegenWrappers e of
          NeutralExpr (Branch branches def) ->
            let bsArr = NonEmptyArray.toArray branches
                parts = Array.mapWithIndex (\i (Pair cond armBody) ->
                  let rest = Array.drop (i + 1) bsArr
                      varsRest = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) rest
                      condRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive (Set.union (freeVariables armBody) varsRest)) false cond
                      condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields curBound cond) condRaw
                  in "if " <> condCode <> " {\n        " <> genPureStep curBound curAlive armBody <> "\n    }"
                ) bsArr
            in String.joinWith " else " parts <> " else {\n        " <> genPureStep curBound curAlive def <> "\n    }"
          NeutralExpr (Let mbId lvl val body)
            | fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId) /= trParamName ->
                let bName = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in if localVarName body == Just bName && not (Set.member bName (freeVariables val)) then
                     genPureStep curBound curAlive val
                   else
                     let bodyVars = freeVariables body
                         valCode = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bodyVars) false val
                         valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                         deadCode = if Set.member bName bodyVars then "" else "    drop(" <> bName <> ");\n"
                     in "{\n    let mut " <> bName <> " = " <> valCode <> ";\n" <> deadCode <> "    " <> genPureStep (Map.insert bName valTy curBound) curAlive body <> "\n}"
          NeutralExpr (Fail _) -> "unimplemented!()"
          inner -> case kind, inner of
            TailRecEither, NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ errExpr ]) ->
              let errRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false errExpr
                  errCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound errExpr) errRaw
              in "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> errCode <> "));"
            TailRecEither, NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ stepVal ]) ->
              case stripCodegenWrappers stepVal of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
                  emitLoopUpdate curBound curAlive nextExpr
                NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
                  let doneRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
                      doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr) doneRaw
                  in "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> doneCode <> "));"
                _ ->
                  let svRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false stepVal
                      svCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal) svRaw
                  in matchStepForDone svCode (\d -> "std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> d <> "))")
            TailRecMaybe, NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              "break " <> label <> " " <> maybePrefix <> "Maybe::__purust_ctor_Nothing();"
            TailRecMaybe, NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ stepVal ]) ->
              case stripCodegenWrappers stepVal of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
                  emitLoopUpdate curBound curAlive nextExpr
                NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
                  let doneRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
                      doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr) doneRaw
                  in "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> doneCode <> "));"
                _ ->
                  let svRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false stepVal
                      svCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal) svRaw
                  in matchStepForDone svCode (\d -> "std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> d <> "))")
            TailRecEither, _ ->
              let eRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false inner
                  eCode = boxUnbox renames valueEnums globalClassFields currentMod eitherAdt (inferTypeExpr currentMod aritiesMap globalClassFields curBound inner) eRaw
              in "{ let __tr_e: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __tr_e.as_ref() { " <> eitherPrefix <> "Either::Left(__tr_l) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__tr_l.clone())), " <> eitherPrefix <> "Either::Right(__tr_r) => " <> matchStepForDone "__tr_r.clone()" (\d -> "std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> d <> "))") <> " } }"
            TailRecMaybe, _ ->
              let mRaw = emitExpr renames valueEnums currentMod allZeroArity bodyReuse Nothing aritiesMap globalClassFields curBound curAlive false inner
                  mCode = boxUnbox renames valueEnums globalClassFields currentMod maybeAdt (inferTypeExpr currentMod aritiesMap globalClassFields curBound inner) mRaw
              in "{ let __tr_m: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __tr_m.as_ref() { " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " " <> maybePrefix <> "Maybe::__purust_ctor_Nothing(), " <> maybePrefix <> "Maybe::Just(__tr_j) => " <> matchStepForDone "__tr_j.clone()" (\d -> "std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> d <> "))") <> " } }"

        retAdt = case kind of
          TailRecEither -> eitherAdt
          TailRecMaybe -> maybeAdt
        loopCode =
          "{\n" <> preludeCode <> seedDecls <> "    " <>
          label <> ": loop {\n        " <> genPureStep loopBound loopAlive effectiveBody <> "\n    }\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy retAdt loopCode
