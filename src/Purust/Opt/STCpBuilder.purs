-- | General `STArray CodePoint/Int` + `Data.String.CodePoints.fromCodePointArray`
-- | fusion into stack-backed `purust_core::PurustCpBuilder`.
module Purust.Opt.STCpBuilder
  ( analyzeLocalSTCpBuilder
  , tryEmitSTCpBuilderBind
  , tryEmitSTCpBuilderPushExpr
  , emitDiscardedSTCpBuilderEffect
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith)
import Purust.CodeGen.Ir.Analysis (continuesLoop, evalEffectCode, expandSmallDirectEffCalls, stripEffectLambda)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.ReuseContextOps (shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, exprChildren, exprMentionsVar, freeVariables, isEffectNode, localIdentOf, localVarName, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, InlineEffectLoop(..), LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.LocalSTArrayOpt (isSTArrayNewCall)

matchSTPush :: String -> NeutralExpr -> Maybe { valE :: NeutralExpr, arrE :: NeutralExpr }
matchSTPush currentMod e = case stripCodegenWrappers e of
  NeutralExpr (EffectDefer inner) -> matchSTPush currentMod inner
  NeutralExpr (UncurriedEffectAbs [] inner) -> matchSTPush currentMod inner
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_ST_push"
    , [ valE, arrE ] <- NonEmptyArray.toArray args -> Just { valE, arrE }
  NeutralExpr (UncurriedEffectApp fn [ valE, arrE ])
    | directCallName currentMod fn == Just "Data_Array_ST_pushImpl" -> Just { valE, arrE }
  _ -> Nothing

matchSTFreeze :: String -> NeutralExpr -> Maybe NeutralExpr
matchSTFreeze currentMod e = case stripCodegenWrappers e of
  NeutralExpr (EffectDefer inner) -> matchSTFreeze currentMod inner
  NeutralExpr (UncurriedEffectAbs [] inner) -> matchSTFreeze currentMod inner
  NeutralExpr (App fn args)
    | fnNm <- directCallName currentMod fn
    , fnNm == Just "Data_Array_ST_unsafeFreeze" || fnNm == Just "Data_Array_ST_freeze"
    , [ arrE ] <- NonEmptyArray.toArray args -> Just arrE
  NeutralExpr (UncurriedEffectApp fn [ arrE ])
    | fnNm <- directCallName currentMod fn
    , fnNm == Just "Data_Array_ST_unsafeFreezeImpl" || fnNm == Just "Data_Array_ST_freezeImpl" -> Just arrE
  _ -> Nothing

matchFromCodePointArray :: String -> NeutralExpr -> Maybe NeutralExpr
matchFromCodePointArray currentMod e = case stripCodegenWrappers e of
  NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
    Just "Data_String_CodePoints_fromCodePointArray", [ arrE ] -> Just arrE
    Just "Data_String_CodePoints__fromCodePointArray", [ _, arrE ] -> Just arrE
    _, _ -> Nothing
  _ -> Nothing

isCodePointCompatible :: String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> NeutralExpr -> Boolean
isCodePointCompatible currentMod aritiesMap globalClassFields curBound valE =
  case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE) of
    Int -> true
    Any -> true
    TypeVar _ -> true
    ADT "CodePoint" _ _ -> true
    _ -> false

-- | Analyze a local `buf <- STArray.new` scope to verify EVERY use of `buf`
-- | is push-only `STArray.push` (discarded return) of Int/CodePoint values,
-- | frozen at most once per path, and every use of the frozen array is solely
-- | a single `Data.String.CodePoints.fromCodePointArray` call per path.
analyzeLocalSTCpBuilder
  :: String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> NeutralExpr
  -> Boolean
analyzeLocalSTCpBuilder currentMod reuseContext aritiesMap globalClassFields bound bufName body =
  let
    failR = { ok: false, hasFreeze: false }
    okUnused = { ok: true, hasFreeze: false }
    mergeSeq a b = { ok: a.ok && b.ok, hasFreeze: a.hasFreeze || b.hasFreeze }
    mergeAlt a b = { ok: a.ok && b.ok, hasFreeze: a.hasFreeze || b.hasFreeze }

    checkFrozenOnlyFromCp fName = goF
      where
      -- Count single-path occurrences of `fromCodePointArray fName`; reject
      -- any escape, closure capture, or multi-use on the same dynamic path.
      scanUses e@(NeutralExpr syn) =
        if not (exprMentionsVar fName e) then { ok: true, uses: 0 }
        else case matchFromCodePointArray currentMod e of
          Just arrE | localVarName arrE == Just fName -> { ok: true, uses: 1 }
          _ -> case syn of
            Abs _ _ -> { ok: false, uses: 0 }
            UncurriedAbs _ _ -> { ok: false, uses: 0 }
            UncurriedEffectAbs _ _ -> { ok: false, uses: 0 }
            EffectDefer _ -> { ok: false, uses: 0 }
            LetRec _ _ _ -> { ok: false, uses: 0 }
            Local mbId lvl -> if localIdentOf mbId lvl == fName then { ok: false, uses: 0 } else { ok: true, uses: 0 }
            Branch pairs def ->
              let pArr = NonEmptyArray.toArray pairs
                  condBad = Array.any (\(Pair c _) -> exprMentionsVar fName c) pArr
              in if condBad then { ok: false, uses: 0 }
                 else
                   let rDef = scanUses def
                   in Array.foldl (\acc (Pair _ a) ->
                        let ra = scanUses a
                        in { ok: acc.ok && ra.ok, uses: max acc.uses ra.uses }
                      ) rDef pArr
            Let mbId lvl v b ->
              let nm = localIdentOf mbId lvl
                  rv = scanUses v
                  rb = if nm == fName then { ok: true, uses: 0 } else scanUses b
              in { ok: rv.ok && rb.ok && (rv.uses + rb.uses <= 1), uses: rv.uses + rb.uses }
            EffectBind mbId lvl v b ->
              let nm = localIdentOf mbId lvl
                  rv = scanUses v
                  rb = if nm == fName then { ok: true, uses: 0 } else scanUses b
              in { ok: rv.ok && rb.ok && (rv.uses + rb.uses <= 1), uses: rv.uses + rb.uses }
            _ ->
              Array.foldl (\acc ch ->
                let rc = scanUses ch
                    tot = acc.uses + rc.uses
                in { ok: acc.ok && rc.ok && tot <= 1, uses: tot }
              ) { ok: true, uses: 0 } (exprChildren e)

      goF e =
        let r = scanUses e
        in { ok: r.ok && r.uses == 1, hasFreeze: r.ok && r.uses == 1 }

    go isDisc cb expr =
      if not (exprMentionsVar bufName expr) then okUnused
      else case stripCodegenWrappers expr of
        NeutralExpr (EffectDefer inner) -> go isDisc cb inner
        NeutralExpr (UncurriedEffectAbs [] inner) -> go isDisc cb inner
        NeutralExpr (Let mbId lvl val rest) ->
          let nm = localIdentOf mbId lvl
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields cb val
          in if exprMentionsVar bufName val then
               case stripCodegenWrappers rest of
                 NeutralExpr (EffectBind ebId ebLvl ebVal ebCont)
                   | localVarName (stripEffectLambda ebVal) == Just nm
                   , not (exprMentionsVar nm ebCont) ->
                       let ebNm = localIdentOf ebId ebLvl
                           ebUsed = ebNm /= "_" && exprMentionsVar ebNm ebCont
                           rVal = go (not ebUsed) cb val
                       in if not rVal.ok then failR
                          else if ebNm == bufName then rVal
                          else mergeSeq rVal (go isDisc (Map.insert ebNm Any cb) ebCont)
                 _ | localVarName rest == Just nm -> go isDisc cb val
                 _ -> failR
             else if nm == bufName then okUnused
             else go isDisc (Map.insert nm vTy cb) rest
        NeutralExpr (EffectBind mbId lvl val rest) ->
          let nm = localIdentOf mbId lvl
          in case matchSTFreeze currentMod val of
            Just arrE | localVarName arrE == Just bufName ->
              if nm == "_" || exprMentionsVar bufName rest then failR
              else checkFrozenOnlyFromCp nm rest
            _ ->
              let used = nm /= "_" && exprMentionsVar nm rest
                  rVal = go (not used) cb val
              in if not rVal.ok || rVal.hasFreeze then failR
                 else if nm == bufName then rVal
                 else mergeSeq rVal (go isDisc (Map.insert nm Any cb) rest)
        NeutralExpr (Branch pairs def) ->
          let pArr = NonEmptyArray.toArray pairs
          in if Array.any (\(Pair c _) -> exprMentionsVar bufName c) pArr then failR
             else Array.foldl (\acc (Pair _ a) -> mergeAlt acc (go isDisc cb a)) (go isDisc cb def) pArr
        stripped -> case matchSTPush currentMod stripped of
          Just { valE, arrE } | localVarName arrE == Just bufName ->
            if isDisc && not (exprMentionsVar bufName valE) && isCodePointCompatible currentMod aritiesMap globalClassFields cb valE
            then okUnused
            else failR
          _ -> case stripped of
            NeutralExpr (App fn args) ->
              let argsArr = NonEmptyArray.toArray args
              in case inlineEffectLoopCall currentMod fn argsArr of
                Just (InlineForLoop false lo hi lpBody) ->
                  if exprMentionsVar bufName lo || exprMentionsVar bufName hi then failR
                  else case stripCodegenWrappers lpBody of
                    NeutralExpr (Abs ps inner) ->
                      if Array.any (\(Tuple m l) -> localIdentOf m l == bufName) (NonEmptyArray.toArray ps) then okUnused
                      else
                        let cb' = Array.foldl (\b (Tuple m l) -> Map.insert (localIdentOf m l) Int b) cb (NonEmptyArray.toArray ps)
                            rLp = go true cb' (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner))
                        in if rLp.ok && not rLp.hasFreeze then okUnused else failR
                    _ -> failR
                Just (InlineWhileLoop false cond lpBody) ->
                  if exprMentionsVar bufName cond then failR
                  else
                    let rLp = go true cb (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda lpBody))
                    in if rLp.ok && not rLp.hasFreeze then okUnused else failR
                Just (InlineForeachLoop false arr lpBody) ->
                  if exprMentionsVar bufName arr then failR
                  else case stripCodegenWrappers lpBody of
                    NeutralExpr (Abs ps inner) ->
                      if Array.any (\(Tuple m l) -> localIdentOf m l == bufName) (NonEmptyArray.toArray ps) then okUnused
                      else
                        let cb' = Array.foldl (\b (Tuple m l) -> Map.insert (localIdentOf m l) Any b) cb (NonEmptyArray.toArray ps)
                            rLp = go true cb' (expandSmallDirectEffCalls currentMod reuseContext.directEffFns (stripEffectLambda inner))
                        in if rLp.ok && not rLp.hasFreeze then okUnused else failR
                    _ -> failR
                _ -> failR
            _ -> failR

    res = go false bound body
  in res.ok && res.hasFreeze

tryEmitSTCpBuilderBind
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> Boolean
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitSTCpBuilderBind emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock name realVal body =
  if not inEffectBlock then Nothing
  else if isSTArrayNewCall currentMod realVal then do
    guard (analyzeLocalSTCpBuilder currentMod reuseContext aritiesMap globalClassFields bound name body)
    let cpVar = "__purust_cpb_" <> name
        newMbLoop = mbLoop >>= \l -> if l.name == name then Nothing else Just l
        baseSh = shadowReuseVars [ name ] reuseContext
        cpReuse = baseSh
          { cpBuilderVars = Map.insert name cpVar baseSh.cpBuilderVars
          , targetStrOut = Nothing
          }
        bodyContinues = continuesLoop currentMod newMbLoop body
        bodyExecutesInline = bodyContinues || executesInEffectBlockWith cpReuse currentMod body
        rawBody = emitExpr renames valueEnums currentMod allZeroArity cpReuse newMbLoop aritiesMap globalClassFields (Map.insert name Any bound) alive true body
        bodyCode = if bodyExecutesInline || isEffectNode body || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawBody else evalEffectCode rawBody
    pure ("{\n    let mut " <> cpVar <> ": purust_core::PurustCpBuilder = purust_core::PurustCpBuilder::new();\n    " <> bodyCode <> "\n}")
  else case matchSTFreeze currentMod realVal of
    Just arrE | Just bufNm <- localVarName arrE, Just cpVar <- Map.lookup bufNm reuseContext.cpBuilderVars ->
      let newMbLoop = mbLoop >>= \l -> if l.name == name then Nothing else Just l
          baseSh = shadowReuseVars [ name ] reuseContext
          fzReuse = baseSh
            { cpBuilderVars = Map.delete bufNm baseSh.cpBuilderVars
            , cpBuilderFrozenVars = Map.insert name cpVar baseSh.cpBuilderFrozenVars
            }
          bodyContinues = continuesLoop currentMod newMbLoop body
          bodyExecutesInline = bodyContinues || executesInEffectBlockWith fzReuse currentMod body
          rawBody = emitExpr renames valueEnums currentMod allZeroArity fzReuse newMbLoop aritiesMap globalClassFields (Map.insert name Any bound) alive true body
          bodyCode = if bodyExecutesInline || isEffectNode body || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawBody else evalEffectCode rawBody
      in Just bodyCode
    _ -> Nothing

tryEmitSTCpBuilderPushExpr
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> Boolean
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitSTCpBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive returnUnit valE arrE = do
  nm <- localVarName arrE
  cpVar <- Map.lookup nm reuseContext.cpBuilderVars
  let boxCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, targetStrOut = Nothing }
      valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
      valInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
      stmt = "{ " <> cpVar <> ".push(" <> valInt <> "); }"
  pure (if returnUnit then "{ " <> cpVar <> ".push(" <> valInt <> "); crate::Value::Unit }" else stmt)

emitDiscardedSTCpBuilderEffect
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> NeutralExpr
  -> Maybe String
emitDiscardedSTCpBuilderEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive =
  if Map.isEmpty reuseContext.cpBuilderVars then const Nothing else go bound
  where
  go curB expr = case stripCodegenWrappers expr of
    NeutralExpr (EffectDefer inner) -> go curB inner
    NeutralExpr (UncurriedEffectAbs [] inner) -> go curB inner
    NeutralExpr (Branch pairs def)
      | not (Array.null (NonEmptyArray.toArray pairs)) ->
          let pArr = NonEmptyArray.toArray pairs
              boxCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, targetStrOut = Nothing }
              isNoopPure e = case stripCodegenWrappers e of
                NeutralExpr (EffectPure v) -> case stripCodegenWrappers v of
                  NeutralExpr (Lit _) -> true
                  NeutralExpr (Local _ _) -> true
                  _ -> false
                NeutralExpr (Lit _) -> true
                _ -> false
              emitArmStmt arm = case go curB arm of
                Just s -> Just { stmt: s, hit: true }
                Nothing -> if isNoopPure arm then Just { stmt: "{}", hit: false } else Nothing
              armsRes = Array.mapMaybe (\(Pair c a) -> map (\r -> { c, stmt: r.stmt, hit: r.hit }) (emitArmStmt a)) pArr
          in case emitArmStmt def of
            Just defR | Array.length armsRes == Array.length pArr && (defR.hit || Array.any _.hit armsRes) ->
              let armStrs = Array.mapWithIndex (\i ar ->
                    let restFvs = Set.union (freeVariables def) (Array.foldl (\acc (Pair c2 a2) -> Set.union acc (Set.union (freeVariables c2) (freeVariables a2))) Set.empty (Array.drop (i + 1) pArr))
                        cRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields curB (Set.unions [ alive, restFvs, freeVariables ar.c ]) false ar.c
                        cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields curB ar.c) cRaw
                    in "if " <> cCode <> " { " <> ar.stmt <> " }"
                  ) armsRes
                  elsePart = if defR.stmt == "{}" then "" else " else { " <> defR.stmt <> " }"
              in Just (String.joinWith " else " armStrs <> elsePart)
            _ -> Nothing
    stripped -> case matchSTPush currentMod stripped of
      Just { valE, arrE } ->
        tryEmitSTCpBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive false valE arrE
      Nothing -> Nothing
