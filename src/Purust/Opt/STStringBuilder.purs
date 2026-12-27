-- | General `STArray String` + `Data.String.Common.joinWith` -> `&mut String`
-- | builder fusion and push-only `__sb` worker emission (with `STCpBuilder`
-- | fallback delegation for `CodePoint`/`Int` builders).
module Purust.Opt.STStringBuilder
  ( module SBReExport
  , emitSTStringBuilderWorkerCompanion
  , analyzeLocalSTStringBuilder
  , tryEmitSTStringBuilderBind
  , emitDiscardedSTStringBuilderEffect
  , tryEmitSTStringBuilderPushExpr
  , tryEmitSTStringBuilderLetPush
  , tryEmitSTStringBuilderWorkerCall
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, maySetFastExnWith)
import Purust.CodeGen.Expr.AppBorrowArgs (emitBorrowedAdtArg)
import Purust.CodeGen.Expr.LetBorrow (matchArrayIndexRead)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, continuesLoop, evalEffectCode, expandSmallDirectEffCalls, stripEffectLambda)
import Purust.CodeGen.Ir.Core (alwaysDiverges, exprSizeWithin, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.Loop.SliceBceAnalysis (emitBceUsizeIndex)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, isDirectValueLocal, shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, freeVariables, isEffectNode, localIdentOf, localVarName, sanitizeIdent, stArrParamRustType, stripCodegenWrappers)
import Purust.CodeGen.Types (EmitExprFn, InlineEffectLoop(..), LoopContext, ReuseContext, StrBuilderVar)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.LocalSTArrayOpt (analyzeLocalSTArrayGroup, extractLocalSTArrayInit, isSTArrayNewCall)
import Purust.Opt.STCpBuilder (emitDiscardedSTCpBuilderEffect, tryEmitSTCpBuilderBind, tryEmitSTCpBuilderPushExpr)
import Purust.Opt.STStringBuilderCross (checkOtherStArgs, matchJoinWithLit, matchSTFreeze, matchSTPush)
import Purust.Opt.STStringBuilderCross (computeModuleSTStringBuilderWorkers, computeModuleSTStringBuilderWorkersWithExports) as SBReExport
import Purust.Opt.StringInto (emitExprIntoStringBuilder)
import Purust.Opt.StringLiteralEmit (emitPushLitIntoOutExpr)

emitSTStringBuilderWorkerCompanion
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Array String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> String
emitSTStringBuilderWorkerCompanion emitExpr renames valueEnums modNameStr allZeroArity fnReuseContext mergedArities globalClassFields bound identName deduped paramPairs rawEffBody =
  case Map.lookup identName fnReuseContext.strBuilderWorkers of
    Nothing -> ""
    Just sbSpec ->
      let effBody = expandSmallDirectEffCalls modNameStr fnReuseContext.directEffFns rawEffBody
          sbParamName = sanitizeIdent (fromMaybe "_" (Array.index deduped sbSpec.sbParamIdx))
          sbVar = "__purust_sb_" <> sbParamName
          otherStMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) sbSpec.otherStParams)
          ltList = (if Array.null sbSpec.otherStParams then [] else [ "'__st" ]) <> (if isJust sbSpec.borrowedAdtParam then [ "'__fa" ] else [])
          ltDecl = if Array.null ltList then "" else "<" <> String.joinWith ", " ltList <> ">"
          pCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
            let p = sanitizeIdent pName
            in if i == sbSpec.sbParamIdx then sbVar <> ": &mut String"
               else case Map.lookup i otherStMap of
                 Just sp -> "mut __purust_starr_vec_" <> p <> ": " <> stArrParamRustType "'__st" sp.elemKind sp.readOnly
                 Nothing -> case sbSpec.borrowedAdtParam of
                   Just ab | ab.paramIdx == i -> (if p == "_" then "" else "mut ") <> p <> ": &'__fa " <> ab.innerAdt
                   _ ->
                     if Set.member i sbSpec.borrowedRefParams then p <> ": &crate::UnknownType"
                     else (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          ) paramPairs
          otherStEntries = Array.mapMaybe (\sp ->
            Array.index deduped sp.paramIdx <#> \pName ->
              let p = sanitizeIdent pName
              in Tuple p { vecVar: "__purust_starr_vec_" <> p, elemKind: sp.elemKind, readOnly: sp.readOnly }
          ) sbSpec.otherStParams
          borrowedAdtName = sbSpec.borrowedAdtParam >>= \ab ->
            Array.index deduped ab.paramIdx <#> sanitizeIdent
          borrowedRefNames = Set.fromFoldable $ Array.mapMaybe (\i ->
            if Set.member i sbSpec.borrowedRefParams then Array.index deduped i <#> sanitizeIdent else Nothing
          ) (Array.range 0 (Array.length deduped - 1))
          sbReuse = fnReuseContext
            { strBuilderVars = Map.insert sbParamName { sbVar, sep: "", firstFlag: Nothing, isDirectOut: false } fnReuseContext.strBuilderVars
            , intSTArrVars = Map.union (Map.fromFoldable otherStEntries) fnReuseContext.intSTArrVars
            , borrowedAdtVars = case borrowedAdtName of
                Just nm | nm /= "_" -> Set.insert nm fnReuseContext.borrowedAdtVars
                _ -> fnReuseContext.borrowedAdtVars
            , borrowedRefValVars = Set.union borrowedRefNames fnReuseContext.borrowedRefValVars
            , hasLockedOuterSTArr = fnReuseContext.hasLockedOuterSTArr || not (Array.null sbSpec.otherStParams)
            , strBuilderDiscardRet = false
            , targetStrOut = Nothing
            , targetArrayPush = Nothing
            , targetUnboxedRet = Nothing
            , targetUnboxedEffScalar = Nothing
            }
          bodyCode = emitExpr renames valueEnums modNameStr allZeroArity sbReuse Nothing mergedArities globalClassFields bound Set.empty true effBody
          retSig = if sbSpec.discardsRet then "" else " -> crate::UnknownType"
          wrappedBody = if sbSpec.discardsRet then "let _ = {\n        " <> bodyCode <> "\n    };" else bodyCode
          inlineAttr = if exprSizeWithin 120 effBody && not (String.contains (Pattern (sbSpec.workerName <> "(")) bodyCode) then "#[inline]\n" else ""
          vis = if not (Set.member identName fnReuseContext.privateWorkers) && Array.null sbSpec.otherStParams && isNothing sbSpec.borrowedAdtParam then "pub " else ""
      in inlineAttr <> vis <> "fn " <> sbSpec.workerName <> ltDecl <> "(" <> pCode <> ")" <> retSig <> " {\n    " <> wrappedBody <> "\n}\n\n"

-- | Analyze a local `buf <- STArray.new` scope to verify EVERY use of `buf`
-- | is push-only (or via verified `__sb` workers), every `push` return value is
-- | discarded, and every freeze is consumed solely by `joinWith <lit>`.
analyzeLocalSTStringBuilder
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> NeutralExpr
  -> Maybe { sep :: String, isDirectOut :: Boolean }
analyzeLocalSTStringBuilder valueEnums currentMod reuseContext aritiesMap globalClassFields bound bufName body =
  let
    failR = { ok: false, seps: Set.empty, usesWorker: false, allDirectJoin: false }
    okUnused = { ok: true, seps: Set.empty, usesWorker: false, allDirectJoin: false }
    mergeSeq a b =
      { ok: a.ok && b.ok
      , seps: Set.union a.seps b.seps
      , usesWorker: a.usesWorker || b.usesWorker
      , allDirectJoin: b.allDirectJoin
      }
    mergeAlt a b =
      { ok: a.ok && b.ok
      , seps: Set.union a.seps b.seps
      , usesWorker: a.usesWorker || b.usesWorker
      , allDirectJoin: a.allDirectJoin && b.allDirectJoin
      }

    checkFrozenOnlyJoin fName = goF
      where
      goF e = case stripCodegenWrappers e of
        NeutralExpr (EffectDefer inner) -> goF inner
        NeutralExpr (EffectPure inner) -> case matchJoinWithLit currentMod inner of
          Just jw | localVarName jw.arrE == Just fName ->
            { ok: true, seps: Set.singleton jw.sep, usesWorker: false, allDirectJoin: true }
          _ -> goPureDirect fName inner
        NeutralExpr (App fn args)
          | directCallName currentMod fn == Just "Control_Applicative_pure"
          , [ _, inner ] <- NonEmptyArray.toArray args -> goF (NeutralExpr (EffectPure inner))
        NeutralExpr (Let mbId lvl lVal lBody) ->
          let nm = localIdentOf mbId lvl
          in if exprMentionsVar fName lVal then
               case matchJoinWithLit currentMod lVal of
                 Just jw | localVarName jw.arrE == Just fName && not (exprMentionsVar fName lBody) ->
                   { ok: true, seps: Set.singleton jw.sep, usesWorker: false, allDirectJoin: false }
                 _ -> failR
             else if nm == fName then okUnused
             else goF lBody
        NeutralExpr (Branch pairs def) ->
          let pArr = NonEmptyArray.toArray pairs
          in if Array.any (\(Pair c _) -> exprMentionsVar fName c) pArr then failR
             else Array.foldl (\acc (Pair _ a) -> mergeAlt acc (goF a)) (goF def) pArr
        other -> goPureDirect fName other

    goPureDirect fName expr = case matchJoinWithLit currentMod expr of
      Just jw | localVarName jw.arrE == Just fName ->
        { ok: true, seps: Set.singleton jw.sep, usesWorker: false, allDirectJoin: true }
      _ ->
        let scanRes = goScan expr
        in if scanRes.ok && not (Set.isEmpty scanRes.seps) then scanRes { allDirectJoin = false } else failR
      where
      goScan e@(NeutralExpr syn) =
        if not (exprMentionsVar fName e) then okUnused
        else case matchJoinWithLit currentMod e of
          Just jw | localVarName jw.arrE == Just fName ->
            { ok: true, seps: Set.singleton jw.sep, usesWorker: false, allDirectJoin: false }
          _ -> case syn of
            Abs _ _ -> failR
            UncurriedAbs _ _ -> failR
            UncurriedEffectAbs _ _ -> failR
            EffectDefer _ -> failR
            LetRec _ _ _ -> failR
            Local mbId lvl -> if localIdentOf mbId lvl == fName then failR else okUnused
            Let mbId lvl v b ->
              let nm = localIdentOf mbId lvl
              in mergeSeq (goScan v) (if nm == fName then okUnused else goScan b)
            _ -> Array.foldl (\acc ch -> mergeSeq acc (goScan ch)) okUnused (exprChildren e)

    sbDummy = { sbVar: "", sep: "", firstFlag: Nothing, isDirectOut: false }
    initStEnv = map (\info -> { elemKind: info.elemKind, readOnly: info.readOnly }) reuseContext.intSTArrVars

    go isDisc cb stEnv expr =
      if not (exprMentionsVar bufName expr) then okUnused
      else case stripCodegenWrappers expr of
        NeutralExpr (EffectDefer inner) -> go isDisc cb stEnv inner
        NeutralExpr (UncurriedEffectAbs [] inner) -> go isDisc cb stEnv inner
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
                           rVal = go (not ebUsed) cb stEnv val
                       in if not rVal.ok then failR
                          else if ebNm == bufName then rVal
                          else mergeSeq rVal (go isDisc (Map.insert ebNm Any cb) (Map.delete ebNm stEnv) ebCont)
                 _ | localVarName rest == Just nm -> go isDisc cb stEnv val
                 _ -> failR
             else if nm == bufName then okUnused
             else go isDisc (Map.insert nm vTy cb) (Map.delete nm stEnv) rest
        NeutralExpr (EffectBind mbId lvl val rest) ->
          let nm = localIdentOf mbId lvl
          in case matchSTFreeze currentMod val of
            Just arrE | localVarName arrE == Just bufName ->
              if nm == "_" || exprMentionsVar bufName rest then failR
              else checkFrozenOnlyJoin nm rest
            _ ->
              let used = nm /= "_" && exprMentionsVar nm rest
                  rVal = go (not used) cb stEnv val
                  stEnv' =
                    if exprMentionsVar bufName val then Map.delete nm stEnv
                    else case extractLocalSTArrayInit currentMod (stripEffectLambda val) of
                      Just initKind ->
                        let probeCtx = reuseContext
                              { intSTArrVars = map (\s -> { vecVar: "", elemKind: s.elemKind, readOnly: s.readOnly }) stEnv
                              , strBuilderVars = Map.insert bufName sbDummy reuseContext.strBuilderVars
                              }
                            valTy = inferTypeExpr currentMod aritiesMap globalClassFields cb val
                        in case analyzeLocalSTArrayGroup valueEnums currentMod probeCtx aritiesMap globalClassFields cb nm valTy initKind rest of
                          Just ek -> Map.insert nm { elemKind: ek, readOnly: false } stEnv
                          Nothing -> Map.delete nm stEnv
                      Nothing -> Map.delete nm stEnv
              in if not rVal.ok then failR
                 else if nm == bufName then rVal
                 else mergeSeq rVal (go isDisc (Map.insert nm Any cb) stEnv' rest)
        NeutralExpr (Branch pairs def) ->
          let pArr = NonEmptyArray.toArray pairs
          in if Array.any (\(Pair c _) -> exprMentionsVar bufName c) pArr then failR
             else Array.foldl (\acc (Pair _ a) -> mergeAlt acc (go isDisc cb stEnv a)) (go isDisc cb stEnv def) pArr
        stripped -> case matchSTPush currentMod stripped of
          Just { valE, arrE } | localVarName arrE == Just bufName ->
            if isDisc && not (exprMentionsVar bufName valE) then okUnused else failR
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
                        in go true cb' stEnv (stripEffectLambda inner)
                    _ -> failR
                Just (InlineWhileLoop false cond lpBody) ->
                  if exprMentionsVar bufName cond then failR
                  else go true cb stEnv (stripEffectLambda lpBody)
                Just (InlineForeachLoop false arr lpBody) ->
                  if exprMentionsVar bufName arr then failR
                  else case stripCodegenWrappers lpBody of
                    NeutralExpr (Abs ps inner) ->
                      if Array.any (\(Tuple m l) -> localIdentOf m l == bufName) (NonEmptyArray.toArray ps) then okUnused
                      else
                        let cb' = Array.foldl (\b (Tuple m l) -> Map.insert (localIdentOf m l) Any b) cb (NonEmptyArray.toArray ps)
                        in go true cb' stEnv (stripEffectLambda inner)
                    _ -> failR
                _ -> case directCallName currentMod fn >>= flip Map.lookup reuseContext.strBuilderWorkers of
                  Just wSpec | Array.length argsArr == wSpec.arity ->
                    let okOther = Array.all identity (Array.mapWithIndex (\i a -> i == wSpec.sbParamIdx || not (exprMentionsVar bufName a)) argsArr)
                        atIdx = Array.index argsArr wSpec.sbParamIdx >>= localVarName
                        okSt = checkOtherStArgs stEnv wSpec.sbParamIdx wSpec.otherStParams argsArr
                    in if okOther && atIdx == Just bufName && okSt && (not wSpec.discardsRet || isDisc) then
                         { ok: true, seps: Set.empty, usesWorker: true, allDirectJoin: false }
                       else failR
                  _ -> failR
            _ -> failR

    res = go false bound initStEnv body
  in do
    guard res.ok
    case Array.fromFoldable res.seps of
      [ sep ] -> do
        guard (not res.usesWorker || sep == "")
        let canDirect = isJust reuseContext.targetStrOut
              && sep == ""
              && res.allDirectJoin
              && not (maySetFastExnWith reuseContext currentMod body)
        pure { sep, isDirectOut: canDirect }
      _ -> Nothing

emitPushIntoSB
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
  -> StrBuilderVar
  -> NeutralExpr
  -> String
emitPushIntoSB emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive sb valE =
  let sepPrefix = case sb.firstFlag of
        Just fl | sb.sep /= "" ->
          "if " <> fl <> " { " <> fl <> " = false; } else { " <> emitPushLitIntoOutExpr sb.sbVar sb.sep <> " }\n"
        _ -> ""
      streamCode = emitExprIntoStringBuilder emitExpr renames valueEnums currentMod allZeroArity aritiesMap globalClassFields sb.sbVar reuseContext bound alive valE
  in "{ " <> sepPrefix <> streamCode <> " }"

-- | Intercept `buf <- STArray.new` and `frozen <- STArray.unsafeFreeze/freeze buf`
-- | inside `Effects.purs` (delegating to `STCpBuilder` when not a string builder).
tryEmitSTStringBuilderBind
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
tryEmitSTStringBuilderBind emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock name realVal body =
  let
    sbRes =
      if not inEffectBlock then Nothing
      else if isSTArrayNewCall currentMod realVal then
        analyzeLocalSTStringBuilder valueEnums currentMod reuseContext aritiesMap globalClassFields bound name body <#> \plan ->
          let sbOwn = "__purust_sb_own_" <> name
              sbVar = case plan.isDirectOut, reuseContext.targetStrOut of
                true, Just outE -> outE
                _, _ -> "__purust_sb_" <> name
              firstFlag = if plan.sep == "" then Nothing else Just ("__purust_sbf_" <> name)
              newMbLoop = mbLoop >>= \l -> if l.name == name then Nothing else Just l
              baseSh = shadowReuseVars [ name ] reuseContext
              sbReuse = baseSh
                { strBuilderVars = Map.insert name { sbVar, sep: plan.sep, firstFlag, isDirectOut: plan.isDirectOut } baseSh.strBuilderVars
                , targetStrOut = if plan.isDirectOut then baseSh.targetStrOut else Nothing
                }
              bodyContinues = continuesLoop currentMod newMbLoop body
              bodyExecutesInline = bodyContinues || executesInEffectBlockWith sbReuse currentMod body
              rawBody = emitExpr renames valueEnums currentMod allZeroArity sbReuse newMbLoop aritiesMap globalClassFields (Map.insert name Any bound) alive true body
              bodyCode = if bodyExecutesInline || isEffectNode body || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawBody else evalEffectCode rawBody
              initDecl =
                if plan.isDirectOut then ""
                else
                  "    let mut " <> sbOwn <> ": String = String::with_capacity(256);\n"
                  <> "    let " <> sbVar <> ": &mut String = &mut " <> sbOwn <> ";\n"
                  <> (case firstFlag of
                        Just fl -> "    let mut " <> fl <> ": bool = true;\n"
                        Nothing -> "")
          in "{\n" <> initDecl <> "    " <> bodyCode <> "\n}"
      else case matchSTFreeze currentMod realVal of
        Just arrE | Just bufNm <- localVarName arrE, Just sb <- Map.lookup bufNm reuseContext.strBuilderVars ->
          let newMbLoop = mbLoop >>= \l -> if l.name == name then Nothing else Just l
              baseSh = shadowReuseVars [ name ] reuseContext
              fzReuse = baseSh
                { strBuilderVars = Map.delete bufNm baseSh.strBuilderVars
                , strBuilderFrozenVars = Map.insert name { sbVar: sb.sbVar, sep: sb.sep, isDirectOut: sb.isDirectOut } baseSh.strBuilderFrozenVars
                }
              bodyContinues = continuesLoop currentMod newMbLoop body
              bodyExecutesInline = bodyContinues || executesInEffectBlockWith fzReuse currentMod body
              rawBody = emitExpr renames valueEnums currentMod allZeroArity fzReuse newMbLoop aritiesMap globalClassFields (Map.insert name Any bound) alive true body
              bodyCode = if bodyExecutesInline || isEffectNode body || isJust reuseContext.targetUnboxedEffScalar || isJust reuseContext.targetUnboxedRet then rawBody else evalEffectCode rawBody
          in Just bodyCode
        _ -> Nothing
  in case sbRes of
    Just s -> Just s
    Nothing -> tryEmitSTCpBuilderBind emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock name realVal body

tryEmitSTStringBuilderPushExpr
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
tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive returnUnit valE arrE =
  case localVarName arrE >>= flip Map.lookup reuseContext.strBuilderVars of
    Just sb ->
      let stmt = emitPushIntoSB emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive sb valE
      in Just (if returnUnit then "{ " <> stmt <> "; crate::Value::Unit }" else stmt)
    Nothing ->
      tryEmitSTCpBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive returnUnit valE arrE

-- | ANF `let s = rhs in STArray.push s buf` -> stream `rhs` directly into `buf`
-- | without allocating intermediate `PursString`.
tryEmitSTStringBuilderLetPush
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
tryEmitSTStringBuilderLetPush emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock letName letVal letBody = do
  guard (inEffectBlock && not (Map.isEmpty reuseContext.strBuilderVars) && not (isEffectNode letVal))
  let stripEffWrappers e = case stripCodegenWrappers e of
        NeutralExpr (EffectDefer inner) -> stripEffWrappers inner
        NeutralExpr (UncurriedEffectAbs [] inner) -> stripEffWrappers inner
        other -> other
  case matchSTPush currentMod letBody of
    Just p | localVarName p.valE == Just letName && localVarName p.arrE /= Just letName ->
      tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive true letVal p.arrE
    _ -> case stripEffWrappers letBody of
      NeutralExpr (EffectBind ebId ebLvl ebVal ebRest) -> do
        let ebNm = localIdentOf ebId ebLvl
        p <- matchSTPush currentMod ebVal
        guard (localVarName p.valE == Just letName && localVarName p.arrE /= Just letName)
        guard (ebNm == "_" || not (exprMentionsVar ebNm ebRest))
        guard (not (exprMentionsVar letName ebRest))
        let pushAlive = Set.union alive (freeVariables ebRest)
        stmt <- tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound pushAlive false letVal p.arrE
        let tailReuse = shadowReuseVars [ letName, ebNm ] reuseContext
            tailMbLoop = mbLoop >>= \l -> if l.name == letName || l.name == ebNm then Nothing else Just l
            tailCode =
              if not (executesInEffectBlockWith tailReuse currentMod ebRest) && not (continuesLoop currentMod tailMbLoop ebRest) && not (alwaysDiverges ebRest) then
                let raw = emitExpr renames valueEnums currentMod allZeroArity tailReuse tailMbLoop aritiesMap globalClassFields bound alive false ebRest
                in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound ebRest) raw)
              else
                emitExpr renames valueEnums currentMod allZeroArity tailReuse tailMbLoop aritiesMap globalClassFields bound alive true ebRest
        pure ("{\n    " <> stmt <> "\n    " <> tailCode <> "\n}")
      _ -> Nothing

tryEmitSTStringBuilderWorkerCall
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
  -> Array ExprType
  -> Array NeutralExpr
  -> Maybe String
tryEmitSTStringBuilderWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive wrapUnit calleeName paramTypes argsArr = do
  guard (not (Map.isEmpty reuseContext.strBuilderVars))
  wSpec <- Map.lookup calleeName reuseContext.strBuilderWorkers
  guard (Array.length argsArr == wSpec.arity)
  sbArg <- Array.index argsArr wSpec.sbParamIdx
  sbNm <- localVarName sbArg
  sb <- Map.lookup sbNm reuseContext.strBuilderVars
  guard (sb.sep == "")
  let stEnv = map (\info -> { elemKind: info.elemKind, readOnly: info.readOnly }) reuseContext.intSTArrVars
  guard (checkOtherStArgs stEnv wSpec.sbParamIdx wSpec.otherStParams argsArr)
  let otherStMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) wSpec.otherStParams)
      boxCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, targetStrOut = Nothing }
      argsFree = map freeVariables argsArr
      borrowEnv =
        { emitExpr, renames, valueEnums, modNameStr: currentMod, allZeroArity
        , reuseContext, argBaseCtx: boxCtx, mbLoop, aritiesMap, globalClassFields
        , bound, alive, calleeDefArgs: paramTypes, argsArray: argsArr, argsFree, isTco: false
        }
      emitOneArg i arg =
        if i == wSpec.sbParamIdx then { bind: "", code: "&mut *" <> sb.sbVar }
        else case Map.lookup i otherStMap of
          Just sp ->
            let stInfo = fromMaybe { vecVar: "", elemKind: sp.elemKind, readOnly: sp.readOnly } (localVarName arg >>= flip Map.lookup reuseContext.intSTArrVars)
            in { bind: "", code: if sp.readOnly then "&" <> stInfo.vecVar <> "[..]" else "&mut *" <> stInfo.vecVar }
          Nothing ->
            let priorBorrowed = Array.mapWithIndex (\j a ->
                  if j < i && (Set.member j wSpec.borrowedRefParams || map _.paramIdx wSpec.borrowedAdtParam == Just j) then freeVariables a else Set.empty
                ) argsArr
                argAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree <> priorBorrowed))
            in case wSpec.borrowedAdtParam of
              Just ab | ab.paramIdx == i ->
                case matchArrayIndexRead currentMod arg of
                  Just { arrE, idxE }
                    | Just arrNm <- localVarName arrE
                    , isDirectValueLocal reuseContext arrNm
                    , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arrE) == "crate::UnknownType" ->
                        let idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.insert arrNm argAlive) false idxE
                            idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
                        in case Map.lookup arrNm reuseContext.boxedArraySliceVars of
                          Just slVar ->
                            let mbBce = reuseContext.sliceBce >>= \bce -> emitBceUsizeIndex (activeInt32Vars reuseContext mbLoop) bce arrNm idxE
                                readExpr = case mbBce of
                                  Just "__BCE_STATIC__" -> "(unsafe { " <> slVar <> ".get_unchecked((" <> idxCode <> ") as usize) }).unwrap_class_ref::<" <> ab.innerAdt <> ">()"
                                  Just uIdx -> "(unsafe { " <> slVar <> ".get_unchecked(" <> uIdx <> ") }).unwrap_class_ref::<" <> ab.innerAdt <> ">()"
                                  Nothing -> "(&" <> slVar <> "[(" <> idxCode <> ") as usize]).unwrap_class_ref::<" <> ab.innerAdt <> ">()"
                            in { bind: "", code: readExpr }
                          Nothing ->
                            let arrRef = borrowValueLocalExpr reuseContext arrNm
                                idxVar = "__sb_i_" <> show i
                                ownVar = "__sb_own_" <> show i
                                refVar = "__sb_a_" <> show i
                                bindCode =
                                  "let " <> idxVar <> ": usize = (" <> idxCode <> ") as usize; "
                                  <> "let " <> ownVar <> ": crate::UnknownType; "
                                  <> "let " <> refVar <> ": &" <> ab.innerAdt <> " = if let std::option::Option::Some(__el) = (" <> arrRef <> ").array_get_ref(" <> idxVar <> ") { __el.unwrap_class_ref::<" <> ab.innerAdt <> ">() } else { " <> ownVar <> " = purust_core::cold_call(|| (" <> arrRef <> ").array_get(" <> idxVar <> ")); " <> ownVar <> ".unwrap_class_ref::<" <> ab.innerAdt <> ">() }; "
                            in { bind: bindCode, code: refVar }
                  _ ->
                    { bind: "", code: emitBorrowedAdtArg borrowEnv { paramIdx: ab.paramIdx, adtRepr: ab.adtRepr, innerAdt: ab.innerAdt, rcBorrow: false } arg argAlive }
              _ ->
                if Set.member i wSpec.borrowedRefParams then
                  case localVarName arg of
                    Just nm | isDirectValueLocal reuseContext nm && codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) == "crate::UnknownType" ->
                      { bind: "", code: borrowValueLocalExpr reuseContext nm }
                    _ ->
                      let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                          valCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) raw
                      in { bind: "", code: "&(" <> valCode <> ")" }
                else
                  let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                      pTy = fromMaybe Any (Array.index paramTypes i)
                  in { bind: "", code: boxUnbox renames valueEnums globalClassFields currentMod pTy (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) raw }
      argParts = Array.mapWithIndex emitOneArg argsArr
      binds = String.joinWith "" (map _.bind argParts)
      callCore = wSpec.workerName <> "(" <> String.joinWith ", " (map _.code argParts) <> ")"
      call = if binds == "" then callCore else "{ " <> binds <> callCore <> " }"
  pure (if wSpec.discardsRet && wrapUnit then "{ " <> call <> "; crate::Value::Unit }" else call)

-- | Emit a `()` statement for a discarded `EffectBind` RHS targeting a fused `strBuilderVars`
-- | or `cpBuilderVars`.
emitDiscardedSTStringBuilderEffect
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
emitDiscardedSTStringBuilderEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive expr0 =
  case if Map.isEmpty reuseContext.strBuilderVars then Nothing else go bound expr0 of
    Just s -> Just s
    Nothing -> emitDiscardedSTCpBuilderEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive expr0
  where
  go curB expr = case stripCodegenWrappers expr of
    NeutralExpr (EffectDefer inner) -> go curB inner
    NeutralExpr (UncurriedEffectAbs [] inner) -> go curB inner
    NeutralExpr (Let mbId lvl lVal lBody) ->
      let lNm = localIdentOf mbId lvl
      in case matchSTPush currentMod lBody of
        Just p | localVarName p.valE == Just lNm && localVarName p.arrE /= Just lNm && not (isEffectNode lVal) ->
          tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive false lVal p.arrE
        _ -> Nothing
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
        tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curB alive false valE arrE
      Nothing -> case stripped of
        NeutralExpr (App fn args)
          | Just calleeNm <- directCallName currentMod fn
          , Just effInfo <- Map.lookup calleeNm reuseContext.directEffFns
          , Just wSpec <- Map.lookup calleeNm reuseContext.strBuilderWorkers ->
              tryEmitSTStringBuilderWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB alive false calleeNm effInfo.argTypes (NonEmptyArray.toArray args) <#> \call ->
                if wSpec.discardsRet then call else "(" <> call <> ").drop_fast()"
        _ -> Nothing
