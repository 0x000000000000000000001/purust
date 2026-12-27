-- | General `STArray String` + `Data.String.Common.joinWith` -> `&mut String`
-- | builder fusion and push-only `__sb` worker specialization.
module Purust.Opt.STStringBuilder
  ( computeModuleSTStringBuilderWorkers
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
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, maySetFastExnWith)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, evalEffectCode, expandSmallDirectEffCalls, stripEffectLambda)
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.ReuseContextOps (shadowReuseVars)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, freeVariables, isEffectNode, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (DirectEffFnInfo, EmitExprFn, InlineEffectLoop(..), LoopContext, ReuseContext, StrBuilderVar, StrBuilderWorkerSpec)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.LocalSTArrayOpt (isSTArrayNewCall)
import Purust.Opt.StringInto (emitExprIntoStringBuilder)
import Purust.Utf16 (rustStrLiteral)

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

matchJoinWithLit :: String -> NeutralExpr -> Maybe { sep :: String, arrE :: NeutralExpr }
matchJoinWithLit currentMod e = case stripCodegenWrappers e of
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_String_Common_joinWith"
    , [ sepE, arrE ] <- NonEmptyArray.toArray args
    , NeutralExpr (Lit (LitString sep)) <- stripCodegenWrappers sepE -> Just { sep, arrE }
  _ -> Nothing

classifyStringPushVal :: String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> NeutralExpr -> { compat :: Boolean, known :: Boolean }
classifyStringPushVal currentMod aritiesMap globalClassFields curBound valE =
  case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound valE) of
    String -> { compat: true, known: true }
    Any -> { compat: true, known: false }
    TypeVar _ -> { compat: true, known: false }
    _ -> { compat: false, known: false }

-- | Analyze a top-level `directEffFns` binding to determine if any parameter
-- | is a push-only `STArray String` builder parameter.
analyzeSTBuilderWorker
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String DirectEffFnInfo
  -> Map String StrBuilderWorkerSpec
  -> String
  -> Array String
  -> Array ExprType
  -> NeutralExpr
  -> Maybe StrBuilderWorkerSpec
analyzeSTBuilderWorker valueEnums currentMod aritiesMap globalClassFields directEffFns knownWorkers fnName params argTypes body =
  let
    arity = Array.length params
    paramBound0 = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip params argTypes))
    checkParam idx = do
      pNm <- Array.index params idx
      pTy <- Array.index argTypes idx
      guard (pNm /= "_" && codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType")
      guard (exprMentionsVar pNm body)
      let res = checkBody true paramBound0 pNm idx body
      guard (res.ok && res.hasPush && res.allString && res.hasKnownString)
      pure
        { workerName: fnName <> "__sb"
        , arity
        , sbParamIdx: idx
        , captures: []
        , discardsRet: res.needsDiscard
        }
  in Array.findMap checkParam (Array.range 0 (arity - 1))
  where
  bad = { ok: false, hasPush: false, allString: false, hasKnownString: false, needsDiscard: false }
  okEmpty = { ok: true, hasPush: false, allString: true, hasKnownString: false, needsDiscard: false }
  merge a b =
    { ok: a.ok && b.ok
    , hasPush: a.hasPush || b.hasPush
    , allString: a.allString && b.allString
    , hasKnownString: a.hasKnownString || b.hasKnownString
    , needsDiscard: a.needsDiscard || b.needsDiscard
    }

  checkBody isTailOrDisc curBound pNm pIdx = go isTailOrDisc curBound
    where
    go allowPushRet cb expr =
      if not (exprMentionsVar pNm expr) then okEmpty
      else case stripCodegenWrappers expr of
        NeutralExpr (EffectDefer inner) -> go allowPushRet cb inner
        NeutralExpr (UncurriedEffectAbs [] inner) -> go allowPushRet cb inner
        NeutralExpr (Let mbId lvl val rest) ->
          let nm = localIdentOf mbId lvl
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields cb val
          in if exprMentionsVar pNm val then
               case stripCodegenWrappers rest of
                 NeutralExpr (EffectBind ebId ebLvl ebVal ebCont)
                   | localVarName (stripEffectLambda ebVal) == Just nm
                   , not (exprMentionsVar nm ebCont) ->
                       let ebNm = localIdentOf ebId ebLvl
                           ebUsed = ebNm /= "_" && exprMentionsVar ebNm ebCont
                           rVal = go (not ebUsed) cb val
                       in if not rVal.ok then bad
                          else if ebNm == pNm then rVal
                          else merge rVal (go allowPushRet (Map.insert ebNm Any cb) ebCont)
                 _ | localVarName rest == Just nm -> go allowPushRet cb val
                 _ -> bad
             else if nm == pNm then okEmpty
             else go allowPushRet (Map.insert nm vTy cb) rest
        NeutralExpr (EffectBind mbId lvl val rest) ->
          let nm = localIdentOf mbId lvl
              used = nm /= "_" && exprMentionsVar nm rest
              rVal = go (not used) cb val
          in if not rVal.ok then bad
             else if nm == pNm then rVal
             else merge rVal (go allowPushRet (Map.insert nm Any cb) rest)
        NeutralExpr (Branch pairs def) ->
          let pArr = NonEmptyArray.toArray pairs
              condBad = Array.any (\(Pair c _) -> exprMentionsVar pNm c) pArr
          in if condBad then bad
             else Array.foldl (\acc (Pair _ arm) -> merge acc (go allowPushRet cb arm)) (go allowPushRet cb def) pArr
        stripped -> case matchSTPush currentMod stripped of
          Just { valE, arrE } | localVarName arrE == Just pNm ->
            if not allowPushRet || exprMentionsVar pNm valE then bad
            else
              let cls = classifyStringPushVal currentMod aritiesMap globalClassFields cb valE
              in { ok: true, hasPush: true, allString: cls.compat, hasKnownString: cls.known, needsDiscard: true }
          _ -> case stripped of
            NeutralExpr (App fn args) ->
              let argsArr = NonEmptyArray.toArray args
              in case inlineEffectLoopCall currentMod fn argsArr of
                Just (InlineForLoop false lo hi lpBody) ->
                  if exprMentionsVar pNm lo || exprMentionsVar pNm hi then bad
                  else case stripCodegenWrappers lpBody of
                    NeutralExpr (Abs ps inner) ->
                      let cb' = Array.foldl (\b (Tuple m l) -> Map.insert (localIdentOf m l) Int b) cb (NonEmptyArray.toArray ps)
                      in if Array.any (\(Tuple m l) -> localIdentOf m l == pNm) (NonEmptyArray.toArray ps) then okEmpty
                         else go true cb' (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda inner))
                    _ -> bad
                Just (InlineWhileLoop false cond lpBody) ->
                  if exprMentionsVar pNm cond then bad
                  else go true cb (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda lpBody))
                Just (InlineForeachLoop false arr lpBody) ->
                  if exprMentionsVar pNm arr then bad
                  else case stripCodegenWrappers lpBody of
                    NeutralExpr (Abs ps inner) ->
                      let cb' = Array.foldl (\b (Tuple m l) -> Map.insert (localIdentOf m l) Any b) cb (NonEmptyArray.toArray ps)
                      in if Array.any (\(Tuple m l) -> localIdentOf m l == pNm) (NonEmptyArray.toArray ps) then okEmpty
                         else go true cb' (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda inner))
                    _ -> bad
                _ -> case directCallName currentMod fn of
                  Just cNm | cNm == fnName && Array.length argsArr == Array.length params ->
                    let okOther = Array.all identity (Array.mapWithIndex (\i a -> i == pIdx || not (exprMentionsVar pNm a)) argsArr)
                        atIdx = Array.index argsArr pIdx >>= localVarName
                    in if okOther && atIdx == Just pNm && allowPushRet then
                         { ok: true, hasPush: false, allString: true, hasKnownString: false, needsDiscard: false }
                       else bad
                  Just cNm | Just wSpec <- Map.lookup cNm knownWorkers, Array.length argsArr == wSpec.arity ->
                    let okOther = Array.all identity (Array.mapWithIndex (\i a -> i == wSpec.sbParamIdx || not (exprMentionsVar pNm a)) argsArr)
                        atIdx = Array.index argsArr wSpec.sbParamIdx >>= localVarName
                    in if okOther && atIdx == Just pNm && (not wSpec.discardsRet || allowPushRet) then
                         { ok: true, hasPush: true, allString: true, hasKnownString: true, needsDiscard: wSpec.discardsRet }
                       else bad
                  _ -> bad
            _ -> bad

computeModuleSTStringBuilderWorkers
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String DirectEffFnInfo
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String StrBuilderWorkerSpec
computeModuleSTStringBuilderWorkers valueEnums modNameStr globalArities globalClassFields directEffFns namedGroups =
  let
    decls = Array.concatMap (\g ->
      Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in case Map.lookup identName directEffFns of
          Nothing -> Nothing
          Just effInfo ->
            let arity = Array.length effInfo.argTypes
                innerExpr = case expr of
                  NeutralExpr (Typed _ inner) -> inner
                  _ -> expr
            in case extractAbsParams arity innerExpr of
              Just (Tuple rawParams body) ->
                Just
                  { name: identName
                  , params: map sanitizeIdent (dedupArgs rawParams)
                  , argTypes: effInfo.argTypes
                  , body: expandSmallDirectEffCalls modNameStr directEffFns body
                  }
              Nothing -> Nothing
      ) g.bindings
    ) namedGroups
    goPass fuel acc =
      if fuel <= 0 || Array.null decls then acc
      else
        let next = Array.foldl (\cur d ->
              if Map.member d.name cur then cur
              else case analyzeSTBuilderWorker valueEnums modNameStr globalArities globalClassFields directEffFns cur d.name d.params d.argTypes d.body of
                Just spec -> Map.insert d.name spec cur
                Nothing -> cur
            ) acc decls
        in if Map.size next == Map.size acc then acc else goPass (fuel - 1) next
  in goPass 3 Map.empty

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
          pCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
            let p = sanitizeIdent pName
            in if i == sbSpec.sbParamIdx then sbVar <> ": &mut String"
               else (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          ) paramPairs
          sbReuse = fnReuseContext
            { strBuilderVars = Map.insert sbParamName { sbVar, sep: "", firstFlag: Nothing, isDirectOut: false } fnReuseContext.strBuilderVars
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
      in inlineAttr <> "fn " <> sbSpec.workerName <> "(" <> pCode <> ")" <> retSig <> " {\n    " <> wrappedBody <> "\n}\n\n"

-- | Analyze a local `buf <- STArray.new` scope to verify EVERY use of `buf`
-- | is push-only (or via verified `__sb` workers), every `push` return value is
-- | discarded, and every freeze is consumed solely by `joinWith <lit>`.
analyzeLocalSTStringBuilder
  :: String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> NeutralExpr
  -> Maybe { sep :: String, isDirectOut :: Boolean }
analyzeLocalSTStringBuilder currentMod reuseContext aritiesMap globalClassFields bound bufName body =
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
        -- Allow `fName` inside `joinWith lit fName` nested in a pure expression (exact 1 use, never escaped)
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

    go isDisc cb expr =
      if not (exprMentionsVar bufName expr) then okUnused
      else case stripCodegenWrappers expr of
        NeutralExpr (EffectDefer inner) -> go isDisc cb inner
        NeutralExpr (UncurriedEffectAbs [] inner) -> go isDisc cb inner
        NeutralExpr (Let mbId lvl val rest) ->
          let nm = localIdentOf mbId lvl
              vTy = inferTypeExpr currentMod aritiesMap globalClassFields cb val
          in if exprMentionsVar bufName val then failR
             else if nm == bufName then okUnused
             else go isDisc (Map.insert nm vTy cb) rest
        NeutralExpr (EffectBind mbId lvl val rest) ->
          let nm = localIdentOf mbId lvl
          in case matchSTFreeze currentMod val of
            Just arrE | localVarName arrE == Just bufName ->
              if nm == "_" || exprMentionsVar bufName rest then failR
              else checkFrozenOnlyJoin nm rest
            _ ->
              let used = nm /= "_" && exprMentionsVar nm rest
                  rVal = go (not used) cb val
              in if not rVal.ok then failR
                 else if nm == bufName then rVal
                 else mergeSeq rVal (go isDisc (Map.insert nm Any cb) rest)
        NeutralExpr (Branch pairs def) ->
          let pArr = NonEmptyArray.toArray pairs
          in if Array.any (\(Pair c _) -> exprMentionsVar bufName c) pArr then failR
             else Array.foldl (\acc (Pair _ a) -> mergeAlt acc (go isDisc cb a)) (go isDisc cb def) pArr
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
                        in go true cb' (stripEffectLambda inner)
                    _ -> failR
                Just (InlineWhileLoop false cond lpBody) ->
                  if exprMentionsVar bufName cond then failR
                  else go true cb (stripEffectLambda lpBody)
                Just (InlineForeachLoop false arr lpBody) ->
                  if exprMentionsVar bufName arr then failR
                  else case stripCodegenWrappers lpBody of
                    NeutralExpr (Abs ps inner) ->
                      if Array.any (\(Tuple m l) -> localIdentOf m l == bufName) (NonEmptyArray.toArray ps) then okUnused
                      else
                        let cb' = Array.foldl (\b (Tuple m l) -> Map.insert (localIdentOf m l) Any b) cb (NonEmptyArray.toArray ps)
                        in go true cb' (stripEffectLambda inner)
                    _ -> failR
                _ -> case directCallName currentMod fn >>= flip Map.lookup reuseContext.strBuilderWorkers of
                  Just wSpec | Array.length argsArr == wSpec.arity ->
                    let okOther = Array.all identity (Array.mapWithIndex (\i a -> i == wSpec.sbParamIdx || not (exprMentionsVar bufName a)) argsArr)
                        atIdx = Array.index argsArr wSpec.sbParamIdx >>= localVarName
                    in if okOther && atIdx == Just bufName && (not wSpec.discardsRet || isDisc) then
                         { ok: true, seps: Set.empty, usesWorker: true, allDirectJoin: false }
                       else failR
                  _ -> failR
            _ -> failR

    res = go false bound body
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
          "if " <> fl <> " { " <> fl <> " = false; } else { " <> sb.sbVar <> ".push_str(" <> rustStrLiteral sb.sep <> "); }\n"
        _ -> ""
      streamCode = emitExprIntoStringBuilder emitExpr renames valueEnums currentMod allZeroArity aritiesMap globalClassFields sb.sbVar reuseContext bound alive valE
  in "{ " <> sepPrefix <> streamCode <> " }"

-- | Intercept `buf <- STArray.new` and `frozen <- STArray.unsafeFreeze/freeze buf`
-- | inside `Effects.purs`.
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
  if not inEffectBlock then Nothing
  else if isSTArrayNewCall currentMod realVal then
    analyzeLocalSTStringBuilder currentMod reuseContext aritiesMap globalClassFields bound name body <#> \plan ->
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
tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive returnUnit valE arrE = do
  nm <- localVarName arrE
  sb <- Map.lookup nm reuseContext.strBuilderVars
  let stmt = emitPushIntoSB emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive sb valE
  pure (if returnUnit then "{ " <> stmt <> "; crate::Value::Unit }" else stmt)

-- | ANF `let s = rhs in STArray.push s buf` -> stream `rhs` directly into `buf`
-- | without allocating intermediate `PursString`.
tryEmitSTStringBuilderLetPush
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
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitSTStringBuilderLetPush emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive inEffectBlock letName letVal letBody = do
  guard (inEffectBlock && not (Map.isEmpty reuseContext.strBuilderVars) && not (isEffectNode letVal))
  case matchSTPush currentMod letBody of
    Just p | localVarName p.valE == Just letName && localVarName p.arrE /= Just letName ->
      tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive true letVal p.arrE
    _ -> case stripCodegenWrappers letBody of
      NeutralExpr (EffectBind ebId ebLvl ebVal ebRest) -> do
        let ebNm = localIdentOf ebId ebLvl
        p <- matchSTPush currentMod ebVal
        guard (localVarName p.valE == Just letName && localVarName p.arrE /= Just letName)
        guard (ebNm == "_" || not (exprMentionsVar ebNm ebRest))
        guard (not (exprMentionsVar letName ebRest))
        let pushAlive = Set.union alive (freeVariables ebRest)
        stmt <- tryEmitSTStringBuilderPushExpr emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound pushAlive false letVal p.arrE
        let tailCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive true ebRest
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
  let boxCtx = reuseContext { targetUnboxedRet = Nothing, targetUnboxedEffScalar = Nothing, targetStrOut = Nothing }
      argsFree = map freeVariables argsArr
      argCodes = Array.mapWithIndex (\i arg ->
        if i == wSpec.sbParamIdx then "&mut *" <> sb.sbVar
        else
          let argAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
              raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
              pTy = fromMaybe Any (Array.index paramTypes i)
          in boxUnbox renames valueEnums globalClassFields currentMod pTy (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) raw
      ) argsArr
      call = wSpec.workerName <> "(" <> String.joinWith ", " argCodes <> ")"
  pure (if wSpec.discardsRet && wrapUnit then "{ " <> call <> "; crate::Value::Unit }" else call)

-- | Emit a `()` statement for a discarded `EffectBind` RHS targeting a fused `strBuilderVars`.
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
emitDiscardedSTStringBuilderEffect emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive =
  if Map.isEmpty reuseContext.strBuilderVars then const Nothing else go bound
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
          , Just effInfo <- Map.lookup calleeNm reuseContext.directEffFns ->
              tryEmitSTStringBuilderWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curB alive false calleeNm effInfo.argTypes (NonEmptyArray.toArray args)
        _ -> Nothing
