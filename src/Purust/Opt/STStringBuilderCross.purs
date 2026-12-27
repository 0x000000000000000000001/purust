-- | STStringBuilder worker analysis (mutual recursion, exact discardsRet,
-- | companion otherStParams) and cross-module export filtering.
module Purust.Opt.STStringBuilderCross
  ( matchSTPush
  , matchSTFreeze
  , matchJoinWithLit
  , checkOtherStArgs
  , computeModuleSTStringBuilderWorkers
  , computeModuleExportedSTStringBuilderWorkers
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup, BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Literal(..), Module(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Array.STWorkerCross (computeModuleSTWorkersWithExternal)
import Purust.CodeGen.Ir.Analysis (expandSmallDirectEffCalls, matchFusedOptCall, stripEffectLambda)
import Purust.CodeGen.Ir.Core (dedupArgs, effectResultType, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.Loop.Ownership (computeDirectEffFns)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractFinalRetType, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (DirectEffFnInfo, FusedOptCall(..), InlineEffectLoop(..), STArrElemKind, STWorkerParam, STWorkerSpec, StrBuilderWorkerSpec, UnboxedRetKind)
import Purust.DataLayout (ValueEnums)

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

type WorkerCand =
  { arity :: Int
  , sbParamIdx :: Int
  , otherStParams :: Array STWorkerParam
  , discardsRet :: Boolean
  }

type BodyCheckRes =
  { ok :: Boolean
  , hasDirectPush :: Boolean
  , allString :: Boolean
  , hasKnownString :: Boolean
  , needsDiscard :: Boolean
  , calledWorkers :: Set String
  }

checkOtherStArgs
  :: Map String { elemKind :: STArrElemKind, readOnly :: Boolean }
  -> Int
  -> Array STWorkerParam
  -> Array NeutralExpr
  -> Boolean
checkOtherStArgs stEnv sbIdx otherStParams argsArr =
  let otherMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) otherStParams)
      checkAt i arg =
        if i == sbIdx then true
        else case Map.lookup i otherMap of
          Just sp -> case localVarName arg >>= flip Map.lookup stEnv of
            Just info -> info.elemKind == sp.elemKind && (not info.readOnly || sp.readOnly)
            Nothing -> false
          Nothing -> case localVarName arg of
            Just nm -> not (Map.member nm stEnv)
            Nothing -> true
  in Array.all identity (Array.mapWithIndex checkAt argsArr)

checkSTBuilderWorkerParam
  :: String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String DirectEffFnInfo
  -> Map String (Array WorkerCand)
  -> Array String
  -> Array ExprType
  -> Array STWorkerParam
  -> Int
  -> NeutralExpr
  -> BodyCheckRes
checkSTBuilderWorkerParam currentMod aritiesMap globalClassFields directEffFns candMap params argTypes myOtherStParams pIdx body =
  let
    pNm = fromMaybe "_" (Array.index params pIdx)
    paramBound0 = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip params argTypes))
    myStEnv = Map.fromFoldable $ Array.mapMaybe (\sp ->
      Array.index params sp.paramIdx <#> \nm -> Tuple nm { elemKind: sp.elemKind, readOnly: sp.readOnly }
    ) myOtherStParams
    bad = { ok: false, hasDirectPush: false, allString: false, hasKnownString: false, needsDiscard: false, calledWorkers: Set.empty }
    okEmpty = { ok: true, hasDirectPush: false, allString: true, hasKnownString: false, needsDiscard: false, calledWorkers: Set.empty }
    mergeSeq a b =
      { ok: a.ok && b.ok
      , hasDirectPush: a.hasDirectPush || b.hasDirectPush
      , allString: a.allString && b.allString
      , hasKnownString: a.hasKnownString || b.hasKnownString
      , needsDiscard: b.needsDiscard
      , calledWorkers: Set.union a.calledWorkers b.calledWorkers
      }
    mergeAlt a b =
      { ok: a.ok && b.ok
      , hasDirectPush: a.hasDirectPush || b.hasDirectPush
      , allString: a.allString && b.allString
      , hasKnownString: a.hasKnownString || b.hasKnownString
      , needsDiscard: a.needsDiscard || b.needsDiscard
      , calledWorkers: Set.union a.calledWorkers b.calledWorkers
      }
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
                          else if ebNm == pNm then rVal { needsDiscard = false }
                          else mergeSeq rVal (go allowPushRet (Map.insert ebNm Any cb) ebCont)
                 _ | localVarName rest == Just nm -> go allowPushRet cb val
                 _ -> bad
             else if nm == pNm then okEmpty
             else go allowPushRet (Map.insert nm vTy cb) rest
        NeutralExpr (EffectBind mbId lvl val rest) ->
          let nm = localIdentOf mbId lvl
              used = nm /= "_" && exprMentionsVar nm rest
              rVal = go (not used) cb val
          in if not rVal.ok then bad
             else if nm == pNm then rVal { needsDiscard = false }
             else mergeSeq rVal (go allowPushRet (Map.insert nm Any cb) rest)
        NeutralExpr (Branch pairs def) ->
          let pArr = NonEmptyArray.toArray pairs
              condBad = Array.any (\(Pair c _) -> exprMentionsVar pNm c) pArr
          in if condBad then bad
             else Array.foldl (\acc (Pair _ arm) -> mergeAlt acc (go allowPushRet cb arm)) (go allowPushRet cb def) pArr
        stripped -> case matchSTPush currentMod stripped of
          Just { valE, arrE } | localVarName arrE == Just pNm ->
            if not allowPushRet || exprMentionsVar pNm valE then bad
            else
              let cls = classifyStringPushVal currentMod aritiesMap globalClassFields cb valE
              in { ok: true, hasDirectPush: true, allString: cls.compat, hasKnownString: cls.known, needsDiscard: true, calledWorkers: Set.empty }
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
                         else (go true cb' (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda inner))) { needsDiscard = false }
                    _ -> bad
                Just (InlineWhileLoop false cond lpBody) ->
                  if exprMentionsVar pNm cond then bad
                  else (go true cb (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda lpBody))) { needsDiscard = false }
                Just (InlineForeachLoop false arr lpBody) ->
                  if exprMentionsVar pNm arr then bad
                  else case stripCodegenWrappers lpBody of
                    NeutralExpr (Abs ps inner) ->
                      let cb' = Array.foldl (\b (Tuple m l) -> Map.insert (localIdentOf m l) Any b) cb (NonEmptyArray.toArray ps)
                      in if Array.any (\(Tuple m l) -> localIdentOf m l == pNm) (NonEmptyArray.toArray ps) then okEmpty
                         else (go true cb' (expandSmallDirectEffCalls currentMod directEffFns (stripEffectLambda inner))) { needsDiscard = false }
                    _ -> bad
                _ -> case directCallName currentMod fn of
                  Just cNm | Just cands <- Map.lookup cNm candMap ->
                    let matchCand c =
                          Array.length argsArr == c.arity
                            && (Array.index argsArr c.sbParamIdx >>= localVarName) == Just pNm
                            && Array.all identity (Array.mapWithIndex (\i a -> i == c.sbParamIdx || not (exprMentionsVar pNm a)) argsArr)
                            && (not c.discardsRet || allowPushRet)
                            && checkOtherStArgs myStEnv c.sbParamIdx c.otherStParams argsArr
                    in case Array.find matchCand cands of
                      Just c ->
                        { ok: true, hasDirectPush: false, allString: true, hasKnownString: false, needsDiscard: c.discardsRet, calledWorkers: Set.singleton cNm }
                      Nothing -> bad
                  _ -> bad
            _ -> bad
  in go true paramBound0 body

-- | Two-phase fixpoint: greatest-fixpoint safety (supporting mutual recursion
-- | and exact `discardsRet` propagation) followed by least-fixpoint groundedness.
computeModuleSTStringBuilderWorkers
  :: ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String DirectEffFnInfo
  -> Map String STWorkerSpec
  -> Map String StrBuilderWorkerSpec
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String StrBuilderWorkerSpec
computeModuleSTStringBuilderWorkers valueEnums modNameStr globalArities globalClassFields directEffFns moduleStWorkers externalWorkers namedGroups =
  let
    decls = Array.concatMap (\g ->
      Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
        in if Map.member identName externalWorkers then Nothing
           else case Map.lookup identName directEffFns of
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
    extCandMap = map (\s -> [ { arity: s.arity, sbParamIdx: s.sbParamIdx, otherStParams: s.otherStParams, discardsRet: s.discardsRet } ]) externalWorkers
    initLocal :: Map String (Array WorkerCand)
    initLocal = Map.fromFoldable $ Array.mapMaybe (\d ->
      let arity = Array.length d.params
          stParamsOf = maybe [] _.stParams (Map.lookup d.name moduleStWorkers)
          cands = Array.mapMaybe (\idx -> do
            pNm <- Array.index d.params idx
            pTy <- Array.index d.argTypes idx
            guard (pNm /= "_" && codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == "crate::UnknownType")
            guard (exprMentionsVar pNm d.body)
            let otherSt = Array.filter (\sp -> sp.paramIdx /= idx) stParamsOf
            pure { arity, sbParamIdx: idx, otherStParams: otherSt, discardsRet: false }
          ) (Array.range 0 (arity - 1))
      in if Array.null cands then Nothing else Just (Tuple d.name cands)
    ) decls
    stepSafety localMap =
      let fullMap = Map.union localMap extCandMap
          stepDecl acc d = case Map.lookup d.name localMap of
            Nothing -> acc
            Just cands ->
              let updated = Array.mapMaybe (\c ->
                    let r = checkSTBuilderWorkerParam modNameStr globalArities globalClassFields directEffFns fullMap d.params d.argTypes c.otherStParams c.sbParamIdx d.body
                    in if r.ok && r.allString then Just (c { discardsRet = c.discardsRet || r.needsDiscard }) else Nothing
                  ) cands
              in if Array.null updated then acc else Map.insert d.name updated acc
      in Array.foldl stepDecl Map.empty decls
    sameCandList a b =
      Array.length a == Array.length b
        && Array.all (\(Tuple x y) -> x.sbParamIdx == y.sbParamIdx && x.discardsRet == y.discardsRet) (Array.zip a b)
    sameCandMap m1 m2 =
      Map.size m1 == Map.size m2
        && Array.all (\(Tuple k v1) -> maybe false (sameCandList v1) (Map.lookup k m2)) (Map.toUnfoldable m1 :: Array _)
    fixSafety fuel cur =
      if fuel <= 0 then cur
      else let next = stepSafety cur in if sameCandMap cur next then cur else fixSafety (fuel - 1) next
    safeMulti = fixSafety (Array.length decls * 2 + 4) initLocal
    safeSingle0 = Map.mapMaybe (\cs -> map (\c -> [ c ]) (Array.head cs)) safeMulti
    safeSingle = fixSafety (Array.length decls + 2) safeSingle0
    fullSafe = Map.union safeSingle extCandMap
    declInfo = Array.mapMaybe (\d -> do
      c <- Map.lookup d.name safeSingle >>= Array.head
      let r = checkSTBuilderWorkerParam modNameStr globalArities globalClassFields directEffFns fullSafe d.params d.argTypes c.otherStParams c.sbParamIdx d.body
      guard (r.ok && r.allString)
      pure { name: d.name, cand: c, res: r }
    ) decls
    fixGrounded fuel grounded =
      if fuel <= 0 then grounded
      else
        let next = Array.foldl (\g di ->
              if Set.member di.name g then g
              else if (di.res.hasDirectPush && di.res.hasKnownString)
                || Array.any (\cn -> Set.member cn g) (Array.fromFoldable di.res.calledWorkers)
              then Set.insert di.name g
              else g
            ) grounded declInfo
        in if Set.size next == Set.size grounded then grounded else fixGrounded (fuel - 1) next
    groundedNames = fixGrounded (Array.length declInfo + 2) (Map.keys externalWorkers)
    isUnitEffRet nm = case Map.lookup nm globalArities of
      Just fnTy -> case unwrapType (effectResultType (extractFinalRetType fnTy)) of
        Unit -> true
        ADT n fqn _ -> n == "Unit" || Array.last fqn == Just "Unit"
        _ -> false
      Nothing -> false
    groundedDecls = Array.mapMaybe (\di ->
      if Set.member di.name groundedNames then
        Array.find (\d -> d.name == di.name) decls <#> \d -> { d, cand: di.cand }
      else Nothing
    ) declInfo
    groundedByName = Map.fromFoldable (map (\g -> Tuple g.d.name g) groundedDecls)
    checkSbAdtCand curAdtMap g pSan targetRepr = go true (Set.singleton pSan) g.d.body
      where
      sbNm = fromMaybe "_" (Array.index g.d.params g.cand.sbParamIdx)
      myStEnv = Map.fromFoldable $ Array.mapMaybe (\sp ->
        Array.index g.d.params sp.paramIdx <#> \nm -> Tuple nm { elemKind: sp.elemKind, readOnly: sp.readOnly }
      ) g.cand.otherStParams
      checkSbCall fnE argsArr = case directCallName modNameStr fnE of
        Just cNm
          | Just cg <- Map.lookup cNm groundedByName
          , Just ab <- Map.lookup cNm curAdtMap
          , Array.length argsArr == cg.cand.arity
          , (Array.index argsArr cg.cand.sbParamIdx >>= localVarName) == Just sbNm
          , checkOtherStArgs myStEnv cg.cand.sbParamIdx cg.cand.otherStParams argsArr
          , ab.adtRepr == targetRepr -> Just ab.paramIdx
        _ -> Nothing
      go inEff bSet e@(NeutralExpr syn') =
        if Set.isEmpty (Set.intersection bSet (freeVariables e)) then true
        else case syn' of
          Typed _ inner -> go inEff bSet inner
          Syn.TypeApp inner _ -> go inEff bSet inner
          EffectDefer inner -> if inEff then go true bSet inner else false
          UncurriedEffectAbs [] inner -> if inEff then go true bSet inner else false
          EffectPure inner -> go false bSet inner
          PrimOp (Op1 (OpIsTag _) a) | maybe false (\nm -> Set.member nm bSet) (localVarName a) -> true
          Accessor base (GetCtorField _ _ _ _ _ _) | maybe false (\nm -> Set.member nm bSet) (localVarName base) -> true
          App fnE args ->
            let argsArr = NonEmptyArray.toArray args
            in case (if inEff then inlineEffectLoopCall modNameStr fnE argsArr else Nothing) of
              Just (InlineForLoop false lo hi lpBody) ->
                go false bSet lo && go false bSet hi && case stripCodegenWrappers lpBody of
                  NeutralExpr (Abs ps inner) ->
                    let bSet' = Array.foldl (\s (Tuple m l) -> Set.delete (localIdentOf m l) s) bSet (NonEmptyArray.toArray ps)
                    in go true bSet' (stripEffectLambda inner)
                  _ -> Set.isEmpty (Set.intersection bSet (freeVariables lpBody))
              Just (InlineWhileLoop false cond lpBody) ->
                go true bSet (stripEffectLambda cond) && go true bSet (stripEffectLambda lpBody)
              Just (InlineUntilLoop false cond) ->
                go true bSet (stripEffectLambda cond)
              Just (InlineForeachLoop false arr lpBody) ->
                go false bSet arr && case stripCodegenWrappers lpBody of
                  NeutralExpr (Abs ps inner) ->
                    let bSet' = Array.foldl (\s (Tuple m l) -> Set.delete (localIdentOf m l) s) bSet (NonEmptyArray.toArray ps)
                    in go true bSet' (stripEffectLambda inner)
                  _ -> Set.isEmpty (Set.intersection bSet (freeVariables lpBody))
              _ ->
                let mbIdx = checkSbCall fnE argsArr
                in Set.isEmpty (Set.intersection bSet (freeVariables fnE))
                  && Array.all (\(Tuple idx a) ->
                       (mbIdx == Just idx && maybe false (\nm -> Set.member nm bSet) (localVarName a)) || go false bSet a
                     ) (Array.mapWithIndex Tuple argsArr)
          UncurriedApp fnE argsArr ->
            let mbIdx = checkSbCall fnE argsArr
            in Set.isEmpty (Set.intersection bSet (freeVariables fnE))
              && Array.all (\(Tuple idx a) ->
                   (mbIdx == Just idx && maybe false (\nm -> Set.member nm bSet) (localVarName a)) || go false bSet a
                 ) (Array.mapWithIndex Tuple argsArr)
          Branch pairs def ->
            Array.all (\(Pair c a) -> go false bSet c && go inEff bSet a) (NonEmptyArray.toArray pairs) && go inEff bSet def
          Local _ _ -> not (maybe false (\nm -> Set.member nm bSet) (localVarName e))
          Let mbId lvl val rest ->
            let lNm = localIdentOf mbId lvl
            in case localVarName val of
              Just vNm | Set.member vNm bSet -> go inEff (Set.insert lNm bSet) rest
              _ -> go false bSet val && go inEff (Set.delete lNm bSet) rest
          EffectBind mbId lvl val rest ->
            let lNm = localIdentOf mbId lvl
            in go true bSet val && go true (Set.delete lNm bSet) rest
          Abs _ _ -> false
          UncurriedAbs _ _ -> false
          UncurriedEffectAbs _ _ -> false
          LetRec _ _ _ -> false
          _ -> Array.all (go false bSet) (exprChildren e)
    initAdtCands = Map.fromFoldable $ Array.mapMaybe (\g ->
      let stIdxs = Set.fromFoldable (map _.paramIdx g.cand.otherStParams)
          cands = Array.mapMaybe (\i -> do
            guard (i /= g.cand.sbParamIdx && not (Set.member i stIdxs))
            pSan <- Array.index g.d.params i
            pTy <- Array.index g.d.argTypes i
            let repr = codegenExprTypeWithValueEnums valueEnums modNameStr false pTy
                innerAdt = SCU.dropRight 1 (SCU.drop 12 repr)
            guard (pSan /= "_" && Set.member pSan (freeVariables g.d.body))
            guard (String.indexOf (Pattern "std::rc::Rc<") repr == Just 0 && SCU.takeRight 1 repr == ">")
            guard (not (String.contains (Pattern "Data_Map_Internal::Map") innerAdt) && not (modNameStr == "Data_Map_Internal" && innerAdt == "crate::Map"))
            pure { paramIdx: i, pSan, adtRepr: repr, innerAdt }
          ) (Array.range 0 (Array.length g.d.params - 1))
      in Array.head cands <#> \c -> Tuple g.d.name c
    ) groundedDecls
    fixAdt fuel cur =
      if fuel <= 0 then cur
      else
        let next = Map.mapMaybeWithKey (\nm c ->
              Map.lookup nm groundedByName >>= \g ->
                if checkSbAdtCand cur g c.pSan c.adtRepr then Just c else Nothing
            ) cur
        in if Map.size next == Map.size cur then cur else fixAdt (fuel - 1) next
    borrowedAdtMap = fixAdt (Array.length groundedDecls + 2) initAdtCands
    checkSbRefCand curRefMap g pSan = go true g.d.body
      where
      sbNm = fromMaybe "_" (Array.index g.d.params g.cand.sbParamIdx)
      myStEnv = Map.fromFoldable $ Array.mapMaybe (\sp ->
        Array.index g.d.params sp.paramIdx <#> \nm -> Tuple nm { elemKind: sp.elemKind, readOnly: sp.readOnly }
      ) g.cand.otherStParams
      checkSbCall fnE argsArr = case directCallName modNameStr fnE of
        Just cNm
          | Just cg <- Map.lookup cNm groundedByName
          , Just rSet <- Map.lookup cNm curRefMap
          , Array.length argsArr == cg.cand.arity
          , (Array.index argsArr cg.cand.sbParamIdx >>= localVarName) == Just sbNm
          , checkOtherStArgs myStEnv cg.cand.sbParamIdx cg.cand.otherStParams argsArr -> rSet
        _ -> Set.empty
      checkCall inEff fnE argsArr =
        case (if inEff then inlineEffectLoopCall modNameStr fnE argsArr else Nothing) of
          Just (InlineForLoop false lo hi lpBody) ->
            go false lo && go false hi && case stripCodegenWrappers lpBody of
              NeutralExpr (Abs ps inner) ->
                Array.any (\(Tuple m l) -> localIdentOf m l == pSan) (NonEmptyArray.toArray ps) || go true (stripEffectLambda inner)
              _ -> not (Set.member pSan (freeVariables lpBody))
          Just (InlineWhileLoop false cond lpBody) ->
            go true (stripEffectLambda cond) && go true (stripEffectLambda lpBody)
          Just (InlineUntilLoop false cond) ->
            go true (stripEffectLambda cond)
          Just (InlineForeachLoop false arr lpBody) ->
            go false arr && case stripCodegenWrappers lpBody of
              NeutralExpr (Abs ps inner) ->
                Array.any (\(Tuple m l) -> localIdentOf m l == pSan) (NonEmptyArray.toArray ps) || go true (stripEffectLambda inner)
              _ -> not (Set.member pSan (freeVariables lpBody))
          _ -> case directCallName modNameStr fnE, argsArr of
            Just "Data_Array_length", [ a0 ] | localVarName a0 == Just pSan -> true
            Just "Data_Array_unsafeIndexImpl", [ a0, idxE ] | localVarName a0 == Just pSan -> go false idxE
            Just "Control_Monad_ST_Internal_read", [ rE ] | localVarName rE == Just pSan -> true
            Just "Effect_Ref_read", [ rE ] | localVarName rE == Just pSan -> true
            Just "Control_Monad_ST_Internal_write", [ vE, rE ] | localVarName rE == Just pSan -> go false vE
            Just "Effect_Ref_write", [ vE, rE ] | localVarName rE == Just pSan -> go false vE
            _, _ ->
              let rSet = checkSbCall fnE argsArr
              in not (Set.member pSan (freeVariables fnE))
                && Array.all (\(Tuple idx a) ->
                     (Set.member idx rSet && localVarName a == Just pSan) || go false a
                   ) (Array.mapWithIndex Tuple argsArr)
      go inEff e@(NeutralExpr syn') =
        if not (Set.member pSan (freeVariables e)) then true
        else case matchFusedOptCall modNameStr e of
          Just (OptArrayIndex arrE idxE) | localVarName arrE == Just pSan -> go false idxE
          _ -> case syn' of
            Typed _ inner -> go inEff inner
            Syn.TypeApp inner _ -> go inEff inner
            EffectDefer inner -> if inEff then go true inner else false
            UncurriedEffectAbs [] inner -> if inEff then go true inner else false
            EffectPure inner -> go false inner
            PrimEffect (EffectRefRead rE) | localVarName rE == Just pSan -> true
            PrimEffect (EffectRefWrite rE vE) | localVarName rE == Just pSan -> go false vE
            Accessor base (GetProp _) | localVarName base == Just pSan -> true
            Accessor base (GetIndex idx) | idx >= 0 && localVarName base == Just pSan -> true
            PrimOp (Op1 OpArrayLength a) | localVarName a == Just pSan -> true
            PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pSan -> true
            PrimOp (Op2 OpArrayIndex arrE idxE) | localVarName arrE == Just pSan -> go false idxE
            App fnE args -> checkCall inEff fnE (NonEmptyArray.toArray args)
            UncurriedApp fnE args -> checkCall false fnE args
            UncurriedEffectApp fnE args -> checkCall inEff fnE args
            Branch pairs def ->
              Array.all (\(Pair c a) -> go false c && go inEff a) (NonEmptyArray.toArray pairs) && go inEff def
            Local _ _ -> localVarName e /= Just pSan
            Let mbId lvl val rest -> go false val && (localIdentOf mbId lvl == pSan || go inEff rest)
            EffectBind mbId lvl val rest -> go true val && (localIdentOf mbId lvl == pSan || go true rest)
            Abs _ _ -> false
            UncurriedAbs _ _ -> false
            UncurriedEffectAbs _ _ -> false
            LetRec _ _ _ -> false
            _ -> Array.all (go false) (exprChildren e)
    initRefCands = Map.fromFoldable $ Array.mapMaybe (\g ->
      let stIdxs = Set.fromFoldable (map _.paramIdx g.cand.otherStParams)
          adtIdx = map _.paramIdx (Map.lookup g.d.name borrowedAdtMap)
          idxs = Set.fromFoldable $ Array.mapMaybe (\i -> do
            guard (i /= g.cand.sbParamIdx && not (Set.member i stIdxs) && adtIdx /= Just i)
            pSan <- Array.index g.d.params i
            pTy <- Array.index g.d.argTypes i
            guard (pSan /= "_" && Set.member pSan (freeVariables g.d.body))
            guard (codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == "crate::UnknownType")
            pure i
          ) (Array.range 0 (Array.length g.d.params - 1))
      in if Set.isEmpty idxs then Nothing else Just (Tuple g.d.name idxs)
    ) groundedDecls
    fixRef fuel cur =
      if fuel <= 0 then cur
      else
        let next = Map.mapMaybeWithKey (\nm rSet ->
              Map.lookup nm groundedByName >>= \g ->
                let kept = Set.filter (\i -> maybe false (\pSan -> checkSbRefCand cur g pSan) (Array.index g.d.params i)) rSet
                in if Set.isEmpty kept then Nothing else Just kept
            ) cur
        in if next == cur then cur else fixRef (fuel - 1) next
    borrowedRefMap = fixRef (Array.length groundedDecls + 2) initRefCands
    localSpecs = Map.fromFoldable $ Array.mapMaybe (\di ->
      if Set.member di.name groundedNames then
        let mbAdt = map (\c -> { paramIdx: c.paramIdx, adtRepr: c.adtRepr, innerAdt: c.innerAdt }) (Map.lookup di.name borrowedAdtMap)
            refSet = fromMaybe Set.empty (Map.lookup di.name borrowedRefMap)
        in Just $ Tuple di.name
          { workerName: di.name <> "__sb"
          , arity: di.cand.arity
          , sbParamIdx: di.cand.sbParamIdx
          , otherStParams: di.cand.otherStParams
          , borrowedAdtParam: mbAdt
          , borrowedRefParams: refSet
          , captures: []
          , discardsRet: di.cand.discardsRet || isUnitEffRet di.name
          }
      else Nothing
    ) declInfo
  in Map.union localSpecs externalWorkers

-- | Compute exported STStringBuilder `__sb` worker specs whose Rust signatures
-- | are crate-independent and guaranteed to match the module's generated
-- | `pub fn <name>__sb` companion.
computeModuleExportedSTStringBuilderWorkers
  :: ValueEnums
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String DirectEffFnInfo
  -> Map String STWorkerSpec
  -> Map String StrBuilderWorkerSpec
  -> Map String (Set Int)
  -> Map String (Set Int)
  -> Map String UnboxedRetKind
  -> Map String DirectEffFnInfo
  -> Module Ann
  -> BackendModule
  -> Map String StrBuilderWorkerSpec
computeModuleExportedSTStringBuilderWorkers valueEnums globalAritiesMap globalClassFields externalDirectEffs externalSTWorkers externalSBWorkers modBor modRcPbor modUnb modEff (Module coreFnMod) backendMod =
  let
    modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
    isSimpleCrossRepr r =
      r == "i64"
        || r == "f64"
        || r == "bool"
        || r == "char"
        || r == "()"
        || r == "crate::UnknownType"
        || r == "purust_core::PursString"
  in if modNameStr == "Data_Map_Internal" || modNameStr == "Data_Map" || modNameStr == "Data_List_Types" || modNameStr == "Data_List" then Map.empty
     else
       let exportedNames = Set.fromFoldable (map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) coreFnMod.exports)
           localFullEff = computeDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields Set.empty false false false externalDirectEffs backendMod.bindings
           allEff = Map.union localFullEff externalDirectEffs
           modStW = computeModuleSTWorkersWithExternal valueEnums modNameStr globalAritiesMap globalClassFields allEff externalSTWorkers backendMod.bindings
           computed = computeModuleSTStringBuilderWorkers valueEnums modNameStr globalAritiesMap globalClassFields allEff modStW externalSBWorkers backendMod.bindings
           keep k spec =
             if not (Set.member k exportedNames)
               || Map.member k externalSBWorkers
               || Map.member k modBor
               || Map.member k modRcPbor
               || Map.member k modUnb
               || not (Array.null spec.captures)
               || not (Array.null spec.otherStParams)
               || isJust spec.borrowedAdtParam
               || not (Set.isEmpty spec.borrowedRefParams)
             then Nothing
             else case Map.lookup k modEff of
               Just effInfo
                 | Array.all (\ty -> isSimpleCrossRepr (codegenExprTypeWithValueEnums valueEnums modNameStr true ty)) effInfo.argTypes ->
                     Just (spec { workerName = "Purs_" <> modNameStr <> "::" <> spec.workerName })
               _ -> Nothing
       in Map.mapMaybeWithKey keep computed
