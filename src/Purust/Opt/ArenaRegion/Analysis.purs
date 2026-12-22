-- | Scoped bump-arena region specialization analysis for closed recursive ADTs.
module Purust.Opt.ArenaRegion.Analysis
  ( collectArenaAdts
  , collectArenaFns
  , isRcInExpr
  , isRcInCtorFieldExpr
  , isArenaValueExpr
  , letValProducesArena
  , exprAllocatesInArena
  , findRegionCandidate
  , unboxedRetRustTypeInArena
  , codegenTypeInArena
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (and, or)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (dedupArgs, inferTypeExpr, matchBalancedSlabCall)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, inlineLeadingJoins, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Types (ActiveArenaSpec, ArenaAdtSpec, ArenaFnSpec, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.ListIntrinsics (ListCall(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.Opt.ArenaRegion.Safety (ArenaExpect(..), exprAllocatesAdt, exprArenaSafe, exprTypeMentionsAdt, isCtorDefBody, rcInSelfCallsSafe)

collectArenaAdts
  :: ValueEnums
  -> String
  -> Boolean
  -> Array DataDecl
  -> Map.Map String ArenaAdtSpec
collectArenaAdts valueEnums modNameStr hasStandardMap dataDecls =
  Map.fromFoldable (Array.mapMaybe analyzeDecl dataDecls)
  where
  repr = codegenExprTypeWithValueEnums valueEnums modNameStr false
  modParts = String.split (Pattern "_") modNameStr
  analyzeDecl decl = do
    guard (not (Array.null decl.constructors))
    guard (not (isValueEnum valueEnums modNameStr decl.name))
    guard (not (hasStandardMap && decl.name == "Map"))
    guard (not (modNameStr == "Data_List_Types" && decl.name == "List"))
    let rustEnumName = sanitizeIdent decl.name
        rcRepr = "std::rc::Rc<crate::" <> rustEnumName <> ">"
        selfTy = ADT decl.name (Array.snoc modParts decl.name) []
    guard (repr selfTy == rcRepr)
    let analyzeCtor ctor =
          let fieldInfos = Array.mapWithIndex (\i fTy ->
                let fRepr = repr fTy
                    isDirectRec = fRepr == rcRepr
                    mentions = exprTypeMentionsAdt modNameStr decl.name fTy
                    isOpaqueAny = case unwrapType fTy of
                      Any -> true
                      TypeVar _ -> true
                      _ -> false
                in if isDirectRec then Just { idx: i, rec: true, isStr: false }
                   else if not mentions && not isOpaqueAny && not (String.contains (Pattern ("crate::" <> rustEnumName)) fRepr) then
                     Just { idx: i, rec: false, isStr: unwrapType fTy == String && (fRepr == "purust_core::PursString" || fRepr == "String") }
                   else Nothing
              ) ctor.fields
          in if Array.any isNothing fieldInfos then Nothing
             else
               let recIdxs = Set.fromFoldable (Array.mapMaybe (\mb -> mb >>= \x -> if x.rec then Just x.idx else Nothing) fieldInfos)
                   strIdxs = Set.fromFoldable (Array.mapMaybe (\mb -> mb >>= \x -> if x.isStr then Just x.idx else Nothing) fieldInfos)
               in Just
                 { rawName: ctor.name
                 , rustName: sanitizeIdent ctor.name
                 , fieldTys: ctor.fields
                 , recFieldIdxs: recIdxs
                 , strFieldIdxs: strIdxs
                 }
    ctors <- Array.foldr (\c acc -> case analyzeCtor c, acc of
      Just x, Just xs -> Just (Array.cons x xs)
      _, _ -> Nothing) (Just []) decl.constructors
    guard (Array.any (\c -> Set.size c.recFieldIdxs >= 2) ctors)
    let nullaryCtors = Set.fromFoldable (Array.mapMaybe (\c -> if Array.null c.fieldTys then Just c.rustName else Nothing) ctors)
        recFieldMap = Map.fromFoldable (map (\c -> Tuple c.rustName c.recFieldIdxs) ctors)
        strFieldMap = Map.fromFoldable (map (\c -> Tuple c.rustName c.strFieldIdxs) ctors)
    pure (Tuple rustEnumName
      { rawName: decl.name
      , rustEnumName
      , arenaEnumName: rustEnumName <> "__Arena"
      , rcRepr
      , ctors
      , nullaryCtors
      , recFieldMap
      , strFieldMap
      })

collectArenaFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Map.Map String UnboxedRetKind
  -> Map.Map String (Array Int)
  -> Map.Map String (Array Int)
  -> Set.Set String
  -> Map.Map String { workerName :: String, enumName :: String, adtTy :: ExprType, param0 :: String, param1 :: String, body :: NeutralExpr, reflexive :: Boolean }
  -> Map.Map String String
  -> Map.Map String ArenaAdtSpec
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> { arenaAdts :: Map.Map String ArenaAdtSpec
     , arenaFns :: Map.Map String (Map.Map String ArenaFnSpec)
     , arenaEqWorkers :: Set.Set String
     }
collectArenaFns valueEnums modNameStr aritiesMap globalClassFields strBorrowFns unboxedRetFns unboxedAsciiFns sborrowAsciiFns blockedNames localEqWorkers localEqAliases candAdts namedGroups =
  if Map.isEmpty candAdts then { arenaAdts: Map.empty, arenaFns: Map.empty, arenaEqWorkers: Set.empty }
  else
    let
      repr = codegenExprTypeWithValueEnums valueEnums modNameStr false
      eqWorkersFor adt = Set.fromFoldable $ Array.mapMaybe (\(Tuple dictFqn eqW) ->
        if eqW.enumName == "crate::" <> adt.rustEnumName then Just dictFqn else Nothing
      ) (Map.toUnfoldable localEqWorkers)
      allBindings = Array.concatMap (\g ->
        let isSelfRec = g.recursive && Array.length g.bindings == 1
        in map (\b -> { isSelfRec, binding: b }) g.bindings
      ) namedGroups
      initialCandsFor adt = Map.fromFoldable $ Array.mapMaybe (\{ isSelfRec, binding: Tuple (Ident rawNm) bExpr } ->
        let fullName = modNameStr <> "_" <> sanitizeIdent rawNm
        in if rawNm == "main" || Set.member fullName blockedNames || isCtorDefBody bExpr then Nothing
           else case Map.lookup fullName aritiesMap of
             Nothing -> Nothing
             Just fnTy ->
               let argTypes = extractAllArgTypes fnTy
                   retType = extractFinalRetType fnTy
                   arity = Array.length argTypes
                   innerE = case bExpr of
                     NeutralExpr (Typed _ inn) -> inn
                     _ -> bExpr
               in if arity == 0 then Nothing
                  else case extractAbsParams arity innerE of
                    Nothing -> Nothing
                    Just (Tuple rawPs rawBody) ->
                      let body = inlineLeadingJoins rawBody
                          params = dedupArgs rawPs
                          arenaParamIdxs = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i t ->
                            if repr t == adt.rcRepr then Just i else Nothing
                          ) argTypes
                          otherParamMentions = or $ Array.mapWithIndex (\i t ->
                            not (Set.member i arenaParamIdxs) && exprTypeMentionsAdt modNameStr adt.rawName t
                          ) argTypes
                          returnsArena = repr retType == adt.rcRepr
                          mbUk = Map.lookup fullName unboxedRetFns
                          validUnboxed = case mbUk of
                            Nothing -> not (not returnsArena && exprTypeMentionsAdt modNameStr adt.rawName retType)
                            Just (UnboxedTuple t0 t1) ->
                              let r0 = repr t0 == adt.rcRepr
                                  r1 = repr t1 == adt.rcRepr
                                  bad0 = not r0 && exprTypeMentionsAdt modNameStr adt.rawName t0
                                  bad1 = not r1 && exprTypeMentionsAdt modNameStr adt.rawName t1
                              in (r0 || r1) && not bad0 && not bad1
                            Just _ -> false
                          touchesAdt = not (Set.isEmpty arenaParamIdxs) || returnsArena || isJust mbUk
                          strIdxs = fromMaybe Set.empty (Map.lookup fullName strBorrowFns)
                          asciiIdxs = case mbUk of
                            Just _ -> fromMaybe [] (Map.lookup fullName unboxedAsciiFns)
                            Nothing -> fromMaybe [] (Map.lookup fullName sborrowAsciiFns)
                          validStrParams = Array.all (\i -> not (Set.member i arenaParamIdxs)) (Array.fromFoldable strIdxs)
                      in if not touchesAdt || otherParamMentions || not validUnboxed || not validStrParams then Nothing
                         else Just (Tuple fullName
                           { spec:
                               { fullName
                               , adtName: adt.rustEnumName
                               , arity
                               , arenaParamIdxs
                               , strBorrowIdxs: strIdxs
                               , asciiIdxs
                               , returnsArena
                               , unboxedRet: mbUk
                               , allocates: false
                               , rcInParamIdx: Nothing
                               }
                           , isSelfRec
                           , params
                           , argTypes
                           , retType
                           , body
                           })
      ) allBindings
      refineForAdt adt =
        let
          eqSet = eqWorkersFor adt
          cands0 = initialCandsFor adt
          stepValid curMap =
            let specMap = map _.spec curMap
                kept = Map.filter (\c ->
                  let bound0 = Map.fromFoldable (Array.filter (\(Tuple k _) -> k /= "_") (Array.zip (map sanitizeIdent c.params) c.argTypes))
                      adtVars0 = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i p ->
                        if Set.member i c.spec.arenaParamIdxs && p /= "_" then Just (sanitizeIdent p) else Nothing
                      ) c.params
                      retExpect = case c.spec.unboxedRet of
                        Just (UnboxedTuple t0 t1) -> ExpectTuple (repr t0 == adt.rcRepr) (repr t1 == adt.rcRepr)
                        _ -> if c.spec.returnsArena then ExpectAdt else ExpectNonAdt
                  in exprArenaSafe valueEnums modNameStr aritiesMap globalClassFields localEqWorkers localEqAliases adt specMap eqSet Map.empty bound0 adtVars0 Map.empty retExpect c.body
                ) curMap
            in if Map.size kept == Map.size curMap then kept else stepValid kept
          validMap = stepValid cands0
          computeAllocs curSpecs =
            let nextSpecs = mapWithIndex (\fnNm sp ->
                  if sp.allocates then sp
                  else case Map.lookup fnNm validMap of
                    Just c ->
                      if exprAllocatesAdt modNameStr adt curSpecs c.body
                        then sp { allocates = true }
                        else sp
                    Nothing -> sp
                ) curSpecs
                changed = Array.any (\k -> map _.allocates (Map.lookup k nextSpecs) /= map _.allocates (Map.lookup k curSpecs)) (Array.fromFoldable (Map.keys curSpecs))
            in if changed then computeAllocs nextSpecs else nextSpecs
          allocSpecs = computeAllocs (map _.spec validMap)
          finalSpecs = mapWithIndex (\fnNm sp ->
            case Map.lookup fnNm validMap of
              Just c
                | sp.returnsArena && sp.allocates && isNothing sp.unboxedRet && Set.isEmpty sp.strBorrowIdxs
                , [ pIdx ] <- Array.fromFoldable sp.arenaParamIdxs
                , Just pRaw <- Array.index c.params pIdx
                , pSan <- sanitizeIdent pRaw
                , pSan /= "_"
                , rcInSelfCallsSafe modNameStr adt fnNm sp.arity pIdx pSan c.body ->
                    sp { rcInParamIdx = Just pIdx }
              _ -> sp
          ) allocSpecs
          hasAllocFn = Array.any _.allocates (Array.fromFoldable (Map.values finalSpecs))
          validEqs = Set.filter (\dictFqn -> case Map.lookup dictFqn localEqWorkers of
            Just eqW ->
              let eqBound = Map.fromFoldable [ Tuple eqW.param0 eqW.adtTy, Tuple eqW.param1 eqW.adtTy ]
                  eqAdtVars = Set.fromFoldable [ eqW.param0, eqW.param1 ]
              in exprArenaSafe valueEnums modNameStr aritiesMap globalClassFields localEqWorkers localEqAliases adt finalSpecs eqSet Map.empty eqBound eqAdtVars Map.empty ExpectNonAdt eqW.body
            Nothing -> false) eqSet
        in if hasAllocFn then Just { adt, specs: finalSpecs, eqs: validEqs } else Nothing
      perAdt = Array.mapMaybe refineForAdt (Array.fromFoldable (Map.values candAdts))
    in
      { arenaAdts: Map.fromFoldable (map (\r -> Tuple r.adt.rustEnumName r.adt) perAdt)
      , arenaFns: Map.fromFoldable (map (\r -> Tuple r.adt.rustEnumName r.specs) perAdt)
      , arenaEqWorkers: Array.foldl (\acc r -> Set.union r.eqs acc) Set.empty perAdt
      }

isRcInExpr :: ActiveArenaSpec -> String -> NeutralExpr -> Boolean
isRcInExpr ar currentMod e = case stripCodegenWrappers e of
  NeutralExpr (Local _ _) -> maybe false (\v -> Set.member v ar.rcInParams) (localVarName e)
  NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyNm) (Ident cn) _ fIdx)) ->
    let mStr = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        recSet = fromMaybe Set.empty (Map.lookup (sanitizeIdent cn) ar.adt.recFieldMap)
    in mStr == currentMod && sanitizeIdent tyNm == ar.adt.rustEnumName && Set.member fIdx recSet && isRcInExpr ar currentMod base
  _ -> false

isRcInCtorFieldExpr :: ActiveArenaSpec -> String -> NeutralExpr -> Boolean
isRcInCtorFieldExpr ar currentMod e = case stripCodegenWrappers e of
  NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyNm) (Ident cn) _ fIdx)) ->
    let mStr = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        recSet = fromMaybe Set.empty (Map.lookup (sanitizeIdent cn) ar.adt.recFieldMap)
    in mStr == currentMod && sanitizeIdent tyNm == ar.adt.rustEnumName && Set.member fIdx recSet && isRcInExpr ar currentMod base
  _ -> false

isArenaValueExpr
  :: ActiveArenaSpec
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Boolean
isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound = go ar.localArenaVars ar.rcInParams
  where
  repr = codegenExprTypeWithValueEnums valueEnums currentMod false
  go locA rcP e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> case localVarName e of
      Just v -> Set.member v locA && not (Set.member v rcP)
      Nothing -> false
    NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName tyNm) _ _) ->
      let mStr = case mbM of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> currentMod
      in mStr == currentMod && sanitizeIdent tyNm == ar.adt.rustEnumName
    NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyNm) (Ident cn) _ fIdx)) ->
      let mStr = case mbM of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> currentMod
          cSan = sanitizeIdent cn
      in if mStr == "Data_Tuple" && cSan == "Tuple" && (fIdx == 0 || fIdx == 1) then
           case localVarName base >>= flip Map.lookup reuseContext.unboxedVars of
             Just (UnboxedTuple t0 t1) -> repr (if fIdx == 0 then t0 else t1) == ar.adt.rcRepr
             _ -> case stripCodegenWrappers base of
               NeutralExpr (App uFn uArgs)
                 | Just fnNm <- directCallName currentMod uFn
                 , Just sp <- Map.lookup ar.adt.rustEnumName reuseContext.arenaFns >>= Map.lookup fnNm
                 , sp.adtName == ar.adt.rustEnumName
                 , NonEmptyArray.length uArgs == sp.arity
                 , Just (UnboxedTuple t0 t1) <- sp.unboxedRet ->
                     repr (if fIdx == 0 then t0 else t1) == ar.adt.rcRepr
               _ -> false
         else if mStr == currentMod && sanitizeIdent tyNm == ar.adt.rustEnumName then
           let recSet = fromMaybe Set.empty (Map.lookup cSan ar.adt.recFieldMap)
           in Set.member fIdx recSet && go locA rcP base
         else false
    NeutralExpr (App fn argsNe) ->
      case directCallName currentMod fn >>= \fnNm -> Map.lookup ar.adt.rustEnumName reuseContext.arenaFns >>= Map.lookup fnNm of
        Just sp | sp.adtName == ar.adt.rustEnumName && NonEmptyArray.length argsNe == sp.arity -> sp.returnsArena
        _ -> case localVarName fn >>= flip Map.lookup reuseContext.localArenaRecLoops of
          Just _ -> repr (inferTypeExpr currentMod aritiesMap globalClassFields bound e) == ar.adt.rcRepr
          Nothing -> false
    NeutralExpr (Branch brs def) ->
      repr (inferTypeExpr currentMod aritiesMap globalClassFields bound e) == ar.adt.rcRepr
        && (Array.any (\(Pair _ arm) -> go locA rcP arm) (NonEmptyArray.toArray brs) || go locA rcP def)
    NeutralExpr (Let mbI lv v b) ->
      let nm = localIdentOf mbI lv
          vProd = go locA rcP v || isRcInCtorFieldExpr (ar { localArenaVars = locA, rcInParams = rcP }) currentMod v
          locA' = if vProd then Set.insert nm locA else Set.delete nm locA
          rcP' = Set.delete nm rcP
      in go locA' rcP' b
    NeutralExpr (LetRec _ _ b) -> go locA rcP b
    _ -> false

letValProducesArena
  :: ActiveArenaSpec
  -> ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Boolean
letValProducesArena ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound val =
  isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound val
    || isRcInCtorFieldExpr ar currentMod val
    || (case stripCodegenWrappers val of
          NeutralExpr (Local _ _) -> maybe false (\v -> Set.member v ar.rcInParams) (localVarName val)
          _ -> false)

exprAllocatesInArena :: ActiveArenaSpec -> String -> ReuseContext -> NeutralExpr -> Boolean
exprAllocatesInArena ar currentMod reuseContext =
  exprAllocatesAdt currentMod ar.adt (fromMaybe Map.empty (Map.lookup ar.adt.rustEnumName reuseContext.arenaFns))

-- | Finds an eligible scoped bump-arena ADT for a non-escaping expression `expr`
-- | (such as `EffectPure`, a `FoldArray` step, or a non-recursive top-level function body).
findRegionCandidate
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Maybe { adt :: ArenaAdtSpec, bridgeVars :: Set.Set String }
findRegionCandidate valueEnums currentMod reuseContext aritiesMap globalClassFields bound expr =
  if isJust reuseContext.activeArena || Map.isEmpty reuseContext.arenaAdts || containsBalancedSlab expr then Nothing
  else
    let
      candidates = Array.mapMaybe checkAdt (Array.fromFoldable (Map.values reuseContext.arenaAdts))
      adtBranching adt = Array.foldl (\m c -> max m (Set.size c.recFieldIdxs)) 1 adt.ctors
      countAllocCalls adtFns = goCnt
        where
        goCnt e@(NeutralExpr syn) = case syn of
          App fn args ->
            let h = case directCallName currentMod fn >>= flip Map.lookup adtFns of
                  Just sp | sp.allocates -> 1
                  _ -> 0
            in h + Array.foldl (\s a -> s + goCnt a) 0 (NonEmptyArray.toArray args)
          UncurriedApp fn args ->
            let h = case directCallName currentMod fn >>= flip Map.lookup adtFns of
                  Just sp | sp.allocates -> 1
                  _ -> 0
            in h + Array.foldl (\s a -> s + goCnt a) 0 args
          _ -> Array.foldl (\s ch -> s + goCnt ch) 0 (exprChildren e)
      scoreCand c =
        let adtFns = fromMaybe Map.empty (Map.lookup c.adt.rustEnumName reuseContext.arenaFns)
            br = adtBranching c.adt
            calls = max 1 (countAllocCalls adtFns expr)
        in br * br * calls + Map.size adtFns
      pickBest best c = if scoreCand c > scoreCand best then c else best
    in case Array.uncons candidates of
      Nothing -> Nothing
      Just { head, tail } -> Just (Array.foldl pickBest head tail)
  where
  repr = codegenExprTypeWithValueEnums valueEnums currentMod false
  containsBalancedSlab e@(NeutralExpr syn) = case syn of
    App fn args -> isJust (matchBalancedSlabCall reuseContext.balancedSlabPairs currentMod fn (NonEmptyArray.toArray args)) || Array.any containsBalancedSlab (exprChildren e)
    UncurriedApp fn args -> isJust (matchBalancedSlabCall reuseContext.balancedSlabPairs currentMod fn args) || Array.any containsBalancedSlab (exprChildren e)
    _ -> Array.any containsBalancedSlab (exprChildren e)
  isNilExpr e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ _ (Ident "Nil") []) -> true
    NeutralExpr (Var (Qualified (Just (ModuleName "Data.List.Types")) (Ident "Nil"))) -> true
    NeutralExpr (Var (Qualified Nothing (Ident "Nil"))) | currentMod == "Data_List_Types" -> true
    _ -> false
  matchEndoFold e = case stripCodegenWrappers e of
    NeutralExpr (App fn argsNe) ->
      case ListIntrinsics.matchListIntrinsicCall currentMod true true fn (NonEmptyArray.toArray argsNe) of
        Just (ListFoldl { foldFn, init, list }) -> case extractAbsParams 2 foldFn of
          Just (Tuple [ accP, elP ] stepBody) -> case stripCodegenWrappers list of
            NeutralExpr (App bFn bArgsNe) -> do
              bName <- directCallName currentMod bFn
              b <- Map.lookup bName reuseContext.endoListBuilders
              { init: callArgs, last: nilArg } <- Array.unsnoc (NonEmptyArray.toArray bArgsNe)
              guard (Array.length callArgs == Array.length b.params && isNilExpr nilArg)
              let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn
                  argTys = extractAllArgTypes fTy
                  accTy = fromMaybe Any (Array.index argTys 0)
                  elTy = fromMaybe Any (Array.index argTys 1)
              pure { bName, b, callArgs, init, accP, elP, accTy, elTy, stepBody }
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing
    _ -> Nothing
  endoBuilderBodySafe adt adtFns eqSet bName b =
    let arity = Array.length b.params + 1
        bBound = Map.fromFoldable (Array.filter (\(Tuple k _) -> k /= "_") b.params)
        bAdtVars = Set.fromFoldable (Array.mapMaybe (\(Tuple p t) -> if repr t == adt.rcRepr then Just p else Nothing) b.params)
        matchCons e = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ]) -> Just { el, rest }
          NeutralExpr (App f as) | directCallName currentMod f == Just "Data_List_Types_Cons", [ el, rest ] <- NonEmptyArray.toArray as -> Just { el, rest }
          _ -> Nothing
        goB curBound curAdtVars curE = case stripCodegenWrappers curE of
          NeutralExpr (Fail _) -> true
          NeutralExpr (Local _ _) -> localVarName curE == Just b.accParam
          _ -> case matchCons curE of
            Just { el, rest } ->
              exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty curBound curAdtVars Map.empty ExpectAdt el
                && goB curBound curAdtVars rest
            Nothing -> case stripCodegenWrappers curE of
              NeutralExpr (App f as) | directCallName currentMod f == Just bName && NonEmptyArray.length as == arity ->
                case Array.unsnoc (NonEmptyArray.toArray as) of
                  Just { init: preArgs, last: restArg } ->
                    and (Array.mapWithIndex (\i a ->
                      let pIsAdt = maybe false (\(Tuple _ pt) -> repr pt == adt.rcRepr) (Array.index b.params i)
                      in exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty curBound curAdtVars Map.empty (if pIsAdt then ExpectAdt else ExpectNonAdt) a
                    ) preArgs)
                      && goB curBound curAdtVars restArg
                  Nothing -> false
              NeutralExpr (Branch bs d) ->
                Array.all (\(Pair c a) ->
                  exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty curBound curAdtVars Map.empty ExpectNonAdt c
                    && goB curBound curAdtVars a
                ) (NonEmptyArray.toArray bs)
                  && goB curBound curAdtVars d
              NeutralExpr (Let mbI lv v rest) ->
                let nm = localIdentOf mbI lv
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                    vIsAdt = repr vTy == adt.rcRepr
                in (if vIsAdt then
                      exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty curBound curAdtVars Map.empty ExpectAdt v
                        && goB (Map.insert nm vTy curBound) (Set.insert nm curAdtVars) rest
                    else if exprTypeMentionsAdt currentMod adt.rawName vTy then false
                    else
                      exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty curBound curAdtVars Map.empty ExpectNonAdt v
                        && goB (Map.insert nm vTy curBound) (Set.delete nm curAdtVars) rest)
              _ -> false
    in goB bBound bAdtVars (inlineLeadingJoins b.body)
  collectBridgeVars adt adtFns root = goV root
    where
    isOuterAdtVar v = case Map.lookup v bound of
      Just ty -> repr ty == adt.rcRepr
      Nothing -> false
    goV e@(NeutralExpr syn) = case syn of
      Typed _ inn -> goV inn
      Syn.TypeApp inn _ -> goV inn
      App fn argsNe ->
        let args = NonEmptyArray.toArray argsNe
            mbSp = directCallName currentMod fn >>= flip Map.lookup adtFns
            skipBridgeIdx i = case mbSp of
              Just sp | Array.length args == sp.arity ->
                sp.rcInParamIdx == Just i
                  || (not sp.allocates && not sp.returnsArena && isNothing sp.unboxedRet && Set.size sp.arenaParamIdxs == 1 && Set.member i sp.arenaParamIdxs)
              _ -> false
        in Array.foldl (\acc (Tuple i a) ->
             if skipBridgeIdx i && maybe false isOuterAdtVar (localVarName a) then acc
             else Set.union acc (goV a)
           ) Set.empty (Array.mapWithIndex Tuple args)
      Local _ _ -> case localVarName e of
        Just v | isOuterAdtVar v -> Set.singleton v
        _ -> Set.empty
      Let mbI lv v b ->
        let nm = localIdentOf mbI lv
        in Set.union (goV v) (Set.delete nm (goV b))
      _ -> Array.foldl (\acc ch -> Set.union acc (goV ch)) Set.empty (exprChildren e)
  checkAdt adt =
    let adtFns = fromMaybe Map.empty (Map.lookup adt.rustEnumName reuseContext.arenaFns)
        eqSet = Set.filter (\d -> map _.enumName (Map.lookup d reuseContext.localEqWorkers) == Just ("crate::" <> adt.rustEnumName)) reuseContext.arenaEqWorkers
        retTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
    in if Map.isEmpty adtFns || exprTypeMentionsAdt currentMod adt.rawName retTy then Nothing
       else case matchEndoFold expr of
         Just ef | repr ef.elTy == adt.rcRepr && not (exprTypeMentionsAdt currentMod adt.rawName ef.accTy) ->
           let stepBound =
                 let b0 = if ef.accP /= "_" then Map.insert ef.accP ef.accTy bound else bound
                 in if ef.elP /= "_" then Map.insert ef.elP ef.elTy b0 else b0
               stepAdtVars = if ef.elP /= "_" then Set.singleton ef.elP else Set.empty
               allocates = exprAllocatesAdt currentMod adt adtFns ef.b.body
                 || Array.any (exprAllocatesAdt currentMod adt adtFns) ef.callArgs
                 || exprAllocatesAdt currentMod adt adtFns ef.stepBody
               callArgsSafe = and $ Array.mapWithIndex (\i a ->
                 let pIsAdt = maybe false (\(Tuple _ pt) -> repr pt == adt.rcRepr) (Array.index ef.b.params i)
                 in exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty bound Set.empty Map.empty (if pIsAdt then ExpectAdt else ExpectNonAdt) a
               ) ef.callArgs
               initSafe = exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty bound Set.empty Map.empty ExpectNonAdt ef.init
               stepSafe = exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty stepBound stepAdtVars Map.empty ExpectNonAdt ef.stepBody
           in if allocates && callArgsSafe && initSafe && stepSafe && endoBuilderBodySafe adt adtFns eqSet ef.bName ef.b then
                Just { adt, bridgeVars: Array.foldl (\acc a -> Set.union acc (collectBridgeVars adt adtFns a)) Set.empty ef.callArgs }
              else Nothing
         _ ->
           let allocates = exprAllocatesAdt currentMod adt adtFns expr
               safe = exprArenaSafe valueEnums currentMod aritiesMap globalClassFields reuseContext.localEqWorkers reuseContext.localEqAliases adt adtFns eqSet Map.empty bound Set.empty Map.empty ExpectNonAdt expr
           in if allocates && safe then
                Just { adt, bridgeVars: collectBridgeVars adt adtFns expr }
              else Nothing

codegenTypeInArena :: Maybe ActiveArenaSpec -> ValueEnums -> String -> Boolean -> ExprType -> String
codegenTypeInArena mbArena valueEnums currentMod isRet ty =
  let base = codegenExprTypeWithValueEnums valueEnums currentMod isRet ty
  in case mbArena of
    Just ar | base == ar.adt.rcRepr -> ar.arenaRefTy
    _ -> base

unboxedRetRustTypeInArena :: Maybe ActiveArenaSpec -> ValueEnums -> String -> UnboxedRetKind -> String
unboxedRetRustTypeInArena mbArena valueEnums currentMod uk = case mbArena, uk of
  Just ar, UnboxedTuple t0 t1 ->
    "(" <> codegenTypeInArena (Just ar) valueEnums currentMod true t0 <> ", " <> codegenTypeInArena (Just ar) valueEnums currentMod true t1 <> ")"
  _, _ -> unboxedRetRustType valueEnums currentMod uk
