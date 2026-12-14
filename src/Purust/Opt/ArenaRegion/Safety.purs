-- | Safety, escape, and allocation predicates for scoped bump-arena region specialization.
module Purust.Opt.ArenaRegion.Safety
  ( LocalRecArenaInfo
  , ArenaExpect(..)
  , exprTypeMentionsAdt
  , isCtorDefBody
  , exprArenaSafe
  , exprAllocatesAdt
  , rcInSelfCallsSafe
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (and, or)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (dedupArgs, directSelfCallsOnly, inferTypeExpr)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArenaAdtSpec, ArenaFnSpec, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

type LocalRecArenaInfo =
  { arity :: Int
  , arenaParamIdxs :: Set.Set Int
  , returnsArena :: Boolean
  , retUnboxedTuple :: Maybe (Tuple Boolean Boolean)
  }

data ArenaExpect
  = ExpectAdt
  | ExpectNonAdt
  | ExpectTuple Boolean Boolean

isExpectAdt :: ArenaExpect -> Boolean
isExpectAdt ExpectAdt = true
isExpectAdt _ = false

isExpectNonAdt :: ArenaExpect -> Boolean
isExpectNonAdt ExpectNonAdt = true
isExpectNonAdt _ = false

isExpectTuple :: Boolean -> Boolean -> ArenaExpect -> Boolean
isExpectTuple a0 a1 (ExpectTuple b0 b1) = a0 == b0 && a1 == b1
isExpectTuple _ _ _ = false

exprTypeMentionsAdt :: String -> String -> ExprType -> Boolean
exprTypeMentionsAdt currentMod rawAdtName = go
  where
  go = case _ of
    ADT cls fqn args ->
      let mStr = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
          aName = fromMaybe cls (Array.last fqn)
      in (mStr == currentMod && aName == rawAdtName) || Array.any go args
    Func args ret -> Array.any go args || go ret
    Array el -> go el
    Record (Row fs mbTail) -> Array.any (\(Tuple _ t) -> go t) fs || fromMaybe false (map go mbTail)
    Row fs mbTail -> Array.any (\(Tuple _ t) -> go t) fs || fromMaybe false (map go mbTail)
    ForAll _ t -> go t
    CoreFn.TypeApp a bs -> go a || Array.any go bs
    ConstrainedType cs t -> Array.any (\(Tuple _ ts) -> Array.any go ts) cs || go t
    _ -> false

isCtorDefBody :: NeutralExpr -> Boolean
isCtorDefBody e = case stripCodegenWrappers e of
  NeutralExpr (CtorDef _ _ _ _) -> true
  _ -> false

exprArenaSafe
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String { workerName :: String, enumName :: String, adtTy :: ExprType, param0 :: String, param1 :: String, body :: NeutralExpr, reflexive :: Boolean }
  -> Map.Map String String
  -> ArenaAdtSpec
  -> Map.Map String ArenaFnSpec
  -> Set.Set String
  -> Map.Map String LocalRecArenaInfo
  -> Map.Map String ExprType
  -> Set.Set String
  -> Map.Map String (Tuple Boolean Boolean)
  -> ArenaExpect
  -> NeutralExpr
  -> Boolean
exprArenaSafe valueEnums modNameStr aritiesMap globalClassFields localEqWorkers localEqAliases adt arenaFns eqSet = go
  where
  repr = codegenExprTypeWithValueEnums valueEnums modNameStr false
  isAdtTy t = repr t == adt.rcRepr
  mentionsAdt t = exprTypeMentionsAdt modNameStr adt.rawName t
  isCtorOfAdt mbM tyNm =
    let mStr = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> modNameStr
    in mStr == modNameStr && sanitizeIdent tyNm == adt.rustEnumName
  isTupleCtor mbM cn =
    let mStr = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> modNameStr
    in mStr == "Data_Tuple" && sanitizeIdent cn == "Tuple"
  isEqTarget fn = case stripCodegenWrappers fn of
    NeutralExpr (Accessor dBase (GetProp "eq")) ->
      case directCallName modNameStr dBase of
        Just dictFqn -> Set.member dictFqn eqSet && Map.member dictFqn localEqWorkers
        Nothing -> false
    _ -> case directCallName modNameStr fn >>= flip Map.lookup localEqAliases of
      Just dictFqn -> Set.member dictFqn eqSet && Map.member dictFqn localEqWorkers
      Nothing -> false
  go localRecs bound adtVars tupVars expect e = case e of
    NeutralExpr (Syn.TypeApp inn _) -> go localRecs bound adtVars tupVars expect inn
    NeutralExpr (Typed targetTy inn) ->
      let innerStrip = stripCodegenWrappers inn
          isTupleProj = case innerStrip of
            NeutralExpr (Accessor tupBase (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ fIdx))
              | isTupleCtor mbM cn && (fIdx == 0 || fIdx == 1) ->
                  case localVarName tupBase >>= flip Map.lookup tupVars of
                    Just (Tuple s0 s1) -> Just (if fIdx == 0 then s0 else s1)
                    Nothing -> case stripCodegenWrappers tupBase of
                      NeutralExpr (App uFn uArgs)
                        | Just fnNm <- directCallName modNameStr uFn
                        , Just sp <- Map.lookup fnNm arenaFns
                        , NonEmptyArray.length uArgs == sp.arity
                        , Just (UnboxedTuple t0 t1) <- sp.unboxedRet ->
                            Just (if fIdx == 0 then isAdtTy t0 else isAdtTy t1)
                      _ -> Nothing
            _ -> Nothing
      in case isTupleProj of
        Just slotIsAdt ->
          case expect of
            ExpectAdt -> slotIsAdt && go localRecs bound adtVars tupVars ExpectAdt innerStrip
            ExpectNonAdt -> not slotIsAdt && go localRecs bound adtVars tupVars ExpectNonAdt innerStrip
            ExpectTuple _ _ -> false
        Nothing ->
          let isOuterBoxedAdt = isExpectAdt expect && isAdtTy targetTy && case localVarName innerStrip of
                Just v | not (Set.member v adtVars) && not (Map.member v tupVars) -> case Map.lookup v bound of
                  Just t -> case unwrapType t of
                    Any -> true
                    TypeVar _ -> true
                    _ -> false
                  Nothing -> false
                _ -> false
              tIsAny = case unwrapType targetTy of
                Any -> true
                TypeVar _ -> true
                _ -> false
          in if isOuterBoxedAdt then true
             else if tIsAny && not (isExpectNonAdt expect) then false
             else if tIsAny && isAdtTy (inferTypeExpr modNameStr aritiesMap globalClassFields bound innerStrip) then false
             else go localRecs bound adtVars tupVars expect innerStrip
    NeutralExpr (Fail _) -> true
    NeutralExpr PrimUndefined -> isExpectNonAdt expect
    NeutralExpr (Lit lit) -> case lit of
      LitInt _ -> isExpectNonAdt expect
      LitNumber _ -> isExpectNonAdt expect
      LitString _ -> isExpectNonAdt expect
      LitChar _ -> isExpectNonAdt expect
      LitBoolean _ -> isExpectNonAdt expect
      LitArray xs -> isExpectNonAdt expect && Array.all (go localRecs bound adtVars tupVars ExpectNonAdt) xs
      LitRecord ps -> isExpectNonAdt expect && Array.all (\(Prop _ v) -> go localRecs bound adtVars tupVars ExpectNonAdt v) ps
    NeutralExpr (Update base ps) ->
      isExpectNonAdt expect
        && go localRecs bound adtVars tupVars ExpectNonAdt base
        && Array.all (\(Prop _ v) -> go localRecs bound adtVars tupVars ExpectNonAdt v) ps
    NeutralExpr (Local mbId lvl) ->
      let nm = localIdentOf mbId lvl
      in case Map.lookup nm tupVars of
        Just (Tuple s0 s1) -> isExpectTuple s0 s1 expect
        Nothing -> case expect of
          ExpectAdt -> Set.member nm adtVars || maybe false isAdtTy (Map.lookup nm bound)
          ExpectNonAdt -> not (Set.member nm adtVars) && not (maybe false mentionsAdt (Map.lookup nm bound))
          ExpectTuple _ _ -> false
    NeutralExpr (Var q) ->
      let varTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound (NeutralExpr (Var q))
      in case expect of
        ExpectAdt -> isAdtTy varTy
        ExpectNonAdt -> not (mentionsAdt varTy)
        ExpectTuple _ _ -> false
    NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName tyNm) (Ident cn) fields) ->
      if isCtorOfAdt mbM tyNm then
        let cSan = sanitizeIdent cn
            recSet = fromMaybe Set.empty (Map.lookup cSan adt.recFieldMap)
        in isExpectAdt expect
          && and (Array.mapWithIndex (\i (Tuple _ fv) ->
               go localRecs bound adtVars tupVars (if Set.member i recSet then ExpectAdt else ExpectNonAdt) fv
             ) fields)
      else if isTupleCtor mbM cn && Array.length fields == 2 then
        case expect, fields of
          ExpectTuple s0 s1, [ Tuple _ f0, Tuple _ f1 ] ->
            go localRecs bound adtVars tupVars (if s0 then ExpectAdt else ExpectNonAdt) f0
              && go localRecs bound adtVars tupVars (if s1 then ExpectAdt else ExpectNonAdt) f1
          ExpectNonAdt, [ Tuple _ f0, Tuple _ f1 ] ->
            go localRecs bound adtVars tupVars ExpectNonAdt f0
              && go localRecs bound adtVars tupVars ExpectNonAdt f1
          _, _ -> false
      else
        isExpectNonAdt expect && Array.all (\(Tuple _ fv) -> go localRecs bound adtVars tupVars ExpectNonAdt fv) fields
    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) a)) ->
      if not (isExpectNonAdt expect) then false
      else
        let cMod = case mbM of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> modNameStr
            isAdtTag = case Map.lookup (cMod <> "_" <> sanitizeIdent cn) aritiesMap of
              Just cTy -> isAdtTy (extractFinalRetType cTy)
              Nothing -> false
        in go localRecs bound adtVars tupVars (if isAdtTag then ExpectAdt else ExpectNonAdt) a
    NeutralExpr (PrimOp (Op1 _ a)) ->
      isExpectNonAdt expect && go localRecs bound adtVars tupVars ExpectNonAdt a
    NeutralExpr (PrimOp (Op2 _ a b)) ->
      isExpectNonAdt expect
        && go localRecs bound adtVars tupVars ExpectNonAdt a
        && go localRecs bound adtVars tupVars ExpectNonAdt b
    NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyNm) (Ident cn) _ fIdx)) ->
      if isCtorOfAdt mbM tyNm then
        let recSet = fromMaybe Set.empty (Map.lookup (sanitizeIdent cn) adt.recFieldMap)
            isRec = Set.member fIdx recSet
        in (if isRec then isExpectAdt expect else isExpectNonAdt expect)
          && go localRecs bound adtVars tupVars ExpectAdt base
      else if isTupleCtor mbM cn && (fIdx == 0 || fIdx == 1) then
        case localVarName base >>= flip Map.lookup tupVars of
          Just (Tuple s0 s1) ->
            let slotIsAdt = if fIdx == 0 then s0 else s1
            in if slotIsAdt then isExpectAdt expect else isExpectNonAdt expect
          Nothing -> case stripCodegenWrappers base of
            NeutralExpr (App uFn uArgs)
              | Just fnNm <- directCallName modNameStr uFn
              , Just sp <- Map.lookup fnNm arenaFns
              , NonEmptyArray.length uArgs == sp.arity
              , Just (UnboxedTuple t0 t1) <- sp.unboxedRet ->
                  let s0 = isAdtTy t0
                      s1 = isAdtTy t1
                      slotIsAdt = if fIdx == 0 then s0 else s1
                  in (if slotIsAdt then isExpectAdt expect else isExpectNonAdt expect)
                    && go localRecs bound adtVars tupVars (ExpectTuple s0 s1) base
            _ -> isExpectNonAdt expect && go localRecs bound adtVars tupVars ExpectNonAdt base
      else
        isExpectNonAdt expect && go localRecs bound adtVars tupVars ExpectNonAdt base
    NeutralExpr (Accessor base _) ->
      isExpectNonAdt expect && go localRecs bound adtVars tupVars ExpectNonAdt base
    NeutralExpr (Branch brs def) ->
      Array.all (\(Pair c b) ->
        go localRecs bound adtVars tupVars ExpectNonAdt c
          && go localRecs bound adtVars tupVars expect b
      ) (NonEmptyArray.toArray brs)
        && go localRecs bound adtVars tupVars expect def
    NeutralExpr (Let mbId lvl val body) ->
      let nm = localIdentOf mbId lvl
          valTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound val
          newBound = Map.insert nm valTy bound
          mbValTup = case stripCodegenWrappers val of
            NeutralExpr (App uFn uArgs)
              | Just fnNm <- directCallName modNameStr uFn
              , Just sp <- Map.lookup fnNm arenaFns
              , NonEmptyArray.length uArgs == sp.arity
              , Just (UnboxedTuple t0 t1) <- sp.unboxedRet ->
                  Just (Tuple (isAdtTy t0) (isAdtTy t1))
            _ -> Nothing
      in case mbValTup of
        Just tupPair@(Tuple s0 s1) ->
          go localRecs bound adtVars tupVars (ExpectTuple s0 s1) val
            && onlyTupleProjUses nm body
            && go localRecs newBound (Set.delete nm adtVars) (Map.insert nm tupPair tupVars) expect body
        Nothing ->
          if isAdtTy valTy then
            go localRecs bound adtVars tupVars ExpectAdt val
              && go localRecs newBound (Set.insert nm adtVars) (Map.delete nm tupVars) expect body
          else if mentionsAdt valTy then false
          else
            go localRecs bound adtVars tupVars ExpectNonAdt val
              && go localRecs newBound (Set.delete nm adtVars) (Map.delete nm tupVars) expect body
    NeutralExpr (LetRec _ bs body) ->
      case NonEmptyArray.toArray bs of
        [ Tuple (Ident rawRec) recVal ] ->
          let recNm = sanitizeIdent rawRec
              recTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound recVal
              recArgTys = extractAllArgTypes recTy
              recRetTy = extractFinalRetType recTy
              recArity = Array.length recArgTys
              recInner = case recVal of
                NeutralExpr (Typed _ inn) -> inn
                _ -> recVal
              recArenaParams = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i t ->
                if isAdtTy t then Just i else Nothing
              ) recArgTys
              badParam = or $ Array.mapWithIndex (\i t -> not (Set.member i recArenaParams) && mentionsAdt t) recArgTys
              recReturnsAdt = isAdtTy recRetTy
              recRetRepr = repr recRetTy
              recRetIsTuple = recRetRepr == "std::rc::Rc<Purs_Data_Tuple::Tuple>" || recRetRepr == "std::rc::Rc<crate::Tuple>"
              recRetTup = case expect of
                ExpectTuple s0 s1 | recRetIsTuple && Set.member recNm (freeVariables body) -> Just (Tuple s0 s1)
                _ -> Nothing
              retOk = recReturnsAdt || isJust recRetTup || not (mentionsAdt recRetTy)
          in if recArity == 0 || badParam || not retOk then false
             else case extractAbsParams recArity recInner of
               Nothing -> false
               Just (Tuple rawPs recBody) ->
                 let ps = dedupArgs rawPs
                     lrInfo = { arity: recArity, arenaParamIdxs: recArenaParams, returnsArena: recReturnsAdt, retUnboxedTuple: if recReturnsAdt then Nothing else recRetTup }
                     localRecs' = Map.insert recNm lrInfo localRecs
                     recBound = Array.foldl (\b (Tuple p t) -> if p == "_" then b else Map.insert (sanitizeIdent p) t b) bound (Array.zip ps recArgTys)
                     recAdtVars = Array.foldl (\s (Tuple i p) ->
                       let sp = sanitizeIdent p
                       in if sp == "_" then s else if Set.member i recArenaParams then Set.insert sp s else Set.delete sp s
                     ) adtVars (Array.mapWithIndex Tuple ps)
                     recTupVars = Array.foldl (\m p -> Map.delete (sanitizeIdent p) m) tupVars ps
                     recExpect = case lrInfo.retUnboxedTuple of
                       Just (Tuple s0 s1) -> ExpectTuple s0 s1
                       Nothing -> if recReturnsAdt then ExpectAdt else ExpectNonAdt
                 in directSelfCallsOnly recNm recArity recBody
                   && directSelfCallsOnly recNm recArity body
                   && go localRecs' recBound recAdtVars recTupVars recExpect recBody
                   && go localRecs' (Map.insert recNm recTy bound) (Set.delete recNm adtVars) (Map.delete recNm tupVars) expect body
        _ -> false
    NeutralExpr (App fn argsNe) ->
      checkApp localRecs bound adtVars tupVars expect fn (NonEmptyArray.toArray argsNe)
    NeutralExpr (UncurriedApp fn argsArr) ->
      checkApp localRecs bound adtVars tupVars expect fn argsArr
    NeutralExpr (Abs _ _) ->
      isExpectNonAdt expect && closureIsIndependent adtVars tupVars e
    NeutralExpr (UncurriedAbs _ _) ->
      isExpectNonAdt expect && closureIsIndependent adtVars tupVars e
    NeutralExpr (UncurriedEffectAbs _ _) ->
      isExpectNonAdt expect && closureIsIndependent adtVars tupVars e
    _ -> false

  closureIsIndependent adtVars tupVars cloExpr =
    let fvs = freeVariables cloExpr
    in Set.isEmpty (Set.intersection fvs adtVars)
      && Set.isEmpty (Set.intersection fvs (Map.keys tupVars))
      && not (exprAllocatesAdt modNameStr adt arenaFns cloExpr)

  onlyTupleProjUses targetVar root = goU root
    where
    goU e@(NeutralExpr syn) =
      if not (Set.member targetVar (freeVariables e)) then true
      else case syn of
        Typed _ inn -> goU inn
        Syn.TypeApp inn _ -> goU inn
        Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ fIdx)
          | isTupleCtor mbM cn && (fIdx == 0 || fIdx == 1) && localVarName base == Just targetVar -> true
        Local mbI lv -> localIdentOf mbI lv /= targetVar
        Let mbI lv v b -> goU v && (localIdentOf mbI lv == targetVar || goU b)
        Abs ps b -> Array.any (\(Tuple m l) -> localIdentOf m l == targetVar) (NonEmptyArray.toArray ps) || goU b
        UncurriedAbs ps b -> Array.any (\(Tuple m l) -> localIdentOf m l == targetVar) ps || goU b
        UncurriedEffectAbs ps b -> Array.any (\(Tuple m l) -> localIdentOf m l == targetVar) ps || goU b
        LetRec _ bs b ->
          Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) (NonEmptyArray.toArray bs)
            || (Array.all (\(Tuple _ v) -> goU v) (NonEmptyArray.toArray bs) && goU b)
        _ -> Array.all goU (exprChildren e)

  checkApp localRecs bound adtVars tupVars expect fn argsArr =
    let m = Array.length argsArr
    in case localVarName fn >>= flip Map.lookup localRecs of
      Just lr | lr.arity == m ->
        let retOk = case expect, lr.retUnboxedTuple of
              ExpectTuple a0 a1, Just (Tuple b0 b1) -> a0 == b0 && a1 == b1
              ExpectAdt, Nothing -> lr.returnsArena
              ExpectNonAdt, Nothing -> not lr.returnsArena
              _, _ -> false
        in retOk && and (Array.mapWithIndex (\i a ->
          go localRecs bound adtVars tupVars (if Set.member i lr.arenaParamIdxs then ExpectAdt else ExpectNonAdt) a
        ) argsArr)
      _ ->
        if isEqTarget fn && m == 2 then
          isExpectNonAdt expect
            && Array.all (go localRecs bound adtVars tupVars ExpectAdt) argsArr
        else case directCallName modNameStr fn >>= flip Map.lookup arenaFns of
          Just sp | sp.arity == m ->
            let retOk = case expect, sp.unboxedRet of
                  ExpectTuple a0 a1, Just (UnboxedTuple t0 t1) -> a0 == isAdtTy t0 && a1 == isAdtTy t1
                  ExpectAdt, Nothing -> sp.returnsArena
                  ExpectNonAdt, Nothing -> not sp.returnsArena
                  _, _ -> false
            in retOk && and (Array.mapWithIndex (\i a ->
              go localRecs bound adtVars tupVars (if Set.member i sp.arenaParamIdxs then ExpectAdt else ExpectNonAdt) a
            ) argsArr)
          _ ->
            let callRetTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound (NeutralExpr (UncurriedApp fn argsArr))
            in isExpectNonAdt expect
              && not (mentionsAdt callRetTy)
              && go localRecs bound adtVars tupVars ExpectNonAdt fn
              && Array.all (go localRecs bound adtVars tupVars ExpectNonAdt) argsArr

exprAllocatesAdt :: String -> ArenaAdtSpec -> Map.Map String ArenaFnSpec -> NeutralExpr -> Boolean
exprAllocatesAdt modNameStr adt arenaFns = go
  where
  go e@(NeutralExpr syn) = case syn of
    CtorSaturated (Qualified mbM _) _ (ProperName tyNm) _ fs ->
      let mStr = case mbM of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> modNameStr
      in (mStr == modNameStr && sanitizeIdent tyNm == adt.rustEnumName && not (Array.null fs))
        || Array.any (\(Tuple _ v) -> go v) fs
    App fn args ->
      let fnHit = case directCallName modNameStr fn >>= flip Map.lookup arenaFns of
            Just sp -> sp.adtName == adt.rustEnumName && sp.allocates && NonEmptyArray.length args == sp.arity
            Nothing -> false
      in fnHit || go fn || Array.any go (NonEmptyArray.toArray args)
    UncurriedApp fn args ->
      let fnHit = case directCallName modNameStr fn >>= flip Map.lookup arenaFns of
            Just sp -> sp.adtName == adt.rustEnumName && sp.allocates && Array.length args == sp.arity
            Nothing -> false
      in fnHit || go fn || Array.any go args
    _ -> Array.any go (exprChildren e)

-- | Checks whether `pSan` (param `pIdx` of `fnNm`) can be passed as `&'__rc crate::<T>`
-- | in `<fnNm>__arena_rc_in`: every tail self-call must pass `pSan` or a `GetCtorField`
-- | chain rooted at `pSan` at `pIdx`, and no local `LetRec` may rebind or capture `pSan`
-- | as an arena value.
rcInSelfCallsSafe :: String -> ArenaAdtSpec -> String -> Int -> Int -> String -> NeutralExpr -> Boolean
rcInSelfCallsSafe modNameStr adt fnNm arity pIdx pSan = go true
  where
  isRootedAtP e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> localVarName e == Just pSan
    NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyNm) (Ident cn) _ fIdx)) ->
      let mStr = case mbM of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> modNameStr
          recSet = fromMaybe Set.empty (Map.lookup (sanitizeIdent cn) adt.recFieldMap)
      in mStr == modNameStr && sanitizeIdent tyNm == adt.rustEnumName && Set.member fIdx recSet && isRootedAtP base
    _ -> false
  go inTail e@(NeutralExpr syn) = case syn of
    Typed _ inn -> go inTail inn
    Syn.TypeApp inn _ -> go inTail inn
    Branch brs def ->
      Array.all (\(Pair c b) -> go false c && go inTail b) (NonEmptyArray.toArray brs) && go inTail def
    Let mbI lv v b ->
      let nm = localIdentOf mbI lv
      in go false v && (nm == pSan || go inTail b)
    LetRec _ bs b ->
      let bsArr = NonEmptyArray.toArray bs
      in not (Array.any (\(Tuple _ v) -> Set.member pSan (freeVariables v)) bsArr)
        && (Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == pSan) bsArr || go inTail b)
    App fn argsNe ->
      let args = NonEmptyArray.toArray argsNe
          isSelf = directCallName modNameStr fn == Just fnNm && Array.length args == arity
      in if isSelf && inTail then
           maybe false isRootedAtP (Array.index args pIdx)
             && Array.all (go false) args
         else Array.all (go false) args
    _ -> Array.all (go false) (exprChildren e)
