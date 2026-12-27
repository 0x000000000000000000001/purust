-- | Borrowing, owned-field transfers, direct-Effect functions, Int-ref scalarization, and slot mutation checks.
module Purust.CodeGen.Loop.Ownership
  ( borrowedReadVars
  , isBorrowableLocal
  , consumedConstructorSource
  , ownedFieldSources
  , rewriteOwnedFields
  , reuseTestedNullaries
  , computeDirectEffFns
  , computeModuleDirectEffFns
  , canScalarizeLocalIntRef
  , canScalarizeLocalScalarRef
  , canScalarizeLocalValRef
  , canDirectSlotMutate
  , onlyBorrowedRefPropUses
  , onlyBorrowedRefPropUsesInEff
  , FusedRegexMatchMode(..)
  , extractFusedRegexMatchFirstBranch
  , extractFusedRegexMatchFirstLenBranch
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup, BackendModule)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.Analysis.ShareNullaries (reuseNullaries)
import Purust.Analysis.OwnedFields (OwnedFields, fieldSources, projectionChain, rewriteFields)
import Purust.Opt.MapCowHelpers (isStandardMapReprIn)
import Purust.DataLayout (ValueEnums)
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Literal(..), Module(..), Prop(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (DirectEffFnInfo, FusedOptCall(..), LoopContext, ReuseContext)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, localVarName, sanitizeIdent, stArrElemType, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, dedupArgs, effectResultType, eqPureKeyExpr, exprSizeWithin, extractPartialPeekCall, extractStateValueBody, inferTypeExpr, isUnconvertedLocal, nullaryValue)
import Purust.CodeGen.Ir.Analysis (isEffectOrSTType, matchFusedOptCall, matchInlineEffectLetRec, tailRecEffectCall)
import Purust.CodeGen.Ir.Simplify (bodyMayThrowWith, inlineRefModifyCall)
import Purust.CodeGen.Array.Analysis (isGuaranteedEffectBody)
import Purust.CodeGen.Loop.EffBorrow (computeEffBorrowedRefParams)

-- Variables only borrowed by an index read: the accessor takes `&self`, so
-- the receiver must not be cloned. Only a plain variable reference qualifies;
-- a computed receiver is a temporary with nothing to keep alive.
borrowedReadVars :: NeutralExpr -> Set.Set String
borrowedReadVars e = case stripCodegenWrappers e of
  NeutralExpr (Local _ _) -> freeVariables e
  _ -> Set.empty

-- Native ADT reads borrow their Rc receiver. Representation-changing wrappers
-- and non-locals still need the normal ownership path when evaluating the base.
isBorrowableLocal :: (NeutralExpr -> String) -> NeutralExpr -> Boolean
isBorrowableLocal operandType operand =
  String.indexOf (Pattern "std::rc::Rc<") (operandType operand) == Just 0 && isUnconvertedLocal operandType operand

-- Reuse only a native local projected by the constructor being rebuilt, after
-- its last use. Non-local bases and representation conversions keep allocating.
consumedConstructorSource :: (NeutralExpr -> String) -> String -> String -> Set String -> Array NeutralExpr -> Maybe String
consumedConstructorSource operandType resultType ctorName alive fields =
  Array.head (Array.mapMaybe source (Array.concatMap projectionChain fields))
  where
  source (NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident projectedCtor) _ _)))
    | projectedCtor == ctorName
    , operandType base == resultType
    , isBorrowableLocal operandType base =
        Array.head (Array.filter (\name -> not (Set.member name alive))
          (Array.fromFoldable (freeVariables base)))
  source _ = Nothing

ownedFieldSources :: ValueEnums -> String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set String -> Array NeutralExpr -> Array OwnedFields
ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound alive =
  fieldSources operandType localName (\key -> map extractAllArgTypes (Map.lookup key aritiesMap)) sanitizeIdent currentMod alive
  where
  operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
  localName operand = if isBorrowableLocal operandType operand && not (isStandardMapReprIn aritiesMap currentMod (operandType operand))
    then Array.head (Array.fromFoldable (freeVariables operand)) else Nothing

rewriteOwnedFields :: ValueEnums -> String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> OwnedFields -> NeutralExpr -> Maybe NeutralExpr
rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound = rewriteFields operandType localName
  where
  operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
  localName operand = if isBorrowableLocal operandType operand && not (isStandardMapReprIn aritiesMap currentMod (operandType operand))
    then Array.head (Array.fromFoldable (freeVariables operand)) else Nothing

-- Only a positive tag test on a borrowed native local establishes this fact.
-- Matching a nullary expression in the body also proves the payload is empty.
reuseTestedNullaries :: ValueEnums -> String -> Set.Set String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> NeutralExpr -> NeutralExpr -> NeutralExpr
reuseTestedNullaries valueEnums currentMod nonRcVars aritiesMap globalClassFields bound cond body =
  case tested cond of
    Just { key, value } -> reuseNullaries
      (nullaryValue valueEnums currentMod aritiesMap globalClassFields bound)
      representation key value body
    Nothing -> body
  where
  representation value = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
  tested wrapped@(NeutralExpr (Typed _ inner))
    | representation wrapped == representation inner = tested inner
  tested (NeutralExpr (Syn.TypeApp inner _)) = tested inner
  tested (NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident ctor))) value)))
    | isBorrowableLocal representation value
    , fromMaybe true (map (\nm -> not (Set.member nm nonRcVars)) (localVarName value)) = Just { key: representation value <> "::" <> ctor, value }
  tested _ = Nothing

computeDirectEffFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Set.Set String
  -> Boolean
  -> Boolean
  -> Boolean
  -> Map.Map String DirectEffFnInfo
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String DirectEffFnInfo
computeDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields blockedNames hasStandardMap hasStandardListTypes hasStandardListMod externalDirectEffFns namedGroups =
  let
    hasLambdaOrRec (NeutralExpr syn) = case syn of
      Abs _ _ -> true
      UncurriedAbs _ _ -> true
      UncurriedEffectAbs _ _ -> true
      LetRec _ _ _ -> true
      _ -> Array.any hasLambdaOrRec (exprChildren (NeutralExpr syn))
    initial = Array.concatMap (\g ->
      Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let rawIdent = sanitizeIdent rawNm
            identName = modNameStr <> "_" <> rawIdent
            inferredTy = fromMaybe (inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty expr) (Map.lookup identName globalAritiesMap)
            argTypes = extractAllArgTypes inferredTy
            retType = extractFinalRetType inferredTy
            arity = Array.length argTypes
            innerExpr = case expr of
              NeutralExpr (Typed _ inner) -> inner
              _ -> expr
            hasOverride =
              (hasStandardMap && isJust (MapIntrinsics.overrideMapBinding rawIdent (Array.replicate arity "a")))
                || (hasStandardListTypes && isJust (ListIntrinsics.overrideListTypesBinding rawIdent (Array.replicate arity "a")))
                || (hasStandardListMod && isJust (ListIntrinsics.overrideListBinding rawIdent (Array.replicate arity "a")))
        in if rawIdent == "main"
              || arity < 1
              || arity > maxNativeFunctionArity
              || Set.member identName blockedNames
              || hasOverride
              || not (isEffectOrSTType retType)
              || codegenExprTypeWithValueEnums valueEnums modNameStr true retType /= "crate::UnknownType"
           then Nothing
           else case extractAbsParams arity innerExpr of
             Just (Tuple rawParams body) ->
               let deduped = map sanitizeIdent (dedupArgs rawParams)
                   canInline = not g.recursive
                     && exprSizeWithin 45 body
                     && not (hasLambdaOrRec body)
                     && Array.all (_ /= "_") deduped
                     && Array.length (Array.nub (map sanitizeIdent rawParams)) == Array.length rawParams
                     && Array.length (Array.nub deduped) == Array.length deduped
                   spec = if canInline then Just { params: deduped, body } else Nothing
                   canTailRecInline = not g.recursive
                     && exprSizeWithin 90 body
                     && Array.all (_ /= "_") deduped
                     && Array.length (Array.nub (map sanitizeIdent rawParams)) == Array.length rawParams
                     && Array.length (Array.nub deduped) == Array.length deduped
                   trSpec = if canTailRecInline then Just { params: deduped, body } else Nothing
               in Just { identName, argTypes, retType, params: deduped, body, isRec: g.recursive, inlineSpec: spec, tailRecSpec: trSpec }
             Nothing -> Nothing
      ) g.bindings
    ) namedGroups
    extArMap = map (\info -> Array.length info.argTypes) externalDirectEffFns
    extStSet = Set.fromFoldable $ Array.mapMaybe (\(Tuple k info) -> if info.isST then Just k else Nothing) (Map.toUnfoldable externalDirectEffFns :: Array (Tuple String DirectEffFnInfo))
    refineEff depth cands =
      if depth > 6 || Array.null cands then cands
      else
        let arMap = Map.union (Map.fromFoldable (map (\c -> Tuple c.identName (Array.length c.argTypes)) cands)) extArMap
            kept = Array.filter (\c -> isGuaranteedEffectBody modNameStr arMap c.body) cands
        in if Array.length kept == Array.length cands then kept else refineEff (depth + 1) kept
    valid = refineEff 0 initial
    refineST depth stSet =
      if depth > 6 || Set.isEmpty stSet then stSet
      else
        let allSt = Set.union stSet extStSet
            kept = Set.fromFoldable (Array.mapMaybe (\c ->
              if Set.member c.identName stSet && not (bodyMayThrowWith modNameStr allSt c.body)
                then Just c.identName
                else Nothing) valid)
        in if kept == stSet then stSet else refineST (depth + 1) kept
    initST = Set.fromFoldable (map _.identName valid)
    finalST = refineST 0 initST
    findIntRefParam c =
      if c.isRec || not (Set.member c.identName finalST) then Nothing
      else
        let initBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip c.params c.argTypes))
            tryIdx i = case Array.index c.params i, Array.index c.argTypes i of
              Just pNm, Just pTy
                | pNm /= "_"
                , codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == "crate::UnknownType" ->
                    if checkIntRefUsage modNameStr Map.empty globalAritiesMap globalClassFields initBound pNm true c.body == Just true then
                      Just { paramIdx: i, isST: true }
                    else if checkIntRefUsage modNameStr Map.empty globalAritiesMap globalClassFields initBound pNm false c.body == Just true then
                      Just { paramIdx: i, isST: false }
                    else Nothing
              _, _ -> Nothing
        in Array.findMap tryIdx (Array.range 0 (Array.length c.params - 1))
    borrowedMap = computeEffBorrowedRefParams valueEnums modNameStr externalDirectEffFns Map.empty Map.empty valid
  in Map.fromFoldable (map (\c ->
       Tuple c.identName
         { effName: c.identName <> "__eff", argTypes: c.argTypes, isST: Set.member c.identName finalST
         , inlineSpec: c.inlineSpec, tailRecSpec: c.tailRecSpec, intRefParam: findIntRefParam c
         , borrowedRefParams: fromMaybe Set.empty (Map.lookup c.identName borrowedMap)
         }) valid)

-- | Compute exported cross-module `__eff` companions for a module in topological order.
-- | Restricted to exported bindings outside native-overridden stdlib modules so every
-- | published entry matches an emitted `pub fn <name>__eff(...) -> crate::UnknownType`.
computeModuleDirectEffFns
  :: ValueEnums
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String DirectEffFnInfo
  -> Module Ann
  -> BackendModule
  -> Map.Map String DirectEffFnInfo
computeModuleDirectEffFns valueEnums globalAritiesMap globalClassFields externalDirectEffFns (Module coreFnMod) backendMod =
  let modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
  in if modNameStr == "Data_Map_Internal" || modNameStr == "Data_Map" || modNameStr == "Data_List_Types" || modNameStr == "Data_List" then Map.empty
     else
       let exportedNames = Set.fromFoldable (map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) coreFnMod.exports)
           found = computeDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields Set.empty false false false externalDirectEffFns backendMod.bindings
       in Map.filterKeys (\k -> Set.member k exportedNames && Map.member k globalAritiesMap && not (Map.member k externalDirectEffFns))
            (map (\info -> info { inlineSpec = Nothing, tailRecSpec = Nothing, intRefParam = Nothing }) found)

-- | Check whether every occurrence of `targetVar` in `rootExpr` is a non-escaping
-- | `Int` ref operation of kind `isST` (or a call to a direct-effect helper whose
-- | `intRefParam` accepts `&mut i64`). Returns `Just true` iff valid and used at
-- | least once, `Just false` if unused, `Nothing` if it escapes or uses non-Int.
checkIntRefUsage
  :: String
  -> Map String DirectEffFnInfo
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Boolean
  -> NeutralExpr
  -> Maybe Boolean
checkIntRefUsage = checkRefUsage (Just Int) false Map.empty Map.empty

checkRefUsage
  :: Maybe ExprType
  -> Boolean
  -> Map String ExprType
  -> Map String ExprType
  -> String
  -> Map String DirectEffFnInfo
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Boolean
  -> NeutralExpr
  -> Maybe Boolean
checkRefUsage mbScalarTy devMode initRefTys initArrElemTys currentMod directEffFns aritiesMap globalClassFields initBound targetVar isST = go Map.empty initRefTys initBound
  where
  isIntOnly = mbScalarTy == Just Int
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  isAllowedVal curB e =
    not (Set.member targetVar (freeVariables e))
      && case mbScalarTy of
        Just sTy ->
          let vTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB e)
          in vTy == sTy || vTy == Any
        Nothing -> true
  isIntModifyCb curB kind cb =
    isIntOnly && not (Set.member targetVar (freeVariables cb)) && case stripCodegenWrappers cb of
      NeutralExpr (Abs ps cbBody) | [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps ->
        let pNm = identOf mbId lvl
            b0 = if pNm == "_" then curB else Map.insert pNm Int curB
        in if kind == "modifyImpl" then
             case extractStateValueBody cbBody of
               Just sv ->
                 let b1 = Array.foldl (\acc l -> Map.insert l.name (inferTypeExpr currentMod aritiesMap globalClassFields acc l.val) acc) b0 sv.lets
                 in unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields b1 sv.stateExpr) == Int
                   && unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields b1 sv.valueExpr) == Int
               Nothing -> false
           else
             unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields b0 cbBody) == Int
      _ -> false
  stripEffNode e@(NeutralExpr syn) = case syn of
    Typed _ inner -> stripEffNode inner
    Syn.TypeApp inner _ -> stripEffNode inner
    EffectDefer inner -> stripEffNode inner
    UncurriedEffectAbs _ inner -> stripEffNode inner
    _ -> e
  stripEffCb e = case stripEffNode e of
    NeutralExpr (Abs ps inner) | NonEmptyArray.length ps == 1 -> inner
    other -> other
  extractContainerElemTy curB expr = case localVarName expr >>= flip Map.lookup initArrElemTys of
    Just et -> et
    Nothing -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB expr) of
      ADT _ _ ts -> fromMaybe Any (Array.last ts)
      _ -> Any
  extractNewRefInit v = case stripEffNode v of
    NeutralExpr (PrimEffect (EffectRefNew initE)) -> Just initE
    NeutralExpr (App fn args)
      | [ initE ] <- NonEmptyArray.toArray args
      , Just fnNm <- directCallName currentMod fn
      , fnNm == "Control_Monad_ST_Internal_new" || fnNm == "Effect_Ref_new" || fnNm == "Effect_Ref__new" -> Just initE
    _ -> Nothing
  extractEffBindTy refTys curB v =
    let rawT = effectResultType (inferTypeExpr currentMod aritiesMap globalClassFields curB v)
    in if unwrapType rawT /= Any then rawT
       else case extractPartialPeekCall currentMod (stripEffNode v) of
         Just pk -> extractContainerElemTy curB pk.arr
         Nothing ->
           let mbRef = case stripEffNode v of
                 NeutralExpr (PrimEffect (EffectRefRead r)) -> Just r
                 NeutralExpr (App fn args)
                   | [ r ] <- NonEmptyArray.toArray args
                   , Just fnNm <- directCallName currentMod fn
                   , fnNm == "Control_Monad_ST_Internal_read" || fnNm == "Effect_Ref_read" -> Just r
                 NeutralExpr (UncurriedEffectApp fn [ r ])
                   | Just fnNm <- directCallName currentMod fn
                   , fnNm == "Control_Monad_ST_Internal_read" || fnNm == "Effect_Ref_read" -> Just r
                 _ -> Nothing
           in case mbRef >>= localVarName of
             Just rNm | rNm == targetVar -> fromMaybe Any mbScalarTy
             Just rNm -> case Map.lookup rNm refTys of
               Just rt -> rt
               Nothing -> fromMaybe Any (Map.lookup rNm curB <#> \t -> case unwrapType t of
                 ADT _ _ ts -> fromMaybe Any (Array.last ts)
                 _ -> Any)
             Nothing -> Any
  peelLoopCb recMap refTys curB pTy e = case stripCodegenWrappers e of
    NeutralExpr (Abs ps cbBody) | [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps ->
      let pNm = identOf mbId lvl
      in if pNm == targetVar then Just false
         else go (Map.delete pNm recMap) (Map.delete pNm refTys) (if pNm == "_" then curB else Map.insert pNm pTy curB) (stripEffCb cbBody)
    _ -> Nothing
  go recMap refTys curB expr =
    if not (Set.member targetVar (freeVariables expr)) then Just false
    else case stripEffNode expr of
      NeutralExpr (PrimEffect (EffectRefRead ref))
        | isST && localVarName ref == Just targetVar -> Just true
      NeutralExpr (PrimEffect (EffectRefWrite ref v))
        | isST && localVarName ref == Just targetVar && isAllowedVal curB v -> Just true
      NeutralExpr (EffectBind mbId lvl v b) -> do
        uV <- go recMap refTys curB (stripEffCb v)
        let nm = identOf mbId lvl
        if nm == targetVar then pure uV
        else do
          let vTy = extractEffBindTy refTys curB v
              refTys' = case extractNewRefInit v of
                Just initE -> Map.insert nm (inferTypeExpr currentMod aritiesMap globalClassFields curB initE) refTys
                Nothing -> Map.delete nm refTys
          uB <- go (Map.delete nm recMap) refTys' (Map.insert nm vTy curB) b
          pure (uV || uB)
      NeutralExpr (Let mbId lvl v b) ->
        let nm = identOf mbId lvl
        in if Set.member targetVar (freeVariables v) then
             -- Allow non-escaping local effect bindings and tailRecM step closures.
             case stripEffNode b of
               NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                 | localVarName (stripEffNode ebVal) == Just nm
                 , not (Set.member nm (freeVariables ebCont)) ->
                     go recMap refTys curB (NeutralExpr (EffectBind ebMbId ebLvl v ebCont))
               other
                 | localVarName other == Just nm -> go recMap refTys curB v
               NeutralExpr (App fn args) ->
                 let argsArr = NonEmptyArray.toArray args
                 in case tailRecEffectCall currentMod fn argsArr of
                   Just tr
                     | localVarName tr.callback == Just nm
                     , not (Set.member targetVar (freeVariables tr.seed)) ->
                         go recMap refTys curB (NeutralExpr (App fn (map (\a -> if localVarName a == Just nm then v else a) args)))
                   _ -> Nothing
               _ -> Nothing
           else if nm == targetVar then Just false
           else go (Map.delete nm recMap) (Map.delete nm refTys) (Map.insert nm (inferTypeExpr currentMod aritiesMap globalClassFields curB v) curB) b
      NeutralExpr (LetRec _ binds b) ->
        let bindsArr = NonEmptyArray.toArray binds
            bindNames = map (\(Tuple (Ident n) _) -> sanitizeIdent n) bindsArr
        in if Array.all (\(Tuple _ v) -> not (Set.member targetVar (freeVariables v))) bindsArr then
             if Array.elem targetVar bindNames then Just false
             else go (Array.foldl (flip Map.delete) recMap bindNames) (Array.foldl (flip Map.delete) refTys bindNames) curB b
           else if devMode then Nothing
           else case bindsArr of
             [ Tuple (Ident _) val ] ->
               let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curB val
               in case matchInlineEffectLetRec currentMod valTy bindsArr b of
                 Nothing -> Nothing
                 Just info -> do
                   let recMap' = Map.insert info.name (Array.length info.params) recMap
                       rhsRefTys = Array.foldl (flip Map.delete) (Map.delete info.name refTys) info.params
                       rhsBound = Array.foldl (\m (Tuple p ty) -> if p == "_" then m else Map.insert p ty m) curB (Array.zip info.params info.argTypes)
                   uRhs <- if info.name == targetVar || Array.elem targetVar info.params then Just false else go recMap' rhsRefTys rhsBound info.rhsBody
                   uBody <- if info.name == targetVar then Just false else go recMap' (Map.delete info.name refTys) curB b
                   pure (uRhs || uBody)
             _ -> Nothing
      NeutralExpr (Branch bs def) ->
        let bsArr = NonEmptyArray.toArray bs
        in if Array.any (\(Pair c _) -> Set.member targetVar (freeVariables c)) bsArr then Nothing
           else do
             us <- traverse (\(Pair _ arm) -> go recMap refTys curB arm) bsArr
             ud <- go recMap refTys curB def
             pure (ud || Array.any identity us)
      NeutralExpr (App fn args) ->
        let argsArr = NonEmptyArray.toArray args
        in case directCallName currentMod fn, argsArr of
          Just "Control_Monad_ST_Internal_read", [ r ]
            | isST && localVarName r == Just targetVar -> Just true
          Just "Effect_Ref_read", [ r ]
            | not isST && localVarName r == Just targetVar -> Just true
          Just "Control_Monad_ST_Internal_write", [ v, r ]
            | isST && localVarName r == Just targetVar && isAllowedVal curB v -> Just true
          Just "Effect_Ref_write", [ v, r ]
            | not isST && localVarName r == Just targetVar && isAllowedVal curB v -> Just true
          Just wNm, [ condE, bodyE ]
            | wNm == "Control_Monad_ST_Internal_while" || wNm == "Effect_whileE" -> do
                uC <- go recMap refTys curB (stripEffCb condE)
                uB <- go recMap refTys curB (stripEffCb bodyE)
                pure (uC || uB)
          Just "Effect_untilE", [ condE ] -> go recMap refTys curB (stripEffCb condE)
          Just fNm, [ loE, hiE, bodyE ]
            | (fNm == "Control_Monad_ST_Internal_for" || fNm == "Effect_forE")
            , not (Set.member targetVar (freeVariables loE))
            , not (Set.member targetVar (freeVariables hiE)) ->
                peelLoopCb recMap refTys curB Int bodyE
          Just feNm, [ arrE, bodyE ]
            | (feNm == "Control_Monad_ST_Internal_foreach" || feNm == "Effect_foreachE")
            , not (Set.member targetVar (freeVariables arrE)) ->
                peelLoopCb recMap refTys curB Any bodyE
          _, _ -> case inlineRefModifyCall currentMod fn argsArr of
            Just ms
              | String.contains (Pattern "Control_Monad_ST_Internal_") ms.fnPrefix == isST
              , localVarName ms.ref == Just targetVar
              , isIntModifyCb curB ms.kind ms.cb -> Just true
            _ -> case tailRecEffectCall currentMod fn argsArr of
              Just tr | not (Set.member targetVar (freeVariables tr.seed)) ->
                let peelCb b e = case stripCodegenWrappers e of
                      NeutralExpr (Abs ps cbBody) | [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps ->
                        let pNm = identOf mbId lvl
                        in if pNm == targetVar then Just false
                           else
                             let initTy = inferTypeExpr currentMod aritiesMap globalClassFields curB tr.seed
                                 b' = if pNm == "_" then b else Map.insert pNm initTy b
                             in go Map.empty (Map.delete pNm refTys) b' (stripEffCb cbBody)
                      NeutralExpr (Let mbId lvl v rest)
                        | not (Set.member targetVar (freeVariables v)) ->
                            let lNm = identOf mbId lvl
                            in if lNm == targetVar then Just false
                               else peelCb (Map.insert lNm (inferTypeExpr currentMod aritiesMap globalClassFields b v) b) rest
                      _ -> Nothing
                in peelCb curB tr.callback
              _ -> case localVarName fn >>= flip Map.lookup recMap of
                Just arity
                  | Array.length argsArr == arity
                  , Array.all (\a -> not (Set.member targetVar (freeVariables a))) argsArr -> Just false
                _ -> case directCallName currentMod fn >>= \nm -> Map.lookup nm directEffFns of
                  Just effInfo
                    | isIntOnly
                    , Just irp <- effInfo.intRefParam
                    , irp.isST == isST
                    , Array.length argsArr == Array.length effInfo.argTypes
                    , (Array.index argsArr irp.paramIdx >>= localVarName) == Just targetVar
                    , Array.all (\(Tuple i a) -> i == irp.paramIdx || not (Set.member targetVar (freeVariables a))) (Array.mapWithIndex Tuple argsArr) ->
                        Just true
                  _ -> Nothing
      NeutralExpr (UncurriedApp fn args) ->
        case localVarName fn >>= flip Map.lookup recMap of
          Just arity
            | Array.length args == arity
            , Array.all (\a -> not (Set.member targetVar (freeVariables a))) args -> Just false
          _ -> Nothing
      _ -> Nothing

seedRefTys :: ReuseContext -> Map String ExprType
seedRefTys rc = Map.union (map (const Int) rc.intRefVars) (Map.mapMaybe _.scalarTy rc.valRefVars)

seedArrElemTys :: ReuseContext -> Map String ExprType
seedArrElemTys rc = map (\st -> stArrElemType st.elemKind) rc.intSTArrVars

canScalarizeLocalIntRef :: String -> ReuseContext -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> String -> Boolean -> NeutralExpr -> Boolean
canScalarizeLocalIntRef currentMod reuseContext aritiesMap globalClassFields bound targetVar isST body =
  targetVar /= "_" && isJust (checkRefUsage (Just Int) reuseContext.devMode (seedRefTys reuseContext) (seedArrElemTys reuseContext) currentMod reuseContext.directEffFns aritiesMap globalClassFields bound targetVar isST body)

canScalarizeLocalScalarRef :: String -> ReuseContext -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> String -> Boolean -> ExprType -> NeutralExpr -> Boolean
canScalarizeLocalScalarRef currentMod reuseContext aritiesMap globalClassFields bound targetVar isST scalarTy body =
  targetVar /= "_" && (scalarTy == Boolean || scalarTy == Number || scalarTy == Char)
    && isJust (checkRefUsage (Just scalarTy) reuseContext.devMode (seedRefTys reuseContext) (seedArrElemTys reuseContext) currentMod reuseContext.directEffFns aritiesMap globalClassFields bound targetVar isST body)

canScalarizeLocalValRef :: String -> ReuseContext -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> String -> Boolean -> NeutralExpr -> Boolean
canScalarizeLocalValRef currentMod reuseContext aritiesMap globalClassFields bound targetVar isST body =
  targetVar /= "_" && isJust (checkRefUsage Nothing reuseContext.devMode (seedRefTys reuseContext) (seedArrElemTys reuseContext) currentMod reuseContext.directEffFns aritiesMap globalClassFields bound targetVar isST body)

-- Replace a non-escaping static record state in `tailRecM` with stack-local
-- scalar variables so iterations never allocate/drop a heap record.

canDirectSlotMutate :: String -> Maybe LoopContext -> String -> NeutralExpr -> String -> Set.Set String -> NeutralExpr -> Boolean
canDirectSlotMutate currentMod mbLoop arrNm idxExpr targetVar allowedFields = walk
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  extractPoke e = case stripCodegenWrappers e of
    NeutralExpr (EffectDefer inner) -> extractPoke inner
    NeutralExpr (EffectBind _ _ inner (NeutralExpr (EffectPure _))) -> extractPoke inner
    NeutralExpr (EffectBind _ _ inner (NeutralExpr (Typed _ (NeutralExpr (EffectPure _))))) -> extractPoke inner
    NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
      Just "Data_Array_ST_poke", [ iE, vE, aE ] -> Just { idxE: iE, valE: vE, arrE: aE }
      _, _ -> Nothing
    NeutralExpr (UncurriedEffectApp fn args) -> case directCallName currentMod fn, args of
      Just "Data_Array_ST_pokeImpl", [ iE, vE, aE ] -> Just { idxE: iE, valE: vE, arrE: aE }
      _, _ -> Nothing
    _ -> Nothing
  okTailOnlyArr e =
    if not (Set.member arrNm (freeVariables e)) then true
    else case stripCodegenWrappers e of
      NeutralExpr (EffectPure inner) -> okTailOnlyArr inner
      NeutralExpr (App fn args) -> case mbLoop of
        Just l
          | l.tco
          , (directCallName currentMod fn == Just l.name || localVarName fn == Just l.name)
          , argsArr <- NonEmptyArray.toArray args
          , Array.length argsArr == Array.length l.params ->
              Array.all (\(Tuple pNm arg) ->
                if pNm == arrNm then localVarName arg == Just arrNm
                else not (Set.member arrNm (freeVariables arg))
              ) (Array.zip l.params argsArr)
        _ -> false
      NeutralExpr (Branch bs def) ->
        Array.all (\(Pair c b) -> not (Set.member arrNm (freeVariables c)) && okTailOnlyArr b) (NonEmptyArray.toArray bs)
          && okTailOnlyArr def
      NeutralExpr (Let mbId lvl v b) ->
        not (Set.member arrNm (freeVariables v))
          && identOf mbId lvl /= arrNm
          && okTailOnlyArr b
      _ -> false
  safeRead e =
    not (Set.member arrNm (freeVariables e))
      && onlyBorrowedRefPropUses targetVar e
      && allDirectRecPropsValid targetVar allowedFields e
  walk e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl v b) ->
      let nm = identOf mbId lvl
      in safeRead v && nm /= targetVar && nm /= arrNm && walk b
    NeutralExpr (EffectBind mbId lvl act cont) ->
      let nm = identOf mbId lvl
      in if nm == targetVar || nm == arrNm then false
         else case extractPoke act of
           Just pk
             | localVarName pk.arrE == Just arrNm
             , eqPureKeyExpr pk.idxE idxExpr
             , NeutralExpr (Update baseE props) <- stripCodegenWrappers pk.valE
             , localVarName baseE == Just targetVar ->
                 let updKeys = Set.fromFoldable (map (\(Prop k _) -> k) props)
                 in Array.all (\(Prop k v) -> Set.member k allowedFields && safeRead v) props
                      && onlyBorrowedRefPropUses targetVar cont
                      && allDirectRecPropsValid targetVar (Set.difference allowedFields updKeys) cont
                      && okTailOnlyArr cont
           _ -> safeRead act && walk cont
    _ -> false

onlyBorrowedRefPropUses :: String -> NeutralExpr -> Boolean
onlyBorrowedRefPropUses = onlyBorrowedRefPropUsesInEff false

onlyBorrowedRefPropUsesInEff :: Boolean -> String -> NeutralExpr -> Boolean
onlyBorrowedRefPropUsesInEff initEff targetVar = go initEff
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go inEff e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inEff inner
    Syn.TypeApp inner _ -> go inEff inner
    Accessor base (GetProp _) | localVarName base == Just targetVar -> true
    Local mbId lvl -> identOf mbId lvl /= targetVar
    EffectDefer _ -> not (exprMentionsVar targetVar e)
    Branch alts def ->
      Array.all (\(Pair c a) -> go false c && go inEff a) (NonEmptyArray.toArray alts) && go inEff def
    Let mbId lvl v b -> go false v && (identOf mbId lvl == targetVar || go inEff b)
    EffectBind mbId lvl v b ->
      if inEff then go true v && (identOf mbId lvl == targetVar || go true b)
      else not (exprMentionsVar targetVar e)
    EffectPure v ->
      if inEff then go false v else not (exprMentionsVar targetVar e)
    PrimEffect _ ->
      if inEff then Array.all (go false) (exprChildren e) else not (exprMentionsVar targetVar e)
    Abs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) (NonEmptyArray.toArray ps) then true
      else not (exprMentionsVar targetVar e)
    UncurriedAbs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    UncurriedEffectAbs ps _ ->
      if Array.any (\(Tuple m l) -> identOf m l == targetVar) ps then true
      else not (exprMentionsVar targetVar e)
    LetRec _ _ _ -> not (exprMentionsVar targetVar e)
    _ -> Array.all (go false) (exprChildren e)

data FusedRegexMatchMode
  = FusedRegexMatchLen
  | FusedRegexMatchStr

-- | Match `case Regex.match re s of Just arr -> case fromJust (head arr) of Just tok -> ...; ...`
-- | (supporting both 1-arm + fallback and 2-arm branches).
-- | When `tok` is only used via `Data.String.CodeUnits.length`, rewrites to `FusedRegexMatchLen`
-- | (`Data_String_Regex_match_first_len`); otherwise rewrites `tok` directly to an unboxed `String`
-- | via `FusedRegexMatchStr` (`Data_String_Regex_match_first_str_ref`), eliminating the intermediate
-- | `Maybe (NonEmptyArray (Maybe String))` wrapper allocations.
extractFusedRegexMatchFirstBranch
  :: String
  -> String
  -> String
  -> String
  -> NeutralExpr
  -> Maybe { mode :: FusedRegexMatchMode, justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedRegexMatchFirstBranch currentMod targetName lenVar strVar body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    matchIsTag varNm ctorNm cond = case stripCodegenWrappers cond of
      NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
        | cn == ctorNm && localVarName scrut == Just varNm -> true
      _ -> false
    isJustFieldOf varNm e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
        | localVarName base == Just varNm -> true
      _ -> false
    isZeroInt e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt 0)) -> true
      _ -> false
    isIndex0Of varNm e = case matchFusedOptCall currentMod e of
      Just (OptArrayIndex arrArg idxArg) -> isJustFieldOf varNm arrArg && isZeroInt idxArg
      _ -> case stripCodegenWrappers e of
        NeutralExpr (App fn args) -> case directCallName currentMod fn, NonEmptyArray.toArray args of
          Just "Data_Array_head", [ arrArg ] -> isJustFieldOf varNm arrArg
          Just "Data_Array_index", [ arrArg, idxArg ] -> isJustFieldOf varNm arrArg && isZeroInt idxArg
          Just "Data_Array__index", [ jArg, nArg, arrArg, idxArg ] ->
            directCallName currentMod jArg == Just "Data_Maybe_Just"
              && directCallName currentMod nArg == Just "Data_Maybe_Nothing"
              && isJustFieldOf varNm arrArg && isZeroInt idxArg
          _, _ -> false
        _ -> false
    isFailExpr e = case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> true
      _ -> false
    isUnwrapJustBranch ixNm e = case stripCodegenWrappers e of
      NeutralExpr (Branch pairs def) | isFailExpr def ->
        case NonEmptyArray.toArray pairs of
          [ Pair c1 a1 ] -> matchIsTag ixNm "Just" c1 && isJustFieldOf ixNm a1
          [ Pair c1 a1, Pair c2 a2 ] ->
            (matchIsTag ixNm "Just" c1 && isJustFieldOf ixNm a1 && matchIsTag ixNm "Nothing" c2 && isFailExpr a2)
              || (matchIsTag ixNm "Nothing" c1 && isFailExpr a1 && matchIsTag ixNm "Just" c2 && isJustFieldOf ixNm a2)
          _ -> false
      _ -> false
    isFromJustHeadOf varNm e = case stripCodegenWrappers e of
      NeutralExpr (App fjFn fjArgs)
        | directCallName currentMod fjFn == Just "Data_Maybe_fromJust"
        , [ _, hdCall ] <- NonEmptyArray.toArray fjArgs ->
            isIndex0Of varNm hdCall
      NeutralExpr (Let ixMbId ixLvl ixVal ixBody)
        | isIndex0Of varNm ixVal
        , isUnwrapJustBranch (identOf ixMbId ixLvl) ixBody -> true
      _ -> false
    lenLocal = NeutralExpr (Typed Int (NeutralExpr (Local (Just (Ident lenVar)) (Level (-942)))))
    strLocal = NeutralExpr (Typed String (NeutralExpr (Local (Just (Ident strVar)) (Level (-943)))))
    rewriteWith matchSpecial tokVar = go
      where
      go e@(NeutralExpr syn) = case matchSpecial tokVar e of
        Just replacement -> Just replacement
        Nothing -> case syn of
          Typed ty inner -> map (\i' -> NeutralExpr (Typed ty i')) (go inner)
          Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (go inner)
          Local mbId lvl -> if identOf mbId lvl == tokVar then Nothing else Just e
          Var _ -> Just e
          CtorDef _ _ _ _ -> Just e
          PrimUndefined -> Just e
          Fail _ -> Just e
          Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse go xs)
          Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (go v)) ps)
          Lit _ -> Just e
          Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (go base)
          Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> go base <*> traverse (\(Prop k v) -> map (Prop k) (go v)) ps
          App fn args -> (\f' as' -> NeutralExpr (App f' as')) <$> go fn <*> traverse go args
          UncurriedApp fn args -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> go fn <*> traverse go args
          UncurriedEffectApp fn args -> (\f' as' -> NeutralExpr (UncurriedEffectApp f' as')) <$> go fn <*> traverse go args
          PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (go a)
          PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> go a <*> go b
          CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (go v)) fs)
          Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) pairs <*> go def
          Let mbId lvl v b ->
            let nm = identOf mbId lvl
            in if nm == tokVar then map (\v' -> NeutralExpr (Let mbId lvl v' b)) (go v)
               else (\v' b' -> NeutralExpr (Let mbId lvl v' b')) <$> go v <*> go b
          _ -> if Set.member tokVar (freeVariables e) then Nothing else Just e
    matchTokLen tokVar e = case stripCodegenWrappers e of
      NeutralExpr (App lFn lArgs)
        | directCallName currentMod lFn == Just "Data_String_CodeUnits_length"
        , [ tokArg ] <- NonEmptyArray.toArray lArgs
        , isJustFieldOf tokVar tokArg -> Just lenLocal
      NeutralExpr (UncurriedApp lFn lArgs)
        | directCallName currentMod lFn == Just "Data_String_CodeUnits_length"
        , [ tokArg ] <- lArgs
        , isJustFieldOf tokVar tokArg -> Just lenLocal
      _ -> Nothing
    matchTokStr tokVar e =
      if isJustFieldOf tokVar e then Just strLocal else Nothing
    rewriteTok tokVar arm =
      case rewriteWith matchTokLen tokVar arm of
        Just j' -> Just { mode: FusedRegexMatchLen, justArm: j' }
        Nothing -> map (\j' -> { mode: FusedRegexMatchStr, justArm: j' }) (rewriteWith matchTokStr tokVar arm)
    -- `Regex.match` always produces `Just fullMatch` at index 0 whenever the outer match is `Just`,
    -- so any inner `Nothing` / fallback arm on `head arr` is unreachable.
    matchTokBranch hNm hBody = case stripCodegenWrappers hBody of
      NeutralExpr (Branch pairs _) ->
        case Array.uncons (NonEmptyArray.toArray pairs) of
          Just { head: Pair c1 a1, tail: rest }
            | matchIsTag hNm "Just" c1 -> rewriteTok hNm a1
            | matchIsTag hNm "Nothing" c1
            , [ Pair c2 a2 ] <- rest
            , matchIsTag hNm "Just" c2 -> rewriteTok hNm a2
          _ -> Nothing
      _ -> Nothing
    matchInnerJustArm justArm = case stripCodegenWrappers justArm of
      NeutralExpr (Let hMbId hLvl hVal hBody)
        | isFromJustHeadOf targetName hVal
        , not (Set.member targetName (freeVariables hBody)) ->
            matchTokBranch (identOf hMbId hLvl) hBody
      NeutralExpr (Let ixMbId ixLvl ixVal ixBody)
        | isIndex0Of targetName ixVal
        , not (Set.member targetName (freeVariables ixBody)) ->
            let ixNm = identOf ixMbId ixLvl
            in case stripCodegenWrappers ixBody of
              NeutralExpr (Let hMbId hLvl hVal hBody)
                | isUnwrapJustBranch ixNm hVal
                , not (Set.member ixNm (freeVariables hBody)) ->
                    matchTokBranch (identOf hMbId hLvl) hBody
              _ -> Nothing
      _ -> Nothing
    freeInPairs = Array.any (\(Pair c b) -> Set.member targetName (freeVariables c) || Set.member targetName (freeVariables b))
  in case stripCodegenWrappers body of
    NeutralExpr (Branch pairs def) ->
      case Array.uncons (NonEmptyArray.toArray pairs) of
        Just { head: Pair c1 a1, tail: rest }
          | matchIsTag targetName "Just" c1 ->
              case rest of
                [] | not (Set.member targetName (freeVariables def)) ->
                  map (\r -> { mode: r.mode, justArm: r.justArm, nothingArm: def }) (matchInnerJustArm a1)
                [ Pair c2 a2 ]
                  | matchIsTag targetName "Nothing" c2
                  , not (Set.member targetName (freeVariables a2))
                  , not (Set.member targetName (freeVariables def)) ->
                      map (\r -> { mode: r.mode, justArm: r.justArm, nothingArm: a2 }) (matchInnerJustArm a1)
                _ | not (freeInPairs rest) && not (Set.member targetName (freeVariables def)) ->
                  case NonEmptyArray.fromArray rest of
                    Just restNe ->
                      map (\r -> { mode: r.mode, justArm: r.justArm, nothingArm: NeutralExpr (Branch restNe def) }) (matchInnerJustArm a1)
                    Nothing -> Nothing
                _ -> Nothing
          | matchIsTag targetName "Nothing" c1
          , [ Pair c2 a2 ] <- rest
          , matchIsTag targetName "Just" c2
          , not (Set.member targetName (freeVariables a1))
          , not (Set.member targetName (freeVariables def)) ->
              map (\r -> { mode: r.mode, justArm: r.justArm, nothingArm: a1 }) (matchInnerJustArm a2)
        _ -> Nothing
    _ -> Nothing

extractFusedRegexMatchFirstLenBranch
  :: String
  -> String
  -> String
  -> NeutralExpr
  -> Maybe { justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedRegexMatchFirstLenBranch currentMod targetName lenVar body =
  case extractFusedRegexMatchFirstBranch currentMod targetName lenVar ("__purust_re_str_" <> targetName) body of
    Just r -> case r.mode of
      FusedRegexMatchLen -> Just { justArm: r.justArm, nothingArm: r.nothingArm }
      FusedRegexMatchStr -> Nothing
    Nothing -> Nothing
