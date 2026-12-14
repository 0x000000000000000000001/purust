-- | General array-producer and linear vector-accumulator analyses:
-- | constant char arrays, callback-deforestable string array producers,
-- | snoc-only linear Vec accumulators, and borrow-safe array indexing checks.
module Purust.Opt.LoopVecOpt
  ( computeConstCharArrays
  , isArrayPushProducer
  , computeRoStrMapForeachStrFns
  , matchArraySnoc
  , isSnocVecField
  , onlyBorrowingArrayReads
  , extractArrayElemTy
  , analyzeSnocVecParams
  , analyzeSnocStrParams
  , isSnocStrRetBody
  , analyzeStackStrAccParams
  , matchStackStrAppend
  , exprCallsCharAt
  , analyzeWorklistTupleParams
  , matchTupleCtor
  , worklistSlotRustType
  , worklistSlotExprType
  , worklistSlotFromValue
  , worklistVecRustType
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, extractFoldStep2, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), WorklistSlotKind(..), WorklistTupleParam)
import Purust.DataLayout (ValueEnums)

computeConstCharArrays
  :: forall r
   . String
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map String (Array Char)
computeConstCharArrays modNameStr groups =
  Map.fromFoldable $ Array.concatMap (\g ->
    if g.recursive then []
    else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
      case stripCodegenWrappers bExpr of
        NeutralExpr (Lit (LitArray xs)) | not (Array.null xs) && Array.length xs <= 64 -> do
          chars <- traverse (\x -> case stripCodegenWrappers x of
            NeutralExpr (Lit (LitChar c)) -> Just c
            _ -> Nothing) xs
          pure (Tuple (modNameStr <> "_" <> sanitizeIdent rawNm) chars)
        _ -> Nothing
    ) g.bindings
  ) groups

isArrayPushProducer :: String -> NeutralExpr -> Boolean
isArrayPushProducer currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (App aFn aArgs) -> case arrayIntrinsicCall currentMod false aFn (NonEmptyArray.toArray aArgs) of
    Just (MapArray _) -> true
    Just (FilterArray _) -> true
    Just (MapMaybeArray _) -> true
    Just (ArrayBindArray _) -> true
    _ -> false
  NeutralExpr (UncurriedApp aFn aArgs) -> case arrayIntrinsicCall currentMod false aFn aArgs of
    Just (MapArray _) -> true
    Just (FilterArray _) -> true
    Just (MapMaybeArray _) -> true
    Just (ArrayBindArray _) -> true
    _ -> false
  NeutralExpr (Let _ _ _ b) -> isArrayPushProducer currentMod b
  NeutralExpr (Branch bs def) ->
    Array.all (\(Pair _ b) -> isArrayPushProducer currentMod b) (NonEmptyArray.toArray bs)
      && isArrayPushProducer currentMod def
  _ -> false

extractArrayElemTy :: ExprType -> Maybe ExprType
extractArrayElemTy ty = case unwrapType ty of
  Array el -> Just (unwrapType el)
  CoreFn.TypeApp f [ el ] -> case unwrapType f of
    Array _ -> Just (unwrapType el)
    _ -> Nothing
  _ -> Nothing

computeRoStrMapForeachStrFns
  :: forall r
   . String
  -> Map String { paramIdx :: Int, arity :: Int }
  -> Map String ExprType
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Set String
computeRoStrMapForeachStrFns modNameStr roStrMapFns aritiesMap groups =
  Set.fromFoldable $ Array.concatMap (\g ->
    if g.recursive then []
    else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) -> do
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
      guard (Map.member identName roStrMapFns)
      fnTy <- Map.lookup identName aritiesMap
      let argTypes = extractAllArgTypes fnTy
          retType = extractFinalRetType fnTy
      guard (extractArrayElemTy retType == Just String)
      Tuple _ body <- extractAbsParams (Array.length argTypes) bExpr
      guard (isArrayPushProducer modNameStr body)
      pure identName
    ) g.bindings
  ) groups

matchArraySnoc :: String -> String -> NeutralExpr -> Maybe NeutralExpr
matchArraySnoc currentMod targetVar expr = case stripCodegenWrappers expr of
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_snoc"
    , [ arrE, elE ] <- NonEmptyArray.toArray args
    , localVarName arrE == Just targetVar
    , not (Set.member targetVar (freeVariables elE)) -> Just elE
  NeutralExpr (UncurriedApp fn [ arrE, elE ])
    | directCallName currentMod fn == Just "Data_Array_snoc"
    , localVarName arrE == Just targetVar
    , not (Set.member targetVar (freeVariables elE)) -> Just elE
  _ -> Nothing

isSnocVecField :: String -> String -> String -> NeutralExpr -> Boolean
isSnocVecField currentMod fieldKey fieldVar rwStep =
  let res = checkLeaf rwStep
  in res.ok && res.sawSnoc
  where
  identOf mbId lvl = case mbId of
    Just (Ident s) -> sanitizeIdent s
    Nothing -> "lvl_" <> show (unwrap lvl)
  noVar e = not (Set.member fieldVar (freeVariables e))
  checkLeaf e = case stripCodegenWrappers e of
    NeutralExpr (Fail _) -> { ok: true, sawSnoc: false }
    NeutralExpr (Local _ _) -> { ok: true, sawSnoc: false }
    NeutralExpr (Lit (LitRecord outProps)) ->
      Array.foldl (\acc (Prop k v) ->
        if not acc.ok then acc
        else if k == fieldKey then
          if localVarName v == Just fieldVar then acc
          else if isJust (matchArraySnoc currentMod fieldVar v) then acc { sawSnoc = true }
          else { ok: false, sawSnoc: false }
        else if noVar v then acc
        else { ok: false, sawSnoc: false }
      ) { ok: true, sawSnoc: false } outProps
    NeutralExpr (Branch pairs def) ->
      let psOk = Array.all (\(Pair c _) -> noVar c) (NonEmptyArray.toArray pairs)
          armRes = Array.snoc (map (\(Pair _ b) -> checkLeaf b) (NonEmptyArray.toArray pairs)) (checkLeaf def)
      in { ok: psOk && Array.all _.ok armRes, sawSnoc: Array.any _.sawSnoc armRes }
    NeutralExpr (Let mbId lvl v b) ->
      if not (noVar v) then { ok: false, sawSnoc: false }
      else if identOf mbId lvl == fieldVar then { ok: true, sawSnoc: false }
      else checkLeaf b
    NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
      Just (FoldArray r) | noVar r.arr -> checkFoldFn r.fn
      _ -> { ok: false, sawSnoc: false }
    NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
      Just (FoldArray r) | noVar r.arr -> checkFoldFn r.fn
      _ -> { ok: false, sawSnoc: false }
    _ -> { ok: false, sawSnoc: false }
  checkFoldFn fExpr = case extractFoldStep2 fExpr of
    Just (Tuple pNames b) ->
      if Array.elem fieldVar pNames then { ok: true, sawSnoc: false }
      else checkLeaf b
    Nothing -> { ok: false, sawSnoc: false }

onlyBorrowingArrayReads :: String -> String -> NeutralExpr -> Boolean
onlyBorrowingArrayReads currentMod arrNm expr = go expr
  where
  identOf mbId lvl = case mbId of
    Just (Ident s) -> sanitizeIdent s
    Nothing -> "lvl_" <> show (unwrap lvl)
  go e =
    if not (Set.member arrNm (freeVariables e)) then true
    else case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op1 OpArrayLength a)) | localVarName a == Just arrNm -> true
      NeutralExpr (UncurriedApp fn [ _, _, a, i ])
        | directCallName currentMod fn == Just "Data_Array_indexImpl"
        , localVarName a == Just arrNm -> go i
      NeutralExpr (App fn args)
        | directCallName currentMod fn == Just "Data_Array_indexImpl"
        , [ _, _, a, i ] <- NonEmptyArray.toArray args
        , localVarName a == Just arrNm -> go i
      NeutralExpr (App fn args)
        | directCallName currentMod fn == Just "Data_Array_index"
        , [ a, i ] <- NonEmptyArray.toArray args
        , localVarName a == Just arrNm -> go i
      NeutralExpr (Local mbId lvl) -> identOf mbId lvl /= arrNm
      NeutralExpr (Let mbId lvl v b) ->
        go v && (identOf mbId lvl == arrNm || go b)
      NeutralExpr (Abs _ _) -> false
      NeutralExpr (UncurriedAbs _ _) -> false
      NeutralExpr (UncurriedEffectAbs _ _) -> false
      NeutralExpr (LetRec _ _ _) -> false
      _ -> Array.all go (exprChildren e)

-- | Detect `LetRec` parameters initialized to `[]` that are only updated by
-- | `Data.Array.snoc` in TCO self-calls and consumed linearly at exit leaves.
analyzeSnocVecParams
  :: ValueEnums
  -> String
  -> String
  -> Array (Tuple String ExprType)
  -> Array (Array NeutralExpr)
  -> NeutralExpr
  -> Map String { paramIdx :: Int, vecVar :: String }
analyzeSnocVecParams valueEnums currentMod fnName paramPairs entryCalls innerExpr =
  if Array.null entryCalls then Map.empty
  else Map.fromFoldable $ Array.mapMaybe (\(Tuple idx (Tuple pRaw ty)) ->
    let pSan = sanitizeIdent pRaw
        repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
        allInitEmpty = Array.all (\cArgs -> case Array.index cArgs idx of
          Just a -> case stripCodegenWrappers a of
            NeutralExpr (Lit (LitArray [])) -> true
            _ -> false
          Nothing -> false) entryCalls
    in if pSan == "_" || repr /= "crate::UnknownType" || not allInitEmpty then Nothing
       else
         let res = checkParam idx pSan innerExpr
         in if res.ok && res.sawSnoc
            then Just (Tuple pSan { paramIdx: idx, vecVar: "__sv_" <> pSan })
            else Nothing
  ) (Array.mapWithIndex Tuple paramPairs)
  where
  arity = Array.length paramPairs
  identOf mbId lvl = case mbId of
    Just (Ident s) -> sanitizeIdent s
    Nothing -> "lvl_" <> show (unwrap lvl)
  checkParam idx pSan root = go true root
    where
    noVar e = not (Set.member pSan (freeVariables e))
    checkSelf args =
      let othersOk = Array.all (\(Tuple j a) -> j == idx || noVar a) (Array.mapWithIndex Tuple args)
      in if not othersOk then { ok: false, sawSnoc: false }
         else case Array.index args idx of
           Just argI
             | localVarName argI == Just pSan -> { ok: true, sawSnoc: false }
             | isJust (matchArraySnoc currentMod pSan argI) -> { ok: true, sawSnoc: true }
           _ -> { ok: false, sawSnoc: false }
    checkLinearSlot e =
      if noVar e then Just { used: false, sawSnoc: false }
      else if localVarName e == Just pSan then Just { used: true, sawSnoc: false }
      else if isJust (matchArraySnoc currentMod pSan e) then Just { used: true, sawSnoc: true }
      else Nothing
    checkSlots exprs =
      Array.foldl (\acc e ->
        if not acc.ok then acc
        else case checkLinearSlot e of
          Nothing -> { ok: false, usedCount: 0, sawSnoc: false }
          Just s ->
            let uc = acc.usedCount + (if s.used then 1 else 0)
            in { ok: uc <= 1, usedCount: uc, sawSnoc: acc.sawSnoc || s.sawSnoc }
      ) { ok: true, usedCount: 0, sawSnoc: false } exprs
    go isTail e =
      if noVar e then { ok: true, sawSnoc: false }
      else if not isTail then { ok: false, sawSnoc: false }
      else case stripCodegenWrappers e of
        NeutralExpr (App fn argsNe)
          | localVarName fn == Just fnName, NonEmptyArray.length argsNe == arity ->
              checkSelf (NonEmptyArray.toArray argsNe)
        NeutralExpr (UncurriedApp fn args)
          | localVarName fn == Just fnName, Array.length args == arity ->
              checkSelf args
        NeutralExpr (Branch pairs def) ->
          let condsOk = Array.all (\(Pair c _) -> noVar c) (NonEmptyArray.toArray pairs)
              arms = Array.snoc (map (\(Pair _ b) -> go true b) (NonEmptyArray.toArray pairs)) (go true def)
          in { ok: condsOk && Array.all _.ok arms, sawSnoc: Array.any _.sawSnoc arms }
        NeutralExpr (Let mbId lvl v b) ->
          if not (noVar v) then { ok: false, sawSnoc: false }
          else if identOf mbId lvl == pSan then { ok: true, sawSnoc: false }
          else go true b
        NeutralExpr (Local _ _) | localVarName e == Just pSan -> { ok: true, sawSnoc: false }
        NeutralExpr (Lit (LitRecord props)) ->
          let r = checkSlots (map (\(Prop _ v) -> v) props)
          in { ok: r.ok, sawSnoc: r.sawSnoc }
        NeutralExpr (CtorSaturated _ _ _ _ fields) ->
          let r = checkSlots (map (\(Tuple _ v) -> v) fields)
          in { ok: r.ok, sawSnoc: r.sawSnoc }
        _ ->
          if isJust (matchArraySnoc currentMod pSan e) then { ok: true, sawSnoc: true }
          else { ok: false, sawSnoc: false }

exprCallsCharAt :: String -> String -> NeutralExpr -> Boolean
exprCallsCharAt currentMod targetVar = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident s) -> sanitizeIdent s
    Nothing -> "lvl_" <> show (unwrap lvl)
  checkCall fn args = case directCallName currentMod fn, args of
    Just "Data_String_CodeUnits__charAt", [ _, _, _, s ] -> localVarName s == Just targetVar
    Just "Data_String_CodeUnits_charAt", [ _, s ] -> localVarName s == Just targetVar
    Just "Data_String_CodeUnits_take", [ _, s ] -> localVarName s == Just targetVar
    Just "Data_String_CodeUnits_drop", [ _, s ] -> localVarName s == Just targetVar
    _, _ -> false
  go e =
    if not (Set.member targetVar (freeVariables e)) then false
    else case stripCodegenWrappers e of
      NeutralExpr (App fn argsNe) ->
        let args = NonEmptyArray.toArray argsNe
        in checkCall fn args || go fn || Array.any go args
      NeutralExpr (UncurriedApp fn args) ->
        checkCall fn args || go fn || Array.any go args
      NeutralExpr (Let mbId lvl v b) ->
        go v || (identOf mbId lvl /= targetVar && go b)
      _ -> Array.any go (exprChildren e)

-- | Like `analyzeSnocVecParams`, restricted to parameters that are returned
-- | directly (or via `Data.Array.snoc`) at every exit leaf so they can stay
-- | unboxed as `purust_core::InlineStrArray`.
analyzeSnocStrParams
  :: ValueEnums
  -> String
  -> String
  -> Array (Tuple String ExprType)
  -> Array (Array NeutralExpr)
  -> NeutralExpr
  -> Map String { paramIdx :: Int, vecVar :: String }
analyzeSnocStrParams valueEnums currentMod fnName paramPairs entryCalls innerExpr =
  if Array.null entryCalls then Map.empty
  else Map.fromFoldable $ Array.mapMaybe (\(Tuple idx (Tuple pRaw ty)) ->
    let pSan = sanitizeIdent pRaw
        repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
        allInitEmpty = Array.all (\cArgs -> case Array.index cArgs idx of
          Just a -> case stripCodegenWrappers a of
            NeutralExpr (Lit (LitArray [])) -> true
            _ -> false
          Nothing -> false) entryCalls
    in if pSan == "_" || repr /= "crate::UnknownType" || not allInitEmpty then Nothing
       else
         let res = checkParam idx pSan innerExpr
         in if res.ok && res.sawSnoc
            then Just (Tuple pSan { paramIdx: idx, vecVar: "__sv_" <> pSan })
            else Nothing
  ) (Array.mapWithIndex Tuple paramPairs)
  where
  arity = Array.length paramPairs
  identOf mbId lvl = case mbId of
    Just (Ident s) -> sanitizeIdent s
    Nothing -> "lvl_" <> show (unwrap lvl)
  checkParam idx pSan root = go true root
    where
    noVar e = not (Set.member pSan (freeVariables e))
    checkSelf args =
      let othersOk = Array.all (\(Tuple j a) -> j == idx || noVar a) (Array.mapWithIndex Tuple args)
      in if not othersOk then { ok: false, sawSnoc: false }
         else case Array.index args idx of
           Just argI
             | localVarName argI == Just pSan -> { ok: true, sawSnoc: false }
             | isJust (matchArraySnoc currentMod pSan argI) -> { ok: true, sawSnoc: true }
           _ -> { ok: false, sawSnoc: false }
    go isTail e =
      if noVar e then { ok: true, sawSnoc: false }
      else if not isTail then { ok: false, sawSnoc: false }
      else case stripCodegenWrappers e of
        NeutralExpr (App fn argsNe)
          | localVarName fn == Just fnName, NonEmptyArray.length argsNe == arity ->
              checkSelf (NonEmptyArray.toArray argsNe)
        NeutralExpr (UncurriedApp fn args)
          | localVarName fn == Just fnName, Array.length args == arity ->
              checkSelf args
        NeutralExpr (Branch pairs def) ->
          let condsOk = Array.all (\(Pair c _) -> noVar c) (NonEmptyArray.toArray pairs)
              arms = Array.snoc (map (\(Pair _ b) -> go true b) (NonEmptyArray.toArray pairs)) (go true def)
          in { ok: condsOk && Array.all _.ok arms, sawSnoc: Array.any _.sawSnoc arms }
        NeutralExpr (Let mbId lvl v b) ->
          if not (noVar v) then { ok: false, sawSnoc: false }
          else if identOf mbId lvl == pSan then { ok: true, sawSnoc: false }
          else go true b
        NeutralExpr (Local _ _) | localVarName e == Just pSan -> { ok: true, sawSnoc: false }
        _ ->
          if isJust (matchArraySnoc currentMod pSan e) then { ok: true, sawSnoc: true }
          else { ok: false, sawSnoc: false }

-- | Check whether a function body returning `Array String` is a single TCO
-- | `LetRec` loop with a directly returned `snoc` accumulator parameter.
isSnocStrRetBody :: ValueEnums -> String -> NeutralExpr -> Boolean
isSnocStrRetBody valueEnums currentMod = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (Let _ _ _ b) -> go b
    NeutralExpr (LetRec _ lbs lbody)
      | [ Tuple (Ident rawNm) bExpr ] <- NonEmptyArray.toArray lbs ->
          let fnNm = sanitizeIdent rawNm
              peelArgs acc ex = case stripCodegenWrappers ex of
                NeutralExpr (Abs ps inner) ->
                  let psArr = map (\(Tuple mbId _) -> case mbId of
                        Just (Ident s) -> sanitizeIdent s
                        Nothing -> "_") (NonEmptyArray.toArray ps)
                  in peelArgs (acc <> psArr) inner
                NeutralExpr (UncurriedAbs ps inner) ->
                  let psArr = map (\(Tuple mbId _) -> case mbId of
                        Just (Ident s) -> sanitizeIdent s
                        Nothing -> "_") ps
                  in peelArgs (acc <> psArr) inner
                _ -> Tuple acc ex
              Tuple paramNames innerExpr = peelArgs [] bExpr
              arity = Array.length paramNames
              entryCalls = collectEntryCalls fnNm arity lbody
              paramPairs = map (\p -> Tuple p Any) paramNames
          in arity >= 1 && not (Array.null entryCalls) && not (Map.isEmpty (analyzeSnocStrParams valueEnums currentMod fnNm paramPairs entryCalls innerExpr))
    _ -> false
  collectEntryCalls fnNm arity = collect
    where
    collect ex = case stripCodegenWrappers ex of
      NeutralExpr (Let _ _ _ b) -> collect b
      NeutralExpr (Branch bs def) ->
        Array.concatMap (\(Pair _ b) -> collect b) (NonEmptyArray.toArray bs) <> collect def
      NeutralExpr (App f as)
        | localVarName f == Just fnNm, NonEmptyArray.length as == arity -> [ NonEmptyArray.toArray as ]
      NeutralExpr (UncurriedApp f as)
        | localVarName f == Just fnNm, Array.length as == arity -> [ as ]
      _ -> []

-- | Match `targetVar <> rhs` for a `StackStr` TCO string accumulator.
matchStackStrAppend :: String -> String -> NeutralExpr -> Maybe { kind :: String, rhs :: NeutralExpr }
matchStackStrAppend currentMod targetVar expr = case stripCodegenWrappers expr of
  NeutralExpr (PrimOp (Op2 OpStringAppend a b))
    | localVarName a == Just targetVar
    , not (Set.member targetVar (freeVariables b)) ->
        case stripCodegenWrappers b of
          NeutralExpr (Lit (LitString _)) -> Just { kind: "lit", rhs: b }
          NeutralExpr (App f as)
            | directCallName currentMod f == Just "Data_String_CodeUnits_singleton"
            , [ chE ] <- NonEmptyArray.toArray as -> Just { kind: "char", rhs: chE }
          NeutralExpr (UncurriedApp f [ chE ])
            | directCallName currentMod f == Just "Data_String_CodeUnits_singleton" -> Just { kind: "char", rhs: chE }
          _ -> Just { kind: "str", rhs: b }
  _ -> Nothing

-- | Detect `LetRec` TCO `String` parameters initialized to `""` that are only
-- | updated by identity, `""` reset, or `p <> rhs` append, and never captured
-- | by nested functions/closures.
analyzeStackStrAccParams
  :: String
  -> String
  -> Set Int
  -> Array (Tuple String ExprType)
  -> Array (Array NeutralExpr)
  -> NeutralExpr
  -> Set String
analyzeStackStrAccParams currentMod fnName borrowedStrIdxs paramPairs entryCalls innerExpr =
  if Array.null entryCalls then Set.empty
  else Set.fromFoldable $ Array.mapMaybe (\(Tuple idx (Tuple pRaw ty)) ->
    let pSan = sanitizeIdent pRaw
        allInitEmpty = Array.all (\cArgs -> case Array.index cArgs idx of
          Just a -> case stripCodegenWrappers a of
            NeutralExpr (Lit (LitString "")) -> true
            _ -> false
          Nothing -> false) entryCalls
    in if pSan == "_" || unwrapType ty /= String || Set.member idx borrowedStrIdxs || not allInitEmpty then Nothing
       else
         let res = checkParam idx pSan innerExpr
         in if res.ok && res.sawMut then Just pSan else Nothing
  ) (Array.mapWithIndex Tuple paramPairs)
  where
  arity = Array.length paramPairs
  identOf mbId lvl = case mbId of
    Just (Ident s) -> sanitizeIdent s
    Nothing -> "lvl_" <> show (unwrap lvl)
  noCapture v = goCap
    where
    goCap e =
      if not (Set.member v (freeVariables e)) then true
      else case stripCodegenWrappers e of
        NeutralExpr (Abs _ _) -> false
        NeutralExpr (UncurriedAbs _ _) -> false
        NeutralExpr (UncurriedEffectAbs _ _) -> false
        NeutralExpr (LetRec _ _ _) -> false
        NeutralExpr (Let mbId lvl lVal lBody) ->
          goCap lVal && (identOf mbId lvl == v || goCap lBody)
        _ -> Array.all goCap (exprChildren e)
  checkParam idx pSan root = go true root
    where
    checkSelf args =
      let othersOk = Array.all (\(Tuple j a) -> j == idx || noCapture pSan a) (Array.mapWithIndex Tuple args)
      in if not othersOk then { ok: false, sawMut: false }
         else case Array.index args idx of
           Just argI
             | localVarName argI == Just pSan -> { ok: true, sawMut: false }
             | NeutralExpr (Lit (LitString "")) <- stripCodegenWrappers argI -> { ok: true, sawMut: true }
             | isJust (matchStackStrAppend currentMod pSan argI) -> { ok: true, sawMut: true }
           _ -> { ok: false, sawMut: false }
    noSelfCall e = not (Set.member fnName (freeVariables e))
    go isTail e = case stripCodegenWrappers e of
      NeutralExpr (App fn argsNe)
        | localVarName fn == Just fnName, NonEmptyArray.length argsNe == arity ->
            if isTail then checkSelf (NonEmptyArray.toArray argsNe) else { ok: false, sawMut: false }
      NeutralExpr (UncurriedApp fn args)
        | localVarName fn == Just fnName, Array.length args == arity ->
            if isTail then checkSelf args else { ok: false, sawMut: false }
      NeutralExpr (Branch pairs def) ->
        let condsOk = Array.all (\(Pair c _) -> noCapture pSan c && noSelfCall c) (NonEmptyArray.toArray pairs)
            arms = Array.snoc (map (\(Pair _ b) -> go isTail b) (NonEmptyArray.toArray pairs)) (go isTail def)
        in { ok: condsOk && Array.all _.ok arms, sawMut: Array.any _.sawMut arms }
      NeutralExpr (Let mbId lvl v b) ->
        if not (noCapture pSan v) || not (noSelfCall v) then { ok: false, sawMut: false }
        else if identOf mbId lvl == pSan then { ok: noSelfCall b, sawMut: false }
        else go isTail b
      _ -> { ok: noCapture pSan e && noSelfCall e, sawMut: false }

-- | Match a saturated `Data.Tuple.Tuple s i` constructor application.
worklistSlotKindOf :: ExprType -> Maybe WorklistSlotKind
worklistSlotKindOf ty = case unwrapType ty of
  Int -> Just WlInt
  Number -> Just WlNumber
  Boolean -> Just WlBoolean
  Char -> Just WlChar
  String -> Just WlString
  _ -> Nothing

worklistSlotRustType :: WorklistSlotKind -> String
worklistSlotRustType = case _ of
  WlInt -> "i64"
  WlNumber -> "f64"
  WlBoolean -> "bool"
  WlChar -> "char"
  WlString -> "purust_core::SmallStr"

worklistSlotExprType :: WorklistSlotKind -> ExprType
worklistSlotExprType = case _ of
  WlInt -> Int
  WlNumber -> Number
  WlBoolean -> Boolean
  WlChar -> Char
  WlString -> String

worklistSlotFromValue :: WorklistSlotKind -> String -> String
worklistSlotFromValue kind valExpr = case kind of
  WlInt -> valExpr <> ".unwrap_int()"
  WlNumber -> valExpr <> ".unwrap_number()"
  WlBoolean -> valExpr <> ".unwrap_bool()"
  WlChar -> valExpr <> ".unwrap_char()"
  WlString -> "purust_core::SmallStr::from_str(" <> valExpr <> ".unwrap_string_ref())"

worklistVecRustType :: WorklistSlotKind -> WorklistSlotKind -> String
worklistVecRustType k0 k1 =
  "std::vec::Vec<(" <> worklistSlotRustType k0 <> ", " <> worklistSlotRustType k1 <> ")>"

matchTupleCtor :: String -> NeutralExpr -> Maybe { fst :: NeutralExpr, snd :: NeutralExpr }
matchTupleCtor currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated (Qualified mbMod _) _ (ProperName tyNm) (Ident ctorNm) [ Tuple _ a0, Tuple _ a1 ])
    | (mbMod == Just (ModuleName "Data.Tuple") || (mbMod == Nothing && currentMod == "Data_Tuple"))
    , sanitizeIdent tyNm == "Tuple"
    , sanitizeIdent ctorNm == "Tuple" -> Just { fst: a0, snd: a1 }
  _ -> Nothing

-- | Detect TCO loop parameters of type `Array (Tuple A B)` (for concrete scalar
-- | or String slots `A, B`) that act as a double-buffered level-order worklist:
-- | only read via `Array.length` and a record-accumulator `foldl` (destructuring
-- | elements as `(A, B)` and pushing `Tuple A B` items into a `[]`-initialized
-- | accumulator field that feeds the TCO self-call).
analyzeWorklistTupleParams
  :: ValueEnums
  -> String
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Map String WorklistTupleParam
analyzeWorklistTupleParams valueEnums currentMod fnName paramPairs innerExpr =
  Map.fromFoldable $ Array.mapMaybe (\(Tuple idx (Tuple pName ty)) ->
    let pSan = sanitizeIdent pName
    in if pSan == "_" || codegenExprTypeWithValueEnums valueEnums currentMod false ty /= "crate::UnknownType" then Nothing
       else do
         Tuple fstKind sndKind <- extractArrTupleSlotKinds ty
         snocKey <- checkWorklistParam idx pSan innerExpr
         pure (Tuple pSan { paramIdx: idx, curVar: "__wl_cur_" <> pSan, nextVar: "__wl_next_" <> pSan, snocFieldKey: snocKey, fstKind, sndKind })
  ) (Array.mapWithIndex Tuple paramPairs)
  where
  arity = Array.length paramPairs
  identOf mbId lvl = case mbId of
    Just (Ident s) -> sanitizeIdent s
    Nothing -> "lvl_" <> show (unwrap lvl)
  extractArrTupleSlotKinds ty = case extractArrayElemTy ty of
    Just elTy -> case unwrapType elTy of
      ADT _ fqn [ t0, t1 ] | Array.last fqn == Just "Tuple" ->
        Tuple <$> worklistSlotKindOf t0 <*> worklistSlotKindOf t1
      _ -> Nothing
    Nothing -> Nothing
  onlyArrLenOrAbsent pSan = go
    where
    go e =
      if not (Set.member pSan (freeVariables e)) then true
      else case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 OpArrayLength a)) | localVarName a == Just pSan -> true
        NeutralExpr (Local _ _) -> localVarName e /= Just pSan
        NeutralExpr (Let mbId lvl v b) -> go v && (identOf mbId lvl == pSan || go b)
        NeutralExpr (Abs _ _) -> false
        NeutralExpr (UncurriedAbs _ _) -> false
        NeutralExpr (UncurriedEffectAbs _ _) -> false
        NeutralExpr (LetRec _ _ _) -> false
        _ -> Array.all go (exprChildren e)
  onlyTupleProj target = go
    where
    go e =
      if not (Set.member target (freeVariables e)) then true
      else case stripCodegenWrappers e of
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident ctorNm) _ fIdx))
          | localVarName base == Just target
          , (mbMod == Just (ModuleName "Data.Tuple") || (mbMod == Nothing && currentMod == "Data_Tuple"))
          , sanitizeIdent tyNm == "Tuple" && sanitizeIdent ctorNm == "Tuple" && (fIdx == 0 || fIdx == 1) -> true
        NeutralExpr (Local _ _) -> localVarName e /= Just target
        NeutralExpr (Let mbId lvl v b) -> go v && (identOf mbId lvl == target || go b)
        NeutralExpr (Abs _ _) -> false
        NeutralExpr (UncurriedAbs _ _) -> false
        NeutralExpr (UncurriedEffectAbs _ _) -> false
        NeutralExpr (LetRec _ _ _) -> false
        _ -> Array.all go (exprChildren e)
  allSnocItemsAreTuple accParam fieldKey = goStep
    where
    isFieldProj e = case stripCodegenWrappers e of
      NeutralExpr (Accessor base (GetProp k)) | localVarName base == Just accParam && k == fieldKey -> true
      _ -> false
    isSnocFieldExpr e = case stripCodegenWrappers e of
      NeutralExpr (App sFn sArgs) -> case arrayIntrinsicCall currentMod false sFn (NonEmptyArray.toArray sArgs) of
        Just (SnocArray { arr, item }) | isFieldProj arr -> isJust (matchTupleCtor currentMod item)
        _ -> false
      NeutralExpr (UncurriedApp sFn sArgs) -> case arrayIntrinsicCall currentMod false sFn sArgs of
        Just (SnocArray { arr, item }) | isFieldProj arr -> isJust (matchTupleCtor currentMod item)
        _ -> false
      _ -> false
    goStep e = case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> true
      NeutralExpr (Local _ _) -> localVarName e == Just accParam
      NeutralExpr (Lit (LitRecord ps)) ->
        case Array.find (\(Prop k _) -> k == fieldKey) ps of
          Just (Prop _ v) -> isFieldProj v || isSnocFieldExpr v
          Nothing -> false
      NeutralExpr (Branch pairs def) ->
        Array.all (\(Pair _ b) -> goStep b) (NonEmptyArray.toArray pairs) && goStep def
      NeutralExpr (Let _ _ _ b) -> goStep b
      NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
        Just (FoldArray { isRight: false, fn: inFn, init: inInit }) | localVarName inInit == Just accParam ->
          case extractFoldStep2 inFn of
            Just (Tuple [ inAcc, _ ] inBody) | inAcc /= "_" -> allSnocItemsAreTuple inAcc fieldKey inBody
            _ -> false
        _ -> false
      NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
        Just (FoldArray { isRight: false, fn: inFn, init: inInit }) | localVarName inInit == Just accParam ->
          case extractFoldStep2 inFn of
            Just (Tuple [ inAcc, _ ] inBody) | inAcc /= "_" -> allSnocItemsAreTuple inAcc fieldKey inBody
            _ -> false
        _ -> false
      _ -> false
  matchFoldLet pSan val = case stripCodegenWrappers val of
    NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
      Just (FoldArray fSpec) | not fSpec.isRight && localVarName fSpec.arr == Just pSan -> Just fSpec
      _ -> Nothing
    NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
      Just (FoldArray fSpec) | not fSpec.isRight && localVarName fSpec.arr == Just pSan -> Just fSpec
      _ -> Nothing
    _ -> Nothing
  checkContRecPropOnly idx accRecNm nextKey = goC
    where
    isNextProj e = case stripCodegenWrappers e of
      NeutralExpr (Accessor b (GetProp k)) | localVarName b == Just accRecNm && k == nextKey -> true
      _ -> false
    noNextProj e = case stripCodegenWrappers e of
      NeutralExpr (Accessor b (GetProp k)) | localVarName b == Just accRecNm -> k /= nextKey
      NeutralExpr (Local _ _) -> localVarName e /= Just accRecNm
      _ -> Array.all noNextProj (exprChildren e)
    goC e = case stripCodegenWrappers e of
      NeutralExpr (App fn argsNe)
        | localVarName fn == Just fnName, NonEmptyArray.length argsNe == arity ->
            let args = NonEmptyArray.toArray argsNe
            in Array.all (\(Tuple j a) -> if j == idx then isNextProj a else noNextProj a) (Array.mapWithIndex Tuple args)
      NeutralExpr (UncurriedApp fn args)
        | localVarName fn == Just fnName, Array.length args == arity ->
            Array.all (\(Tuple j a) -> if j == idx then isNextProj a else noNextProj a) (Array.mapWithIndex Tuple args)
      NeutralExpr (Branch pairs def) ->
        Array.all (\(Pair c b) -> noNextProj c && goC b) (NonEmptyArray.toArray pairs) && goC def
      NeutralExpr (Let mbId lvl v b) ->
        noNextProj v && (identOf mbId lvl == accRecNm || goC b)
      _ -> false
  checkWorklistParam idx pSan root =
    let goTail e = case stripCodegenWrappers e of
          NeutralExpr (Branch pairs def) ->
            let condsOk = Array.all (\(Pair c _) -> onlyArrLenOrAbsent pSan c && not (Set.member fnName (freeVariables c))) (NonEmptyArray.toArray pairs)
                armRes = Array.snoc (map (\(Pair _ b) -> goTail b) (NonEmptyArray.toArray pairs)) (goTail def)
            in if not condsOk || Array.any (\arm -> not arm.ok) armRes then { ok: false, key: Nothing }
               else
                 let ks = Array.nub (Array.mapMaybe _.key armRes)
                 in case ks of
                   [] -> { ok: true, key: Nothing }
                   [ k ] -> { ok: true, key: Just k }
                   _ -> { ok: false, key: Nothing }
          NeutralExpr (Let mbId lvl v b) ->
            let lNm = identOf mbId lvl
            in case matchFoldLet pSan v of
              Just fSpec | lNm /= "_" && not (Set.member pSan (freeVariables b)) && not (Set.member pSan (freeVariables fSpec.fn)) && not (Set.member pSan (freeVariables fSpec.init)) ->
                case stripCodegenWrappers fSpec.init, extractFoldStep2 fSpec.fn of
                  NeutralExpr (Lit (LitRecord initProps)), Just (Tuple [ accP, elP ] stepBody)
                    | accP /= "_" && elP /= "_" && onlyTupleProj elP stepBody ->
                        let candKey = Array.findMap (\(Prop k initV) -> case stripCodegenWrappers initV of
                              NeutralExpr (Lit (LitArray []))
                                | allSnocItemsAreTuple accP k stepBody && checkContRecPropOnly idx lNm k b -> Just k
                              _ -> Nothing) initProps
                        in case candKey of
                          Just k -> { ok: true, key: Just k }
                          Nothing -> { ok: false, key: Nothing }
                  _, _ -> { ok: false, key: Nothing }
              _ ->
                if not (onlyArrLenOrAbsent pSan v) || Set.member fnName (freeVariables v) then { ok: false, key: Nothing }
                else if lNm == pSan then { ok: not (Set.member fnName (freeVariables b)), key: Nothing }
                else goTail b
          NeutralExpr (App fn argsNe)
            | localVarName fn == Just fnName, NonEmptyArray.length argsNe == arity ->
                let args = NonEmptyArray.toArray argsNe
                    ok = Array.all (\(Tuple j a) -> if j == idx then localVarName a == Just pSan else not (Set.member pSan (freeVariables a))) (Array.mapWithIndex Tuple args)
                in { ok, key: Nothing }
          NeutralExpr (UncurriedApp fn args)
            | localVarName fn == Just fnName, Array.length args == arity ->
                let ok = Array.all (\(Tuple j a) -> if j == idx then localVarName a == Just pSan else not (Set.member pSan (freeVariables a))) (Array.mapWithIndex Tuple args)
                in { ok, key: Nothing }
          _ -> { ok: onlyArrLenOrAbsent pSan e && not (Set.member fnName (freeVariables e)), key: Nothing }
        r = goTail root
    in if r.ok then r.key else Nothing
