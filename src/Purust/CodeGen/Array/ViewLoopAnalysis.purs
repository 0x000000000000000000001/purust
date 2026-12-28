-- | Array index-read view candidates, cyclic view loops, and loop-invariant array slice hoisting.
module Purust.CodeGen.Array.ViewLoopAnalysis
  ( indexReadArrays
  , intViewCandidate
  , analyzeCyclicViewLoop
  , collectHoistableLoopArrays
  , collectHoistableLoopArraysMany
  , wrapHoistedLoopArraySlices
  , wrapHoistedLoopArraySlicesMulti
  , wrapHoistedAsciiStrByteSlices
  , hasHoistableAsciiStrs
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as SCU
import Purust.CodeGen.Types (CyclicViewLoopSpec, FusedOptCall(..), ReuseContext)
import Purust.CodeGen.ReuseContextOps (isDirectValueLocal)
import Purust.CodeGen.TypeRepr (boundNames, codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, sharedAdtUnboxInner, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (isFloat32Type)
import Purust.CodeGen.Ir.Core (exprSizeWithin, inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall, wrapColdFallback)

-- Array operands of direct index reads, in no particular order.
indexReadArrays :: String -> NeutralExpr -> Array NeutralExpr
indexReadArrays currentMod = go
  where
  go expr@(NeutralExpr syn) = own syn <> foldMap go (exprChildren expr)
  own syn = case syn of
    UncurriedApp producer args -> case directCallName currentMod producer, args of
      Just "Data_Array_unsafeIndexImpl", [ xs, _ ] -> [ xs ]
      _, _ -> []
    PrimOp (Op2 OpArrayIndex xs _) -> [ xs ]
    Accessor xs (GetIndex _) -> [ xs ]
    _ -> []

-- A captured array read by index inside a loop. When every index read expects
-- `Array Int`, we emit both `&[i64]` (`_view`) and `&[Value]` (`_bview`) fast
-- paths; for polymorphic or opaque boxed arrays we emit `&[Value]` (`_bview`).
intViewCandidate
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Array String
  -> NeutralExpr
  -> Maybe { source :: String, emitIntView :: Boolean }
intViewCandidate valueEnums currentMod aritiesMap globalClassFields bound capturedArr body =
  Array.findMap tryVar capturedArr
  where
  reads = indexReadArrays currentMod body
  shadowed = boundNames body
  isLocal name e = case stripCodegenWrappers e of
    NeutralExpr (Local (Just (Ident n)) _) -> sanitizeIdent n == name
    _ -> false
  tryVar name =
    if Set.member name shadowed then Nothing
    else
      let matching = Array.filter (isLocal name) reads
      in if Array.null matching then Nothing
      else case Map.lookup name bound of
        Just ty | codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType" ->
          let allIntReads = Array.all (\r -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound r) == Array Int) matching
          in Just { source: name, emitIntView: allIntReads }
        _ -> Nothing

-- | Detect a general cyclic-index slice-view TCO loop:
-- |   go rem idx accs...
-- |     | rem == 0 = exitExpr    (or rem <= 0)
-- |     | otherwise = ... go (rem - 1) (if idx + 1 == bound then 0 else idx + 1) nextAccs...
-- | where `idx` only indexes the borrowed slice `viewSource` inside `nextAccs`.
-- | Splitting the loop into contiguous slice chunks `for __cyc_el in &__purust_view[idx..idx+chunk]`
-- | eliminates per-iteration bounds checks, wrap branches, and multiply-by-stride addressing
-- | while preserving exact evaluation order and panicking behavior via a guarded fallback.
analyzeCyclicViewLoop
  :: String
  -> String
  -> Array (Tuple String ExprType)
  -> Array (Tuple String ExprType)
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> Maybe CyclicViewLoopSpec
analyzeCyclicViewLoop currentMod fnName paramPairs capPairs i32Set viewSource body =
  let
    isLitInt n e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt k)) -> k == n
      _ -> false
    isVar v e = localVarName e == Just v
    matchExitCond e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b))
        | isLitInt 0 b -> localVarName a
        | isLitInt 0 a -> localVarName b
      NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b))
        | isLitInt 0 b -> localVarName a
      NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b))
        | isLitInt 0 a -> localVarName b
      _ -> Nothing
    matchSubOne v e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) -> isVar v a && isLitInt 1 b
      _ -> false
    matchAddOne v e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
        (isVar v a && isLitInt 1 b) || (isLitInt 1 a && isVar v b)
      _ -> false
    matchCyclicNext idxVar invI32s e = case stripCodegenWrappers e of
      NeutralExpr (Branch brs elseE) | [ Pair cond thenE ] <- NonEmptyArray.toArray brs ->
        if isLitInt 0 thenE && matchAddOne idxVar elseE then
          case stripCodegenWrappers cond of
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b))
              | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
              | matchAddOne idxVar b, Just bv <- localVarName a, Set.member bv invI32s -> Just bv
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b))
              | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b))
              | matchAddOne idxVar b, Just bv <- localVarName a, Set.member bv invI32s -> Just bv
            _ -> Nothing
        else if isLitInt 0 elseE && matchAddOne idxVar thenE then
          case stripCodegenWrappers cond of
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b))
              | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b))
              | matchAddOne idxVar b, Just bv <- localVarName a, Set.member bv invI32s -> Just bv
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpNotEq) a b))
              | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
              | matchAddOne idxVar b, Just bv <- localVarName a, Set.member bv invI32s -> Just bv
            _ -> Nothing
        else Nothing
      NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b))
        | matchAddOne idxVar a, Just bv <- localVarName b, Set.member bv invI32s -> Just bv
      _ -> Nothing
    unwrapLets acc e = case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl val rest) ->
        let nm = case mbId of
              Just (Ident s) -> sanitizeIdent s
              Nothing -> "lvl_" <> show (unwrap lvl)
        in unwrapLets (Array.snoc acc { name: nm, val }) rest
      other -> { lets: acc, tail: other }
    resolveLet letMap e = case localVarName e >>= \nm -> Map.lookup nm letMap of
      Just v -> v
      Nothing -> e
    onlyViewReads idxVar e = case stripCodegenWrappers e of
      NeutralExpr (UncurriedApp fn [ xsA, ixA ])
        | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
        , localVarName xsA == Just viewSource
        , localVarName ixA == Just idxVar -> Tuple true true
      NeutralExpr (App fn args)
        | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
        , [ xsA, ixA ] <- NonEmptyArray.toArray args
        , localVarName xsA == Just viewSource
        , localVarName ixA == Just idxVar -> Tuple true true
      NeutralExpr (PrimOp (Op2 OpArrayIndex xsA ixA))
        | localVarName xsA == Just viewSource
        , localVarName ixA == Just idxVar -> Tuple true true
      NeutralExpr (Local _ _) ->
        if localVarName e == Just idxVar then Tuple false false else Tuple true false
      NeutralExpr (Typed _ inner) -> onlyViewReads idxVar inner
      NeutralExpr (Syn.TypeApp inner _) -> onlyViewReads idxVar inner
      _ ->
        Array.foldl (\(Tuple ok hr) ch ->
          let Tuple ok2 hr2 = onlyViewReads idxVar ch
          in Tuple (ok && ok2) (hr || hr2)
        ) (Tuple true false) (exprChildren e)
  in case stripCodegenWrappers body of
    NeutralExpr (Branch brs stepExpr) | [ Pair exitCond exitExpr ] <- NonEmptyArray.toArray brs -> do
      remVar <- matchExitCond exitCond
      if not (Set.member remVar i32Set) then Nothing else pure unit
      remIdx <- Array.findIndex (\(Tuple p _) -> sanitizeIdent p == remVar) paramPairs
      let unwrapped = unwrapLets [] stepExpr
          letMap = Map.fromFoldable (map (\l -> Tuple l.name l.val) unwrapped.lets)
      callArgs <- case stripCodegenWrappers unwrapped.tail of
        NeutralExpr (App fn args)
          | (localVarName fn == Just fnName || directCallName currentMod fn == Just fnName)
          , Array.length (NonEmptyArray.toArray args) == Array.length paramPairs -> Just (NonEmptyArray.toArray args)
        _ -> Nothing
      remArg <- Array.index callArgs remIdx
      if not (matchSubOne remVar (resolveLet letMap remArg)) then Nothing else pure unit
      let capInvI32s = Set.fromFoldable (Array.mapMaybe (\(Tuple c _) -> let cs = sanitizeIdent c in if Set.member cs i32Set then Just cs else Nothing) capPairs)
          paramInvI32s = Set.fromFoldable (Array.mapMaybe (\(Tuple i (Tuple p _)) ->
            let ps = sanitizeIdent p
            in if i /= remIdx && Set.member ps i32Set && (Array.index callArgs i >>= localVarName) == Just ps then Just ps else Nothing
          ) (Array.mapWithIndex Tuple paramPairs))
          invI32s = Set.union capInvI32s paramInvI32s
      foundIdx <- Array.findMap (\(Tuple i (Tuple p _)) ->
        let ps = sanitizeIdent p
        in if i == remIdx || not (Set.member ps i32Set) then Nothing
           else do
             argE <- Array.index callArgs i
             bv <- matchCyclicNext ps invI32s (resolveLet letMap argE)
             pure { idxIdx: i, idxVar: ps, boundVar: bv }
      ) (Array.mapWithIndex Tuple paramPairs)
      let accUpdates = Array.mapMaybe (\(Tuple i (Tuple p ty)) ->
            let ps = sanitizeIdent p
            in if i == remIdx || i == foundIdx.idxIdx then Nothing
               else case Array.index callArgs i of
                 Just argE | localVarName argE /= Just ps ->
                   Just { paramName: ps, paramTy: ty, argExpr: argE }
                 _ -> Nothing
          ) (Array.mapWithIndex Tuple paramPairs)
      if Array.null accUpdates then Nothing else pure unit
      let neededFromAccs = Array.foldl (\s u -> Set.union s (freeVariables u.argExpr)) Set.empty accUpdates
          keptLetsRev = Array.foldr (\l st ->
            if Set.member l.name st.needed
            then { needed: Set.union (Set.delete l.name st.needed) (freeVariables l.val), kept: Array.cons l st.kept }
            else st
          ) { needed: neededFromAccs, kept: [] } unwrapped.lets
          keptLets = keptLetsRev.kept
          allAccExprs = map _.val keptLets <> map _.argExpr accUpdates
          usesRem = Array.any (\e -> Set.member remVar (freeVariables e)) allAccExprs
          Tuple allIdxSafe hasViewRead = Array.foldl (\(Tuple ok hr) e ->
            let Tuple ok2 hr2 = onlyViewReads foundIdx.idxVar e
            in Tuple (ok && ok2) (hr || hr2)
          ) (Tuple true false) allAccExprs
      if usesRem || not allIdxSafe || not hasViewRead then Nothing
      else Just
        { remIdx
        , remVar
        , idxIdx: foundIdx.idxIdx
        , idxVar: foundIdx.idxVar
        , boundVar: foundIdx.boundVar
        , exitExpr
        , keptLets
        , accUpdates
        }
    _ -> Nothing

collectHoistableLoopArrays
  :: ValueEnums
  -> String
  -> Map.Map String (Array (Tuple String ExprType))
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Array { varName :: String, kind :: String, isPoly :: Boolean, adtInner :: Maybe { innerAdt :: String, isScalarAdt :: Boolean } }
collectHoistableLoopArrays valueEnums currentMod globalClassFields reuseContext loopBound varyingVars rootBody =
  collectHoistableLoopArraysMany valueEnums currentMod globalClassFields reuseContext loopBound varyingVars [ rootBody ]

collectHoistableLoopArraysMany
  :: ValueEnums
  -> String
  -> Map.Map String (Array (Tuple String ExprType))
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array NeutralExpr
  -> Array { varName :: String, kind :: String, isPoly :: Boolean, adtInner :: Maybe { innerAdt :: String, isScalarAdt :: Boolean } }
collectHoistableLoopArraysMany valueEnums currentMod globalClassFields reuseContext loopBound varyingVars roots =
  if not (Array.all (exprSizeWithin 1200) roots) then []
  else
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    emptyInfo = { arrs: Set.empty, optArrs: Set.empty, rawIdxArrs: Set.empty, counts: Map.empty, shadowed: Set.empty, elemKinds: Map.empty }
    merge a b =
      { arrs: Set.union a.arrs b.arrs
      , optArrs: Set.union a.optArrs b.optArrs
      , rawIdxArrs: Set.union a.rawIdxArrs b.rawIdxArrs
      , counts: Map.unionWith (+) a.counts b.counts
      , shadowed: Set.union a.shadowed b.shadowed
      , elemKinds: Map.unionWith Set.union a.elemKinds b.elemKinds
      }
    elemKindOf mbTy = case mbTy of
      Just t -> case unwrapType t of
        Int -> "int"
        Number -> "num"
        el | isFloat32Type el -> "f32"
        Any -> "any"
        _ -> "other"
      Nothing -> "any"
    recOpt mbTy nm = { arrs: Set.singleton nm, optArrs: Set.singleton nm, rawIdxArrs: Set.empty, counts: Map.singleton nm 1, shadowed: Set.empty, elemKinds: case elemKindOf mbTy of
      "any" -> Map.empty
      k -> Map.singleton nm (Set.singleton k) }
    recRaw mbTy nm = { arrs: Set.singleton nm, optArrs: Set.empty, rawIdxArrs: Set.singleton nm, counts: Map.singleton nm 1, shadowed: Set.empty, elemKinds: case elemKindOf mbTy of
      "any" -> Map.empty
      k -> Map.singleton nm (Set.singleton k) }
    collect mbTy e@(NeutralExpr syn) = case syn of
      Typed t inner -> collect (Just t) inner
      _ ->
        let fromSelf = case matchFusedOptCall currentMod e of
              Just (OptArrayIndex arrExpr _) -> case localVarName arrExpr of
                Just nm -> recOpt mbTy nm
                Nothing -> emptyInfo
              _ -> case syn of
                PrimOp (Op2 OpArrayIndex arrExpr _) -> case localVarName arrExpr of
                  Just nm -> recRaw mbTy nm
                  Nothing -> emptyInfo
                UncurriedApp fn [ arrExpr, _ ] | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl" -> case localVarName arrExpr of
                  Just nm -> recRaw mbTy nm
                  Nothing -> emptyInfo
                App fn args ->
                  let argsArr = NonEmptyArray.toArray args
                  in case directCallName currentMod fn of
                    Just "Data_Array_unsafeIndexImpl" | [ arrExpr, _ ] <- argsArr -> case localVarName arrExpr of
                      Just nm -> recRaw mbTy nm
                      Nothing -> emptyInfo
                    Just cNm | Just slParams <- Map.lookup cNm reuseContext.sliceForwardFns ->
                      Array.foldl (\acc sp -> case Array.index argsArr sp.paramIdx >>= localVarName of
                        Just nm -> merge acc (recOpt Nothing nm)
                        Nothing -> acc) emptyInfo slParams
                    _ -> emptyInfo
                UncurriedApp fn args -> case directCallName currentMod fn >>= flip Map.lookup reuseContext.sliceForwardFns of
                  Just slParams ->
                    Array.foldl (\acc sp -> case Array.index args sp.paramIdx >>= localVarName of
                      Just nm -> merge acc (recOpt Nothing nm)
                      Nothing -> acc) emptyInfo slParams
                  Nothing -> emptyInfo
                Accessor arrExpr (GetIndex idx) | idx >= 0 -> case localVarName arrExpr of
                  Just nm -> recRaw mbTy nm
                  Nothing -> emptyInfo
                _ -> emptyInfo
            childRes = case syn of
              Let mbId lvl v b ->
                let r = merge (collect Nothing v) (collect Nothing b)
                in r { shadowed = Set.insert (identOf mbId lvl) r.shadowed }
              EffectBind mbId lvl v b ->
                let r = merge (collect Nothing v) (collect Nothing b)
                in r { shadowed = Set.insert (identOf mbId lvl) r.shadowed }
              LetRec _ bs b ->
                Array.foldl (\acc (Tuple (Ident n) v) ->
                  let r = merge acc (collect Nothing v)
                  in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (collect Nothing b) (NonEmptyArray.toArray bs)
              Abs ps b ->
                let r = collect Nothing b
                    psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
                in r { shadowed = Set.union psSet r.shadowed }
              UncurriedAbs ps b ->
                let r = collect Nothing b
                    psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
                in r { shadowed = Set.union psSet r.shadowed }
              UncurriedEffectAbs ps b ->
                let r = collect Nothing b
                    psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
                in r { shadowed = Set.union psSet r.shadowed }
              _ -> Array.foldl (\acc ch -> merge acc (collect Nothing ch)) emptyInfo (exprChildren e)
        in merge fromSelf childRes
    info = Array.foldl (\acc r -> merge acc (collect Nothing r)) emptyInfo roots
    kindRank k = if k == "int" || k == "num" || k == "f32" then 0 else 1
    eligible = Array.mapMaybe (\nm ->
      if Set.member nm varyingVars
        || Set.member nm info.shadowed
        || not (isDirectValueLocal reuseContext nm)
        || Map.member nm reuseContext.intArraySliceVars
        || Map.member nm reuseContext.numArraySliceVars
        || Map.member nm reuseContext.f32ArraySliceVars
        || Map.member nm reuseContext.boxedArraySliceVars
        || Map.member nm reuseContext.adtArraySliceVars
        || Map.member nm reuseContext.flatRecSliceVars
        || Map.member nm reuseContext.borrowedFrozenSTArrs then Nothing
      else case Map.lookup nm loopBound of
        Just ty | codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType" ->
          let inferFromReads = case Map.lookup nm info.elemKinds of
                Just ks | ks == Set.singleton "int" -> "int"
                Just ks | ks == Set.singleton "num" -> "num"
                Just ks | ks == Set.singleton "f32" -> "f32"
                _ -> "boxed"
              kind = case unwrapType ty of
                Array Int -> "int"
                Array Number -> "num"
                Array el | isFloat32Type el -> "f32"
                Any -> inferFromReads
                Array elTy | unwrapType elTy == Any -> inferFromReads
                _ -> "boxed"
              isPoly = case unwrapType ty of
                Array elTy -> unwrapType elTy == Any
                _ -> true
              adtInner = case unwrapType ty of
                Array elTy
                  | kind == "boxed"
                  , not isPoly
                  , Set.member nm info.optArrs
                  , not (Set.member nm info.rawIdxArrs) ->
                      sharedAdtUnboxInner valueEnums currentMod globalClassFields elTy >>= \innerAdt ->
                        if Set.member innerAdt reuseContext.plainScalarAdts then
                          Just { innerAdt, isScalarAdt: true }
                        else Nothing
                _ -> Nothing
              cnt = fromMaybe 0 (Map.lookup nm info.counts)
          in Just { varName: nm, kind, isPoly, adtInner, cnt }
        _ -> Nothing
    ) (Array.fromFoldable info.arrs)
    sorted = Array.sortBy (\a b ->
      compare (kindRank a.kind) (kindRank b.kind)
        <> compare b.cnt a.cnt
        <> compare a.varName b.varName
    ) eligible
  in map (\s -> { varName: s.varName, kind: s.kind, isPoly: s.isPoly, adtInner: s.adtInner }) (Array.take 3 sorted)

wrapHoistedLoopArraySlices
  :: ValueEnums
  -> String
  -> Map.Map String (Array (Tuple String ExprType))
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> (ReuseContext -> String)
  -> String
wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields reuseContext loopBound varyingVars rootBody emitLoop =
  wrapHoistedLoopArraySlicesMulti valueEnums currentMod globalClassFields reuseContext loopBound varyingVars [ rootBody ] emitLoop

collectHoistableAsciiStrs
  :: String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array NeutralExpr
  -> Array { varName :: String, isBorrowed :: Boolean, isDirectPursStr :: Boolean }
collectHoistableAsciiStrs currentMod reuseContext loopBound varyingVars roots =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    emptyInfo = { strs: Set.empty, shadowed: Set.empty }
    merge a b = { strs: Set.union a.strs b.strs, shadowed: Set.union a.shadowed b.shadowed }
    collect e@(NeutralExpr syn) =
      let fromSelf = case matchFusedOptCall currentMod e of
            Just (OptCharAt _ sExpr) -> case localVarName sExpr of
              Just nm -> { strs: Set.singleton nm, shadowed: Set.empty }
              Nothing -> emptyInfo
            _ -> emptyInfo
          childRes = case syn of
            Let mbId lvl v b ->
              let r = merge (collect v) (collect b)
              in r { shadowed = Set.insert (identOf mbId lvl) r.shadowed }
            EffectBind mbId lvl v b ->
              let r = merge (collect v) (collect b)
              in r { shadowed = Set.insert (identOf mbId lvl) r.shadowed }
            LetRec _ bs b ->
              Array.foldl (\acc (Tuple (Ident n) v) ->
                let r = merge acc (collect v)
                in r { shadowed = Set.insert (sanitizeIdent n) r.shadowed }) (collect b) (NonEmptyArray.toArray bs)
            Abs ps b ->
              let r = collect b
                  psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
              in r { shadowed = Set.union psSet r.shadowed }
            UncurriedAbs ps b ->
              let r = collect b
                  psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              in r { shadowed = Set.union psSet r.shadowed }
            UncurriedEffectAbs ps b ->
              let r = collect b
                  psSet = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              in r { shadowed = Set.union psSet r.shadowed }
            _ -> Array.foldl (\acc ch -> merge acc (collect ch)) emptyInfo (exprChildren e)
      in merge fromSelf childRes
    info = Array.foldl (\acc r -> merge acc (collect r)) emptyInfo roots
    isDirectPursStr nm =
      not (Set.member nm reuseContext.borrowedStrVars)
        && not (Set.member nm reuseContext.stackStrVars)
        && not (Map.member nm reuseContext.packedStr7Vars)
        && not (Set.member nm reuseContext.stackStrAccParams)
        && not (Map.member nm reuseContext.unboxedVars)
        && map unwrapType (Map.lookup nm loopBound) == Just String
  in Array.take 2 $ Array.mapMaybe (\nm ->
    let isBorrowed = Set.member nm reuseContext.borrowedStrVars
        isStack = Set.member nm reuseContext.stackStrVars
        isDirect = isDirectPursStr nm
    in if Set.member nm varyingVars
         || Set.member nm info.shadowed
         || Map.member nm reuseContext.asciiStrByteSliceVars
         || not (isBorrowed || isStack || isDirect) then Nothing
       else Just { varName: nm, isBorrowed, isDirectPursStr: isDirect }
  ) (Array.fromFoldable info.strs)

hasHoistableAsciiStrs
  :: String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array NeutralExpr
  -> Boolean
hasHoistableAsciiStrs currentMod reuseContext loopBound varyingVars roots =
  not reuseContext.devMode && not (Array.null (collectHoistableAsciiStrs currentMod reuseContext loopBound varyingVars roots))

wrapHoistedAsciiStrByteSlices
  :: String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array NeutralExpr
  -> (ReuseContext -> String)
  -> String
wrapHoistedAsciiStrByteSlices currentMod reuseContext loopBound varyingVars roots emitLoop =
  let
    eligible = collectHoistableAsciiStrs currentMod reuseContext loopBound varyingVars roots
    withinConst = Array.all (exprSizeWithin 1200) roots
    withinKnown = Array.all (exprSizeWithin 600) roots
    withinUnknown = Array.all (exprSizeWithin 300) roots
    wrapOne entry innerEmit r =
      let nm = entry.varName
          bsVar = "__purust_sbs_" <> nm
          bytesExpr = if entry.isBorrowed then nm <> ".as_bytes()" else nm <> ".as_str().as_bytes()"
          rFast = r
            { asciiStrByteSliceVars = Map.insert nm bsVar r.asciiStrByteSliceVars
            , knownAsciiStrVars = Map.insert nm "true" r.knownAsciiStrVars
            }
      in case Map.lookup nm r.knownAsciiStrVars of
        Just "true" ->
          "{\n    let " <> bsVar <> ": &[u8] = " <> bytesExpr <> ";\n    " <> innerEmit rFast <> "\n}"
        Just av | (withinConst && SCU.take 15 av == "__PURUST_ASCII_") || withinKnown ->
          "if " <> av <> " {\n    let " <> bsVar <> ": &[u8] = " <> bytesExpr <> ";\n    " <> innerEmit rFast <> "\n} else {\n    " <> innerEmit r <> "\n}"
        Nothing | withinUnknown ->
          let ascCheck = if entry.isDirectPursStr then "(" <> nm <> ").is_ascii_fast()" else "(" <> nm <> ").is_ascii()"
          in "if " <> ascCheck <> " {\n    let " <> bsVar <> ": &[u8] = " <> bytesExpr <> ";\n    " <> innerEmit rFast <> "\n} else {\n    " <> innerEmit r <> "\n}"
        _ -> innerEmit r
  in if reuseContext.devMode || Array.null eligible then emitLoop reuseContext
     else (Array.foldr wrapOne emitLoop eligible) reuseContext

wrapHoistedLoopArraySlicesMulti
  :: ValueEnums
  -> String
  -> Map.Map String (Array (Tuple String ExprType))
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array NeutralExpr
  -> (ReuseContext -> String)
  -> String
wrapHoistedLoopArraySlicesMulti valueEnums currentMod globalClassFields reuseContext loopBound varyingVars roots rawEmitLoop =
  let emitLoop r = wrapHoistedAsciiStrByteSlices currentMod r loopBound varyingVars roots rawEmitLoop
      specs = collectHoistableLoopArraysMany valueEnums currentMod globalClassFields reuseContext loopBound varyingVars roots
      sliceVarFor s = (if s.kind == "int" then "__purust_isl_" else if s.kind == "num" then "__purust_nsl_" else if s.kind == "f32" then "__purust_fsl_" else "__purust_bsl_") <> s.varName
      sliceMethodFor mode s = if s.kind == "int" then (if mode == "u8" then "byte_array_slice_now" else if mode == "i32" then "int32_array_slice_now" else if mode == "poly" then "int_slice_now" else "int_array_slice_now") else if s.kind == "num" then "number_array_slice_now" else if s.kind == "f32" then "float32_array_slice_now" else "boxed_array_slice_now"
      adtSliceVarFor s = "__purust_tsl_" <> s.varName
      addSlice mode r s sv =
        if s.kind == "int" then r
          { intArraySliceVars = Map.insert s.varName sv r.intArraySliceVars
          , byteSliceVars = if mode == "u8" then Set.insert s.varName r.byteSliceVars else Set.delete s.varName r.byteSliceVars
          , int32SliceVars = if mode == "i32" then Set.insert s.varName r.int32SliceVars else Set.delete s.varName r.int32SliceVars
          , polyIntSliceVars = if mode == "poly" then Set.insert s.varName r.polyIntSliceVars else Set.delete s.varName r.polyIntSliceVars
          }
        else if s.kind == "num" then r { numArraySliceVars = Map.insert s.varName sv r.numArraySliceVars }
        else if s.kind == "f32" then r { f32ArraySliceVars = Map.insert s.varName sv r.f32ArraySliceVars }
        else r { boxedArraySliceVars = Map.insert s.varName sv r.boxedArraySliceVars }
      smallRoots = Array.all (exprSizeWithin 180) roots
      wrapAdtVec s sv innerEmit r = case s.adtInner of
        Nothing -> innerEmit r
        Just ai ->
          let tsv = adtSliceVarFor s
              rAdt = r { adtArraySliceVars = Map.insert s.varName { sliceVar: tsv, innerAdt: ai.innerAdt, isScalarAdt: ai.isScalarAdt } r.adtArraySliceVars }
              vecBind =
                if ai.isScalarAdt then
                  "let " <> tsv <> ": std::vec::Vec<" <> ai.innerAdt <> "> = " <> sv <> ".iter().map(|__v| __v.unwrap_class::<" <> ai.innerAdt <> ">().clone()).collect();"
                else
                  "let " <> tsv <> ": std::vec::Vec<&" <> ai.innerAdt <> "> = " <> sv <> ".iter().map(|__v| __v.unwrap_class::<" <> ai.innerAdt <> ">()).collect();"
          in "if " <> sv <> ".len() <= 4096 {\n            " <> vecBind <> "\n            " <> innerEmit rAdt <> "\n        } else {\n            " <> innerEmit r <> "\n        }"
  in case specs of
    [] -> emitLoop reuseContext
    [ s0 ] ->
      let sv0 = sliceVarFor s0
      in if s0.kind == "int" then
           let rU8 = addSlice "u8" reuseContext s0 sv0
               r32 = addSlice "i32" reuseContext s0 sv0
               r64 = addSlice "i64" reuseContext s0 sv0
               slowBranch = "if let std::option::Option::Some(" <> sv0 <> ") = (" <> s0.varName <> ").int_array_slice_now() {\n        " <> wrapAdtVec s0 sv0 emitLoop r64 <> "\n    } else {\n        " <> emitLoop reuseContext <> "\n    }"
           in "if let std::option::Option::Some(" <> sv0 <> ") = (" <> s0.varName <> ").byte_array_slice_now() {\n        " <> wrapAdtVec s0 sv0 emitLoop rU8 <> "\n    } else if let std::option::Option::Some(" <> sv0 <> ") = (" <> s0.varName <> ").int32_array_slice_now() {\n        " <> wrapAdtVec s0 sv0 emitLoop r32 <> "\n    } else {\n        " <> wrapColdFallback slowBranch <> "\n    }"
         else
           let m0 = sliceMethodFor "i64" s0
               fastReuse = addSlice "i64" reuseContext s0 sv0
               fallback = if s0.isPoly then emitLoop reuseContext else wrapColdFallback (emitLoop reuseContext)
           in "if let std::option::Option::Some(" <> sv0 <> ") = (" <> s0.varName <> ")." <> m0 <> "() {\n        " <> wrapAdtVec s0 sv0 emitLoop fastReuse <> "\n    } else {\n        " <> fallback <> "\n    }"
    [ s0, s1 ] ->
      let sv0 = sliceVarFor s0
          sv1 = sliceVarFor s1
          wrap2 r = wrapAdtVec s0 sv0 (\r0 -> wrapAdtVec s1 sv1 emitLoop r0) r
          pairArm m0 m1 =
            let r = addSlice m1 (addSlice m0 reuseContext s0 sv0) s1 sv1
            in "if let (std::option::Option::Some(" <> sv0 <> "), std::option::Option::Some(" <> sv1 <> ")) = ((" <> s0.varName <> ")." <> sliceMethodFor m0 s0 <> "(), (" <> s1.varName <> ")." <> sliceMethodFor m1 s1 <> "()) {\n        " <> wrap2 r <> "\n    }"
      in if s0.kind == "int" && s1.kind == "int" then
           let coldPoly = (if smallRoots then "" else pairArm "i32" "u8" <> " else ") <> pairArm "poly" "poly" <> " else {\n        " <> emitLoop reuseContext <> "\n    }"
           in pairArm "u8" "i32"
             <> " else " <> pairArm "i32" "i32"
             <> " else " <> pairArm "u8" "u8"
             <> (if smallRoots then " else " <> pairArm "i32" "u8" else "")
             <> " else {\n        " <> wrapColdFallback coldPoly <> "\n    }"
         else if s0.kind == "int" || s1.kind == "int" then
           let slowBranch = pairArm "i64" "i64" <> " else {\n        " <> emitLoop reuseContext <> "\n    }"
           in pairArm "u8" "u8" <> " else " <> pairArm "i32" "i32" <> " else {\n        " <> wrapColdFallback slowBranch <> "\n    }"
         else
           let m0 = sliceMethodFor "i64" s0
               m1 = sliceMethodFor "i64" s1
               fastReuse = addSlice "i64" (addSlice "i64" reuseContext s0 sv0) s1 sv1
               fallback = if s0.isPoly || s1.isPoly then emitLoop reuseContext else wrapColdFallback (emitLoop reuseContext)
           in "if let (std::option::Option::Some(" <> sv0 <> "), std::option::Option::Some(" <> sv1 <> ")) = ((" <> s0.varName <> ")." <> m0 <> "(), (" <> s1.varName <> ")." <> m1 <> "()) {\n        " <> wrap2 fastReuse <> "\n    } else {\n        " <> fallback <> "\n    }"
    [ s0, s1, s2 ] ->
      let sv0 = sliceVarFor s0
          sv1 = sliceVarFor s1
          sv2 = sliceVarFor s2
          wrapAll r = wrapAdtVec s0 sv0 (\r0 -> wrapAdtVec s1 sv1 (\r1 -> wrapAdtVec s2 sv2 emitLoop r1) r0) r
          triArm m0 m1 m2 =
            let r = addSlice m2 (addSlice m1 (addSlice m0 reuseContext s0 sv0) s1 sv1) s2 sv2
            in "if let (std::option::Option::Some(" <> sv0 <> "), std::option::Option::Some(" <> sv1 <> "), std::option::Option::Some(" <> sv2 <> ")) = ((" <> s0.varName <> ")." <> sliceMethodFor m0 s0 <> "(), (" <> s1.varName <> ")." <> sliceMethodFor m1 s1 <> "(), (" <> s2.varName <> ")." <> sliceMethodFor m2 s2 <> "()) {\n        " <> wrapAll r <> "\n    }"
          intCount = (if s0.kind == "int" then 1 else 0) + (if s1.kind == "int" then 1 else 0) + (if s2.kind == "int" then 1 else 0)
      in if intCount >= 2 then
           let coldPoly = (if smallRoots then "" else triArm "u8" "u8" "u8" <> " else ") <> triArm "poly" "poly" "poly" <> " else {\n        " <> emitLoop reuseContext <> "\n    }"
           in (if s0.kind == "int" then triArm "u8" "i32" "i32" <> " else " else "")
             <> (if intCount == 2 && s0.kind == "int" && s1.kind == "int" then triArm "i32" "u8" "i32" <> " else " else "")
             <> triArm "i32" "i32" "i32"
             <> (if smallRoots then " else " <> triArm "u8" "u8" "u8" else "")
             <> " else {\n        " <> wrapColdFallback coldPoly <> "\n    }"
         else if intCount == 1 then
           let slowBranch = triArm "i64" "i64" "i64" <> " else {\n        " <> emitLoop reuseContext <> "\n    }"
           in triArm "u8" "u8" "u8" <> " else " <> triArm "i32" "i32" "i32" <> " else {\n        " <> wrapColdFallback slowBranch <> "\n    }"
         else
           let m0 = sliceMethodFor "i64" s0
               m1 = sliceMethodFor "i64" s1
               m2 = sliceMethodFor "i64" s2
               fastReuse = addSlice "i64" (addSlice "i64" (addSlice "i64" reuseContext s0 sv0) s1 sv1) s2 sv2
               fallback = if s0.isPoly || s1.isPoly || s2.isPoly then emitLoop reuseContext else wrapColdFallback (emitLoop reuseContext)
           in "if let (std::option::Option::Some(" <> sv0 <> "), std::option::Option::Some(" <> sv1 <> "), std::option::Option::Some(" <> sv2 <> ")) = ((" <> s0.varName <> ")." <> m0 <> "(), (" <> s1.varName <> ")." <> m1 <> "(), (" <> s2.varName <> ")." <> m2 <> "()) {\n        " <> wrapAll fastReuse <> "\n    } else {\n        " <> fallback <> "\n    }"
    _ -> emitLoop reuseContext
