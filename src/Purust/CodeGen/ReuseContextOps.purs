-- | ReuseContext shadowing, lazy fallback dispatch, pure-nullary detection, and local variable substitution.
module Purust.CodeGen.ReuseContextOps
  ( emptyReuseContext
  , shadowReuseVars
  , shadowLocalVars
  , clearValueTargets
  , clearBranchTargets
  , clearNestedFnLocals
  , enterClosureScope
  , closureCloneOutsideExpr
  , hasOutlineBlockingContext
  , isSpecialLocalVar
  , isNonBorrowableLocal
  , canBorrowLocalExpr
  , isDirectValueLocal
  , borrowValueLocalExpr
  , firstLazy
  , firstLazyOr
  , isDeadPureNullary
  , substLocalVar
  , isArenaLocalVar
  , isArenaRcInVar
  , arenaEnumForVar
  , isNarrowIntSlice
  , intSliceGetExpr
  , intSliceGetUncheckedExpr
  , intSliceGetOptExpr
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Literal(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Purust.Analysis.RecordLayouts (emptyTypedRecordLayouts)
import Purust.CodeGen.Types (ActiveArenaSpec, CountedAffineIdx(..), ReuseContext)
import Purust.CodeGen.Loop.SliceBceAnalysis (shadowSliceBce)
import Purust.CodeGen.TypeRepr (stripCodegenWrappers, freeVariables, localIdentOf, localVarName, sanitizeIdent)

-- | Evaluate lazy `Maybe` producers in order, returning the first `Just` without
-- | computing subsequent candidates (essential in strict PureScript).
firstLazy :: forall a. Array (Unit -> Maybe a) -> Maybe a
firstLazy fns = go 0
  where
  len = Array.length fns
  go i
    | i >= len = Nothing
    | otherwise = case Array.index fns i of
        Just f -> case f unit of
          Just x -> Just x
          Nothing -> go (i + 1)
        Nothing -> Nothing

-- | Like `firstLazy`, invoking the fallback thunk only when all candidates return `Nothing`.
firstLazyOr :: forall a. Array (Unit -> Maybe a) -> (Unit -> a) -> a
firstLazyOr fns fallback = case firstLazy fns of
  Just x -> x
  Nothing -> fallback unit

shadowLocalVars :: Array String -> ReuseContext -> ReuseContext
shadowLocalVars = shadowReuseVars

-- | Clear all active return/output-buffer targets when emitting a sub-expression
-- | that evaluates to a normal Rust value (e.g. a call argument or condition).
clearValueTargets :: ReuseContext -> ReuseContext
clearValueTargets ctx = ctx
  { targetArrayPush = Nothing
  , targetUnboxedRet = Nothing
  , targetUnboxedEffScalar = Nothing
  , targetStrOut = Nothing
  , targetCowStr = false
  }

-- | Clear output targets plus branch-only escape state (`deadCellCandidates`,
-- | `altFailJoin`) when evaluating a guard or branch condition.
clearBranchTargets :: ReuseContext -> ReuseContext
clearBranchTargets ctx = (clearValueTargets ctx)
  { deadCellCandidates = Map.empty
  , altFailJoin = Nothing
  , tcoLoopLabel = Nothing
  , tailLocalFnCaps = Map.empty
  }

-- | Clear stack/loop/slice/downcast local context that cannot remain valid
-- | inside a nested Rust `fn` item (before installing that worker's own params).
clearNestedFnLocals :: ReuseContext -> ReuseContext
clearNestedFnLocals ctx = (clearBranchTargets ctx)
  { borrowedTupleVars = Map.empty
  , directRecPtrVars = Map.empty
  , ownedDirectRecVars = Map.empty
  , intArraySliceVars = Map.empty
  , int32SliceVars = Set.empty
  , byteSliceVars = Set.empty
  , polyIntSliceVars = Set.empty
  , asciiStrByteSliceVars = Map.empty
  , sliceOnlyIntVars = Set.empty
  , numArraySliceVars = Map.empty
  , f32ArraySliceVars = Map.empty
  , boxedArraySliceVars = Map.empty
  , intSTArrVars = Map.empty
  , strBuilderVars = Map.empty
  , strBuilderFrozenVars = Map.empty
  , strBuilderDiscardRet = false
  , cpBuilderVars = Map.empty
  , cpBuilderFrozenVars = Map.empty
  , borrowedFrozenSTArrs = Map.empty
  , flatRecSliceVars = Map.empty
  , adtArraySliceVars = Map.empty
  , countedLoopBounds = Nothing
  , sliceBce = Nothing
  , localInt32Vars = Set.empty
  , smallMulIntVars = Set.empty
  , smallMulMaybeIntVars = Set.empty
  , downcastAdtVars = Map.empty
  , downcastMaybeAdtVars = Map.empty
  , hoistedCtorFields = Map.empty
  , provenIntCtorVars = Map.empty
  , loopAlwaysOkCtor = Map.empty
  , inPlaceCompact = Nothing
  , suffixCopySpec = Nothing
  , fusedInlineStr = Nothing
  , unwrappedUncurriedVars = Map.empty
  , lazySelfVars = Map.empty
  , worklistNextVars = Map.empty
  , spineInitVec = Nothing
  , localConstDicts = Map.filter (\d -> Set.isEmpty d.fvs) ctx.localConstDicts
  }

-- | Transition `ReuseContext` across a Rust `move ||` closure boundary: shadow
-- | the closure's parameters and strip every borrowed/stack/loop/arena/target
-- | representation that cannot escape into the closure body.
enterClosureScope :: Array String -> ReuseContext -> ReuseContext
enterClosureScope params ctx =
  let shadowed = shadowReuseVars params ctx
  in (clearNestedFnLocals shadowed)
    { unwrappedUncurriedVars = shadowed.unwrappedUncurriedVars
    , activeArena = Nothing
    , localArenaRecLoops = Map.empty
    , activeScopedEnv = Nothing
    , linearLoopMaps = Map.empty
    , borrowedRefValVars = Set.empty
    , borrowedRcAdtVars = Set.empty
    , borrowedFuncVars = Set.empty
    , borrowedPursStrVars = Set.empty
    , borrowedStrVars = Set.empty
    }

-- | Emit the Rust expression that clones/materializes an outer local `v` into an
-- | owned value suitable for capturing inside a `move ||` closure, handling direct
-- | record pointers and borrowed `&Value` / `&Rc` / `&str` parameters.
closureCloneOutsideExpr :: ReuseContext -> String -> String
closureCloneOutsideExpr reuseContext v =
  let sv = sanitizeIdent v
  in case Map.lookup v reuseContext.directRecPtrVars of
       Just dr -> "purust_core::" <> dr.structName <> "::into_value((*(" <> dr.ptrVar <> ")).clone())"
       Nothing ->
         if Set.member v reuseContext.borrowedRefValVars || Set.member v reuseContext.borrowedFuncVars || Set.member v reuseContext.borrowedPursStrVars then "(*" <> sv <> ").clone()"
         else if Set.member v reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> sv <> ")"
         else if Set.member v reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> sv <> ")"
         else sv <> ".clone()"

shadowReuseVars :: Array String -> ReuseContext -> ReuseContext
shadowReuseVars names ctx =
  Array.foldl (\r p ->
    if p == "_" then r
    else
      let s = sanitizeIdent p
      in if Set.member s r.borrowedStrVars
          || Set.member s r.stackStrVars
          || Map.member s r.packedStr7Vars
          || Map.member s r.knownAsciiStrVars
          || Map.member s r.asciiStrByteSliceVars
          || Set.member s r.knownAsciiCharVars
          || Set.member s r.borrowedAdtVars
          || Set.member s r.borrowedRcAdtVars
          || Set.member s r.borrowedRefValVars
          || Set.member s r.borrowedFuncVars
          || Set.member s r.borrowedPursStrVars
          || Map.member s r.directRecPtrVars
          || Map.member s r.ownedDirectRecVars
          || Map.member s r.borrowedTupleVars
          || Map.member s r.unboxedTupleElemVars
          || Map.member s r.worklistTupleParams
          || Map.member s r.worklistNextVars
          || Map.member s r.flatMapVars
          || Map.member s r.hoistedForeignObjVars
          || Map.member s r.linearLoopMaps
          || Map.member s r.linearMapScalarRec
          || Map.member s r.stackListParams
          || Map.member s r.twoListQueues
          || Map.member s r.unboxedVars
          || Map.member s r.unboxedRecStateVars
          || Map.member s r.snocVecParams
          || Map.member s r.snocStrParams
          || Set.member s r.stackStrAccParams
          || Map.member s r.intRefVars
          || Map.member s r.valRefVars
          || Map.member s r.intSTArrVars
          || Map.member s r.strBuilderVars
          || Map.member s r.strBuilderFrozenVars
          || Map.member s r.cpBuilderVars
          || Map.member s r.cpBuilderFrozenVars
          || Map.member s r.strBuilderWorkers
          || Array.any (\sw -> Array.elem s sw.captures) (Array.fromFoldable (Map.values r.strBuilderWorkers))
          || Map.member s r.intArraySliceVars
          || Set.member s r.int32SliceVars
          || Set.member s r.byteSliceVars
          || Set.member s r.polyIntSliceVars
          || Set.member s r.sliceOnlyIntVars
          || Map.member s r.numArraySliceVars
          || Map.member s r.f32ArraySliceVars
          || Map.member s r.boxedArraySliceVars
          || Map.member s r.borrowedFrozenSTArrs
          || Map.member s r.flatRecSliceVars
          || Map.member s r.adtArraySliceVars
          || isJust r.countedLoopBounds
          || isJust r.sliceBce
          || Map.member s r.downcastAdtVars
          || Map.member s r.downcastMaybeAdtVars
          || not (Map.isEmpty r.hoistedCtorFields)
          || Map.member s r.scalarizedRecExitVars
          || Map.member s r.hoParamVars
          || Map.member s r.lazySelfVars
          || Map.member s r.knownValPayloadTys
          || Map.member s r.deferredDirectEffVars
          || Map.member s r.localDirectFns
          || Array.any (\lf -> Array.elem s lf.captures) (Array.fromFoldable (Map.values r.localDirectFns))
          || Map.member s r.stWorkerSpecs
          || Array.any (\sw -> Array.elem s sw.captures) (Array.fromFoldable (Map.values r.stWorkerSpecs))
          || not (Map.isEmpty r.provenIntCtorVars)
          || Map.member s r.loopAlwaysOkCtor
          || isJust r.inPlaceCompact
          || isJust r.suffixCopySpec
          || isJust r.fusedInlineStr
          || isJust r.activeArena
          || Map.member s r.localArenaRecLoops
          || Set.member s r.localInt32Vars
          || Set.member s r.smallMulIntVars
          || Set.member s r.smallMulMaybeIntVars
          || not (Map.isEmpty r.localRangeFns)
          || Map.member s r.hoistedRefs
          || Map.member s r.unboxedLocalRecs
          || Map.member s r.unwrappedUncurriedVars
          || Map.member s r.deadCellCandidates
          || (not (Map.isEmpty r.localConstDicts) && (Map.member s r.localConstDicts || Array.any (\d -> Set.member s d.fvs) (Array.fromFoldable (Map.values r.localConstDicts))))
          || maybe false (\ase -> ase.envParam == s) r.activeScopedEnv then
          r
            { hoistedRefs = Map.delete s r.hoistedRefs
            , unboxedLocalRecs = Map.delete s r.unboxedLocalRecs
            , unwrappedUncurriedVars = Map.delete s r.unwrappedUncurriedVars
            , deadCellCandidates = Map.delete s r.deadCellCandidates
            , borrowedStrVars = Set.delete s r.borrowedStrVars
            , stackStrVars = Set.delete s r.stackStrVars
            , packedStr7Vars = Map.delete s r.packedStr7Vars
            , knownAsciiStrVars = Map.delete s r.knownAsciiStrVars
            , asciiStrByteSliceVars = Map.delete s r.asciiStrByteSliceVars
            , knownAsciiCharVars = Set.delete s r.knownAsciiCharVars
            , borrowedAdtVars = Set.delete s r.borrowedAdtVars
            , borrowedRcAdtVars = Set.delete s r.borrowedRcAdtVars
            , borrowedRefValVars = Set.delete s r.borrowedRefValVars
            , borrowedFuncVars = Set.delete s r.borrowedFuncVars
            , borrowedPursStrVars = Set.delete s r.borrowedPursStrVars
            , directRecPtrVars = Map.delete s r.directRecPtrVars
            , ownedDirectRecVars = Map.delete s r.ownedDirectRecVars
            , borrowedTupleVars = Map.delete s r.borrowedTupleVars
            , unboxedTupleElemVars = Map.delete s r.unboxedTupleElemVars
            , worklistTupleParams = Map.delete s r.worklistTupleParams
            , worklistNextVars = Map.delete s r.worklistNextVars
            , flatMapVars = Map.delete s r.flatMapVars
            , hoistedForeignObjVars = Map.delete s r.hoistedForeignObjVars
            , linearLoopMaps = Map.delete s r.linearLoopMaps
            , linearMapScalarRec = Map.delete s r.linearMapScalarRec
            , stackListParams = Map.delete s r.stackListParams
            , twoListQueues = Map.delete s r.twoListQueues
            , unboxedVars = Map.delete s r.unboxedVars
            , unboxedRecStateVars = Map.delete s r.unboxedRecStateVars
            , snocVecParams = Map.delete s r.snocVecParams
            , snocStrParams = Map.delete s r.snocStrParams
            , stackStrAccParams = Set.delete s r.stackStrAccParams
            , intRefVars = Map.delete s r.intRefVars
            , valRefVars = Map.delete s r.valRefVars
            , intSTArrVars = Map.delete s r.intSTArrVars
            , strBuilderVars = Map.delete s r.strBuilderVars
            , strBuilderFrozenVars = Map.delete s r.strBuilderFrozenVars
            , cpBuilderVars = Map.delete s r.cpBuilderVars
            , cpBuilderFrozenVars = Map.delete s r.cpBuilderFrozenVars
            , strBuilderWorkers = Map.filter (\sw -> not (Array.elem s sw.captures)) (Map.delete s r.strBuilderWorkers)
            , intArraySliceVars = Map.delete s r.intArraySliceVars
            , int32SliceVars = Set.delete s r.int32SliceVars
            , byteSliceVars = Set.delete s r.byteSliceVars
            , polyIntSliceVars = Set.delete s r.polyIntSliceVars
            , sliceOnlyIntVars = Set.delete s r.sliceOnlyIntVars
            , numArraySliceVars = Map.delete s r.numArraySliceVars
            , f32ArraySliceVars = Map.delete s r.f32ArraySliceVars
            , boxedArraySliceVars = Map.delete s r.boxedArraySliceVars
            , borrowedFrozenSTArrs = Map.delete s r.borrowedFrozenSTArrs
            , flatRecSliceVars = Map.delete s r.flatRecSliceVars
            , adtArraySliceVars = Map.delete s r.adtArraySliceVars
            , countedLoopBounds = r.countedLoopBounds >>= \clb ->
                if s == clb.idxVar then Nothing
                else
                  let affClean = Map.filter (\aff -> case aff of
                        AffRowMajor x -> x.rowVar /= s && x.strideVar /= s
                        AffColMajor x -> x.strideVar /= s && x.colVar /= s
                      ) (Map.delete s clb.affineAliases)
                  in Just (clb { invariantIntVars = Set.delete s clb.invariantIntVars, idxAliases = Map.filter (\co -> co.base /= Just s) (Map.delete s clb.idxAliases), affineAliases = affClean, boundedRoVars = Set.delete s clb.boundedRoVars, boundedRoIdxAliases = Map.filter (\br -> br.base /= Just s && br.local /= s) (Map.delete s clb.boundedRoIdxAliases), provenSTRoSlices = Map.filterWithKey (\(Tuple arrNm mbBase) _ -> arrNm /= s && mbBase /= Just s) clb.provenSTRoSlices, guardedInvIntReads = Set.filter (\(Tuple arrNm (Tuple bv _)) -> arrNm /= s && bv /= s) clb.guardedInvIntReads })
            , sliceBce = r.sliceBce >>= shadowSliceBce s
            , downcastAdtVars = Map.delete s r.downcastAdtVars
            , downcastMaybeAdtVars = Map.delete s r.downcastMaybeAdtVars
            , hoistedCtorFields = Map.filter (\hf -> hf.baseVar /= s) r.hoistedCtorFields
            , scalarizedRecExitVars = Map.delete s r.scalarizedRecExitVars
            , hoParamVars = Map.delete s r.hoParamVars
            , lazySelfVars = Map.delete s r.lazySelfVars
            , knownValPayloadTys = Map.delete s r.knownValPayloadTys
            , deferredDirectEffVars = Map.delete s r.deferredDirectEffVars
            , localDirectFns = Map.filter (\lf -> not (Array.elem s lf.captures)) (Map.delete s r.localDirectFns)
            , tailLocalFnCaps = Map.mapMaybe (\cs -> let cs' = Set.delete s cs in if Set.isEmpty cs' then Nothing else Just cs') (Map.delete s r.tailLocalFnCaps)
            , stWorkerSpecs = Map.filter (\sw -> not (Array.elem s sw.captures)) (Map.delete s r.stWorkerSpecs)
            , inPlaceCompact = r.inPlaceCompact >>= \ip -> if s == ip.arrVar || s == ip.svParam || s == ip.idxParam then Nothing else Just ip
            , suffixCopySpec = r.suffixCopySpec >>= \ip -> if s == ip.arrVar || s == ip.svParam || s == ip.idxParam then Nothing else Just ip
            , fusedInlineStr = r.fusedInlineStr >>= \fis -> if s == fis.curParam || s == fis.accParam then Nothing else Just fis
            , provenIntCtorVars = Map.filter (\pi -> pi.varName /= s) r.provenIntCtorVars
            , loopAlwaysOkCtor = Map.delete s r.loopAlwaysOkCtor
            , activeArena = map (\ar -> ar { localArenaVars = Set.delete s ar.localArenaVars, rcInParams = Set.delete s ar.rcInParams }) r.activeArena
            , localArenaRecLoops = Map.delete s r.localArenaRecLoops
            , localInt32Vars = Set.delete s r.localInt32Vars
            , smallMulIntVars = Set.delete s r.smallMulIntVars
            , smallMulMaybeIntVars = Set.delete s r.smallMulMaybeIntVars
            , localRangeFns = Map.filter (\lr -> not (Set.member s (freeVariables lr.loExpr))) (Map.delete s r.localRangeFns)
            , localConstDicts = if Map.isEmpty r.localConstDicts then r.localConstDicts else Map.filter (\d -> not (Set.member s d.fvs)) (Map.delete s r.localConstDicts)
            , activeScopedEnv = r.activeScopedEnv >>= \ase -> if ase.envParam == s then Nothing else Just ase
            }
        else r
  ) ctx names

-- | True when a local-scope non-local control-flow target or special block
-- | emitter is active, preventing outlining a sub-expression into
-- | `purust_core::__purust_outline(move || ...)`.
hasOutlineBlockingContext :: ReuseContext -> Boolean
hasOutlineBlockingContext r =
  isJust r.countedLoopBounds
    || isJust r.sliceBce
    || isJust r.inPlaceCompact
    || isJust r.suffixCopySpec
    || isJust r.fusedInlineStr
    || isJust r.activeArena
    || isJust r.activeScopedEnv
    || isJust r.targetUnboxedRet
    || isJust r.targetUnboxedEffScalar
    || isJust r.targetArrayPush
    || isJust r.targetStrOut
    || not (Map.isEmpty r.strBuilderVars)
    || not (Map.isEmpty r.strBuilderFrozenVars)
    || not (Map.isEmpty r.cpBuilderVars)
    || not (Map.isEmpty r.cpBuilderFrozenVars)
    || not (Map.isEmpty r.asciiStrByteSliceVars)
    || r.strBuilderDiscardRet
    || isJust r.altFailJoin
    || isJust r.spineInitVec
    || r.targetCowStr
    || not (Map.isEmpty r.deadCellCandidates)
    || not (Map.isEmpty r.hoistedCtorFields)
    || not (Map.isEmpty r.provenIntCtorVars)
    || not (Map.isEmpty r.localDirectFns)
    || Array.any (\sw -> not (Array.null sw.captures)) (Array.fromFoldable (Map.values r.stWorkerSpecs))
    || not (Map.isEmpty r.localRangeFns)
    || not (Map.isEmpty r.localStrBorrowLoops)
    || not (Map.isEmpty r.localAdtBorrowLoops)
    || not (Map.isEmpty r.localStrAsciiLoops)
    || not (Map.isEmpty r.localCapAsciiLoops)
    || not (Map.isEmpty r.flatMapFoldLoops)
    || not (Map.isEmpty r.localArenaRecLoops)

-- | True when local variable `v` has a non-standard Rust representation
-- | (borrowed reference, unboxed multi-var split, mutable slice/ref, etc.)
-- | and therefore must not be cloned/moved across an `__purust_outline` boundary.
isSpecialLocalVar :: ReuseContext -> String -> Boolean
isSpecialLocalVar r v =
  Map.member v r.hoistedRefs
    || Map.member v r.intRefVars
    || Map.member v r.valRefVars
    || Map.member v r.intSTArrVars
    || Map.member v r.strBuilderVars
    || Map.member v r.strBuilderFrozenVars
    || Map.member v r.cpBuilderVars
    || Map.member v r.cpBuilderFrozenVars
    || Map.member v r.intArraySliceVars
    || Set.member v r.int32SliceVars
    || Set.member v r.byteSliceVars
    || Set.member v r.polyIntSliceVars
    || Set.member v r.sliceOnlyIntVars
    || Map.member v r.numArraySliceVars
    || Map.member v r.f32ArraySliceVars
    || Map.member v r.boxedArraySliceVars
    || Map.member v r.borrowedFrozenSTArrs
    || Map.member v r.flatRecSliceVars
    || Map.member v r.adtArraySliceVars
    || Map.member v r.downcastAdtVars
    || Map.member v r.downcastMaybeAdtVars
    || Map.member v r.scalarizedRecExitVars
    || Map.member v r.directRecPtrVars
    || Map.member v r.ownedDirectRecVars
    || Map.member v r.borrowedTupleVars
    || Map.member v r.unboxedTupleElemVars
    || Map.member v r.worklistTupleParams
    || Map.member v r.worklistNextVars
    || Map.member v r.flatMapVars
    || Map.member v r.hoistedForeignObjVars
    || Map.member v r.linearLoopMaps
    || Map.member v r.linearMapScalarRec
    || Map.member v r.stackListParams
    || Map.member v r.twoListQueues
    || Map.member v r.unboxedVars
    || Map.member v r.unboxedRecStateVars
    || Map.member v r.unboxedLocalRecs
    || Map.member v r.snocVecParams
    || Map.member v r.snocStrParams
    || Set.member v r.stackStrAccParams
    || Map.member v r.hoParamVars
    || Map.member v r.lazySelfVars
    || Map.member v r.deferredDirectEffVars
    || Map.member v r.unwrappedUncurriedVars
    || Set.member v r.borrowedStrVars
    || Set.member v r.borrowedAdtVars
    || Set.member v r.borrowedRcAdtVars
    || Set.member v r.borrowedRefValVars
    || Set.member v r.borrowedFuncVars
    || Set.member v r.borrowedPursStrVars
    || Set.member v r.stackStrVars
    || Map.member v r.packedStr7Vars
    || Map.member v r.knownAsciiStrVars
    || Set.member v r.knownAsciiCharVars
    || Set.member v r.localInt32Vars
    || Set.member v r.smallMulIntVars
    || Set.member v r.smallMulMaybeIntVars

-- | True when local variable `v` has a non-standard Rust representation
-- | whose emission as a plain boxed value consumes (moves) `v` when `v` is
-- | absent from `alive`. Stripping `v` from `alive` around a read-only borrow
-- | of `emitExpr ... (Local v)` is unsound and causes E0382 use-after-move.
isNonBorrowableLocal :: ReuseContext -> String -> Boolean
isNonBorrowableLocal r v =
  Map.member v r.unboxedVars
    || Map.member v r.unboxedRecStateVars
    || Map.member v r.scalarizedRecExitVars
    || Map.member v r.directRecPtrVars
    || Map.member v r.ownedDirectRecVars
    || Map.member v r.hoParamVars
    || Map.member v r.deferredDirectEffVars
    || Map.member v r.snocVecParams
    || Map.member v r.snocStrParams
    || Map.member v r.linearLoopMaps
    || Set.member v r.stackStrVars

-- | True when `e` is a local variable that can safely be omitted from `alive`
-- | for a read-only borrow of `emitExpr ... e` without moving an unboxed or
-- | virtual backing value.
canBorrowLocalExpr :: ReuseContext -> NeutralExpr -> Boolean
canBorrowLocalExpr r e = case localVarName e of
  Just nm -> not (isNonBorrowableLocal r nm)
  Nothing -> false

-- | True when local variable `v` (whose PureScript type lowers to
-- | `crate::UnknownType`) is bound in Rust directly as either an owned `Value`
-- | or a borrowed `&Value` (`borrowedRefValVars`), so read-only `&self`
-- | methods and `&Value` borrows can use `v` directly without cloning.
isDirectValueLocal :: ReuseContext -> String -> Boolean
isDirectValueLocal r v =
  not
    ( Map.member v r.intRefVars
        || Map.member v r.valRefVars
        || Map.member v r.intSTArrVars
        || Map.member v r.strBuilderVars
        || Map.member v r.strBuilderFrozenVars
        || Map.member v r.cpBuilderVars
        || Map.member v r.cpBuilderFrozenVars
        || Set.member v r.sliceOnlyIntVars
        || Map.member v r.scalarizedRecExitVars
        || Map.member v r.directRecPtrVars
        || Map.member v r.ownedDirectRecVars
        || Map.member v r.borrowedTupleVars
        || Map.member v r.unboxedTupleElemVars
        || Map.member v r.worklistTupleParams
        || Map.member v r.worklistNextVars
        || Map.member v r.flatMapVars
        || Map.member v r.hoistedForeignObjVars
        || Map.member v r.linearLoopMaps
        || Map.member v r.linearMapScalarRec
        || Map.member v r.stackListParams
        || Map.member v r.twoListQueues
        || Map.member v r.unboxedVars
        || Map.member v r.unboxedRecStateVars
        || Map.member v r.unboxedLocalRecs
        || Map.member v r.snocVecParams
        || Map.member v r.snocStrParams
        || Set.member v r.stackStrAccParams
        || Map.member v r.hoParamVars
        || Map.member v r.lazySelfVars
        || Map.member v r.deferredDirectEffVars
        || Map.member v r.localDirectFns
        || Set.member v r.borrowedStrVars
        || Set.member v r.borrowedAdtVars
        || Set.member v r.borrowedRcAdtVars
        || Set.member v r.borrowedFuncVars
        || Set.member v r.stackStrVars
        || Set.member v r.localInt32Vars
        || isArenaLocalVar r.activeArena v
        || isArenaRcInVar r.activeArena v
    )

-- | Borrow a direct Value local as `&crate::UnknownType` without cloning.
borrowValueLocalExpr :: ReuseContext -> String -> String
borrowValueLocalExpr r v =
  if Set.member v r.borrowedRefValVars then v else "&" <> v

isDeadPureNullary :: NeutralExpr -> Boolean
isDeadPureNullary e = case stripCodegenWrappers e of
  NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.null fs
  NeutralExpr (Lit (LitInt _)) -> true
  NeutralExpr (Lit (LitNumber _)) -> true
  NeutralExpr (Lit (LitBoolean _)) -> true
  NeutralExpr (Lit (LitChar _)) -> true
  NeutralExpr (Lit (LitString _)) -> true
  _ -> false

substLocalVar :: String -> NeutralExpr -> NeutralExpr -> NeutralExpr
substLocalVar target repl = go
  where
  go e@(NeutralExpr syn) =
    if not (Set.member target (freeVariables e)) then e
    else case syn of
      Local mbId lvl | localIdentOf mbId lvl == target -> repl
      Let mbId lvl v b ->
        let nm = localIdentOf mbId lvl
        in NeutralExpr (Let mbId lvl (go v) (if nm == target then b else go b))
      EffectBind mbId lvl v b ->
        let nm = localIdentOf mbId lvl
        in NeutralExpr (EffectBind mbId lvl (go v) (if nm == target then b else go b))
      Abs ps b ->
        if Array.any (\(Tuple m l) -> localIdentOf m l == target) (NonEmptyArray.toArray ps) then e
        else NeutralExpr (Abs ps (go b))
      UncurriedAbs ps b ->
        if Array.any (\(Tuple m l) -> localIdentOf m l == target) ps then e
        else NeutralExpr (UncurriedAbs ps (go b))
      UncurriedEffectAbs ps b ->
        if Array.any (\(Tuple m l) -> localIdentOf m l == target) ps then e
        else NeutralExpr (UncurriedEffectAbs ps (go b))
      LetRec l bs b ->
        if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == target) (NonEmptyArray.toArray bs) then e
        else NeutralExpr (LetRec l (map (\(Tuple n v) -> Tuple n (go v)) bs) (go b))
      _ -> NeutralExpr (map go syn)

isArenaLocalVar :: Maybe ActiveArenaSpec -> String -> Boolean
isArenaLocalVar mbArena v = case mbArena of
  Just ar -> Set.member v ar.localArenaVars
  Nothing -> false

isArenaRcInVar :: Maybe ActiveArenaSpec -> String -> Boolean
isArenaRcInVar mbArena v = case mbArena of
  Just ar -> Set.member v ar.rcInParams
  Nothing -> false

arenaEnumForVar :: Maybe ActiveArenaSpec -> String -> String -> String
arenaEnumForVar mbArena varNm defaultEnum = case mbArena of
  Just ar | Set.member varNm ar.localArenaVars && defaultEnum == "crate::" <> ar.adt.rustEnumName ->
    "crate::" <> ar.adt.arenaEnumName
  _ -> defaultEnum

isNarrowIntSlice :: ReuseContext -> String -> Boolean
isNarrowIntSlice r nm = Set.member nm r.int32SliceVars || Set.member nm r.byteSliceVars

intSliceGetExpr :: ReuseContext -> String -> String -> String -> String
intSliceGetExpr r nm sv uExpr =
  if Set.member nm r.polyIntSliceVars then sv <> ".get_i64(" <> uExpr <> ")"
  else if isNarrowIntSlice r nm then "(" <> sv <> "[" <> uExpr <> "] as i64)"
  else sv <> "[" <> uExpr <> "]"

intSliceGetUncheckedExpr :: ReuseContext -> String -> String -> String -> String
intSliceGetUncheckedExpr r nm sv uExpr =
  if Set.member nm r.polyIntSliceVars then "unsafe { " <> sv <> ".get_unchecked_i64(" <> uExpr <> ") }"
  else if isNarrowIntSlice r nm then "(unsafe { *" <> sv <> ".get_unchecked(" <> uExpr <> ") } as i64)"
  else "unsafe { *" <> sv <> ".get_unchecked(" <> uExpr <> ") }"

intSliceGetOptExpr :: ReuseContext -> String -> String -> String -> String
intSliceGetOptExpr r nm sv uExpr =
  if Set.member nm r.polyIntSliceVars then sv <> ".get_opt_i64(" <> uExpr <> ")"
  else if isNarrowIntSlice r nm then sv <> ".get(" <> uExpr <> ").copied().map(|__x| __x as i64)"
  else sv <> ".get(" <> uExpr <> ").copied()"

emptyReuseContext :: ReuseContext
emptyReuseContext =
  { workers: Set.empty
  , childCases: Map.empty
  , postChildCases: Map.empty
  , closedCalls: Set.empty
  , plainTrees: Set.empty
  , functionIterators: Set.empty
  , privateWorkers: Set.empty
  , constructors: Map.empty
  , uncurriedFns: Map.empty
  , balancedSlabPairs: []
  , localOrdKinds: Map.empty
  , localListMapAliases: Set.empty
  , localListFilterAliases: Set.empty
  , tcoListProducers: Map.empty
  , tcoListConsumers: Map.empty
  , hasStandardMap: false
  , hasStandardListTypes: false
  , hasStandardListMod: false
  , hoistedRefs: Map.empty
  , intRefVars: Map.empty
  , valRefVars: Map.empty
  , intSTArrVars: Map.empty
  , hasLockedOuterSTArr: false
  , intArraySliceVars: Map.empty
  , int32SliceVars: Set.empty
  , byteSliceVars: Set.empty
  , polyIntSliceVars: Set.empty
  , sliceOnlyIntVars: Set.empty
  , numArraySliceVars: Map.empty
  , f32ArraySliceVars: Map.empty
  , boxedArraySliceVars: Map.empty
  , borrowedFrozenSTArrs: Map.empty
  , flatRecSliceVars: Map.empty
  , adtArraySliceVars: Map.empty
  , plainScalarAdts: Set.empty
  , countedLoopBounds: Nothing
  , sliceBce: Nothing
  , downcastAdtVars: Map.empty
  , downcastMaybeAdtVars: Map.empty
  , hoistedCtorFields: Map.empty
  , scalarizedRecExitVars: Map.empty
  , localEqWorkers: Map.empty
  , localEqAliases: Map.empty
  , borrowedAdtVars: Set.empty
  , borrowedRcAdtVars: Set.empty
  , borrowedRefValVars: Set.empty
  , borrowedFuncVars: Set.empty
  , borrowedPursStrVars: Set.empty
  , directRecPtrVars: Map.empty
  , ownedDirectRecVars: Map.empty
  , borrowedTupleVars: Map.empty
  , unboxedTupleElemVars: Map.empty
  , borrowedStrVars: Set.empty
  , stackStrVars: Set.empty
  , packedStr7Vars: Map.empty
  , knownRecordShapes: Set.empty
  , typedRecordLayouts: emptyTypedRecordLayouts
  , strBorrowFns: Map.empty
  , ffiPborrowFns: Map.empty
  , localPborrowFns: Map.empty
  , exportedPborrowFns: Set.empty
  , roStrMapFns: Map.empty
  , roStrMapForeachStrFns: Set.empty
  , constCharArrays: Map.empty
  , constStaticSliceCafs: Map.empty
  , snocVecParams: Map.empty
  , inPlaceCompact: Nothing
  , suffixCopySpec: Nothing
  , snocStrParams: Map.empty
  , stackStrAccParams: Set.empty
  , fusedInlineStr: Nothing
  , worklistTupleParams: Map.empty
  , worklistNextVars: Map.empty
  , localStrBorrowLoops: Map.empty
  , localAdtBorrowLoops: Map.empty
  , flatMapVars: Map.empty
  , hoistedForeignObjVars: Map.empty
  , flatMapFoldLoops: Map.empty
  , linearLoopMaps: Map.empty
  , linearMapScalarRec: Map.empty
  , stackListParams: Map.empty
  , localStackAdts: Map.empty
  , spineProducers: Map.empty
  , spineConsumers: Map.empty
  , spineInitVec: Nothing
  , twoListQueues: Map.empty
  , adtBorrowFns: Map.empty
  , valBorrowFns: Map.empty, sliceForwardFns: Map.empty
  , flatRecFns: Map.empty
  , localStateIdApps: Set.empty
  , phantomFunctors: Set.empty
  , localConstDicts: Map.empty
  , localTraversables: Map.empty
  , localCtorHelpers: Map.empty
  , localFoldStepFns: Map.empty
  , localRecordHelpers: Map.empty
  , endoListBuilders: Map.empty
  , revAccListBuilders: Map.empty
  , unwrappedUncurriedVars: Map.empty
  , unboxedRetFns: Map.empty
  , exportedUnboxedRetFnKeys: Set.empty
  , unboxedAsciiFns: Map.empty
  , sborrowAsciiFns: Map.empty
  , localStrAsciiLoops: Map.empty
  , localCapAsciiLoops: Map.empty
  , knownAsciiStrVars: Map.empty
  , asciiStrByteSliceVars: Map.empty
  , knownAsciiCharVars: Set.empty
  , unboxedVars: Map.empty
  , unboxedRecStateVars: Map.empty
  , unboxedRecStateFns: Map.empty
  , tcoRecValFns: Map.empty
  , unboxedLocalRecs: Map.empty
  , targetUnboxedRet: Nothing
  , targetUnboxedEffScalar: Nothing
  , localTakeDummies: Map.empty
  , hoSpecFns: Map.empty
  , hoParamVars: Map.empty
  , lazySelfVars: Map.empty
  , directEffFns: Map.empty
  , deferredDirectEffVars: Map.empty
  , localDirectFns: Map.empty
  , tailLocalFnCaps: Map.empty
  , stWorkerSpecs: Map.empty
  , deadCellCandidates: Map.empty
  , knownValPayloadTys: Map.empty
  , targetArrayPush: Nothing
  , provenIntCtorVars: Map.empty
  , loopAlwaysOkCtor: Map.empty
  , altFailJoin: Nothing
  , tcoLoopLabel: Nothing
  , headPeelListFns: Map.empty
  , rangeListFns: Map.empty
  , localRangeFns: Map.empty
  , arenaAdts: Map.empty
  , arenaFns: Map.empty
  , arenaEqWorkers: Set.empty
  , activeArena: Nothing
  , localArenaRecLoops: Map.empty
  , stringIntoFns: Map.empty
  , optStringIntoFns: Map.empty
  , strBuilderVars: Map.empty
  , strBuilderFrozenVars: Map.empty
  , strBuilderWorkers: Map.empty
  , strBuilderDiscardRet: false
  , cpBuilderVars: Map.empty
  , cpBuilderFrozenVars: Map.empty
  , targetStrOut: Nothing
  , localInt32Vars: Set.empty
  , smallMulIntVars: Set.empty
  , smallMulMaybeIntVars: Set.empty
  , scopedEnvFns: Map.empty
  , activeScopedEnv: Nothing
  , cowStrTupleFns: Map.empty
  , targetCowStr: false
  , labelDepth: 0
  , devMode: false
  , autoPar: true, threadedMode: false, privateArcAdts: Set.empty, localPureFns: Map.empty, gpuCtx: Nothing, extGpuMods: Map.empty, explainRouting: false
  }
