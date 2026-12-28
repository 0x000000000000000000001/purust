-- | Shared data structures, loop specs, and reuse context types for Rust codegen.
module Purust.CodeGen.Types
  ( FlatMapKind(..)
  , LinearLoopMapKind(..)
  , LinearLoopMapInfo
  , StackUnboxedCtor
  , StackUnboxedAdt
  , StackAdtSpec
  , StackListInfo
  , StackListUpdate(..)
  , QueueElemKind(..)
  , TwoListQueueInfo
  , TwoListQueueUpdate(..)
  , UnboxedRetKind(..)
  , module STWorkerTypesReExport
  , CountedOffset
  , CountedAffineIdx(..)
  , CountedLoopBounds
  , SliceBceInvBase(..)
  , SliceBceIdx
  , SliceBceContext
  , DirectEffFnInfo
  , AltFailJoin
  , HeadPeelListFn
  , RangeListFn
  , LocalRangeFn
  , ReuseContext
  , LoopContext
  , ArrayPushTarget(..)
  , OptStringIntoSpec, StrBuilderVar, StrBuilderFrozenVar
  , ArrayView
  , CyclicViewLoopSpec
  , InlineEffectLoop(..)
  , ArrayMonadKind(..)
  , SortOrdKind(..)
  , EqElemKind(..)
  , PayloadGuess(..)
  , ArrayIntrinsic(..)
  , PureTailRecKind(..)
  , ScalarFieldInfo
  , FusedOptCall(..)
  , InPlaceCompactSpec
  , FusedInlineStrSpec
  , WorklistSlotKind(..)
  , WorklistTupleParam
  , UnboxedTupleElemVar
  , UnboxedRecField
  , UnboxedRecStateVar
  , UnboxedRecStateFnSpec
  , SpineProducerInfo
  , SpineConsumerInfo
  , SpineInitVec
  , CpsTree(..)
  , VirtualRecOp(..)
  , VirtualField(..)
  , ClosedLoopCell(..)
  , LinearStrMapOp(..)
  , TupleMapBatchStep(..)
  , TupleMapBatchPipeline
  , FlatMapSource(..)
  , LinearMapUpdate(..)
  , TrmcListFilterSpec
  , RevAccListBuilder
  , ArenaCtorSpec
  , ArenaAdtSpec
  , ArenaFnSpec
  , ScopedEnvKeyKind(..)
  , ScopedEnvValKind(..)
  , ScopedEnvFnSpec
  , ActiveScopedEnv
  , ActiveArenaSpec
  , EmitExprFn
  , ExprCtx
  ) where

import Prelude
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.Syntax (Level)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.CodeGen.Array.RoutingTypes (GpuExportMod, PureFnInfo, STArrElemKind, STWorkerSpec, SliceForwardParam, StrBuilderWorkerSpec, StringIntoSpec)
import Purust.CodeGen.Array.RoutingTypes (STArrElemKind(..), STWorkerParam, STWorkerRetKind(..), STWorkerSpec, SliceForwardParam, StrBuilderWorkerSpec, StringIntoSpec) as STWorkerTypesReExport
import Purust.Analysis.ChildCalls as ChildCalls
import Purust.Analysis.RecordLayouts (TypedRecordLayouts)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.BalancedLoop (BalancedSlabPair)
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics (KeyOrd)
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident, Qualified)
import Data.Tuple (Tuple)
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Maybe (Maybe)

data FlatMapKind
  = FlatIntSet
  | FlatIntHashMap
  | FlatSortedMap
  | FlatStrHashMap
  | FlatStrBorrowedHashMap
  | FlatStrIntBorrowedHashMap
  | FlatTupleHashMap
  | FlatTupleBorrowedIntHashMap
  | FlatForeignObject

derive instance eqFlatMapKind :: Eq FlatMapKind

data LinearLoopMapKind
  = LinearIntSet
  | LinearIntMap
  | LinearIntBoolPairMap
  | LinearStringMap
  | LinearStringIntMap
  | LinearTupleIntStrMap
  | LinearTupleIntStrMapFlat
  | LinearTupleIntStrMapBorrowedInt
  | LinearRoDenseIntMap
  | LinearRoStrHashMap
  | LinearFoldHashMap KeyOrd

derive instance eqLinearLoopMapKind :: Eq LinearLoopMapKind

type LinearLoopMapInfo =
  { kind :: LinearLoopMapKind
  , varName :: String
  }

type StackUnboxedCtor =
  { ctorFqn :: String
  , rustCtor :: String
  , arity :: Int
  , tag :: Int
  , isInt :: Boolean
  }

type StackUnboxedAdt =
  { adtRepr :: String
  , ctors :: Array StackUnboxedCtor
  , hasIntPayload :: Boolean
  }

type StackAdtSpec =
  { adtMod :: String
  , adtModDotted :: String
  , adtTypeName :: String
  , nilCtorName :: String
  , consCtorName :: String
  , payloadTy :: ExprType
  , payloadRepr :: String
  , payloadIsValue :: Boolean
  , payloadIsCopy :: Boolean
  }

type StackListInfo =
  { paramIdx :: Int
  , paramName :: String
  , spec :: StackAdtSpec
  , baseVar :: String
  , ovVar :: String
  , neVar :: String
  , tagVar :: String
  , valVar :: String
  , intValVar :: String
  , elEnumName :: String
  , hasSame :: Boolean
  , lazyUnpopped :: Boolean
  , unboxedAdt :: Maybe StackUnboxedAdt
  }

data StackListUpdate
  = StackTail
  | StackSame
  | StackCons NeutralExpr StackListUpdate
  | StackFoldrCons NeutralExpr NeutralExpr String NeutralExpr StackListUpdate

data QueueElemKind
  = QueueValue
  | QueueInt
  | QueueTupleIntInt

derive instance eqQueueElemKind :: Eq QueueElemKind

type TwoListQueueInfo =
  { paramIdx :: Int
  , paramName :: String
  , varName :: String
  , frontField :: String
  , backField :: String
  , elemKind :: QueueElemKind
  }

data TwoListQueueUpdate
  = QueueUpdSame
  | QueueUpdPush NeutralExpr

data UnboxedRetKind
  = UnboxedTuple ExprType ExprType
  | UnboxedEither ExprType ExprType
  | UnboxedEitherTuple ExprType ExprType ExprType
  | UnboxedRightTupleUnpacked String ExprType ExprType
  | UnboxedMaybe ExprType
  | UnboxedMaybeRef
  | UnboxedMaybeStrRef
  | UnboxedMaybeAdtRef String
  | UnboxedRecord (Array (Tuple String ExprType))
  | UnboxedClosedRecord String
  | UnboxedScalarDelta (Array (Tuple String ExprType))
  | UnboxedStrArray
  | UnboxedAdt { modName :: String, tyName :: String, origTy :: ExprType, ctors :: Map String (Array ExprType) }

derive instance eqUnboxedRetKind :: Eq UnboxedRetKind

-- Generated builder metadata is separate from ordinary signatures, so a
-- foreign function with a similar spelling can never become a cell helper.
type CountedOffset =
  { base :: Maybe String
  , off :: Int
  }

data CountedAffineIdx
  = AffRowMajor { rowVar :: String, strideVar :: String, off :: Int }
  | AffColMajor { strideVar :: String, colVar :: String, off :: Int }

derive instance eqCountedAffineIdx :: Eq CountedAffineIdx
derive instance ordCountedAffineIdx :: Ord CountedAffineIdx

type CountedLoopBounds =
  { idxVar :: String
  , usizeVar :: String
  , invariantIntVars :: Set String
  , idxAliases :: Map String CountedOffset
  , affineAliases :: Map String CountedAffineIdx
  , provenIntSlices :: Map String { sliceVar :: String, base :: Maybe String, minOff :: Int, maxOff :: Int }
  , provenNumSlices :: Map String { sliceVar :: String, base :: Maybe String, minOff :: Int, maxOff :: Int }
  , provenSTArrs :: Map String { sliceVar :: String, base :: Maybe String, elemKind :: STArrElemKind, readOnly :: Boolean, minOff :: Int, maxOff :: Int }
  , provenSTRoSlices :: Map (Tuple String (Maybe String)) { sliceVar :: String, elemKind :: STArrElemKind, minOff :: Int, maxOff :: Int }
  , provenSTAffine :: Map (Tuple String CountedAffineIdx) { sliceVar :: String, elemKind :: STArrElemKind, indexExpr :: String }
  , provenInvIntReads :: Map (Tuple String (Tuple String Int)) String
  , guardedInvIntReads :: Set (Tuple String (Tuple String Int))
  , provenInvNumReads :: Map (Tuple String (Tuple String Int)) String
  , boundedRoVars :: Set String
  , boundedRoIdxAliases :: Map String { base :: Maybe String, local :: String }
  }

data SliceBceInvBase
  = BceInvVar String
  | BceInvDiff String String
  | BceInvSum String String
  | BceInvNeg String

derive instance eqSliceBceInvBase :: Eq SliceBceInvBase
derive instance ordSliceBceInvBase :: Ord SliceBceInvBase

type SliceBceIdx = { iv :: String, scale :: Int, base :: Maybe SliceBceInvBase, off :: Int }

type SliceBceContext =
  { idxVar :: String
  , coVars :: Set String
  , invVars :: Set String
  , nonOverflowVars :: Set String
  , maxSafeStep :: Int
  , aliases :: Map String SliceBceIdx
  , staticRangeVars :: Map String { lo :: Int, hi :: Int }
  , provenAffine :: Map (Tuple String (Tuple (Tuple String Int) (Maybe SliceBceInvBase))) { minOff :: Int, maxOff :: Int, baseVar :: Maybe String }
  , provenStatic :: Map String Int
  , readAliases :: Map String { arrNm :: String, idxE :: NeutralExpr }
  , diffAliases :: Map String { lhs :: String, rhs :: String }
  , nonNegVars :: Set String
  , provenSum :: Map (Tuple String (Tuple String String)) { minOff :: Int, maxOff :: Int }
  , boundedRefSums :: Map String (Array { arrNm :: String, baseVar :: String, minOff :: Int, maxOff :: Int })
  }

type DirectEffFnInfo =
  { effName :: String
  , argTypes :: Array ExprType
  , isST :: Boolean
  , inlineSpec :: Maybe { params :: Array String, body :: NeutralExpr }
  , tailRecSpec :: Maybe { params :: Array String, body :: NeutralExpr }
  , intRefParam :: Maybe { paramIdx :: Int, isST :: Boolean }
  , borrowedRefParams :: Set Int
  }

type AltFailJoin =
  { failCtor :: String
  , okCtor :: String
  , label :: String
  , loopLabel :: String
  , fbAlive :: Set String
  , okRetTy :: Maybe ExprType
  }

type InPlaceCompactSpec =
  { arrVar :: String
  , svParam :: String
  , svIdx :: Int
  , idxParam :: String
  , idxIdx :: Int
  , vecVar :: String
  , rcVar :: String
  , writeVar :: String
  , exitExpr :: Maybe NeutralExpr
  }

type FusedInlineStrSpec =
  { curParam :: String
  , accParam :: String
  , spillLabel :: String
  , shadowParams :: Array String
  }

type UnboxedRecField =
  { prop :: String
  , varName :: String
  , ty :: ExprType
  }

type UnboxedRecStateVar =
  { structName :: String
  , fields :: Array UnboxedRecField
  , movableFields :: Set String
  }

type UnboxedRecStateFnSpec =
  { urecName :: String
  , arity :: Int
  , stateParamIdx :: Int
  , stateStructName :: String
  , stateFields :: Array UnboxedRecField
  , borrowedRefParamIdxs :: Set Int
  }

type SpineProducerInfo =
  { fullName :: String
  , adtMod :: String
  , adtType :: String
  , ctorName :: String
  , recFieldIdx :: Int
  , elemFieldIdx :: Int
  , accIdx :: Int
  , elemTy :: ExprType
  , elemRepr :: String
  }

type SpineConsumerInfo =
  { fullName :: String
  , progIdx :: Int
  , adtMod :: String
  , adtType :: String
  , ctorName :: String
  , recFieldIdx :: Int
  , elemFieldIdx :: Int
  , elemRepr :: String
  , slParamName :: String
  }

type SpineInitVec =
  { slParamName :: String
  , vecVar :: String
  , elemRepr :: String
  }

type ReuseContext =
  { workers :: Set String
  , privateWorkers :: Set String
  , functionIterators :: Set String
  , childCases :: Map String (Array ChildCalls.ConstructorCase)
  , postChildCases :: Map String { branch :: ChildCalls.ConstructorCase, name :: String, permutation :: Maybe String }
  , closedCalls :: Set String
  , plainTrees :: Set String
  , constructors :: Map String
      { name :: Qualified Ident, resultType :: ExprType, typeName :: String }
  , uncurriedFns :: Map String { argTypes :: Array ExprType, retType :: ExprType }
  , balancedSlabPairs :: Array BalancedSlabPair
  , localOrdKinds :: Map String KeyOrd
  , localListMapAliases :: Set String
  , localListFilterAliases :: Set String
  , tcoListProducers :: Map String ListIntrinsics.TcoListProducer
  , tcoListConsumers :: Map String ListIntrinsics.TcoListConsumer
  , hasStandardMap :: Boolean
  , hasStandardListTypes :: Boolean
  , hasStandardListMod :: Boolean
  , hoistedRefs :: Map String { cellVar :: String, isST :: Boolean }
  , intRefVars :: Map String { valVar :: String, isST :: Boolean, trackWritten :: Maybe String }
  , valRefVars :: Map String { valVar :: String, isST :: Boolean, scalarTy :: Maybe ExprType }
  , intSTArrVars :: Map String { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  , hasLockedOuterSTArr :: Boolean
  , borrowedFrozenSTArrs :: Map String { vecVar :: String, elemKind :: STArrElemKind, readOnly :: Boolean }
  , intArraySliceVars :: Map String String
  , int32SliceVars :: Set String, byteSliceVars :: Set String, polyIntSliceVars :: Set String
  , sliceOnlyIntVars :: Set String
  , numArraySliceVars :: Map String String, f32ArraySliceVars :: Map String String
  , boxedArraySliceVars :: Map String String
  , flatRecSliceVars :: Map String { structName :: String, fieldSet :: Set String, sliceVar :: String }
  , adtArraySliceVars :: Map String { sliceVar :: String, innerAdt :: String, isScalarAdt :: Boolean }
  , plainScalarAdts :: Set String
  , countedLoopBounds :: Maybe CountedLoopBounds
  , sliceBce :: Maybe SliceBceContext
  , downcastAdtVars :: Map String { refVar :: String, innerAdt :: String }
  , downcastMaybeAdtVars :: Map String { refVar :: String, innerAdt :: String }
  , hoistedCtorFields :: Map String { baseVar :: String, varName :: String, fieldTy :: ExprType }
  , scalarizedRecExitVars :: Map String { dirtyVar :: String, structName :: Maybe String, fields :: Array { prop :: String, varName :: String, ty :: ExprType } }
  , localEqWorkers :: Map String { workerName :: String, enumName :: String, adtTy :: ExprType, param0 :: String, param1 :: String, body :: NeutralExpr, reflexive :: Boolean }
  , localEqAliases :: Map String String
  , borrowedAdtVars :: Set String
  , borrowedRcAdtVars :: Set String
  , borrowedRefValVars :: Set String, borrowedFuncVars :: Set String, borrowedPursStrVars :: Set String
  , directRecPtrVars :: Map String { structName :: String, fieldSet :: Set String, ptrVar :: String, isMut :: Boolean, stSlot :: Maybe { arrNm :: String, idxExpr :: NeutralExpr } }, ownedDirectRecVars :: Map String String
  , borrowedTupleVars :: Map String { kVar :: String, vVar :: String, kIsStr :: Boolean }
  , unboxedTupleElemVars :: Map String UnboxedTupleElemVar
  , borrowedStrVars :: Set String
  , stackStrVars :: Set String
  , packedStr7Vars :: Map String String
  , knownRecordShapes :: Set String
  , typedRecordLayouts :: TypedRecordLayouts
  , strBorrowFns :: Map String (Set Int)
  , ffiPborrowFns :: Map String (Set Int), localPborrowFns :: Map String (Set Int), exportedPborrowFns :: Set String
  , roStrMapFns :: Map String { paramIdx :: Int, arity :: Int }
  , roStrMapForeachStrFns :: Set String
  , constCharArrays :: Map String (Array Char)
  , constStaticSliceCafs :: Map String { kind :: String, elemRustTy :: String, staticLit :: String }
  , snocVecParams :: Map String String
  , inPlaceCompact :: Maybe InPlaceCompactSpec
  , suffixCopySpec :: Maybe InPlaceCompactSpec
  , snocStrParams :: Map String String
  , stackStrAccParams :: Set String
  , fusedInlineStr :: Maybe FusedInlineStrSpec
  , worklistTupleParams :: Map String WorklistTupleParam
  , worklistNextVars :: Map String String
  , localStrBorrowLoops :: Map String (Set Int)
  , localAdtBorrowLoops :: Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String }
  , flatMapVars :: Map String FlatMapKind
  , hoistedForeignObjVars :: Map String String
  , flatMapFoldLoops :: Map String { mapIdx :: Int, flatKind :: FlatMapKind }
  , linearLoopMaps :: Map String LinearLoopMapInfo
  , linearMapScalarRec :: Map String { structName :: String, fieldSet :: Set String }
  , stackListParams :: Map String StackListInfo
  , localStackAdts :: Map String StackAdtSpec
  , spineProducers :: Map String SpineProducerInfo
  , spineConsumers :: Map String SpineConsumerInfo
  , spineInitVec :: Maybe SpineInitVec
  , twoListQueues :: Map String TwoListQueueInfo
  , adtBorrowFns :: Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  , valBorrowFns :: Map String (Set Int), sliceForwardFns :: Map String (Array SliceForwardParam)
  , flatRecFns :: Map String { params :: Array { idx :: Int, kind :: String, structName :: String, fieldSet :: Set String }, retStruct :: Maybe String, retFieldSet :: Set String, retType :: ExprType, isSelfRec :: Boolean, arity :: Int }
  , localStateIdApps :: Set String
  , phantomFunctors :: Set String
  , localConstDicts :: Map String { expr :: NeutralExpr, fvs :: Set String }
  , localTraversables :: Map String { appParam :: String, fParam :: String, xParam :: String, xTy :: ExprType, body :: NeutralExpr }
  , localCtorHelpers :: Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  , localFoldStepFns :: Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  , localRecordHelpers :: Map String { params :: Array String, argTypes :: Array ExprType, props :: Map String NeutralExpr }
  , endoListBuilders :: Map String { params :: Array (Tuple String ExprType), accParam :: String, body :: NeutralExpr }
  , revAccListBuilders :: Map String RevAccListBuilder
  , unwrappedUncurriedVars :: Map String { varName :: String, argTypes :: Array ExprType, retType :: ExprType }
  , unboxedRetFns :: Map String UnboxedRetKind, exportedUnboxedRetFnKeys :: Set String
  , unboxedAsciiFns :: Map String (Array Int)
  , sborrowAsciiFns :: Map String (Array Int)
  , localStrAsciiLoops :: Map String (Array Int)
  , localCapAsciiLoops :: Map String (Array String)
  , knownAsciiStrVars :: Map String String, asciiStrByteSliceVars :: Map String String
  , knownAsciiCharVars :: Set String
  , unboxedVars :: Map String UnboxedRetKind
  , unboxedRecStateVars :: Map String UnboxedRecStateVar
  , unboxedRecStateFns :: Map String UnboxedRecStateFnSpec
  , tcoRecValFns :: Map String { structName :: Maybe String, recIdx :: Int, arity :: Int, deltaFields :: Maybe (Array (Tuple String ExprType)) }
  , unboxedLocalRecs :: Map String UnboxedRetKind
  , targetUnboxedRet :: Maybe UnboxedRetKind
  , targetUnboxedEffScalar :: Maybe ExprType
  , localTakeDummies :: Map String String
  , hoSpecFns :: Map String { hoParams :: Map Int { argTys :: Array ExprType, retTy :: ExprType }, isCountedIter :: Boolean, isBorrowedDyn :: Boolean }
  , hoParamVars :: Map String { argTys :: Array ExprType, retTy :: ExprType, isBorrowedDyn :: Boolean }
  , lazySelfVars :: Map String String
  , directEffFns :: Map String DirectEffFnInfo
  , deferredDirectEffVars :: Map String { effName :: String, arity :: Int, isST :: Boolean }
  , localDirectFns :: Map String { fnName :: String, captures :: Array String, intSliceCaps :: Set String, numSliceCaps :: Set String, f32SliceCaps :: Set String, boxedSliceCaps :: Set String, borrowedStrCaps :: Set String, borrowedRefCaps :: Set String, borrowedRcCaps :: Set String, borrowedFuncCaps :: Set String, directRecParams :: Map Int { structName :: String, fieldSet :: Set String }, borrowedRcParams :: Map Int String, borrowedRefParams :: Set Int, paramTypes :: Array ExprType, retType :: ExprType, unboxedRet :: Maybe UnboxedRetKind, isEffect :: Boolean, isST :: Boolean }
  , tailLocalFnCaps :: Map String (Set String)
  , stWorkerSpecs :: Map String STWorkerSpec
  , deadCellCandidates :: Map String String
  , knownValPayloadTys :: Map String ExprType
  , targetArrayPush :: Maybe ArrayPushTarget
  , provenIntCtorVars :: Map (Tuple String Int) { varName :: String, isBorrowedRc :: Boolean }
  , loopAlwaysOkCtor :: Map String String
  , altFailJoin :: Maybe AltFailJoin, tcoLoopLabel :: Maybe String
  , headPeelListFns :: Map String HeadPeelListFn
  , rangeListFns :: Map String RangeListFn
  , localRangeFns :: Map String LocalRangeFn
  , arenaAdts :: Map String ArenaAdtSpec
  , arenaFns :: Map String (Map String ArenaFnSpec)
  , arenaEqWorkers :: Set String
  , activeArena :: Maybe ActiveArenaSpec
  , localArenaRecLoops :: Map String { arenaParamIdxs :: Set Int, takesArena :: Boolean }
  , stringIntoFns :: Map String StringIntoSpec, optStringIntoFns :: Map String OptStringIntoSpec
  , strBuilderVars :: Map String StrBuilderVar, strBuilderFrozenVars :: Map String StrBuilderFrozenVar, strBuilderWorkers :: Map String StrBuilderWorkerSpec, strBuilderDiscardRet :: Boolean
  , cpBuilderVars :: Map String String, cpBuilderFrozenVars :: Map String String
  , targetStrOut :: Maybe String
  , localInt32Vars :: Set String
  , smallMulIntVars :: Set String
  , smallMulMaybeIntVars :: Set String
  , scopedEnvFns :: Map String ScopedEnvFnSpec
  , activeScopedEnv :: Maybe ActiveScopedEnv
  , cowStrTupleFns :: Map String { strSlot :: Int, strParamIdx :: Int }
  , targetCowStr :: Boolean, labelDepth :: Int
  , devMode :: Boolean, autoPar :: Boolean, threadedMode :: Boolean, privateArcAdts :: Set String, localPureFns :: Map String PureFnInfo, gpuCtx :: Maybe BackendModule, extGpuMods :: Map String GpuExportMod, explainRouting :: Boolean
  }

type OptStringIntoSpec = { arity :: Int, fnName :: String, adtBorrow :: Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String }, strBorrow :: Maybe (Set Int) }
type StrBuilderVar = { sbVar :: String, sep :: String, firstFlag :: Maybe String, isDirectOut :: Boolean }
type StrBuilderFrozenVar = { sbVar :: String, sep :: String, isDirectOut :: Boolean }

-- A self-recursive loop under tail-call compilation. `view` records a captured
-- `Array Int` that the body reads by index: the loop is then also generated
-- over a borrowed slice, so the runtime representation is dispatched once per
-- call instead of on every read.
type LoopContext =
  { name :: String
  , params :: Array String
  , view :: Maybe ArrayView
  -- False while rendering a tail-call argument or a let-bound value: those are
  -- evaluated before the jump, so they must not emit `continue`.
  , tco :: Boolean
  -- Rust worker `fn` emitted for a local recursive binding, with its leading
  -- captured arguments. A non-tail self-call then lowers to a direct call
  -- instead of allocating a closure for every element.
  , impl :: Maybe { name :: String, result :: ExprType, paramTypes :: Array ExprType, borrowedStrCaps :: Set.Set String, borrowedRefCaps :: Set.Set String, borrowedRcCaps :: Set.Set String, borrowedFuncCaps :: Set.Set String }
  , captures :: Array String
  -- Loop-carried or invariant `Int` bindings narrowed to native `i32` inside a
  -- guarded TCO loop body. Every other site widens them back via `(x as i64)`.
  , int32Vars :: Set.Set String
  }

-- `arg` is the Rust parameter holding `&[i32]` (when `int32 == true`), `&[i64]`
-- (when `boxed == false && not int32`), or `&[purust_core::Value]` (when `boxed == true`)
-- for `source`. When `elemVar` is set inside a cyclic-index slice-chunked loop,
-- reads of `source[idxVar]` read `*elVar` / `elVar` directly from the slice iterator.
data ArrayPushTarget = PushVec String | YieldStr String | PushFlatRec String String | PushFlatRecStack String String String Int

derive instance Eq ArrayPushTarget

type ArrayView =
  { source :: String
  , arg :: String
  , boxed :: Boolean
  , int32 :: Boolean
  , elemVar :: Maybe { idxVar :: String, elVar :: String }
  }

type CyclicViewLoopSpec =
  { remIdx :: Int
  , remVar :: String
  , idxIdx :: Int
  , idxVar :: String
  , boundVar :: String
  , exitExpr :: NeutralExpr
  , keptLets :: Array { name :: String, val :: NeutralExpr }
  , accUpdates :: Array { paramName :: String, paramTy :: ExprType, argExpr :: NeutralExpr }
  }

data InlineEffectLoop
  = InlineForLoop Boolean NeutralExpr NeutralExpr NeutralExpr
  | InlineWhileLoop Boolean NeutralExpr NeutralExpr
  | InlineUntilLoop Boolean NeutralExpr
  | InlineForeachLoop Boolean NeutralExpr NeutralExpr

data ArrayMonadKind = ArrayMonadMaybe | ArrayMonadEither | ArrayMonadEffect

data SortOrdKind = SortIntAsc | SortIntDesc | SortStrAsc | SortNumAsc

data EqElemKind = EqInt | EqString | EqNumber | EqBool | EqChar

data PayloadGuess = PayloadEmpty | PayloadType ExprType | PayloadOpaque

data ArrayIntrinsic
  = EnumFromToIntArray NeutralExpr NeutralExpr
  | UnzipArray NeutralExpr
  | MapArray { withIndex :: Boolean, fn :: NeutralExpr, arr :: NeutralExpr }
  | FilterArray { pred :: NeutralExpr, arr :: NeutralExpr }
  | AnyAllArray { isAll :: Boolean, pred :: NeutralExpr, arr :: NeutralExpr }
  | MapMaybeArray { fn :: NeutralExpr, arr :: NeutralExpr }
  | ArrayBindArray { fn :: NeutralExpr, arr :: NeutralExpr }
  | PartitionArray { pred :: NeutralExpr, arr :: NeutralExpr }
  | SpanArray { pred :: NeutralExpr, arr :: NeutralExpr }
  | ZipWithArray { fn :: NeutralExpr, xs :: NeutralExpr, ys :: NeutralExpr }
  | NubArray { ordKind :: SortOrdKind, arr :: NeutralExpr }
  | EqArray { elemKind :: EqElemKind, xs :: NeutralExpr, ys :: NeutralExpr }
  | FromFoldableIdentityArray NeutralExpr
  | FromFoldableMapValuesArray NeutralExpr
  | UnfoldrArray { step :: NeutralExpr, init :: NeutralExpr }
  | TraverseArray { kind :: ArrayMonadKind, withIndex :: Boolean, fn :: NeutralExpr, arr :: NeutralExpr }
  | FoldMArray { kind :: ArrayMonadKind, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
  | FoldWithIndexArray { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
  | FoldWithIndexArrayPartial { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr }
  | FoldArray { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
  | FoldMapStringArray { fn :: NeutralExpr, arr :: NeutralExpr }
  | JoinWithMapArray { sep :: NeutralExpr, fn :: NeutralExpr, arr :: NeutralExpr }
  | SortArray { isST :: Boolean, ordKind :: Maybe SortOrdKind, cmp :: Maybe NeutralExpr, ordDict :: Maybe NeutralExpr, arr :: NeutralExpr }
  | SortWithArray { isST :: Boolean, ordKind :: Maybe SortOrdKind, ordDict :: NeutralExpr, keyFn :: NeutralExpr, arr :: NeutralExpr }
  | SnocArray { arr :: NeutralExpr, item :: NeutralExpr }
  | ParAffPureMap { withIndex :: Boolean, fn :: NeutralExpr, arr :: NeutralExpr, rawTrav :: NeutralExpr }
  | ScanlArray { fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
data PureTailRecKind = TailRecEither | TailRecMaybe

type ScalarFieldInfo = { key :: String, varName :: String, ty :: ExprType, initExpr :: NeutralExpr }

data FusedOptCall
  = OptFromString NeutralExpr
  | OptIntFromString NeutralExpr NeutralExpr
  | OptStrIndexOf NeutralExpr NeutralExpr
  | OptStrIndexOfStartingAt NeutralExpr NeutralExpr NeutralExpr
  | OptStrLastIndexOf NeutralExpr NeutralExpr
  | OptStrLastIndexOfStartingAt NeutralExpr NeutralExpr NeutralExpr
  | OptCharToEnum NeutralExpr | OptCharAt NeutralExpr NeutralExpr
  | OptArrayIndex NeutralExpr NeutralExpr | OptArrayUpdateAt NeutralExpr NeutralExpr NeutralExpr
  | OptArrayFindIndex NeutralExpr NeutralExpr
  | OptForeignObjectLookup NeutralExpr NeutralExpr

-- | General CPS continuation-stack defunctionalization for self-recursive
-- | functions taking a `Func1<Res, Ret>` continuation parameter. Replaces
-- | heap-allocated `Rc<dyn Fn>` continuations with an explicit local frame
-- | stack (inline `[MaybeUninit<Frame>; 128]` for Copy frames).
data CpsTree
  = CpsReturn NeutralExpr
  | CpsTail (Array NeutralExpr)
  | CpsPush
      { frameIdx :: Int
      , callArgs :: Array NeutralExpr
      , resParam :: String
      , nextArgs :: Array NeutralExpr
      , captures :: Array (Tuple String ExprType)
      }
  | CpsBranch (Array (Tuple NeutralExpr CpsTree)) CpsTree
  | CpsLet String ExprType NeutralExpr CpsTree

-- | General Scalar Replacement of Aggregates (SRA) for non-escaping virtual
-- | records (`Record.Builder` chains, `Update`, `Record.Unsafe.Union` with
-- | literal left) in `Let`. When the bound record variable is ONLY ever read
-- | via `GetProp` in `body`, bind each computed/modified field directly and
-- | rewrite `x.k` to the local binding or `base.origK` (zero heap allocations).
data VirtualRecOp
  = VOpInsert String NeutralExpr
  | VOpDelete String
  | VOpRename String String
  | VOpModify String (Maybe Ident) Level NeutralExpr

data VirtualField
  = VFExpr NeutralExpr
  | VFBaseProp String

data ClosedLoopCell
  = ClosedIntRef { varName :: String, isST :: Boolean, reads :: Boolean, writes :: Boolean }
  | ClosedSTArrs (Array { varName :: String, elemKind :: STArrElemKind, readOnly :: Boolean })

data LinearStrMapOp
  = LsmInsert NeutralExpr NeutralExpr
  | LsmDelete NeutralExpr
  | LsmAlter NeutralExpr NeutralExpr
  | LsmInsertWith NeutralExpr NeutralExpr NeutralExpr

data TupleMapBatchStep
  = BatchAlterTuple
      { accParam :: String
      , elParam :: String
      , arr :: NeutralExpr
      , fieldVar :: String
      , someArm :: Maybe NeutralExpr
      , noneArm :: Maybe NeutralExpr
      , stepBody :: NeutralExpr
      }
  | BatchCondDeleteTuple
      { accParam :: String
      , elParam :: String
      , arr :: NeutralExpr
      , cond :: NeutralExpr
      , deleteOnTrue :: Boolean
      , stepBody :: NeutralExpr
      }

type TupleMapBatchPipeline =
  { init :: NeutralExpr
  , steps :: Array TupleMapBatchStep
  }

data FlatMapSource
  = FlatMapCall { fn :: NeutralExpr, args :: Array NeutralExpr }
  | FlatMapTupleBatch TupleMapBatchPipeline
  | FlatMapStrUnionFold { init :: NeutralExpr, arr :: NeutralExpr, combine :: NeutralExpr }
  | FlatMapIntInsertFold { accParam :: String, elParam :: String, arr :: NeutralExpr, keyExpr :: NeutralExpr, valExpr :: NeutralExpr }
  | FlatMapForeignObjectFromArray { arr :: NeutralExpr }

data LinearMapUpdate
  = LinearUpdSame
  | LinearUpdInsert NeutralExpr NeutralExpr
  | LinearUpdDelete NeutralExpr

type TrmcListFilterSpec =
  { paramName :: String
  , innerAdt :: String
  , nilRust :: String
  , consRust :: String
  , headRustTy :: String
  , predExpr :: NeutralExpr
  , invertPred :: Boolean
  , hoistedIntCaps :: Array String
  }

type RevAccListBuilder =
  { outerParams :: Array (Tuple String ExprType)
  , lrName :: String
  , lrParams :: Array (Tuple String ExprType)
  , lrIsUncurried :: Boolean
  , accIdx :: Int
  , accParam :: String
  , lrBody :: NeutralExpr
  , entryArgs :: Array NeutralExpr
  }

type ArenaCtorSpec =
  { rawName :: String
  , rustName :: String
  , fieldTys :: Array ExprType
  , recFieldIdxs :: Set Int
  , strFieldIdxs :: Set Int
  }

type ArenaAdtSpec =
  { rawName :: String
  , rustEnumName :: String
  , arenaEnumName :: String
  , rcRepr :: String
  , ctors :: Array ArenaCtorSpec
  , nullaryCtors :: Set String
  , recFieldMap :: Map String (Set Int)
  , strFieldMap :: Map String (Set Int)
  }

type ArenaFnSpec =
  { fullName :: String
  , adtName :: String
  , arity :: Int
  , arenaParamIdxs :: Set Int
  , strBorrowIdxs :: Set Int
  , asciiIdxs :: Array Int
  , returnsArena :: Boolean
  , unboxedRet :: Maybe UnboxedRetKind
  , allocates :: Boolean
  , rcInParamIdx :: Maybe Int
  }

data ScopedEnvKeyKind = ScopedKeyString | ScopedKeyInt
derive instance eqScopedEnvKeyKind :: Eq ScopedEnvKeyKind

data ScopedEnvValKind = ScopedValInt | ScopedValNumber | ScopedValBool | ScopedValChar | ScopedValBoxed
derive instance eqScopedEnvValKind :: Eq ScopedEnvValKind

type ScopedEnvFnSpec = { fullName :: String, arity :: Int, envIdx :: Int, keyKind :: ScopedEnvKeyKind, valKind :: ScopedEnvValKind }

data WorklistSlotKind = WlInt | WlNumber | WlBoolean | WlChar | WlString
derive instance eqWorklistSlotKind :: Eq WorklistSlotKind
type WorklistTupleParam =
  { paramIdx :: Int, curVar :: String, nextVar :: String, snocFieldKey :: String, fstKind :: WorklistSlotKind, sndKind :: WorklistSlotKind }

type UnboxedTupleElemVar =
  { fstVar :: String, fstKind :: WorklistSlotKind, sndVar :: String, sndKind :: WorklistSlotKind }

type ActiveScopedEnv = { fnName :: String, envParam :: String, envIdx :: Int, seVar :: String, keyKind :: ScopedEnvKeyKind, valKind :: ScopedEnvValKind, isArena :: Boolean }

type HeadPeelListFn =
  { listRepr :: String, nilMod :: String, nilCn :: String, consCn :: String, headVar :: String, elemListVar :: String, headOutExpr :: NeutralExpr, headOutIsId :: Boolean, predExpr :: NeutralExpr, isDivisibility :: Boolean }

type RangeListFn = { listRepr :: String, nilMod :: String, nilCn :: String, consCn :: String, loIdx :: Int, hiIdx :: Int }
type LocalRangeFn = { consFqn :: String, loExpr :: NeutralExpr }

type ActiveArenaSpec =
  { adt :: ArenaAdtSpec, arenaVar :: String, lifetime :: String, arenaRefTy :: String, arenaParamTy :: String, rcInParams :: Set String, localArenaVars :: Set String }

-- | Recursive expression-emission callback keeping the CodeGen module graph acyclic.
type EmitExprFn =
  Map String String -> ValueEnums -> String -> Set String -> ReuseContext -> Maybe LoopContext
  -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType
  -> Set String -> Boolean -> NeutralExpr -> String

-- | Bundled expression-emission environment passed from `Purust.CodeGen.Expr`
-- | into per-construct expression submodules (`Expr.Let`, `Expr.LetRec`, etc.).
type ExprCtx =
  { emitExpr :: EmitExprFn
  , renames :: Map String String
  , valueEnums :: ValueEnums
  , currentMod :: String
  , allZeroArity :: Set String
  , reuseContext :: ReuseContext
  , boxCtx :: ReuseContext
  , mbLoop :: Maybe LoopContext
  , aritiesMap :: Map String ExprType
  , globalClassFields :: Map String (Array (Tuple String ExprType))
  , bound :: Map String ExprType
  , alive :: Set String
  , inEffectBlock :: Boolean
  , expr :: NeutralExpr
  }
