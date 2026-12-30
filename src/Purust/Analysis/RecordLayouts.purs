-- | Whole-program uniform-scalar and nested closed-record layout analysis.
-- |
-- | Closed record structs (`Record_<fields>`) normally store every field as
-- | `Option<UnknownType>` (32 bytes per field + enum drop glue). When every
-- | closed occurrence of a record shape `S` agrees on a single unboxed scalar
-- | type (`Int`/`Number`/`Boolean`/`Char`, nullary `ValueEnum` with <= 255
-- | constructors, or an acyclic all-`Copy` closed child record <= 64 bytes
-- | up to depth 4) and `S` is not a class dictionary or FFI-exposed struct,
-- | we store `f` directly as `i32`/`f64`/`bool`/`char`/`u8`/`Record_<child>`.
-- | When every field of `S` is unboxed, `Record_<S>` also derives `Copy` with
-- | zero `Drop` glue, and structs <= 16 bytes live inline inside 24-byte `Value`.
module Purust.Analysis.RecordLayouts
  ( module RecordLayoutKindsPublic
  , TypeVisitSet
  , newTypeVisitSet
  , markVisitedType
  , computeTypedRecordLayouts
  , computeTypedRecordLayoutsWith
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), Expr(..), ExprType(..), Guard(..), Ident, Import(..), Literal(..), Module(..), ModuleName(..), Prop(..), Qualified(..))
import Purust.Analysis.RecordLayoutKinds
  ( RecordFieldKind(..)
  , RecordRefFieldKind(..)
  , TypedRecordLayouts(..)
  , copyLayoutsOf
  , blockedEnumsOf
  , boxableRecordStructsOf
  , wideMaybeFieldsOf
  , emptyTypedRecordLayouts
  , fieldKindBoxExpr
  , fieldKindCoreBoxExpr
  , fieldKindExprType
  , fieldKindMatchesType
  , fieldKindReadExpr
  , fieldKindRustType
  , fieldKindStoreExpr
  , fieldKindStoreFromValue
  , fieldKindUnwrapFromValue
  , fromCopyLayouts
  , hasAnyRefFields
  , isAllCopyRecord
  , isFlatArrayRecord
  , isInlineCopyRecord
  , isStackEligibleRecord
  , lookupRecordFieldKind
  , lookupRecordRefFieldKind
  , matchesTargetRecordStruct
  , maxEmbeddedRecordDepth
  , maxEmbeddedRecordFieldBytes
  , maxInlineValueRecordBytes
  , maxStackRecordBytes
  , recordStackBytes
  , refFieldBoxExpr
  , refFieldClearStmt
  , refFieldCoreBoxExpr
  , refFieldRustType
  , refFieldStoreFromValue
  , refFieldTakeBoxExpr
  , refLayoutsOf
  , referencedBoxedRecordTargets
  , resolveSpecializedRecordStruct
  , scalarRecordFieldKind
  , specializedRecordStructName
  , specializedShapesFromLayouts
  , valueEnumFieldsFromLayouts
  ) as RecordLayoutKindsPublic
import Purust.Analysis.RecordLayoutKinds
  ( FieldObs(..)
  , RecordFieldKind(..)
  , RecordRefFieldKind(..)
  , TypedRecordLayouts(..)
  , fieldKindAlign
  , fieldKindByteSize
  , maxEmbeddedRecordDepth
  , maxEmbeddedRecordFieldBytes
  , maxInlineValueRecordBytes
  , mergeObs
  , peelFieldType
  , scalarRecordFieldKind
  , specializedRecordStructName
  )
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.DataLayout (isNullaryEnum)
import Purust.Frontend.MuHost as MuHost
import Purust.PerceusLowering as PerceusLowering

foreign import data TypeVisitSet :: Type
foreign import newTypeVisitSet :: Int -> TypeVisitSet
foreign import markVisitedType :: TypeVisitSet -> Boolean -> ExprType -> Boolean

type CollectState =
  { closedFields :: Map String (Map String FieldObs)
  , blockedStructs :: Set String
  , scalarVariants :: Map String (Set (Array (Tuple String RecordFieldKind)))
  }

computeTypedRecordLayouts
  :: (Array String -> String)
  -> Set String
  -> String
  -> Array (Module Ann)
  -> TypedRecordLayouts
computeTypedRecordLayouts = computeTypedRecordLayoutsWith false Map.empty Set.empty

computeTypedRecordLayoutsWith
  :: Boolean
  -> Map String String
  -> Set String
  -> (Array String -> String)
  -> Set String
  -> String
  -> Array (Module Ann)
  -> TypedRecordLayouts
computeTypedRecordLayoutsWith threaded ffiByMod knownStructNames structNameOf classStructs allFfiContent modules =
  let
    recordFieldObs structName field obs st =
      if Set.member structName st.blockedStructs then st
      else case Map.lookup structName st.closedFields of
        Just curMap -> case Map.lookup field curMap of
          Just prev ->
            let nextObs = mergeObs prev obs
            in if nextObs == prev then st
               else st { closedFields = Map.insert structName (Map.insert field nextObs curMap) st.closedFields }
          Nothing ->
            st { closedFields = Map.insert structName (Map.insert field obs curMap) st.closedFields }
        Nothing ->
          st { closedFields = Map.insert structName (Map.singleton field obs) st.closedFields }

    blockStruct s st =
      if Set.member s st.blockedStructs then st
      else st { blockedStructs = Set.insert s st.blockedStructs }

    recordScalarVariant structName fieldKinds st =
      if Set.member structName st.blockedStructs then st
      else
        let sorted = Array.sortWith (\(Tuple k _) -> k) fieldKinds
        in case Map.lookup structName st.scalarVariants of
          Just curSet | Set.member sorted curSet -> st
          Just curSet -> st { scalarVariants = Map.insert structName (Set.insert sorted curSet) st.scalarVariants }
          Nothing -> st { scalarVariants = Map.insert structName (Set.singleton sorted) st.scalarVariants }

    isSpecialEnumMod mn =
      mn == "Prim" || String.take 5 mn == "Prim_" || String.take 4 mn == "Prim"
        || Array.elem mn
             [ "Effect", "Effect_Exception", "Effect_Console", "Effect_Ref", "Effect_Uncurried"
             , "Control_Monad_ST_Internal", "Data_Array_ST"
             , "Effect_Aff", "Effect_Aff_AVar", "Effect_Aff_Compat"
             , "Foreign", "Promise_Rejection", "Data_Exists"
             , "Data_Variant", "Data_Variant_Internal", "Data_Functor_Variant", "Control_Monad_Free"
             ]

    eligibleValueEnums :: Set (Tuple String String)
    eligibleValueEnums = Array.foldl (\acc (Module m) ->
      let mn = String.replaceAll (Pattern ".") (Replacement "_") (unwrap m.name)
      in if isSpecialEnumMod mn then acc
         else Array.foldl (\a d ->
           if isNullaryEnum d && Array.length d.constructors <= 255 && d.name /= "Void" then
             Set.insert (Tuple mn d.name) a
           else a
         ) acc m.dataDecls
    ) Set.empty modules

    perceusEligibleAdts :: Set String
    perceusEligibleAdts =
      if not threaded then Set.empty
      else PerceusLowering.precomputePerceusTypes $ map (\(Module m) ->
        let dotted = unwrap m.name
            mn = String.replaceAll (Pattern ".") (Replacement "_") dotted
            dataAdts = Array.mapMaybe (\d ->
              if not (isSpecialEnumMod mn) && not (Array.null d.constructors) && d.name /= "Void"
                 && not (mn == "Data_Float32" && d.name == "Float32")
                 && not (isNullaryEnum d && Array.length d.constructors <= 255)
              then Just (sanitizeIdentPure d.name)
              else Nothing
            ) m.dataDecls
            classAdts = map (sanitizeIdentPure <<< _.name) m.classDecls
        in { modKey: mn
           , adts: dataAdts <> classAdts
           , ffiContent: fromMaybe "" (Map.lookup dotted ffiByMod)
           }
      ) modules

    eligiblePerceusData :: Set (Tuple String String)
    eligiblePerceusData =
      if not threaded || Set.isEmpty perceusEligibleAdts then Set.empty
      else Array.foldl (\acc (Module m) ->
        let mn = String.replaceAll (Pattern ".") (Replacement "_") (unwrap m.name)
        in if isSpecialEnumMod mn || mn == "Data_ArrayBuffer_Types" then acc
           else Array.foldl (\a d ->
             if not (Array.null d.constructors) && not (isNullaryEnum d) && d.name /= "Void"
                && not (mn == "Data_Float32" && d.name == "Float32")
                && Set.member (mn <> "::" <> sanitizeIdentPure d.name) perceusEligibleAdts then
               Set.insert (Tuple mn d.name) a
             else a
           ) acc m.dataDecls
      ) Set.empty modules

    obsKindOf :: ExprType -> FieldObs
    obsKindOf ty = case peelFieldType ty of
      Int -> ObsScalar FieldInt
      Number -> ObsScalar FieldNumber
      Boolean -> ObsScalar FieldBoolean
      Char -> ObsScalar FieldChar
      String -> ObsString
      Array elemTy ->
        case peelFieldType elemTy of
          Int -> ObsConflict
          Number -> ObsConflict
          TypeVar _ -> ObsConflict
          Any -> ObsConflict
          ADT className fqn _ ->
            let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                cn = fromMaybe className (Array.last fqn)
            in if mn == "Data_Float32" && cn == "Float32" then ObsConflict else ObsBoxedArray
          Record (Row childFs Nothing) | isJust (traverse (\(Tuple _ t) -> scalarRecordFieldKind t) childFs) -> ObsConflict
          _ -> ObsBoxedArray
      ADT className fqn _ ->
        let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
            cn = fromMaybe className (Array.last fqn)
        in if mn == "Data_Float32" && cn == "Float32" then ObsScalar FieldFloat32
           else if Set.member (Tuple mn cn) eligibleValueEnums
           then ObsScalar (FieldValueEnum mn cn 0)
           else if Set.member (Tuple mn cn) eligiblePerceusData
           then ObsPerceusAdt
           else ObsConflict
      Record (Row childFs Nothing) ->
        let cLabels = map (\(Tuple k _) -> k) childFs
            cUniq = Array.nub cLabels
            cSn = structNameOf cUniq
        in if Array.null cUniq || cSn == "Record_a" || Array.length cUniq /= Array.length cLabels then
             ObsConflict
           else
             let sorted = Array.sortWith (\(Tuple k _) -> k) childFs
                 mbScalars = traverse (\(Tuple k t) -> map (Tuple k) (scalarRecordFieldKind t)) sorted
             in ObsRecord cSn mbScalars
      _ -> ObsConflict

    definedAdtKeys :: Set String
    definedAdtKeys = Array.foldl (\acc (Module m) ->
      let mn = case m.name of ModuleName s -> s
          acc1 = Array.foldl (\a d -> Set.insert (mn <> "." <> d.name) a) acc m.dataDecls
      in Array.foldl (\a c -> Set.insert (mn <> "." <> c.name) a) acc1 m.classDecls
    ) Set.empty modules

    isForeignDataAdt :: Array String -> Boolean
    isForeignDataAdt fqn =
      if Array.length fqn >= 2 then
        let key = String.joinWith "." fqn
            isTransparentOpaque =
              String.take 5 key == "Prim."
                || String.take 26 key == "Data.Function.Uncurried.Fn"
                || String.take 25 key == "Effect.Uncurried.EffectFn"
                || String.take 31 key == "Control.Monad.ST.Uncurried.STFn"
                || Array.elem key
                  [ "Effect.Effect"
                  , "Effect.Ref.Ref"
                  , "Effect.Aff.Aff"
                  , "Effect.Aff.ParAff"
                  , "Effect.Aff.AVar.AVar"
                  , "Control.Monad.ST.Internal.ST"
                  , "Control.Monad.ST.Internal.STRef"
                  , "Data.Array.ST.STArray"
                  , "Data.Array.NonEmpty.Internal.NonEmptyArray"
                  , "Data.Lazy.Lazy"
                  , "Data.Nullable.Nullable"
                  , "Data.Exists.Exists"
                  , "Data.Void.Void"
                  , "Data.NaturalTransformation.NaturalTransformation"
                  , "Data.Map.Internal.Map"
                  , "Data.Map.Internal.Comparator"
                  ]
        in not isTransparentOpaque && not (Set.member key definedAdtKeys)
      else false

    walkModWith :: TypeVisitSet -> CollectState -> Module Ann -> CollectState
    walkModWith visitedTypes = walkMod
      where
      walkType :: Boolean -> ExprType -> CollectState -> CollectState
      walkType inForeign ty st = case ty of
        Int -> st
        Number -> st
        String -> st
        Char -> st
        Boolean -> st
        Unit -> st
        Any -> st
        TypeLevelString _ -> st
        TypeVar _ -> st
        _ | markVisitedType visitedTypes inForeign ty -> st
        Record (Row fields mbTail) ->
          let
            labels = map (\(Tuple k _) -> k) fields
            uniqLabels = Array.nub labels
            sName = structNameOf uniqLabels
            stRec = case mbTail of
              Nothing ->
                if Array.null uniqLabels || sName == "Record_a" || Array.length uniqLabels /= Array.length labels || inForeign then
                  blockStruct sName st
                else
                  let st1 = Array.foldl (\s (Tuple k vTy) -> recordFieldObs sName k (obsKindOf vTy) s) st fields
                  in case traverse (\(Tuple k vTy) -> map (Tuple k) (scalarRecordFieldKind vTy)) fields of
                    Just fks -> recordScalarVariant sName fks st1
                    Nothing -> st1
              Just _ -> st
            stChildren = Array.foldl (\s (Tuple _ vTy) -> walkType inForeign vTy s) stRec fields
          in case mbTail of
            Just tailTy -> walkType inForeign tailTy stChildren
            Nothing -> stChildren
        Row fields mbTail ->
          let st1 = Array.foldl (\s (Tuple _ vTy) -> walkType inForeign vTy s) st fields
          in case mbTail of
            Just t -> walkType inForeign t st1
            Nothing -> st1
        Array t -> walkType inForeign t st
        Func args ret -> walkType inForeign ret (Array.foldl (\s a -> walkType inForeign a s) st args)
        ADT _ fqn args ->
          let argForeign = inForeign || isForeignDataAdt fqn
          in Array.foldl (\s a -> walkType argForeign a s) st args
        TypeApp c args -> walkType inForeign c (Array.foldl (\s a -> walkType inForeign a s) st args)
        ForAll _ body -> walkType inForeign body st
        TypeLam _ body -> walkType inForeign body st
        ConstrainedType cs body ->
          walkType inForeign body (Array.foldl (\s (Tuple _ as) -> Array.foldl (\s2 a -> walkType inForeign a s2) s as) st cs)
        _ -> st

      walkAnn :: Ann -> CollectState -> CollectState
      walkAnn (Ann a) st = case a.type of
        Just ty -> walkType false ty st
        Nothing -> st

      exprAnnType :: Expr Ann -> Maybe ExprType
      exprAnnType = case _ of
        ExprVar (Ann a) _ -> a.type
        ExprLit (Ann a) _ -> a.type
        ExprConstructor (Ann a) _ _ _ -> a.type
        ExprAccessor (Ann a) _ _ -> a.type
        ExprUpdate (Ann a) _ _ -> a.type
        ExprAbs (Ann a) _ _ -> a.type
        ExprApp (Ann a) _ _ -> a.type
        ExprCase (Ann a) _ _ -> a.type
        ExprLet (Ann a) _ _ -> a.type
        ExprTypeApp (Ann a) _ _ -> a.type

      walkBinder :: Binder Ann -> CollectState -> CollectState
      walkBinder b st = case b of
        BinderNull ann -> walkAnn ann st
        BinderVar ann _ -> walkAnn ann st
        BinderNamed ann _ sub -> walkBinder sub (walkAnn ann st)
        BinderLit ann lit ->
          let st1 = walkAnn ann st
          in foldl (flip walkBinder) st1 lit
        BinderConstructor ann _ _ sub -> Array.foldl (flip walkBinder) (walkAnn ann st) sub

      isUnsafeRecordOp :: Qualified Ident -> Boolean
      isUnsafeRecordOp = case _ of
        Qualified (Just (ModuleName "Record.Unsafe")) _ -> true
        _ -> false

      peelTypeApps :: Array ExprType -> Expr Ann -> { head :: Expr Ann, typeArgs :: Array ExprType }
      peelTypeApps acc = case _ of
        ExprTypeApp _ inner ty -> peelTypeApps (Array.snoc acc ty) inner
        other -> { head: other, typeArgs: acc }

      walkExpr :: Expr Ann -> CollectState -> CollectState
      walkExpr e st = case e of
        ExprVar ann@(Ann a) q ->
          let st1 = walkAnn ann st
          in if isUnsafeRecordOp q then case a.type of
               Just ty -> walkType true ty st1
               Nothing -> st1
             else st1
        ExprLit ann lit ->
          let
            st1 = walkAnn ann st
            st2 = case lit of
              LitRecord props ->
                let
                  labels = Array.nub (map (\(Prop k _) -> k) props)
                  sName = structNameOf labels
                in if Array.null labels || sName == "Record_a" then st1
                   else
                     let stA = Array.foldl (\s (Prop k v) ->
                           let obs = case exprAnnType v of
                                 Just vTy -> obsKindOf vTy
                                 Nothing -> ObsConflict
                           in recordFieldObs sName k obs s
                         ) st1 props
                     in if Array.length labels == Array.length props then
                          case traverse (\(Prop k v) -> exprAnnType v >>= scalarRecordFieldKind >>= \fk -> Just (Tuple k fk)) props of
                            Just fks -> recordScalarVariant sName fks stA
                            Nothing -> stA
                        else stA
              _ -> st1
          in foldl (flip walkExpr) st2 lit
        ExprConstructor ann _ _ _ -> walkAnn ann st
        ExprAccessor ann base _ -> walkExpr base (walkAnn ann st)
        ExprUpdate ann base props ->
          let st1 = walkExpr base (walkAnn ann st)
          in Array.foldl (\s (Prop _ v) -> walkExpr v s) st1 props
        ExprAbs ann _ body -> walkExpr body (walkAnn ann st)
        ExprApp ann fn arg -> walkExpr arg (walkExpr fn (walkAnn ann st))
        ExprCase ann scruts alts ->
          let st1 = Array.foldl (flip walkExpr) (walkAnn ann st) scruts
          in Array.foldl (\s (CaseAlternative bs g) ->
               let s2 = Array.foldl (flip walkBinder) s bs
               in case g of
                 Unconditional body -> walkExpr body s2
                 Guarded gs -> Array.foldl (\sg (Guard c b) -> walkExpr b (walkExpr c sg)) s2 gs
             ) st1 alts
        ExprLet ann binds body ->
          walkExpr body (Array.foldl (flip walkBind) (walkAnn ann st) binds)
        ExprTypeApp ann@(Ann a) inner ty ->
          let { head, typeArgs } = peelTypeApps [ ty ] inner
              isUnsafeHead = case head of
                ExprVar _ q -> isUnsafeRecordOp q
                _ -> false
              stOuter = walkAnn ann st
              stArgs = Array.foldl (\s t -> walkType isUnsafeHead t s) stOuter typeArgs
              stUnsafe =
                if isUnsafeHead then case a.type of
                  Just t -> walkType true t stArgs
                  Nothing -> stArgs
                else stArgs
          in case head of
            ExprVar _ _ -> stUnsafe
            ExprConstructor _ _ _ _ -> stUnsafe
            _ -> walkExpr head stUnsafe

      walkBind :: Bind Ann -> CollectState -> CollectState
      walkBind bn st = case bn of
        NonRec (Binding ann _ rhs) -> walkExpr rhs (walkAnn ann st)
        Rec bs -> Array.foldl (\s (Binding ann _ rhs) -> walkExpr rhs (walkAnn ann s)) st bs

      walkMod :: CollectState -> Module Ann -> CollectState
      walkMod st (Module m) =
        let
          st1 = Array.foldl (flip walkBind) st m.decls
          st2 = Array.foldl (\s d -> Array.foldl (\sd c -> Array.foldl (\sc f -> walkType false f sc) sd c.fields) s d.constructors) st1 m.dataDecls
          st3 = Array.foldl (\s cd -> Array.foldl (\sc (Tuple _ mt) -> walkType false mt sc) s cd.methods) st2 m.classDecls
        in
          foldl (\s mbTy -> case mbTy of
            Just t -> walkType true t s
            Nothing -> s
          ) st3 (Map.values m.foreign)

    initState :: CollectState
    initState = { closedFields: Map.empty, blockedStructs: Set.insert "Record_a" classStructs, scalarVariants: Map.empty }

    mergeCollectState :: CollectState -> CollectState -> CollectState
    mergeCollectState a b =
      { blockedStructs: Set.union a.blockedStructs b.blockedStructs
      , closedFields: Map.unionWith (Map.unionWith mergeObs) a.closedFields b.closedFields
      , scalarVariants: Map.unionWith Set.union a.scalarVariants b.scalarVariants
      }

    finalState =
      if Array.length modules < 8 then
        Array.foldl (walkModWith (newTypeVisitSet (Array.length modules * 64))) initState modules
      else
        let perMod = MuHost.parMap (\mod -> walkModWith (newTypeVisitSet 256) initState mod) modules
        in Array.foldl mergeCollectState initState perMod

    baseLayouts =
      Map.mapMaybeWithKey (\sName fieldMap ->
        if Set.member sName finalState.blockedStructs || String.contains (Pattern sName) allFfiContent then
          Nothing
        else
          let
            keptFields = Map.mapMaybe (\obs -> case obs of
              ObsScalar sk -> Just sk
              _ -> Nothing
            ) fieldMap
          in if Map.isEmpty keptFields then Nothing else Just keptFields
      ) finalState.closedFields

    addSpecialized acc (Tuple baseName variants) =
      if Set.member baseName finalState.blockedStructs || String.contains (Pattern baseName) allFfiContent then
        acc
      else
        let
          hasConflict = case Map.lookup baseName finalState.closedFields of
            Just fm -> Array.any (\obs -> case obs of
              ObsScalar _ -> false
              _ -> true) (Array.fromFoldable (Map.values fm))
            Nothing -> false
        in if not hasConflict then acc
           else Array.foldl (\m variant ->
             let specName = specializedRecordStructName baseName (map (\(Tuple _ fk) -> fk) variant)
             in Map.insert specName (Map.fromFoldable variant) m
           ) acc (Array.fromFoldable variants)
    scalarLayouts = Array.foldl addSpecialized baseLayouts (Map.toUnfoldable finalState.scalarVariants)

    -- Bottom-up bounded-depth fixpoint embedding acyclic all-Copy closed child
    -- records (<= maxEmbeddedRecordFieldBytes) as direct struct fields.
    copyStructMetrics :: Map String (Map String RecordFieldKind) -> String -> Maybe { bytes :: Int, align :: Int }
    copyStructMetrics layouts sn =
      if Set.member sn finalState.blockedStructs || String.contains (Pattern sn) allFfiContent || sn == "Record_a" then
        Nothing
      else do
        fm <- Map.lookup sn layouts
        let isSpec = String.take 5 sn == "Typed"
            allFieldsPresent =
              if isSpec then not (Map.isEmpty fm)
              else case Map.lookup sn finalState.closedFields of
                Just obsMap -> not (Map.isEmpty obsMap) && Map.size fm == Map.size obsMap
                Nothing -> false
        if not allFieldsPresent then Nothing
        else
          let kinds = Array.fromFoldable (Map.values fm)
              maxA = Array.foldl max 1 (map fieldKindAlign kinds)
              rawB = Array.foldl (+) 0 (map fieldKindByteSize kinds)
              paddedB = ((rawB + maxA - 1) / maxA) * maxA
          in if paddedB > 0 && paddedB <= maxEmbeddedRecordFieldBytes then Just { bytes: paddedB, align: maxA } else Nothing

    resolveEmbeddedChild :: Map String (Map String RecordFieldKind) -> String -> String -> Maybe (Array (Tuple String RecordFieldKind)) -> Maybe RecordFieldKind
    resolveEmbeddedChild layouts parentSn childBaseSn mbScalars =
      if childBaseSn == parentSn then Nothing
      else case copyStructMetrics layouts childBaseSn of
        Just m -> Just (FieldRecord childBaseSn m.bytes m.align)
        Nothing -> case mbScalars of
          Just sks | not (Array.null sks) ->
            let specSn = specializedRecordStructName childBaseSn (map (\(Tuple _ fk) -> fk) sks)
            in if specSn == parentSn then Nothing
               else map (\m -> FieldRecord specSn m.bytes m.align) (copyStructMetrics layouts specSn)
          _ -> Nothing

    embedStep :: Int -> Map String (Map String RecordFieldKind) -> Map String (Map String RecordFieldKind)
    embedStep remDepth layouts
      | remDepth <= 0 = layouts
      | otherwise =
          let
            stepEntry acc (Tuple sName obsMap) =
              if Set.member sName finalState.blockedStructs || String.contains (Pattern sName) allFfiContent then acc
              else
                let
                  curFm = fromMaybe Map.empty (Map.lookup sName acc)
                  nextFm = Array.foldl (\fm (Tuple k obs) ->
                    if Map.member k fm then fm
                    else case obs of
                      ObsRecord cBase mbSks -> case resolveEmbeddedChild layouts sName cBase mbSks of
                        Just fk -> Map.insert k fk fm
                        Nothing -> fm
                      _ -> fm
                  ) curFm (Map.toUnfoldable obsMap :: Array (Tuple String FieldObs))
                in if Map.size nextFm > Map.size curFm then Map.insert sName nextFm acc else acc
            nextLayouts = Array.foldl stepEntry layouts (Map.toUnfoldable finalState.closedFields :: Array (Tuple String (Map String FieldObs)))
          in if nextLayouts == layouts then layouts else embedStep (remDepth - 1) nextLayouts

    rawLayouts = embedStep maxEmbeddedRecordDepth scalarLayouts

    usedEnumKeys = Array.fromFoldable $ foldl (\acc fieldMap ->
      foldl (\a fk -> case fk of
        FieldValueEnum mn en _ -> Set.insert (Tuple mn en) a
        _ -> a
      ) acc (Map.values fieldMap)
    ) Set.empty (Map.values rawLayouts)

    enumIdMap = Map.fromFoldable (Array.mapWithIndex (\i key -> Tuple key i) usedEnumKeys)

    assignEnumId = case _ of
      FieldValueEnum mn en _ -> FieldValueEnum mn en (fromMaybe 0 (Map.lookup (Tuple mn en) enumIdMap))
      other -> other

    copyLayouts = map (map assignEnumId) rawLayouts

    specializedBaseStructs :: Set String
    specializedBaseStructs =
      foldl (\acc (Tuple baseName _) ->
        let hasConflict = case Map.lookup baseName finalState.closedFields of
              Just fm -> Array.any (\obs -> case obs of
                ObsScalar _ -> false
                _ -> true) (Array.fromFoldable (Map.values fm))
              Nothing -> false
        in if hasConflict then Set.insert baseName acc else acc
      ) Set.empty (Map.toUnfoldable finalState.scalarVariants :: Array (Tuple String _))

    isInlineChild sn = case copyStructMetrics copyLayouts sn of
      Just m -> m.bytes <= maxInlineValueRecordBytes
      Nothing -> false

    canBoxRecordTarget childSn =
      Set.member childSn knownStructNames
        && childSn /= "Record_a"
        && not (Set.member childSn finalState.blockedStructs)
        && not (String.contains (Pattern childSn) allFfiContent)
        && not (Set.member childSn specializedBaseStructs)
        && not (isInlineChild childSn)

    refLayouts =
      Map.mapMaybeWithKey (\sName obsMap ->
        if Set.member sName finalState.blockedStructs || String.contains (Pattern sName) allFfiContent then
          Nothing
        else
          let
            copyFm = fromMaybe Map.empty (Map.lookup sName copyLayouts)
            keptRef = Map.mapMaybeWithKey (\k obs ->
              if Map.member k copyFm then Nothing
              else case obs of
                ObsString -> Just FieldString
                ObsPerceusAdt -> Just FieldPerceus
                ObsBoxedArray -> Just FieldBoxedArray
                ObsRecord childBaseSn _ | canBoxRecordTarget childBaseSn -> Just (FieldBoxedRecord childBaseSn)
                _ -> Nothing
            ) obsMap
          in if Map.isEmpty keptRef then Nothing else Just keptRef
      ) finalState.closedFields

    importerFfisByMod :: Map String (Array String)
    importerFfisByMod = Array.foldl (\acc (Module m) ->
      let dotted = unwrap m.name
      in case Map.lookup dotted ffiByMod of
        Just ffi | not (String.null ffi) ->
          Array.foldl (\a (Import _ (ModuleName dep)) ->
            Map.alter (\cur -> Just (Array.snoc (fromMaybe [] cur) ffi)) dep a
          ) acc m.imports
        _ -> acc
    ) Map.empty modules

    blockedEnums = Array.foldl (\acc (Module m) ->
      let dotted = unwrap m.name
          mn = String.replaceAll (Pattern ".") (Replacement "_") dotted
          ownFfi = fromMaybe "" (Map.lookup dotted ffiByMod)
          importerFfis = fromMaybe [] (Map.lookup dotted importerFfisByMod)
      in Array.foldl (\a d ->
        let en = sanitizeIdentPure d.name
            mentionedQualified = String.contains (Pattern ("Purs_" <> mn <> "::" <> en)) allFfiContent
            mentionedOwn = not (String.null ownFfi) && String.contains (Pattern en) ownFfi
            mentionedImporter = Array.any (String.contains (Pattern en)) importerFfis
            mentionedCtorPath = Array.any (\c -> String.contains (Pattern (en <> "::" <> sanitizeIdentPure c.name)) allFfiContent) d.constructors
        in if mentionedQualified || mentionedOwn || mentionedImporter || mentionedCtorPath then Set.insert (mn <> "::" <> en) a else a
      ) acc m.dataDecls
    ) Set.empty modules

    boxableRecordStructs = Set.filter canBoxRecordTarget knownStructNames

    -- Size-monotonicity budget for wide `Option<T>` (> 8 B) inside `pub enum`:
    -- allow `Option<PursString>` (16B via NonZeroU8 niche), `Option<i64/f64>` (16B),
    -- `Option<InlineRecord>`, and `Option<Value>` (32B) only when the constructor
    -- payload stays <= the enum's baseline max variant payload (or on 1-ctor enums
    -- for non-Value `Option`), guaranteeing zero enum size regressions.
    baseFieldSize :: ExprType -> { bytes :: Int, align :: Int }
    baseFieldSize ty = case peelFieldType ty of
      Int -> { bytes: 8, align: 8 }
      Number -> { bytes: 8, align: 8 }
      Boolean -> { bytes: 1, align: 1 }
      Char -> { bytes: 4, align: 4 }
      Unit -> { bytes: 0, align: 1 }
      String -> { bytes: 16, align: 8 }
      ADT className fqn _ ->
        let amn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
            acn = fromMaybe className (Array.last fqn)
            dotKey = String.joinWith "." fqn
        in if amn == "Data_Float32" && acn == "Float32" then { bytes: 4, align: 4 }
           else if Set.member (Tuple amn acn) eligibleValueEnums then { bytes: 1, align: 1 }
           else if Set.member dotKey definedAdtKeys || dotKey == "Data.Lazy.Lazy" then { bytes: 8, align: 8 }
           else { bytes: 24, align: 8 }
      _ -> { bytes: 24, align: 8 }

    closedRecInfo :: ExprType -> Maybe { isInline :: Boolean, bytes :: Int, align :: Int }
    closedRecInfo ty = case peelFieldType ty of
      Record (Row childFs Nothing) ->
        let labels = Array.nub (map (\(Tuple k _) -> k) childFs)
            baseSn = structNameOf labels
        in if Array.null labels || baseSn == "Record_a" || Array.length labels /= Array.length childFs then Nothing
           else
             let sorted = Array.sortWith (\(Tuple k _) -> k) childFs
                 sn = case traverse (\(Tuple k t) -> map (Tuple k) (scalarRecordFieldKind t)) sorted of
                   Just sks ->
                     let spec = specializedRecordStructName baseSn (map (\(Tuple _ fk) -> fk) sks)
                     in if Map.member spec copyLayouts then spec else baseSn
                   Nothing -> baseSn
             in case copyStructMetrics copyLayouts sn of
               Just m | m.bytes <= maxInlineValueRecordBytes -> Just { isInline: true, bytes: m.bytes, align: m.align }
               _ -> if Set.member sn boxableRecordStructs then Just { isInline: false, bytes: 8, align: 8 } else Nothing
      _ -> Nothing

    variantPayloadBytes :: Array { bytes :: Int, align :: Int } -> Int
    variantPayloadBytes fs =
      let sorted = Array.sortBy (\a b -> compare b.align a.align) fs
          maxA = Array.foldl (\m f -> max m f.align) 1 sorted
          raw = Array.foldl (\off f ->
            let aligned = if f.align <= 1 then off else ((off + f.align - 1) / f.align) * f.align
            in aligned + f.bytes
          ) 0 sorted
      in if maxA <= 1 then raw else ((raw + maxA - 1) / maxA) * maxA

    wideMaybeFields :: Set String
    wideMaybeFields = Array.foldl (\acc (Module m) ->
      let mn = String.replaceAll (Pattern ".") (Replacement "_") (unwrap m.name)
      in if isSpecialEnumMod mn then acc
         else Array.foldl (\a d ->
           let en = sanitizeIdentPure d.name
               enumKey = mn <> "::" <> en
               isReserved = Array.elem enumKey
                 [ "Data_Maybe::Maybe", "Data_Either::Either", "Data_Tuple::Tuple"
                 , "Data_List_Types::List", "Data_Map_Internal::Map", "Data_NonEmpty::NonEmpty"
                 , "Control_Monad_Rec_Class::Step", "Data_Ordering::Ordering"
                 ]
           in if Array.null d.constructors || d.name == "Void" || isReserved
                 || (isNullaryEnum d && Array.length d.constructors <= 255)
                 || Set.member enumKey blockedEnums then a
              else
                let maxBase = Array.foldl (\mx c -> max mx (variantPayloadBytes (map baseFieldSize c.fields))) 0 d.constructors
                    isSingleCtor = Array.length d.constructors == 1
                    classifyCtorField idx fTy = case peelFieldType fTy of
                      Record (Row _ Nothing) -> case closedRecInfo fTy of
                        Just rm -> { idx, narrow: { bytes: rm.bytes, align: rm.align }, wide: { bytes: rm.bytes, align: rm.align }, tier: 0 }
                        Nothing -> { idx, narrow: baseFieldSize fTy, wide: baseFieldSize fTy, tier: 0 }
                      Array _ | obsKindOf fTy == ObsBoxedArray ->
                        { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: 8, align: 8 }, tier: 0 }
                      ADT cn fqn args ->
                        let amn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                            acn = fromMaybe cn (Array.last fqn)
                        in if amn == "Data_Maybe" && acn == "Maybe" then
                             let innerTy = case args of
                                   [ t ] -> t
                                   _ -> Any
                             in case closedRecInfo innerTy of
                               Just { isInline: false } -> { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: 8, align: 8 }, tier: 0 }
                               Just { isInline: true, bytes, align } -> { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: bytes + align, align }, tier: 1 }
                               Nothing -> case peelFieldType innerTy of
                                 Boolean -> { idx, narrow: { bytes: 1, align: 1 }, wide: { bytes: 1, align: 1 }, tier: 0 }
                                 Unit -> { idx, narrow: { bytes: 1, align: 1 }, wide: { bytes: 1, align: 1 }, tier: 0 }
                                 Char -> { idx, narrow: { bytes: 4, align: 4 }, wide: { bytes: 4, align: 4 }, tier: 0 }
                                 String -> { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: 16, align: 8 }, tier: 1 }
                                 Int -> { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: 16, align: 8 }, tier: 1 }
                                 Number -> { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: 16, align: 8 }, tier: 1 }
                                 ADT icn ifqn _ ->
                                   let imn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 ifqn))
                                       icn' = fromMaybe icn (Array.last ifqn)
                                       idot = String.joinWith "." ifqn
                                   in if imn == "Data_Float32" && icn' == "Float32" then { idx, narrow: { bytes: 8, align: 4 }, wide: { bytes: 8, align: 4 }, tier: 0 }
                                      else if Set.member (Tuple imn icn') eligibleValueEnums then { idx, narrow: { bytes: 1, align: 1 }, wide: { bytes: 1, align: 1 }, tier: 0 }
                                      else if Set.member idot definedAdtKeys || idot == "Data.Lazy.Lazy" then { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: 8, align: 8 }, tier: 0 }
                                      else { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: 32, align: 8 }, tier: 2 }
                                 _ -> { idx, narrow: { bytes: 8, align: 8 }, wide: { bytes: 32, align: 8 }, tier: 2 }
                           else { idx, narrow: baseFieldSize fTy, wide: baseFieldSize fTy, tier: 0 }
                      _ -> { idx, narrow: baseFieldSize fTy, wide: baseFieldSize fTy, tier: 0 }
                in Array.foldl (\s c ->
                  let infos = Array.mapWithIndex classifyCtorField c.fields
                      cKey = mn <> "::" <> sanitizeIdentPure c.name <> "::"
                      tryTier targetTier allowSingle st = Array.foldl (\st1 fi ->
                        if fi.tier /= targetTier then st1
                        else
                          let trial = fromMaybe st1.sizes (Array.updateAt fi.idx fi.wide st1.sizes)
                          in if (allowSingle && isSingleCtor) || variantPayloadBytes trial <= maxBase then
                               { sizes: trial, out: Set.insert (cKey <> show fi.idx) st1.out }
                             else st1
                      ) st infos
                      st0 = { sizes: map _.narrow infos, out: s }
                  in (tryTier 2 false (tryTier 1 true st0)).out
                ) a d.constructors
         ) acc m.dataDecls
    ) Set.empty modules
  in
    TypedRecordLayouts { copy: copyLayouts, ref: refLayouts, blockedEnums, boxableRecordStructs, wideMaybeFields }
