-- | Whole-program uniform-scalar layout analysis for closed PureScript records.
-- |
-- | Closed record structs (`Record_<fields>`) normally store every field as
-- | `Option<UnknownType>` (32 bytes per field + enum drop glue). When every
-- | closed occurrence of a record shape `S` agrees on a single unboxed scalar
-- | type (`Int`/`Number`/`Boolean`/`Char` or nullary `ValueEnum` with <= 255
-- | constructors) and `S` is not a class dictionary or FFI-exposed struct,
-- | we store `f` directly as `i32`/`f64`/`bool`/`char`/`u8` (1B to 8B).
-- | When every field of `S` is unboxed, `Record_<S>` also derives `Copy` with
-- | zero `Drop` glue, and structs <= 16 bytes live inline inside 24-byte `Value`.
module Purust.Analysis.RecordLayouts
  ( RecordFieldKind(..)
  , TypedRecordLayouts
  , TypeVisitSet
  , newTypeVisitSet
  , markVisitedType
  , computeTypedRecordLayouts
  , lookupRecordFieldKind
  , fieldKindExprType
  , fieldKindMatchesType
  , fieldKindRustType
  , fieldKindBoxExpr
  , fieldKindCoreBoxExpr
  , fieldKindUnwrapFromValue
  , fieldKindStoreFromValue
  , fieldKindReadExpr
  , fieldKindStoreExpr
  , scalarRecordFieldKind
  , specializedRecordStructName
  , resolveSpecializedRecordStruct
  , specializedShapesFromLayouts
  , valueEnumFieldsFromLayouts
  , matchesTargetRecordStruct
  , isInlineCopyRecord
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), Expr(..), ExprType(..), Guard(..), Ident, Literal(..), Module(..), ModuleName(..), Prop(..), Qualified(..))
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.DataLayout (isNullaryEnum)
import Purust.Frontend.MuHost as MuHost

foreign import data TypeVisitSet :: Type
foreign import newTypeVisitSet :: Int -> TypeVisitSet
foreign import markVisitedType :: TypeVisitSet -> Boolean -> ExprType -> Boolean

data RecordFieldKind
  = FieldInt
  | FieldNumber
  | FieldBoolean
  | FieldChar
  | FieldValueEnum String String Int

derive instance eqRecordFieldKind :: Eq RecordFieldKind
derive instance ordRecordFieldKind :: Ord RecordFieldKind

-- | Keyed by Rust struct name (e.g. `"Record_mass_vx_vy_vz_x_y_z"`) ->
-- | PureScript field label -> uniform unboxed field kind.
type TypedRecordLayouts = Map String (Map String RecordFieldKind)

lookupRecordFieldKind :: TypedRecordLayouts -> String -> String -> Maybe RecordFieldKind
lookupRecordFieldKind layouts structName field =
  Map.lookup structName layouts >>= Map.lookup field

peelFieldType :: ExprType -> ExprType
peelFieldType = case _ of
  ForAll _ t -> peelFieldType t
  ConstrainedType _ t -> peelFieldType t
  TypeApp t _ -> peelFieldType t
  t -> t

fieldKindExprType :: RecordFieldKind -> ExprType
fieldKindExprType = case _ of
  FieldInt -> Int
  FieldNumber -> Number
  FieldBoolean -> Boolean
  FieldChar -> Char
  FieldValueEnum modName enumName _ -> ADT enumName [ modName, enumName ] []

fieldKindMatchesType :: RecordFieldKind -> ExprType -> Boolean
fieldKindMatchesType fk ty = case fk, peelFieldType ty of
  FieldInt, Int -> true
  FieldNumber, Number -> true
  FieldBoolean, Boolean -> true
  FieldChar, Char -> true
  FieldValueEnum modName enumName _, ADT className fqn _ ->
    let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        cn = fromMaybe className (Array.last fqn)
    in mn == modName && cn == enumName
  _, _ -> false

fieldKindRustType :: RecordFieldKind -> String
fieldKindRustType = case _ of
  FieldInt -> "i32"
  FieldNumber -> "f64"
  FieldBoolean -> "bool"
  FieldChar -> "char"
  FieldValueEnum _ _ _ -> "u8"

valueEnumRustPath :: String -> String -> String -> String
valueEnumRustPath currentMod modName enumName =
  (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> sanitizeIdentPure enumName

fieldKindReadExpr :: String -> RecordFieldKind -> String -> String
fieldKindReadExpr currentMod kind expr = case kind of
  FieldInt -> "((" <> expr <> ") as i64)"
  FieldValueEnum modName enumName _ ->
    valueEnumRustPath currentMod modName enumName <> "::__purust_from_u8(" <> expr <> ")"
  _ -> expr

fieldKindStoreExpr :: RecordFieldKind -> String -> String
fieldKindStoreExpr kind expr = case kind of
  FieldInt -> "((" <> expr <> ") as i32)"
  FieldValueEnum _ _ _ -> "((" <> expr <> ") as u8)"
  _ -> expr

fieldKindCoreBoxExpr :: RecordFieldKind -> String -> String
fieldKindCoreBoxExpr kind expr = case kind of
  FieldInt -> "Value::Int((" <> expr <> ") as i64)"
  FieldNumber -> "Value::Number(" <> expr <> ")"
  FieldBoolean -> "Value::Bool(" <> expr <> ")"
  FieldChar -> "Value::Char(" <> expr <> ")"
  FieldValueEnum _ _ enumId -> "__purust_box_value_enum(" <> show enumId <> ", " <> expr <> ")"

fieldKindBoxExpr :: RecordFieldKind -> String -> String
fieldKindBoxExpr kind expr = "purust_core::" <> fieldKindCoreBoxExpr kind expr

fieldKindUnwrapFromValue :: String -> RecordFieldKind -> String -> String
fieldKindUnwrapFromValue currentMod kind valExpr = case kind of
  FieldInt -> "(" <> valExpr <> ").unwrap_int()"
  FieldNumber -> "(" <> valExpr <> ").unwrap_number()"
  FieldBoolean -> "(" <> valExpr <> ").unwrap_bool()"
  FieldChar -> "(" <> valExpr <> ").unwrap_char()"
  FieldValueEnum modName enumName _ ->
    "*(" <> valExpr <> ").unwrap_class::<" <> valueEnumRustPath currentMod modName enumName <> ">()"

fieldKindStoreFromValue :: RecordFieldKind -> String -> String
fieldKindStoreFromValue kind valExpr = case kind of
  FieldInt -> "((" <> valExpr <> ").unwrap_int() as i32)"
  FieldNumber -> "(" <> valExpr <> ").unwrap_number()"
  FieldBoolean -> "(" <> valExpr <> ").unwrap_bool()"
  FieldChar -> "(" <> valExpr <> ").unwrap_char()"
  FieldValueEnum _ _ enumId ->
    "purust_core::__purust_unbox_value_enum(" <> show enumId <> ", &(" <> valExpr <> ")).expect(\"Expected ValueEnum\")"

fieldKindByteSize :: RecordFieldKind -> Int
fieldKindByteSize = case _ of
  FieldInt -> 4
  FieldNumber -> 8
  FieldBoolean -> 1
  FieldChar -> 4
  FieldValueEnum _ _ _ -> 1

fieldKindAlign :: RecordFieldKind -> Int
fieldKindAlign = case _ of
  FieldInt -> 4
  FieldNumber -> 8
  FieldBoolean -> 1
  FieldChar -> 4
  FieldValueEnum _ _ _ -> 1

-- | True when every field of `structName` is an unboxed scalar (`Copy`) and
-- | the packed struct fits in `Value`'s existing 16-byte non-niche payload
-- | without growing `size_of::<Value>()` past 24 bytes (on 64-bit).
isInlineCopyRecord :: TypedRecordLayouts -> String -> Array String -> Boolean
isInlineCopyRecord layouts structName fields =
  if Array.null fields then false
  else case traverse (lookupRecordFieldKind layouts structName) fields of
    Nothing -> false
    Just kinds ->
      let maxAlign = Array.foldl max 1 (map fieldKindAlign kinds)
          rawBytes = Array.foldl (+) 0 (map fieldKindByteSize kinds)
          paddedSize = ((rawBytes + maxAlign - 1) / maxAlign) * maxAlign
      in paddedSize <= 16

data FieldObs
  = ObsScalar RecordFieldKind
  | ObsConflict

derive instance eqFieldObs :: Eq FieldObs

mergeObs :: FieldObs -> FieldObs -> FieldObs
mergeObs (ObsScalar a) (ObsScalar b) | a == b = ObsScalar a
mergeObs _ _ = ObsConflict

scalarRecordFieldKind :: ExprType -> Maybe RecordFieldKind
scalarRecordFieldKind = case _ of
  Int -> Just FieldInt
  Number -> Just FieldNumber
  Boolean -> Just FieldBoolean
  Char -> Just FieldChar
  ForAll _ t -> scalarRecordFieldKind t
  TypeApp t _ -> scalarRecordFieldKind t
  _ -> Nothing

kindTag :: RecordFieldKind -> String
kindTag = case _ of
  FieldInt -> "I"
  FieldNumber -> "N"
  FieldBoolean -> "B"
  FieldChar -> "C"
  FieldValueEnum m n _ -> "E_" <> m <> "_" <> sanitizeIdentPure n

valueEnumFieldsFromLayouts :: TypedRecordLayouts -> Array { modName :: String, enumName :: String, enumId :: Int }
valueEnumFieldsFromLayouts layouts =
  let
    collected = foldl (\acc fieldMap ->
      foldl (\a fk -> case fk of
        FieldValueEnum modName enumName enumId -> Map.insert enumId { modName, enumName, enumId } a
        _ -> a
      ) acc (Map.values fieldMap)
    ) Map.empty (Map.values layouts)
  in
    Array.fromFoldable (Map.values collected)

specializedRecordStructName :: String -> Array RecordFieldKind -> String
specializedRecordStructName baseStructName kinds =
  "Typed" <> baseStructName <> "__" <> String.joinWith "_" (map kindTag kinds)

resolveSpecializedRecordStruct :: TypedRecordLayouts -> String -> Array (Tuple String ExprType) -> String
resolveSpecializedRecordStruct layouts baseStructName fields =
  let sorted = Array.sortWith (\(Tuple k _) -> k) fields
  in case traverse (\(Tuple _ t) -> scalarRecordFieldKind t) sorted of
    Just kinds | not (Array.null kinds) ->
      let specName = specializedRecordStructName baseStructName kinds
      in if Map.member specName layouts then specName else baseStructName
    _ -> baseStructName

specializedShapesFromLayouts :: TypedRecordLayouts -> Array { structName :: String, fields :: Array String }
specializedShapesFromLayouts layouts =
  Array.mapMaybe (\(Tuple structName fieldMap) ->
    if String.take 5 structName == "Typed" then
      Just { structName, fields: Array.fromFoldable (Map.keys fieldMap) }
    else Nothing
  ) (Map.toUnfoldable layouts)

matchesTargetRecordStruct :: (Array String -> String) -> TypedRecordLayouts -> String -> Array String -> Boolean
matchesTargetRecordStruct structNameOf layouts targetSn propKeys =
  let baseSn = structNameOf propKeys
  in if baseSn == targetSn then true
     else if String.take 5 targetSn == "Typed" then
       case Map.lookup targetSn layouts of
         Just fm -> Set.fromFoldable propKeys == Set.fromFoldable (Map.keys fm)
         Nothing -> false
     else false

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
computeTypedRecordLayouts structNameOf classStructs allFfiContent modules =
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

    obsKindOf :: ExprType -> FieldObs
    obsKindOf ty = case peelFieldType ty of
      Int -> ObsScalar FieldInt
      Number -> ObsScalar FieldNumber
      Boolean -> ObsScalar FieldBoolean
      Char -> ObsScalar FieldChar
      ADT className fqn _ ->
        let mn = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
            cn = fromMaybe className (Array.last fqn)
        in if Set.member (Tuple mn cn) eligibleValueEnums
           then ObsScalar (FieldValueEnum mn cn 0)
           else ObsConflict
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
            isPrimBuiltin =
              String.take 5 key == "Prim."
                || key == "Effect.Effect" || key == "Control.Monad.ST.Internal.ST"
                || key == "Control.Monad.ST.Internal.STRef" || key == "Data.Array.ST.STArray"
        in not isPrimBuiltin && not (Set.member key definedAdtKeys)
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
              ObsConflict -> Nothing
            ) fieldMap
          in if Map.isEmpty keptFields then Nothing else Just keptFields
      ) finalState.closedFields

    addSpecialized acc (Tuple baseName variants) =
      if Set.member baseName finalState.blockedStructs || String.contains (Pattern baseName) allFfiContent then
        acc
      else
        let
          hasConflict = case Map.lookup baseName finalState.closedFields of
            Just fm -> Array.any (_ == ObsConflict) (Array.fromFoldable (Map.values fm))
            Nothing -> false
        in if not hasConflict then acc
           else Array.foldl (\m variant ->
             let specName = specializedRecordStructName baseName (map (\(Tuple _ fk) -> fk) variant)
             in Map.insert specName (Map.fromFoldable variant) m
           ) acc (Array.fromFoldable variants)
    rawLayouts = Array.foldl addSpecialized baseLayouts (Map.toUnfoldable finalState.scalarVariants)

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
  in
    map (map assignEnumId) rawLayouts
