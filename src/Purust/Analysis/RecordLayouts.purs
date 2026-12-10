-- | Whole-program uniform-scalar layout analysis for closed PureScript records.
-- |
-- | Closed record structs (`Record_<fields>`) normally store every field as
-- | `Option<UnknownType>` (32 bytes per field + enum drop glue). When every
-- | closed occurrence of a record shape `S` (and every open row mentioning
-- | field `f`) agrees on a single unboxed scalar type (`Int`/`Number`/
-- | `Boolean`/`Char`) and `S` is not a class dictionary or FFI-exposed struct,
-- | we store `f` directly as `i64`/`f64`/`bool`/`char` (8B/1B, 4x smaller).
-- | When every field of `S` is scalar, `Record_<S>` also derives `Copy` with
-- | zero `Drop` glue.
module Purust.Analysis.RecordLayouts
  ( RecordFieldKind(..)
  , TypedRecordLayouts
  , computeTypedRecordLayouts
  , lookupRecordFieldKind
  , fieldKindExprType
  , fieldKindRustType
  , fieldKindBoxExpr
  , fieldKindUnwrapMethod
  , fieldKindValueVariant
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), Expr(..), ExprType(..), Guard(..), Ident, Literal(..), Module(..), ModuleName(..), Prop(..), Qualified(..))

data RecordFieldKind
  = FieldInt
  | FieldNumber
  | FieldBoolean
  | FieldChar

derive instance eqRecordFieldKind :: Eq RecordFieldKind
derive instance ordRecordFieldKind :: Ord RecordFieldKind

-- | Keyed by Rust struct name (e.g. `"Record_mass_vx_vy_vz_x_y_z"`) ->
-- | PureScript field label -> uniform scalar kind.
type TypedRecordLayouts = Map String (Map String RecordFieldKind)

lookupRecordFieldKind :: TypedRecordLayouts -> String -> String -> Maybe RecordFieldKind
lookupRecordFieldKind layouts structName field =
  Map.lookup structName layouts >>= Map.lookup field

fieldKindExprType :: RecordFieldKind -> ExprType
fieldKindExprType = case _ of
  FieldInt -> Int
  FieldNumber -> Number
  FieldBoolean -> Boolean
  FieldChar -> Char

fieldKindRustType :: RecordFieldKind -> String
fieldKindRustType = case _ of
  FieldInt -> "i64"
  FieldNumber -> "f64"
  FieldBoolean -> "bool"
  FieldChar -> "char"

fieldKindValueVariant :: RecordFieldKind -> String
fieldKindValueVariant = case _ of
  FieldInt -> "Value::Int"
  FieldNumber -> "Value::Number"
  FieldBoolean -> "Value::Bool"
  FieldChar -> "Value::Char"

fieldKindBoxExpr :: RecordFieldKind -> String -> String
fieldKindBoxExpr kind expr = "purust_core::" <> fieldKindValueVariant kind <> "(" <> expr <> ")"

fieldKindUnwrapMethod :: RecordFieldKind -> String
fieldKindUnwrapMethod = case _ of
  FieldInt -> "unwrap_int"
  FieldNumber -> "unwrap_number"
  FieldBoolean -> "unwrap_bool"
  FieldChar -> "unwrap_char"

data FieldObs
  = ObsScalar RecordFieldKind
  | ObsConflict

derive instance eqFieldObs :: Eq FieldObs

mergeObs :: FieldObs -> FieldObs -> FieldObs
mergeObs (ObsScalar a) (ObsScalar b) | a == b = ObsScalar a
mergeObs _ _ = ObsConflict

scalarKindOf :: ExprType -> FieldObs
scalarKindOf = case _ of
  Int -> ObsScalar FieldInt
  Number -> ObsScalar FieldNumber
  Boolean -> ObsScalar FieldBoolean
  Char -> ObsScalar FieldChar
  _ -> ObsConflict

type CollectState =
  { closedFields :: Map String (Map String FieldObs)
  , openFields :: Map String FieldObs
  , blockedStructs :: Set String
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
      let
        curMap = fromMaybe Map.empty (Map.lookup structName st.closedFields)
        nextObs = case Map.lookup field curMap of
          Just prev -> mergeObs prev obs
          Nothing -> obs
      in
        st { closedFields = Map.insert structName (Map.insert field nextObs curMap) st.closedFields }

    recordOpenObs field obs st =
      let
        nextObs = case Map.lookup field st.openFields of
          Just prev -> mergeObs prev obs
          Nothing -> obs
      in
        st { openFields = Map.insert field nextObs st.openFields }

    blockStruct s st = st { blockedStructs = Set.insert s st.blockedStructs }

    definedAdtKeys :: Set String
    definedAdtKeys = Array.foldl (\acc (Module m) ->
      let mn = case m.name of ModuleName s -> s
      in Array.foldl (\a d -> Set.insert (mn <> "." <> d.name) a) acc m.dataDecls
    ) Set.empty modules

    isForeignDataAdt :: Array String -> Boolean
    isForeignDataAdt fqn =
      if Array.length fqn >= 2 then
        let key = String.joinWith "." fqn
            isPrimBuiltin =
              key == "Prim.Array" || key == "Prim.Boolean" || key == "Prim.Char"
                || key == "Prim.Int" || key == "Prim.Number" || key == "Prim.String"
                || key == "Prim.Record" || key == "Prim.Function"
                || key == "Effect.Effect" || key == "Control.Monad.ST.Internal.ST"
                || key == "Control.Monad.ST.Internal.STRef" || key == "Data.Array.ST.STArray"
        in not isPrimBuiltin && not (Set.member key definedAdtKeys)
      else false

    walkType :: Boolean -> ExprType -> CollectState -> CollectState
    walkType inForeign ty st = case ty of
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
                Array.foldl (\s (Tuple k vTy) -> recordFieldObs sName k (scalarKindOf vTy) s) st fields
            Just _ ->
              -- Open row `{ k :: T | r }`: mark any conflicting/polymorphic open-row field type.
              Array.foldl (\s (Tuple k vTy) ->
                recordOpenObs k (if inForeign then ObsConflict else scalarKindOf vTy) s
              ) st fields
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
                 else Array.foldl (\s (Prop k v) ->
                   let obs = case exprAnnType v of
                         Just vTy -> scalarKindOf vTy
                         Nothing -> ObsConflict
                   in recordFieldObs sName k obs s
                 ) st1 props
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
        let st1 = walkExpr inner (walkType false ty (walkAnn ann st))
            isUnsafeHead = case inner of
              ExprVar _ q -> isUnsafeRecordOp q
              ExprTypeApp _ inner2 _ -> case inner2 of
                ExprVar _ q -> isUnsafeRecordOp q
                _ -> false
              _ -> false
        in if isUnsafeHead then
             let st2 = walkType true ty st1
             in case a.type of
               Just t -> walkType true t st2
               Nothing -> st2
           else st1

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
    initState = { closedFields: Map.empty, openFields: Map.empty, blockedStructs: Set.insert "Record_a" classStructs }

    finalState = Array.foldl walkMod initState modules
  in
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
