-- | Prepares cross-module arity maps, value-enum sets, and canonical record shapes.
module Purust.Analysis.ModuleMetadata
  ( buildGlobalArities
  , buildGlobalClassFields
  , buildGlobalUncurriedFns
  , chooseRecordShapes
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binding(..), Expr(..), ExprType(..), Ident(..), Module(..))
import Purust.Analysis.ClassFields (superclassFields)
import Purust.CodeGen (sanitizeIdent, uncurriedFnSignature)

buildGlobalArities :: List.List (Module Ann) -> Map.Map String ExprType
buildGlobalArities modules = foldl processModule Map.empty modules
  where
  processModule acc (Module mod) =
    let
      modPrefix = String.replaceAll (Pattern ".") (Replacement "_") (unwrap mod.name) <> "_"

      getTy (Ann ann) = ann.type

      extractAnn = case _ of
        ExprVar ann _ -> ann
        ExprLit ann _ -> ann
        ExprAbs ann _ _ -> ann
        ExprApp ann _ _ -> ann
        ExprTypeApp ann _ _ -> ann
        ExprLet ann _ _ -> ann
        ExprCase ann _ _ -> ann
        ExprConstructor ann _ _ _ -> ann
        ExprAccessor ann _ _ -> ann
        ExprUpdate ann _ _ -> ann

      processBind a = case _ of
        NonRec (Binding ann (Ident name) val) ->
          let tyMb = case getTy ann of
                       Just t -> Just t
                       Nothing -> getTy (extractAnn val)
          in case tyMb of
            Just ty -> Map.insert (modPrefix <> sanitizeIdent name) ty a
            Nothing -> a
        Rec binds ->
          foldl (\a' (Binding ann (Ident name) val) ->
            let tyMb = case getTy ann of
                         Just t -> Just t
                         Nothing -> getTy (extractAnn val)
            in case tyMb of
              Just ty -> Map.insert (modPrefix <> sanitizeIdent name) ty a'
              Nothing -> a'
          ) a binds

      acc1 = foldl processBind acc mod.decls

      acc2 = foldl (\a (Tuple (Ident name) mbTy) ->
          case mbTy of
            Just ty -> Map.insert (modPrefix <> sanitizeIdent name) ty a
            Nothing -> a
        ) acc1 (Map.toUnfoldable mod.foreign :: Array (Tuple Ident (Maybe ExprType)))

      acc3 = foldl (\a decl ->
          foldl (\a2 ctor ->
            let modPath = String.split (Pattern ".") (unwrap mod.name)
                fqn = Array.snoc modPath decl.name
                retTy = ADT decl.name fqn []
                ty = if Array.length ctor.fields > 0 then Func ctor.fields retTy else retTy
            in Map.insert (modPrefix <> sanitizeIdent ctor.name) ty a2
          ) a decl.constructors
        ) acc2 mod.dataDecls

    in acc3

buildGlobalUncurriedFns :: List.List (Module Ann) -> Set.Set String
buildGlobalUncurriedFns modules = foldl processModule Set.empty modules
  where
  processModule acc (Module mod) =
    let
      modPrefix = String.replaceAll (Pattern ".") (Replacement "_") (unwrap mod.name) <> "_"
      getTy (Ann ann) = ann.type
      extractAnn = case _ of
        ExprVar ann _ -> ann
        ExprLit ann _ -> ann
        ExprAbs ann _ _ -> ann
        ExprApp ann _ _ -> ann
        ExprTypeApp ann _ _ -> ann
        ExprLet ann _ _ -> ann
        ExprCase ann _ _ -> ann
        ExprConstructor ann _ _ _ -> ann
        ExprAccessor ann _ _ -> ann
        ExprUpdate ann _ _ -> ann
      insertIfFn a (Binding ann (Ident name) val) =
        let tyMb = case getTy ann of
                     Just t -> Just t
                     Nothing -> getTy (extractAnn val)
        in case tyMb of
          Just ty | isJust (uncurriedFnSignature ty) -> Set.insert (modPrefix <> sanitizeIdent name) a
          _ -> a
      processBind a = case _ of
        NonRec b -> insertIfFn a b
        Rec binds -> foldl insertIfFn a binds
    in foldl processBind acc mod.decls

buildGlobalClassFields :: List.List (Module Ann) -> Map.Map String (Array (Tuple String ExprType))
buildGlobalClassFields modules = foldl processModule Map.empty modules
  where
  processModule acc (Module mod) =
    let modPrefix = String.replaceAll (Pattern ".") (Replacement "_") (unwrap mod.name) <> "_"
    in foldl (\a classDecl ->
         let
           superNames = superclassFields classDecl
           methodNames = map (\(Tuple mName mTy) -> Tuple mName mTy) classDecl.methods
           allFields = Array.concat [superNames, methodNames]
         in Map.insert (modPrefix <> sanitizeIdent classDecl.name) allFields a
       ) acc mod.classDecls

data ShapeOrder = NoOrder | SingleOrder String | ConflictOrder

mergeShapeOrder :: ShapeOrder -> String -> ShapeOrder
mergeShapeOrder NoOrder s = SingleOrder s
mergeShapeOrder (SingleOrder s1) s2 = if s1 == s2 then SingleOrder s1 else ConflictOrder
mergeShapeOrder ConflictOrder _ = ConflictOrder

-- A record shape is shared by every record with the same labels, so its native
-- Rust carrier has a single field order. Preserve the order the source wrote
-- while every occurrence of a label set agrees; fall back to the canonical
-- (sorted) order when the program writes the same set in several orders.
chooseRecordShapes :: Array { literal :: Boolean, shape :: String } -> Array String
chooseRecordShapes occurrences = map choose (Array.fromFoldable (Map.values (foldl insert Map.empty occurrences)))
  where
  insert acc occurrence =
    let labels = Array.filter (not <<< String.null) (String.split (Pattern ",") occurrence.shape)
    in if Array.null labels then acc
       else
         let key = String.joinWith "," (Array.sortBy compare (Array.nub labels))
         in case Map.lookup key acc of
           Nothing -> Map.insert key
             { key
             , literals: if occurrence.literal then SingleOrder occurrence.shape else NoOrder
             , types: if occurrence.literal then NoOrder else SingleOrder occurrence.shape
             }
             acc
           Just entry -> Map.insert key
             ( if occurrence.literal
                 then entry { literals = mergeShapeOrder entry.literals occurrence.shape }
                 else entry { types = mergeShapeOrder entry.types occurrence.shape }
             )
             acc

  -- Literal orders are what JavaScript enumerates, so they win over annotation
  -- orders; when either source disagrees with itself the canonical (sorted)
  -- order stays in place.
  choose entry = case entry.literals of
    SingleOrder only -> only
    NoOrder -> case entry.types of
      SingleOrder only -> only
      _ -> entry.key
    ConflictOrder -> entry.key
