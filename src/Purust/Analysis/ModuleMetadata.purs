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
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binding(..), CaseAlternative(..), CaseGuard(..), Expr(..), ExprType(..), Guard(..), Ident(..), Meta(..), Module(..), Qualified(..))
import Purust.Analysis.ClassFields (superclassFields)
import Purust.CodeGen (sanitizeIdent, uncurriedFnSignature)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)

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
            Just ty -> Map.insert (modPrefix <> sanitizeIdent name) (stageCoreFnFuncType val ty) a
            Nothing -> a
        Rec binds ->
          foldl (\a' (Binding ann (Ident name) val) ->
            let tyMb = case getTy ann of
                         Just t -> Just t
                         Nothing -> getTy (extractAnn val)
            in case tyMb of
              Just ty -> Map.insert (modPrefix <> sanitizeIdent name) (stageCoreFnFuncType val ty) a'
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

-- Preserve staging boundaries for user-written `f a = let x = work a in \b -> ...`
-- (including newtype-wrapped lambdas such as `StrInterner (\s -> ...)` or `Lexer (\s -> ...)`).
-- Compiler-generated dictionary hoisting (`IsSyntheticApp`, zero source spans, pure
-- accessors/literals/vars, and `Rec` local helpers) stays uncurried at full arity so
-- polymorphic typeclass calls pay zero closure overhead, while user staged `let` bindings
-- run exactly once on partial application rather than on every invocation of the closure.
stageCoreFnFuncType :: Expr Ann -> ExprType -> ExprType
stageCoreFnFuncType rootExpr ty =
  case stagedPrefixArity 0 Set.empty rootExpr of
    Just k | k >= 1 -> splitFuncTypeAt k ty
    _ -> ty
  where
  extractMeta = case _ of
    ExprVar (Ann a) _ -> a.meta
    ExprLit (Ann a) _ -> a.meta
    ExprAbs (Ann a) _ _ -> a.meta
    ExprApp (Ann a) _ _ -> a.meta
    ExprTypeApp (Ann a) _ _ -> a.meta
    ExprLet (Ann a) _ _ -> a.meta
    ExprCase (Ann a) _ _ -> a.meta
    ExprConstructor (Ann a) _ _ _ -> a.meta
    ExprAccessor (Ann a) _ _ -> a.meta
    ExprUpdate (Ann a) _ _ -> a.meta

  stripTypeApp = case _ of
    ExprTypeApp _ inner _ -> stripTypeApp inner
    other -> other

  stripNewtypeAndTypeApp e = case stripTypeApp e of
    ExprApp _ fn arg -> case stripTypeApp fn of
      ExprVar (Ann a) _ | a.meta == Just IsNewtype -> stripNewtypeAndTypeApp arg
      _ -> e
    other -> other

  isSyntheticStagingBind = case _ of
    Rec _ -> true
    NonRec (Binding _ _ rhs) ->
      case stripTypeApp rhs of
        ExprVar _ _ -> true
        ExprLit _ _ -> true
        ExprAbs _ _ _ -> true
        ExprConstructor _ _ _ _ -> true
        ExprAccessor _ _ _ -> true
        other -> extractMeta other == Just IsSyntheticApp

  isTrivialScrutinee s = case stripTypeApp s of
    ExprVar _ _ -> true
    ExprLit _ _ -> true
    ExprAccessor _ base _ -> isTrivialScrutinee base
    _ -> false

  isFnExpr fnBinds e = case stripNewtypeAndTypeApp e of
    ExprAbs _ _ _ -> true
    ExprVar _ (Qualified Nothing ident) -> Set.member ident fnBinds
    ExprLet _ binds body -> isFnExpr (collectFnBinds fnBinds binds) body
    ExprCase _ _ alts ->
      let altHasFn (CaseAlternative _ (Unconditional body)) = isFnExpr fnBinds body
          altHasFn (CaseAlternative _ (Guarded gs)) = Array.any (\(Guard _ body) -> isFnExpr fnBinds body) gs
      in Array.any altHasFn alts
    _ -> false

  collectFnBinds fnBinds binds = foldl addBind fnBinds binds
    where
    addBind acc = case _ of
      NonRec (Binding _ ident rhs) ->
        if isFnExpr acc rhs then Set.insert ident acc else Set.delete ident acc
      Rec bs ->
        let pass s = foldl (\a (Binding _ ident rhs) ->
              if isFnExpr a rhs then Set.insert ident a else a) s bs
        in pass (pass acc)

  hasBranchStagingWork fnBinds = go
    where
    go expr = case stripNewtypeAndTypeApp expr of
      ExprLet _ binds body ->
        let fnBinds' = collectFnBinds fnBinds binds
        in if Array.all isSyntheticStagingBind binds then go body
           else isFnExpr fnBinds' body
      ExprCase _ scrutinees alts ->
        (Array.any (not <<< isTrivialScrutinee) scrutinees && isFnExpr fnBinds expr)
          || Array.any (\alt -> case alt of
               CaseAlternative _ (Unconditional body) -> go body
               CaseAlternative _ (Guarded gs) -> Array.any (\(Guard _ body) -> go body) gs
             ) alts
      _ -> false

  stagedPrefixArity k fnBinds e = case stripTypeApp e of
    ExprAbs _ ident body -> stagedPrefixArity (k + 1) (Set.delete ident fnBinds) body
    ExprLet _ binds body
      | k >= 1 ->
          let fnBinds' = collectFnBinds fnBinds binds
          in if Array.all isSyntheticStagingBind binds then stagedPrefixArity k fnBinds' body
             else if isFnExpr fnBinds' body then Just k
             else Nothing
    ExprCase _ _ _
      | k >= 1
      , hasBranchStagingWork fnBinds e
      , isFnExpr fnBinds e -> Just k
    _ -> Nothing

  splitFuncTypeAt k = case _ of
    ForAll vars inner -> ForAll vars (splitFuncTypeAt k inner)
    ConstrainedType cs inner ->
      let c = Array.length cs
      in if k > c then ConstrainedType cs (splitFuncTypeAt (k - c) inner)
         else if k == c then
           let csArgs = map (\(Tuple fqn args) -> ADT (fromMaybe "" (Array.last fqn)) fqn args) cs
               innerOk = case inner of
                 Func innerArgs _ -> Array.length innerArgs <= maxNativeFunctionArity
                 _ -> true
           in if innerOk then Func csArgs inner else ConstrainedType cs inner
         else ConstrainedType cs inner
    Func args ret | k >= 1 && k < Array.length args && Array.length args - k <= maxNativeFunctionArity ->
      Func (Array.take k args) (Func (Array.drop k args) ret)
    other -> other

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
