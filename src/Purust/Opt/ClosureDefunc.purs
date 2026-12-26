-- | General Reynolds closure defunctionalization for closed module-private ADTs.
-- |
-- | Discovers non-exported monomorphic ADTs carrying unary function fields
-- | `A -> B` whose construction sites and call sites are closed within the
-- | module. Synthesizes a closed sum type `__PurustDefunc_N` (one constructor
-- | per closure site, unboxed `#[derive(Clone, Copy)]` whenever its captures
-- | are small Copy scalars) and a static dispatch function
-- | `__purust_defunc_apply_N`, eliminating `Rc<dyn Fn>` allocations and
-- | dynamic dispatch.
module Purust.Opt.ClosureDefunc
  ( optimizeClosureDefunc
  ) where

import Prelude
import Data.Array as Array
import Data.Foldable (any, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..), snd)
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType(..), Ident(..), ModuleName)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.Opt.ClosureDefunc.Rewrite (DefuncFamily, defuncFamily, mentionsAdt)
import Purust.DataLayout (ValueEnums, isSmallCopyEnum)

optimizeClosureDefunc
  :: (String -> String)
  -> Set String
  -> ModuleName
  -> Set Ident
  -> Boolean
  -> Array DataDecl
  -> Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> { dataDecls :: Array DataDecl
     , bindings :: Array (BackendBindingGroup Ident NeutralExpr)
     , arities :: Map String ExprType
     , valueEnums :: ValueEnums
     }
optimizeClosureDefunc sanitize reservedGlobals modName moduleExports hasForeign dataDecls arities bindings =
  if hasForeign || Array.null dataDecls then
    { dataDecls, bindings, arities: Map.empty, valueEnums: Set.empty }
  else
    let
      modDotted = unwrap modName
      modKey = String.replaceAll (Pattern ".") (Replacement "_") modDotted
      exportList = Array.fromFoldable moduleExports

      isPrivateDecl :: DataDecl -> Boolean
      isPrivateDecl decl =
        let
          fullName = modDotted <> "." <> decl.name
          ctorExported = any (\c -> Set.member (Ident c.name) moduleExports) decl.constructors
          exportExposesDecl expIdent =
            case Map.lookup (modKey <> "_" <> sanitize (unwrap expIdent)) arities of
              Just ty -> mentionsAdt fullName ty
              Nothing -> true
        in Array.null decl.vars && not ctorExported && not (any exportExposesDecl exportList)

      privateDecls = Array.filter isPrivateDecl dataDecls

      isEligibleFnField :: ExprType -> Maybe (Tuple ExprType ExprType)
      isEligibleFnField = case _ of
        Func [ argTy ] retTy | isConcreteScalarOrAdt argTy && isConcreteScalarOrAdt retTy ->
          Just (Tuple argTy retTy)
        _ -> Nothing

      isConcreteScalarOrAdt = case _ of
        Int -> true
        Number -> true
        Boolean -> true
        Char -> true
        Unit -> true
        String -> true
        ADT _ _ _ -> true
        Array inner -> isConcreteScalarOrAdt inner
        Record (Row fs Nothing) -> Array.all (isConcreteScalarOrAdt <<< snd) fs
        _ -> false

      -- Group `(ctorName, fieldIdx)` slots across all private ADTs by `(argTy, retTy)`.
      slotGroups :: Map (Tuple ExprType ExprType) (Map String (Set Int))
      slotGroups = foldl (\acc decl ->
        foldl (\acc2 ctor ->
          foldl (\acc3 (Tuple idx fTy) ->
            case isEligibleFnField fTy of
              Nothing -> acc3
              Just key ->
                let inner = case Map.lookup key acc3 of
                      Just m -> Map.alter (\mb -> Just (Set.insert idx (fromMaybe Set.empty mb))) ctor.name m
                      Nothing -> Map.singleton ctor.name (Set.singleton idx)
                in Map.insert key inner acc3)
            acc2
            (Array.mapWithIndex Tuple ctor.fields))
          acc
          decl.constructors)
        Map.empty
        privateDecls

      existingDeclNames = Set.fromFoldable (map _.name dataDecls)
      existingReserved = Set.union reservedGlobals existingDeclNames

      freshTypeName base used =
        let go n =
              let cand = base <> show n
              in if Set.member cand used || Set.member (sanitize cand) used then go (n + 1)
                 else cand
        in go 0

      freshFnName base used =
        let go n =
              let cand = base <> show n
              in if Set.member (sanitize cand) used then go (n + 1)
                 else Ident cand
        in go 0

      candidates :: Array (Tuple (Tuple ExprType ExprType) (Map String (Set Int)))
      candidates = Map.toUnfoldable slotGroups

      step acc (Tuple (Tuple argTy retTy) targetSlots) =
        let
          defuncTypeName = freshTypeName "__PurustDefunc_" acc.used
          applyFnName = freshFnName "__purust_defunc_apply_" acc.used
          defuncTy = ADT (modDotted <> "." <> defuncTypeName) (Array.snoc (String.split (Pattern ".") modDotted) defuncTypeName) []
          fam :: DefuncFamily
          fam =
            { argTy
            , retTy
            , fnTy: Func [ argTy ] retTy
            , defuncTypeName
            , defuncTy
            , applyFnName
            , targetSlots
            , targetCtors: Set.fromFoldable (Map.keys targetSlots)
            }
          curArities = Map.union acc.addedArities arities
        in case defuncFamily sanitize modName acc.dataDecls curArities acc.bindings fam of
          Nothing -> acc
          Just res ->
            let
              rewriteDecl decl = decl
                { constructors = map (\c ->
                    case Map.lookup c.name fam.targetSlots of
                      Nothing -> c
                      Just idxs -> c
                        { fields = Array.mapWithIndex (\i f -> if Set.member i idxs then fam.defuncTy else f) c.fields
                        }) decl.constructors
                }
              dataDecls' = Array.snoc (map rewriteDecl acc.dataDecls) res.newDecl
              ctorGroups = map (\b -> { recursive: false, bindings: [ b ] }) res.newCtorBindings
              applyGroup = { recursive: false, bindings: [ res.applyBinding ] }
              -- Place new ctors first, then rewritten bindings, then apply fn
              -- (apply fn may call module helpers like `stepProgram`, which are visible across the Rust module).
              bindings' = ctorGroups <> res.bindings <> [ applyGroup ]
              valueEnums' =
                if isSmallCopyEnum res.newDecl then
                  Set.insert (Tuple modKey defuncTypeName) acc.valueEnums
                else
                  acc.valueEnums
              used' = Set.insert defuncTypeName (Set.insert (sanitize (unwrap applyFnName)) acc.used)
            in
              { dataDecls: dataDecls'
              , bindings: bindings'
              , addedArities: Map.union res.addedArities acc.addedArities
              , valueEnums: valueEnums'
              , used: used'
              }

      final = foldl step
        { dataDecls
        , bindings
        , addedArities: Map.empty
        , valueEnums: Set.empty
        , used: existingReserved
        }
        candidates
    in
      { dataDecls: final.dataDecls
      , bindings: final.bindings
      , arities: final.addedArities
      , valueEnums: final.valueEnums
      }
