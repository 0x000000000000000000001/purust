-- | Zero-clone array borrowing from ADT constructor fields (`GetCtorField`).
module Purust.CodeGen.Expr.ArrayBorrow
  ( emitCtorFieldArrayBorrow
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.CodeGen.Ir.Analysis (matchUnboxedVarAccess, unboxedVarRefValExpr)
import Purust.CodeGen.List.Analysis (matchStackListHeadAccess)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, extractAllArgTypes, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (ExprCtx)
import Purust.DataLayout (isValueEnum)
import Purust.Opt.ArenaRegion.Analysis (isArenaValueExpr)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

-- | When `arrExpr` projects an `UnknownType` (`Value`) array field out of an
-- | ADT constructor, borrow `ref __ab_f` directly inside `match` instead of
-- | cloning the `Value::Array` container before indexing.
emitCtorFieldArrayBorrow :: ExprCtx -> NeutralExpr -> (String -> String) -> Maybe String
emitCtorFieldArrayBorrow ctx@{ renames, valueEnums, currentMod, reuseContext, aritiesMap, globalClassFields, bound, alive } arrExpr useArr =
  case unboxedVarRefValExpr valueEnums currentMod reuseContext.unboxedVars arrExpr of
    Just uv -> Just (useArr uv.refExpr)
    Nothing -> case stripCodegenWrappers arrExpr of
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod1 _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
        | modName <- case mbMod1 of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> currentMod
        , not (isValueEnum valueEnums modName tyNameStr)
        , not (modName == "Data_Map_Internal" && tyNameStr == "Map")
        , isNothing (matchStackListHeadAccess currentMod reuseContext.stackListParams arrExpr)
        , isNothing (matchUnboxedVarAccess currentMod reuseContext.unboxedVars arrExpr)
        , isNothing (localVarName base >>= \nm -> Map.lookup nm reuseContext.borrowedTupleVars)
        , isNothing (localVarName base >>= \nm -> Map.lookup nm reuseContext.unboxedVars)
        , cName <- sanitizeIdent ctorName
        , ctorFqn <- modName <> "_" <> cName
        , Just cTy <- Map.lookup ctorFqn aritiesMap
        , Just fTy <- Array.index (extractAllArgTypes cTy) fieldIdx
        , lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx == EnumFieldDefault
        , fRepr <- codegenExprTypeWithValueEnums valueEnums currentMod false fTy
        , fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" ->
            let { emitBorrowedAdt } = mkExprHelpers ctx
                enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                matchEnumName = case reuseContext.activeArena of
                  Just ar | modName == currentMod && sanitizeIdent tyNameStr == ar.adt.rustEnumName && isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound base ->
                    "crate::" <> ar.adt.arenaEnumName
                  _ -> enumName
                matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __ab_f" else "_") (Array.range 0 fieldIdx)) <> ", .."
            in Just (emitBorrowedAdt base modName tyNameStr matchEnumName alive (\refExpr ->
                 "{ match " <> refExpr <> " { " <> matchEnumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> useArr "__ab_f" <> ", _ => unreachable!() } }"))
      _ -> Nothing
