-- | String-into companion call emission (`tryEmitStringIntoCall`) with zero-copy borrowed arguments.
module Purust.CodeGen.Expr.StringIntoCall
  ( tryEmitStringIntoCall
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.CodeGen.Expr.AppBorrowArgs (BorrowArgEnv, emitBorrowedAdtArg, emitBorrowedStrArg)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, isArenaLocalVar, isArenaRcInVar, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, extractAllArgTypes, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (StringIntoSpec)
import Purust.Opt.ArenaRegion.Analysis (isArenaValueExpr, isRcInExpr)
import Purust.Utf16 (rustStrLiteral)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

operandTypeOf :: BorrowArgEnv -> NeutralExpr -> String
operandTypeOf { valueEnums, modNameStr, aritiesMap, globalClassFields, bound } operand =
  codegenExprTypeWithValueEnums valueEnums modNameStr false
    (inferTypeExpr modNameStr aritiesMap globalClassFields bound operand)

tryEmitStringIntoCall
  :: BorrowArgEnv
  -> String
  -> String
  -> Maybe String
tryEmitStringIntoCall env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, calleeDefArgs, argsArray, argsFree } outExpr calleeName =
  case Map.lookup calleeName reuseContext.stringIntoFns of
    Nothing -> Nothing
    Just (spec :: StringIntoSpec)
      | Array.length argsArray /= spec.arity -> Nothing
      | Just ar <- reuseContext.activeArena
      , Map.member calleeName (fromMaybe Map.empty (Map.lookup ar.adt.rustEnumName reuseContext.arenaFns))
          || (case spec.adtBorrow of
                Just ab -> ab.innerAdt == "crate::" <> ar.adt.rustEnumName
                Nothing -> false)
          || Array.any (\a ->
               isArenaValueExpr ar valueEnums modNameStr reuseContext aritiesMap globalClassFields bound a
                 || isRcInExpr ar modNameStr a
             ) argsArray -> Nothing
      | otherwise ->
          let asciiSet = Set.fromFoldable spec.asciiIdxs
              priorBorrowedVars i = Array.foldl Set.union Set.empty $ Array.mapMaybe (\j ->
                if j < i && (Set.member j spec.valBorrow || map _.paramIdx spec.adtBorrow == Just j || maybe false (Set.member j) spec.strBorrow)
                then Array.index argsFree j else Nothing
              ) (Array.range 0 (i - 1))
              maybe d f = case _ of
                Nothing -> d
                Just x -> f x
              emitArg i argExpr =
                let argAlive = Set.union (Set.union alive (priorBorrowedVars i)) (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                    pTy = fromMaybe Any (Array.index calleeDefArgs i)
                    isStrB = case spec.strBorrow of
                      Just sIdxs -> Set.member i sIdxs
                      Nothing -> false
                    isAdtB = case spec.adtBorrow of
                      Just ab -> i == ab.paramIdx
                      Nothing -> false
                in if isStrB then
                     if Set.member i asciiSet then
                       case stripCodegenWrappers argExpr of
                         NeutralExpr (Lit (LitString s)) ->
                           let lit = rustStrLiteral s
                           in { bind: "", arg: lit, ascii: Just (lit <> ".is_ascii()") }
                         _ -> case localVarName argExpr of
                           Just nm | Set.member nm reuseContext.borrowedStrVars ->
                             { bind: "", arg: nm, ascii: Just (fromMaybe (nm <> ".is_ascii()") (Map.lookup nm reuseContext.knownAsciiStrVars)) }
                           Just nm | Set.member nm reuseContext.borrowedPursStrVars ->
                             { bind: "", arg: nm <> ".as_str()", ascii: Just (fromMaybe (nm <> ".is_ascii_fast()") (Map.lookup nm reuseContext.knownAsciiStrVars)) }
                           Just nm | Set.member nm reuseContext.stackStrVars ->
                             { bind: "", arg: nm <> ".as_str()", ascii: Just (nm <> ".is_ascii()") }
                           Just nm | not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams) && map unwrapType (Map.lookup nm bound) == Just String ->
                             { bind: "", arg: nm <> ".as_str()", ascii: Just (fromMaybe (nm <> ".is_ascii_fast()") (Map.lookup nm reuseContext.knownAsciiStrVars)) }
                           Just nm | not (Map.member nm reuseContext.unboxedVars) && (operandTypeOf env argExpr == "crate::UnknownType" || map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType") ->
                             let bVar = "__si_s_" <> show i
                             in { bind: "let " <> bVar <> ": &str = (" <> nm <> ").unwrap_string_ref(); ", arg: bVar, ascii: Just ("(" <> nm <> ").str_is_ascii_fast()") }
                           _ ->
                             let mbCtorFastAscii = case stripCodegenWrappers argExpr of
                                   NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
                                     | Just bNm <- localVarName base
                                     , not (Map.member bNm reuseContext.borrowedTupleVars)
                                     , not (Map.member bNm reuseContext.unboxedVars)
                                     , not (Map.member bNm reuseContext.stackListParams) ->
                                         let bMod = case mbMod of
                                               Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                                               Nothing -> modNameStr
                                             bCtor = sanitizeIdent bCn
                                             baseEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                                             bEnum = arenaEnumForVar reuseContext.activeArena bNm baseEnum
                                             fTy = case Map.lookup (bMod <> "_" <> bCtor) aritiesMap of
                                               Just cT -> fromMaybe Any (Array.index (extractAllArgTypes cT) fIdx)
                                               Nothing -> Any
                                             fRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false fTy
                                             bRepr = operandTypeOf env base
                                             mArgs = String.joinWith ", " (map (\k -> if k == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                                             mbBRef =
                                               if Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm then Just bNm
                                               else if Set.member bNm reuseContext.borrowedRcAdtVars then Just ("(" <> bNm <> ").as_ref()")
                                               else if bRepr == "std::rc::Rc<" <> baseEnum <> ">" then Just ("(" <> bNm <> ").as_ref()")
                                               else Nothing
                                             mbPair =
                                               if fRepr == "purust_core::PursString" then Just "((&**__bf), __bf.is_ascii_fast())"
                                               else if fRepr == "String" then Just "((&**__bf), __bf.is_ascii())"
                                               else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then Just "(__bf.unwrap_string_ref(), __bf.str_is_ascii_fast())"
                                               else Nothing
                                         in if (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") || lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields bMod bTy bCn fIdx /= EnumFieldDefault then Nothing
                                            else case mbBRef, mbPair of
                                              Just bRef, Just pairE ->
                                                let bVar = "__si_s_" <> show i
                                                    aVar = "__si_a_" <> show i
                                                in Just { bind: "let (" <> bVar <> ", " <> aVar <> "): (&str, bool) = { match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> mArgs <> ") => " <> pairE <> ", _ => unreachable!() } }; ", arg: bVar, ascii: Just aVar }
                                              _, _ -> Nothing
                                   _ -> Nothing
                                 isCtorLive = case stripCodegenWrappers argExpr of
                                   NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> case localVarName base of
                                     Just bNm -> not (Map.member bNm reuseContext.unboxedVars) && not (Map.member bNm reuseContext.stackListParams)
                                     Nothing -> false
                                   _ -> false
                             in case mbCtorFastAscii of
                               Just r -> r
                               Nothing -> if isCtorLive then
                                  let bVar = "__si_s_" <> show i
                                      borrowed = emitBorrowedStrArg env true argExpr argAlive
                                  in { bind: "let " <> bVar <> ": &str = " <> borrowed <> "; ", arg: bVar, ascii: Just (bVar <> ".is_ascii()") }
                                else
                                  let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
                                      ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                                      sOwned = boxUnbox renames valueEnums globalClassFields modNameStr String ty raw
                                      oVar = "__si_own_" <> show i
                                  in { bind: "let " <> oVar <> ": purust_core::PursString = " <> sOwned <> "; ", arg: oVar <> ".as_str()", ascii: Just (oVar <> ".is_ascii_fast()") }
                     else
                       { bind: "", arg: emitBorrowedStrArg env true argExpr argAlive, ascii: Nothing }
                   else if isAdtB then case spec.adtBorrow of
                     Just ab ->
                       let adtCode = emitBorrowedAdtArg env { paramIdx: ab.paramIdx, adtRepr: ab.adtRepr, innerAdt: ab.innerAdt, rcBorrow: false } argExpr argAlive
                       in { bind: "", arg: adtCode, ascii: Nothing }
                     Nothing -> { bind: "", arg: "", ascii: Nothing }
                   else if Set.member i spec.valBorrow then
                     case localVarName argExpr of
                       Just nm | Set.member nm reuseContext.borrowedRefValVars ->
                         { bind: "", arg: nm, ascii: Nothing }
                       Just nm | isDirectValueLocal reuseContext nm && (operandTypeOf env argExpr == "crate::UnknownType" || map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType") ->
                         { bind: "", arg: "&" <> nm, ascii: Nothing }
                       _ ->
                         let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
                             ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                             vVar = "__si_v_" <> show i
                         in { bind: "let " <> vVar <> ": crate::UnknownType = " <> boxUnbox renames valueEnums globalClassFields modNameStr Any ty raw <> "; ", arg: "&" <> vVar, ascii: Nothing }
                   else
                     let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
                         ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                     in { bind: "", arg: boxUnbox renames valueEnums globalClassFields modNameStr pTy ty raw, ascii: Nothing }
              parts = Array.mapWithIndex emitArg argsArray
              binds = String.joinWith "" (map _.bind parts)
              callArgs = map _.arg parts <> Array.mapMaybe (\idx -> Array.index parts idx >>= _.ascii) spec.asciiIdxs
              callStmt = spec.fnPath <> "(" <> String.joinWith ", " (Array.snoc callArgs outExpr) <> ");"
          in Just (if binds == "" then callStmt else "{ " <> binds <> callStmt <> " }")
