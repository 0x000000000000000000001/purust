-- | Borrowed string and ADT argument lowering helpers for function call sites.
module Purust.CodeGen.Expr.AppBorrowArgs
  ( BorrowArgEnv
  , isBorrowedStrBase
  , isLiveStrBase
  , emitBorrowedStrArg
  , emitBorrowedAdtArg
  , useAdtBorrowAtCall
  , tryEmitStringIntoCall
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Ir.Analysis (argLoopContext, extractFusedPeekBranch, matchFusedOptCall)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, isArenaLocalVar, isArenaRcInVar)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, FusedOptCall(..), LoopContext, ReuseContext, StringIntoSpec, UnboxedRetKind(..), WorklistSlotKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)

type BorrowArgEnv =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , modNameStr :: String
  , allZeroArity :: Set.Set String
  , reuseContext :: ReuseContext
  , argBaseCtx :: ReuseContext
  , mbLoop :: Maybe LoopContext
  , aritiesMap :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , alive :: Set.Set String
  , calleeDefArgs :: Array ExprType
  , argsArray :: Array NeutralExpr
  , argsFree :: Array (Set.Set String)
  , isTco :: Boolean
  }

operandTypeOf :: BorrowArgEnv -> NeutralExpr -> String
operandTypeOf { valueEnums, modNameStr, aritiesMap, globalClassFields, bound } operand =
  codegenExprTypeWithValueEnums valueEnums modNameStr false
    (inferTypeExpr modNameStr aritiesMap globalClassFields bound operand)

isBorrowedStrBase :: BorrowArgEnv -> NeutralExpr -> Boolean
isBorrowedStrBase env@{ modNameStr, reuseContext } e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitString _)) -> true
  NeutralExpr (App dFn dArgs)
    | (directCallName modNameStr dFn == Just "Data_String_CodeUnits_drop"
        || directCallName modNameStr dFn == Just "Data_String_CodeUnits_take")
    , [ _, baseE ] <- NonEmptyArray.toArray dArgs -> isBorrowedStrBase env baseE
  NeutralExpr (App dFn dArgs)
    | directCallName modNameStr dFn == Just "Data_String_CodePoints_take"
    , [ _, baseE ] <- NonEmptyArray.toArray dArgs -> isBorrowedStrBase env baseE
  _ -> case localVarName e of
    Just nm -> Set.member nm reuseContext.borrowedStrVars
    Nothing -> false

isLiveStrBase :: BorrowArgEnv -> NeutralExpr -> Boolean
isLiveStrBase env@{ valueEnums, modNameStr, reuseContext, bound, isTco } e =
  isBorrowedStrBase env e ||
    (not isTco && case localVarName e of
      Just nm ->
        Set.member nm reuseContext.borrowedStrVars
          || map unwrapType (Map.lookup nm bound) == Just String
          || operandTypeOf env e == "crate::UnknownType"
          || map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType"
      Nothing -> false)

emitBorrowedStrArg :: BorrowArgEnv -> Boolean -> NeutralExpr -> Set.Set String -> String
emitBorrowedStrArg env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound } canUseTemp arg argAlive =
  case stripCodegenWrappers arg of
    NeutralExpr (Lit (LitString s)) -> rustStrLiteral s
    NeutralExpr (Let mbId lvl lVal lBody)
      | canUseTemp
      , Just (OptArrayIndex arrE idxE) <- matchFusedOptCall modNameStr lVal
      , Just arrNm <- localVarName arrE
      , Just br <- extractFusedPeekBranch (fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)) "__purust_opt_sb" lBody
      , localVarName br.justArm == Just "__purust_opt_sb"
      , NeutralExpr (Lit (LitString defStr)) <- stripCodegenWrappers br.nothingArm ->
          let idxRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.insert arrNm argAlive) false idxE
              idxCode = boxUnbox renames valueEnums globalClassFields modNameStr Int (inferTypeExpr modNameStr aritiesMap globalClassFields bound idxE) idxRaw
          in if Map.lookup arrNm reuseContext.unboxedVars == Just UnboxedStrArray then
               arrNm <> ".get_str(" <> idxCode <> ").unwrap_or(" <> rustStrLiteral defStr <> ")"
             else
               "(&" <> arrNm <> ").array_get_str_cow(" <> idxCode <> ").as_deref().unwrap_or(" <> rustStrLiteral defStr <> ")"
    NeutralExpr (Branch pairs _)
      | canUseTemp
      , Just (Pair firstCond _) <- Array.head (NonEmptyArray.toArray pairs)
      , Just optVar <- case stripCodegenWrappers firstCond of
          NeutralExpr (PrimOp (Op1 (OpIsTag _) target)) -> localVarName target
          _ -> Nothing
      , Map.lookup optVar reuseContext.unboxedVars == Just UnboxedMaybeStrRef
      , Just br <- extractFusedPeekBranch optVar "__purust_opt_sb" arg
      , localVarName br.justArm == Just "__purust_opt_sb"
      , NeutralExpr (Lit (LitString defStr)) <- stripCodegenWrappers br.nothingArm ->
          optVar <> ".unwrap_or(" <> rustStrLiteral defStr <> ")"
    NeutralExpr (App dFn dArgs)
      | directCallName modNameStr dFn == Just "Data_String_CodeUnits_drop"
      , [ nExpr, baseExpr ] <- NonEmptyArray.toArray dArgs
      , isLiveStrBase env baseExpr ->
          let nRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union argAlive (freeVariables baseExpr)) false nExpr
              nTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound nExpr
              nCode = boxUnbox renames valueEnums globalClassFields modNameStr Int nTy nRaw
          in "purust_core::purust_str_cu_drop_ref(" <> nCode <> ", " <> emitBorrowedStrArg env false baseExpr argAlive <> ")"
    NeutralExpr (App dFn dArgs)
      | directCallName modNameStr dFn == Just "Data_String_CodeUnits_take"
      , [ nExpr, baseExpr ] <- NonEmptyArray.toArray dArgs
      , isLiveStrBase env baseExpr ->
          let nRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union argAlive (freeVariables baseExpr)) false nExpr
              nTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound nExpr
              nCode = boxUnbox renames valueEnums globalClassFields modNameStr Int nTy nRaw
          in "purust_core::str_cu_take_slice(" <> nCode <> ", " <> emitBorrowedStrArg env false baseExpr argAlive <> ")"
    NeutralExpr (App dFn dArgs)
      | directCallName modNameStr dFn == Just "Data_String_CodePoints_take"
      , [ nExpr, baseExpr ] <- NonEmptyArray.toArray dArgs
      , isLiveStrBase env baseExpr ->
          let nRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union argAlive (freeVariables baseExpr)) false nExpr
              nTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound nExpr
              nCode = boxUnbox renames valueEnums globalClassFields modNameStr Int nTy nRaw
          in "purust_core::str_cp_take_slice(" <> nCode <> ", " <> emitBorrowedStrArg env false baseExpr argAlive <> ")"
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
      | Just bNm <- localVarName base
      , Just uv <- Map.lookup bNm reuseContext.unboxedTupleElemVars
      , (mbMod == Just (ModuleName "Data.Tuple") || (isNothing mbMod && modNameStr == "Data_Tuple"))
      , sanitizeIdent bTy == "Tuple" && sanitizeIdent bCn == "Tuple"
      , (fIdx == 0 && uv.fstKind == WlString) || (fIdx == 1 && uv.sndKind == WlString) ->
          (if fIdx == 0 then uv.fstVar else uv.sndVar) <> ".as_str()"
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
      | canUseTemp
      , Just bNm <- localVarName base
      , not (Map.member bNm reuseContext.borrowedTupleVars)
      , not (Map.member bNm reuseContext.unboxedVars)
      , not (Map.member bNm reuseContext.stackListParams) ->
          let bMod = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> modNameStr
              bCtor = sanitizeIdent bCn
              baseEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
              bEnum = arenaEnumForVar reuseContext.activeArena bNm baseEnum
              bFqn = bMod <> "_" <> bCtor
              fTy = case Map.lookup bFqn aritiesMap of
                Just cT -> fromMaybe Any (Array.index (extractAllArgTypes cT) fIdx)
                Nothing -> Any
              fRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false fTy
              bRepr = operandTypeOf env base
              mArgs = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
              mbBRef = if Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm then Just bNm
                       else if Set.member bNm reuseContext.borrowedRcAdtVars then Just ("(" <> bNm <> ").as_ref()")
                       else if bRepr == "std::rc::Rc<" <> baseEnum <> ">" then Just ("(" <> bNm <> ").as_ref()")
                       else Nothing
              mbLeaf = if fRepr == "purust_core::PursString" || fRepr == "String" then Just "(&**__bf)"
                       else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then Just "__bf.unwrap_string_ref()"
                       else Nothing
          in if bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map" then
               let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                   ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
               in "(" <> boxUnbox renames valueEnums globalClassFields modNameStr String ty raw <> ").as_str()"
             else case mbBRef, mbLeaf of
            Just bRef, Just leaf -> "{ match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> mArgs <> ") => " <> leaf <> ", _ => unreachable!() } }"
            _, _ ->
              let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
                  ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
              in "(" <> boxUnbox renames valueEnums globalClassFields modNameStr String ty raw <> ").as_str()"
    _ -> case localVarName arg of
      Just nm | Set.member nm reuseContext.borrowedStrVars -> nm
      Just nm | Set.member nm reuseContext.stackStrVars -> nm <> ".as_str()"
      Just nm | not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String -> nm <> ".as_str()"
      Just nm | not (Map.member nm reuseContext.unboxedVars) && (operandTypeOf env arg == "crate::UnknownType" || map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType") -> "(" <> nm <> ").unwrap_string_ref()"
      _ ->
        let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
            ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
        in "(" <> boxUnbox renames valueEnums globalClassFields modNameStr String ty raw <> ").as_str()"

emitBorrowedAdtArg
  :: BorrowArgEnv
  -> { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> NeutralExpr
  -> Set.Set String
  -> String
emitBorrowedAdtArg env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, calleeDefArgs } ab arg argAlive =
  let fallbackBorrow =
        let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false arg
            ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
            repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
        in if ab.rcBorrow then
             if repr == ab.adtRepr then "&(" <> raw <> ")"
             else case Array.index calleeDefArgs ab.paramIdx of
               Just pTy | codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == ab.adtRepr ->
                 "&(" <> boxUnbox renames valueEnums globalClassFields modNameStr pTy ty raw <> ")"
               _ -> "&(" <> raw <> ")"
           else if repr == ab.adtRepr then "(" <> raw <> ").as_ref()"
           else if repr == "crate::UnknownType" || repr == "purust_core::Value" then "(" <> raw <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
           else case Array.index calleeDefArgs ab.paramIdx of
             Just pTy | codegenExprTypeWithValueEnums valueEnums modNameStr false pTy == ab.adtRepr ->
               "(" <> boxUnbox renames valueEnums globalClassFields modNameStr pTy ty raw <> ").as_ref()"
             _ -> "(" <> boxUnbox renames valueEnums globalClassFields modNameStr Any ty raw <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
  in case localVarName arg of
    Just nm | ab.rcBorrow && Set.member nm reuseContext.borrowedRcAdtVars -> nm
    Just nm | not ab.rcBorrow && Set.member nm reuseContext.borrowedAdtVars -> nm
    Just nm | not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.stackListParams) ->
      let boundRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup nm bound))
      in if ab.rcBorrow then
           if boundRepr == ab.adtRepr then "&" <> nm else fallbackBorrow
         else if boundRepr == ab.adtRepr then nm <> ".as_ref()"
         else if boundRepr == "crate::UnknownType" || boundRepr == "purust_core::Value" then "(" <> nm <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
         else fallbackBorrow
    Just _ -> fallbackBorrow
    Nothing ->
      let
        peelCtorChain acc cur = case stripCodegenWrappers cur of
          NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
            | bMod <- case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> modNameStr
            , not (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") ->
              peelCtorChain (Array.cons { mbMod, bTy, bCn, fIdx } acc) base
          other ->
            if Array.null acc then Nothing else Just { root: other, steps: acc }
        stepInfo s =
          let bMod = case s.mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> modNameStr
              bCtor = sanitizeIdent s.bCn
              bEnum = if bMod == modNameStr then "crate::" <> sanitizeIdent s.bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent s.bTy
              declaredFieldTy = case Map.lookup (bMod <> "_" <> bCtor) aritiesMap of
                Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) s.fIdx)
                Nothing -> Any
              fRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false declaredFieldTy
          in { bMod, bCtor, bEnum, fIdx: s.fIdx, fRepr }
        emitChain steps k curRef = case Array.index steps k of
          Nothing -> Nothing
          Just s ->
            let si = stepInfo s
                bf = "__bf" <> show k
                matchPats = String.joinWith ", " (map (\idx -> if idx == si.fIdx then "ref " <> bf else "_") (Array.range 0 si.fIdx)) <> ", .."
            in case Array.index steps (k + 1) of
              Nothing ->
                if si.fRepr == ab.adtRepr then
                  let leaf = if ab.rcBorrow then bf else bf <> ".as_ref()"
                  in Just ("{ match " <> curRef <> " { " <> si.bEnum <> "::" <> si.bCtor <> "(" <> matchPats <> ") => " <> leaf <> ", _ => unreachable!() } }")
                else if not ab.rcBorrow && (si.fRepr == "crate::UnknownType" || si.fRepr == "purust_core::Value") then
                  Just ("{ match " <> curRef <> " { " <> si.bEnum <> "::" <> si.bCtor <> "(" <> matchPats <> ") => " <> bf <> ".unwrap_class::<" <> ab.innerAdt <> ">(), _ => unreachable!() } }")
                else Nothing
              Just sNext ->
                let nextInfo = stepInfo sNext
                    mbNextRef =
                      if si.fRepr == "std::rc::Rc<" <> nextInfo.bEnum <> ">" then Just (bf <> ".as_ref()")
                      else if si.fRepr == "crate::UnknownType" || si.fRepr == "purust_core::Value" then Just (bf <> ".unwrap_class::<" <> nextInfo.bEnum <> ">()")
                      else Nothing
                in mbNextRef >>= \nextRef ->
                     emitChain steps (k + 1) nextRef # map (\inner ->
                       "{ match " <> curRef <> " { " <> si.bEnum <> "::" <> si.bCtor <> "(" <> matchPats <> ") => " <> inner <> ", _ => unreachable!() } }")
      in case peelCtorChain [] arg of
        Just { root, steps }
          | Just bNm <- localVarName root
          , not (Map.member bNm reuseContext.unboxedVars)
          , not (Map.member bNm reuseContext.stackListParams) ->
              case steps, Map.lookup bNm reuseContext.borrowedTupleVars of
                [ s0 ], Just tv ->
                  let si0 = stepInfo s0
                  in if si0.bMod == "Data_Tuple" && si0.bCtor == "Tuple" && ((si0.fIdx == 0 && not tv.kIsStr) || si0.fIdx == 1) then
                       if not ab.rcBorrow then "(" <> (if si0.fIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
                       else fallbackBorrow
                     else fromMaybe fallbackBorrow (case Array.head steps of
                       Nothing -> Nothing
                       Just hs ->
                         let hsi = stepInfo hs
                             bRepr = operandTypeOf env root
                             bRef = if Set.member bNm reuseContext.borrowedAdtVars then bNm
                                    else if Set.member bNm reuseContext.borrowedRcAdtVars then "(" <> bNm <> ").as_ref()"
                                    else if bRepr == "crate::UnknownType" || bRepr == "purust_core::Value" then "(" <> bNm <> ").unwrap_class::<" <> hsi.bEnum <> ">()"
                                    else "(" <> bNm <> ").as_ref()"
                         in emitChain steps 0 bRef)
                _, _ -> fromMaybe fallbackBorrow (case Array.head steps of
                  Nothing -> Nothing
                  Just hs ->
                    let hsi = stepInfo hs
                        bRepr = operandTypeOf env root
                        bRef = if Set.member bNm reuseContext.borrowedAdtVars then bNm
                               else if Set.member bNm reuseContext.borrowedRcAdtVars then "(" <> bNm <> ").as_ref()"
                               else if bRepr == "crate::UnknownType" || bRepr == "purust_core::Value" then "(" <> bNm <> ").unwrap_class::<" <> hsi.bEnum <> ">()"
                               else "(" <> bNm <> ").as_ref()"
                    in emitChain steps 0 bRef)
        _ -> fallbackBorrow

useAdtBorrowAtCall :: BorrowArgEnv -> { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean } -> Int -> Boolean
useAdtBorrowAtCall { reuseContext, alive, argsArray, argsFree } ab idx =
  if not ab.rcBorrow then true
  else case Array.index argsArray idx of
    Nothing -> false
    Just argExpr ->
      let aAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (idx + 1) argsFree))
      in case localVarName argExpr of
        Just nm -> Set.member nm aAlive || Set.member nm reuseContext.borrowedRcAdtVars
        Nothing -> case stripCodegenWrappers argExpr of
          NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) ->
            case localVarName base of
              Just bNm -> Set.member bNm aAlive || Set.member bNm reuseContext.borrowedRcAdtVars
              Nothing -> false
          _ -> false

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
      | otherwise ->
          let asciiSet = Set.fromFoldable spec.asciiIdxs
              emitArg i argExpr =
                let argAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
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
                           Just nm | Set.member nm reuseContext.stackStrVars ->
                             { bind: "", arg: nm <> ".as_str()", ascii: Just (nm <> ".as_str().is_ascii()") }
                           Just nm | not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String ->
                             { bind: "", arg: nm <> ".as_str()", ascii: Just (fromMaybe (nm <> ".is_ascii()") (Map.lookup nm reuseContext.knownAsciiStrVars)) }
                           Just nm | not (Map.member nm reuseContext.unboxedVars) && (operandTypeOf env argExpr == "crate::UnknownType" || map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType") ->
                             let bVar = "__si_s_" <> show i
                             in { bind: "let " <> bVar <> ": &str = (" <> nm <> ").unwrap_string_ref(); ", arg: bVar, ascii: Just (bVar <> ".is_ascii()") }
                           _ ->
                             let isCtorLive = case stripCodegenWrappers argExpr of
                                   NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> case localVarName base of
                                     Just bNm -> not (Map.member bNm reuseContext.unboxedVars) && not (Map.member bNm reuseContext.stackListParams)
                                     Nothing -> false
                                   _ -> false
                             in if isCtorLive then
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
                   else
                     let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
                         ty = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                     in { bind: "", arg: boxUnbox renames valueEnums globalClassFields modNameStr pTy ty raw, ascii: Nothing }
              parts = Array.mapWithIndex emitArg argsArray
              binds = String.joinWith "" (map _.bind parts)
              callArgs = map _.arg parts <> Array.mapMaybe (\idx -> Array.index parts idx >>= _.ascii) spec.asciiIdxs
              callStmt = calleeName <> "__into(" <> String.joinWith ", " (Array.snoc callArgs outExpr) <> ");"
          in Just (if binds == "" then callStmt else "{ " <> binds <> callStmt <> " }")
