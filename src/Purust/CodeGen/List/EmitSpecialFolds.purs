-- | Specialized Endo list folds, reverse-accumulator list folds, and TRMC list filter emission.
module Purust.CodeGen.List.EmitSpecialFolds
  ( tryEmitEndoListFold
  , emitTrmcListFilter
  , tryEmitRevAccListFold
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, TrmcListFilterSpec)
import Purust.CodeGen.TypeRepr (boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, freeVariables, inlineJoinThunk, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars, substLocalVar)
import Purust.Opt.ArenaRegion.Analysis (exprAllocatesInArena)
import Purust.Opt.ArenaRegion.Emit (emitArenaValueArg)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

tryEmitEndoListFold
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> ExprType
  -> ExprType
  -> String
  -> String
  -> String
  -> (ReuseContext -> String)
  -> NeutralExpr
  -> Maybe String
tryEmitEndoListFold emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy accTy elTy accP elP initCode mkStepCode listExpr =
  let
    isNilExpr e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ _ (Ident "Nil") []) -> true
      NeutralExpr (Var (Qualified (Just (ModuleName "Data.List.Types")) (Ident "Nil"))) -> true
      NeutralExpr (Var (Qualified Nothing (Ident "Nil"))) | currentMod == "Data_List_Types" -> true
      _ -> false
    matchBuilderCall = case stripCodegenWrappers listExpr of
      NeutralExpr (App fn args) | Just fnName <- directCallName currentMod fn ->
        case Map.lookup fnName reuseContext.endoListBuilders, Array.unsnoc (NonEmptyArray.toArray args) of
          Just b, Just { init: callArgs, last: nilArg }
            | Array.length callArgs == Array.length b.params && isNilExpr nilArg ->
                Just { fnName, b, callArgs }
          _, _ -> Nothing
      _ -> Nothing
    matchCons e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ]) ->
        Just { el, rest }
      NeutralExpr (App f as)
        | directCallName currentMod f == Just "Data_List_Types_Cons"
        , [ el, rest ] <- NonEmptyArray.toArray as ->
            Just { el, rest }
      _ -> Nothing
  in case matchBuilderCall of
    Nothing -> Nothing
    Just { fnName, b, callArgs } ->
      let
        arity = Array.length b.params + 1
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        elTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true elTy
        repr = codegenExprTypeWithValueEnums valueEnums currentMod false
        mbArenaEndo = reuseContext.activeArena >>= \ar ->
          let elIsArena = repr elTy == ar.adt.rcRepr
              arenaParamIdxs = Set.fromFoldable $ Array.mapMaybe (\(Tuple i (Tuple _ pTy)) ->
                if repr pTy == ar.adt.rcRepr then Just i else Nothing
              ) (Array.mapWithIndex Tuple b.params)
              arenaParamNames = Set.fromFoldable $ Array.mapMaybe (\(Tuple i (Tuple pNm _)) ->
                if Set.member i arenaParamIdxs && pNm /= "_" then Just pNm else Nothing
              ) (Array.mapWithIndex Tuple b.params)
              takesArena = exprAllocatesInArena ar currentMod reuseContext b.body
              fnArenaRefTy = "&'__a crate::" <> ar.adt.arenaEnumName <> "<'__a>"
              fnArenaParamTy = "&'__a purust_core::TypedArena<crate::" <> ar.adt.arenaEnumName <> "<'__a>>"
              wAr = ar { lifetime = "'__a", arenaRefTy = fnArenaRefTy, arenaParamTy = fnArenaParamTy, rcInParams = Set.empty, localArenaVars = arenaParamNames }
          in if elIsArena || not (Set.isEmpty arenaParamIdxs) || takesArena then
               Just { ar, wAr, elIsArena, arenaParamIdxs, takesArena }
             else Nothing
        effElTyStr = case mbArenaEndo of
          Just ae | ae.elIsArena -> ae.wAr.arenaRefTy
          _ -> elTyStr
        stepCode = case mbArenaEndo of
          Just ae | ae.elIsArena && elP /= "_" ->
            mkStepCode (reuseContext { activeArena = Just (ae.ar { localArenaVars = Set.insert elP ae.ar.localArenaVars, rcInParams = Set.delete elP ae.ar.rcInParams }) })
          _ -> mkStepCode reuseContext
        mbAb = case mbArenaEndo, Map.lookup fnName reuseContext.adtBorrowFns of
          Nothing, Just ab | not ab.rcBorrow && ab.paramIdx < Array.length b.params -> Just ab
          _, _ -> Nothing
        wReuse = case mbArenaEndo, mbAb of
          Just ae, _ -> reuseContext { activeArena = Just ae.wAr }
          Nothing, Just ab -> case Array.index b.params ab.paramIdx of
            Just (Tuple pNm _) -> reuseContext { borrowedAdtVars = Set.insert pNm reuseContext.borrowedAdtVars }
            Nothing -> reuseContext
          Nothing, Nothing -> reuseContext
        wBound = Array.foldl (\m (Tuple pNm pTy) -> Map.insert pNm pTy m) Map.empty b.params
        emitArgVal curReuse curBound curAlive idx argExpr =
          let expTy = fromMaybe Any (map (\(Tuple _ t) -> t) (Array.index b.params idx))
          in case mbArenaEndo, curReuse.activeArena of
            Just ae, Just curAr | Set.member idx ae.arenaParamIdxs ->
              emitArenaValueArg curAr emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive expTy argExpr
            _, _ -> case mbAb of
              Just ab | ab.paramIdx == idx ->
                case stripCodegenWrappers argExpr of
                  NeutralExpr (Local _ _) | Just vNm <- localVarName argExpr, Set.member vNm curReuse.borrowedAdtVars -> vNm
                  NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyStr) cId _ fIdx))
                    | Just bNm <- localVarName base, Set.member bNm curReuse.borrowedAdtVars ->
                        let bMod = case mbM of
                              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                              Nothing -> currentMod
                            bFqn = bMod <> "_" <> sanitizeIdent (unwrap cId)
                            declFTy = case Map.lookup bFqn aritiesMap of
                              Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                              Nothing -> Any
                            fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false declFTy
                            bCtor = sanitizeIdent (unwrap cId)
                            matchPats = String.joinWith ", " (map (\j -> if j == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
                        in if (bMod == "Data_Map_Internal" && sanitizeIdent tyStr == "Map") || lookupEnumFieldKindCtx curReuse renames valueEnums aritiesMap globalClassFields bMod tyStr (unwrap cId) fIdx /= EnumFieldDefault then
                             let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                                 act = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                             in "(" <> boxUnbox renames valueEnums globalClassFields currentMod expTy act raw <> ").as_ref()"
                           else if fRepr == ab.adtRepr then
                             "{ match " <> bNm <> " { " <> ab.innerAdt <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.as_ref(), _ => unreachable!() } }"
                           else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                             "{ match " <> bNm <> " { " <> ab.innerAdt <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.unwrap_class::<" <> ab.innerAdt <> ">(), _ => unreachable!() } }"
                           else
                             let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                                 act = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                             in "(" <> boxUnbox renames valueEnums globalClassFields currentMod expTy act raw <> ").as_ref()"
                  _ ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                        act = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                    in if unwrapType act == Any then "(" <> raw <> ").unwrap_class::<" <> ab.innerAdt <> ">()"
                       else "(" <> boxUnbox renames valueEnums globalClassFields currentMod expTy act raw <> ").as_ref()"
              _ ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false argExpr
                    act = inferTypeExpr currentMod aritiesMap globalClassFields curBound argExpr
                in boxUnbox renames valueEnums globalClassFields currentMod expTy act raw
        emitBuilder curReuse curBound curAlive e = case stripCodegenWrappers e of
          NeutralExpr (Fail _) -> "unimplemented!()"
          NeutralExpr (Local _ _) | localVarName e == Just b.accParam -> "__ef_acc"
          _ -> case matchCons e of
            Just { el, rest } ->
              let elAlive = Set.union curAlive (freeVariables rest)
                  elCode = case mbArenaEndo, curReuse.activeArena of
                    Just ae, Just curAr | ae.elIsArena ->
                      emitArenaValueArg curAr emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound elAlive elTy el
                    _, _ ->
                      let elRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound elAlive false el
                          elAct = inferTypeExpr currentMod aritiesMap globalClassFields curBound el
                      in boxUnbox renames valueEnums globalClassFields currentMod elTy elAct elRaw
                  restCode = emitBuilder curReuse curBound curAlive rest
              in "{ __ef_acc = __ef_step(__ef_acc, " <> elCode <> "); " <> restCode <> " }"
            Nothing -> case stripCodegenWrappers e of
              NeutralExpr (App fn args)
                | directCallName currentMod fn == Just fnName && NonEmptyArray.length args == arity ->
                    case Array.unsnoc (NonEmptyArray.toArray args) of
                      Just { init: preArgs, last: restArg } ->
                        case stripCodegenWrappers restArg of
                          NeutralExpr (Branch rbs rdef)
                            | NonEmptyArray.length rbs <= 4
                            , localVarName rdef == Just b.accParam
                                || Array.any (\(Pair _ arm) -> localVarName arm == Just b.accParam) (NonEmptyArray.toArray rbs) ->
                                let mkBranchCall arm = NeutralExpr (App fn (NonEmptyArray.snoc' preArgs arm))
                                    distributed = NeutralExpr (Branch (map (\(Pair c a) -> Pair c (mkBranchCall a)) rbs) (mkBranchCall rdef))
                                in emitBuilder curReuse curBound curAlive distributed
                          _ ->
                            let restIsAcc = localVarName restArg == Just b.accParam
                                argFrees = map freeVariables preArgs
                                argCodes = Array.mapWithIndex (\i a ->
                                  let subF = Array.drop (i + 1) argFrees
                                      aAlive = Set.union curAlive (Set.union (freeVariables restArg) (Array.foldl Set.union Set.empty subF))
                                  in emitArgVal curReuse curBound aAlive i a
                                ) preArgs
                            in if restIsAcc then
                                 let tmps = String.joinWith "" (Array.mapWithIndex (\i ac -> "let __ef_next_" <> show i <> " = " <> ac <> "; ") argCodes)
                                     assigns = String.joinWith "" (Array.mapWithIndex (\i (Tuple pNm _) -> pNm <> " = __ef_next_" <> show i <> "; ") b.params)
                                 in "{ " <> tmps <> assigns <> "continue; }"
                               else
                                 let arenaCallLead = case mbArenaEndo of
                                       Just ae | ae.takesArena -> "__purust_arena, "
                                       _ -> ""
                                     callExpr = "__purust_efold(" <> arenaCallLead <> "__ef_step, " <> String.joinWith ", " argCodes <> ", __ef_acc)"
                                     restCode = emitBuilder curReuse curBound curAlive restArg
                                 in "{ __ef_acc = " <> callExpr <> "; " <> restCode <> " }"
                      Nothing -> "unimplemented!()"
              NeutralExpr (Branch bs def) ->
                let bsArr = NonEmptyArray.toArray bs
                    goBr idx = case Array.index bsArr idx of
                      Nothing -> emitBuilder curReuse curBound curAlive def
                      Just (Pair c arm) ->
                        let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) bsArr)))
                            cAlive = Set.union curAlive restFvs
                            cRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound cAlive false c
                            cTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound c
                            cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                        in "if " <> cCode <> " {\n        " <> emitBuilder curReuse curBound curAlive arm <> "\n    } else {\n        " <> goBr (idx + 1) <> "\n    }"
                in goBr 0
              NeutralExpr (Let mbId lvl v body') ->
                let nm = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                    vAlive = Set.union curAlive (Set.delete nm (freeVariables body'))
                    vRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound vAlive false v
                    vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                    nextReuse = case curReuse.activeArena of
                      Just curAr ->
                        if repr vTy == curAr.adt.rcRepr then
                          curReuse { activeArena = Just (curAr { localArenaVars = Set.insert nm curAr.localArenaVars, rcInParams = Set.delete nm curAr.rcInParams }) }
                        else
                          curReuse { activeArena = Just (curAr { localArenaVars = Set.delete nm curAr.localArenaVars, rcInParams = Set.delete nm curAr.rcInParams }) }
                      Nothing -> curReuse
                in "{ let mut " <> nm <> " = " <> vRaw <> "; " <> emitBuilder nextReuse (Map.insert nm vTy curBound) curAlive body' <> " }"
              _ -> "unimplemented!()"
        fnGenerics = case mbArenaEndo, mbAb of
          Just _, _ -> "<'__a, __EF: FnMut(" <> accTyStr <> ", " <> effElTyStr <> ") -> " <> accTyStr <> ">"
          Nothing, Just _ -> "<'__pa, __EF: FnMut(" <> accTyStr <> ", " <> effElTyStr <> ") -> " <> accTyStr <> ">"
          Nothing, Nothing -> "<__EF: FnMut(" <> accTyStr <> ", " <> effElTyStr <> ") -> " <> accTyStr <> ">"
        arenaParamLead = case mbArenaEndo of
          Just ae | ae.takesArena -> "__purust_arena: " <> ae.wAr.arenaParamTy <> ", "
          _ -> ""
        arenaOuterLead = case mbArenaEndo of
          Just ae | ae.takesArena -> ae.ar.arenaVar <> ", "
          _ -> ""
        fnParams = String.joinWith ", " (Array.mapWithIndex (\i (Tuple pNm pTy) ->
          let tyStr = case mbArenaEndo, mbAb of
                Just ae, _ | Set.member i ae.arenaParamIdxs -> ae.wAr.arenaRefTy
                Nothing, Just ab | ab.paramIdx == i -> "&'__pa " <> ab.innerAdt
                _, _ -> codegenExprTypeWithValueEnums valueEnums currentMod true pTy
          in "mut " <> pNm <> ": " <> tyStr
        ) b.params)
        fnBody = emitBuilder wReuse wBound Set.empty b.body
        outerArgFrees = map freeVariables callArgs
        outerArgs = Array.mapWithIndex (\i a ->
          let subF = Array.drop (i + 1) outerArgFrees
              aAlive = Set.union alive (Array.foldl Set.union Set.empty subF)
          in emitArgVal reuseContext bound aAlive i a
        ) callArgs
        stepAccBind = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __ef_a; " else "drop(__ef_a); "
        stepElBind = if elP /= "_" then "let mut " <> elP <> ": " <> (case mbArenaEndo of
          Just ae | ae.elIsArena -> ae.ar.arenaRefTy
          _ -> elTyStr) <> " = __ef_e; " else "drop(__ef_e); "
        stepElClosureTy = case mbArenaEndo of
          Just ae | ae.elIsArena -> ae.ar.arenaRefTy
          _ -> elTyStr
        fusedCode =
          "{\n" <>
          "    fn __purust_efold" <> fnGenerics <> "(" <> arenaParamLead <> "__ef_step: &mut __EF, " <> fnParams <> ", mut __ef_acc: " <> accTyStr <> ") -> " <> accTyStr <> " {\n" <>
          "        loop {\n" <>
          "            break " <> fnBody <> ";\n" <>
          "        }\n" <>
          "    }\n" <>
          "    let mut __ef_step = |mut __ef_a: " <> accTyStr <> ", mut __ef_e: " <> stepElClosureTy <> "| -> " <> accTyStr <> " { " <> stepAccBind <> stepElBind <> stepCode <> " };\n" <>
          "    __purust_efold(" <> arenaOuterLead <> "&mut __ef_step, " <> String.joinWith ", " outerArgs <> ", " <> initCode <> ")\n" <>
          "}"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy fusedCode)

emitTrmcListFilter
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Array String
  -> String
  -> String
  -> String
  -> String
  -> TrmcListFilterSpec
  -> String
emitTrmcListFilter emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields innerBound capturedArr fnName ltDecl allArgsCode retTyStr spec =
  let
    predBound = Array.foldl (\b c -> Map.insert c Int b) innerBound spec.hoistedIntCaps
    predReuse =
      let shadowed = shadowReuseVars [ spec.paramName ] boxCtx
      in shadowed { borrowedAdtVars = Set.insert spec.paramName shadowed.borrowedAdtVars }
    predAlive = Set.fromFoldable (map sanitizeIdent capturedArr)
    predRaw = emitExpr renames valueEnums currentMod allZeroArity predReuse Nothing aritiesMap globalClassFields predBound predAlive false spec.predExpr
    predTy = inferTypeExpr currentMod aritiesMap globalClassFields predBound spec.predExpr
    predBool0 = boxUnbox renames valueEnums globalClassFields currentMod Boolean predTy predRaw
    predBool = if spec.invertPred then "!(" <> predBool0 <> ")" else predBool0
    hoistDecls = String.joinWith "" (map (\c -> "        let " <> c <> ": i64 = (" <> c <> ").unwrap_int();\n") spec.hoistedIntCaps)
  in "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n" <>
     "        let mut __trmc_head = " <> spec.paramName <> ";\n" <>
     "        if matches!(__trmc_head.as_ref(), " <> spec.innerAdt <> "::" <> spec.nilRust <> ") {\n" <>
     "            return __trmc_head;\n" <>
     "        }\n" <>
     hoistDecls <>
     "        let mut __trmc_cur: &mut std::rc::Rc<" <> spec.innerAdt <> "> = &mut __trmc_head;\n" <>
     "        loop {\n" <>
     "            if matches!(__trmc_cur.as_ref(), " <> spec.innerAdt <> "::" <> spec.nilRust <> ") {\n" <>
     "                break;\n" <>
     "            }\n" <>
     "            let __trmc_keep_opt: std::option::Option<bool> = if let std::option::Option::Some(__trmc_m) = std::rc::Rc::get_mut(__trmc_cur) {\n" <>
     "                let " <> spec.paramName <> ": &" <> spec.innerAdt <> " = &*__trmc_m;\n" <>
     "                std::option::Option::Some(" <> predBool <> ")\n" <>
     "            } else {\n" <>
     "                std::option::Option::None\n" <>
     "            };\n" <>
     "            if let std::option::Option::Some(__trmc_keep) = __trmc_keep_opt {\n" <>
     "                if __trmc_keep {\n" <>
     "                    match std::rc::Rc::get_mut({ __trmc_cur }).unwrap() {\n" <>
     "                        " <> spec.innerAdt <> "::" <> spec.consRust <> "(_, __trmc_tl) => { __trmc_cur = __trmc_tl; }\n" <>
     "                        _ => unreachable!(),\n" <>
     "                    }\n" <>
     "                } else {\n" <>
     "                    let __trmc_next = match std::rc::Rc::get_mut(__trmc_cur).unwrap().__purust_take() {\n" <>
     "                        std::option::Option::Some(" <> spec.innerAdt <> "::" <> spec.consRust <> "(_, __trmc_tl)) => __trmc_tl,\n" <>
     "                        _ => unreachable!(),\n" <>
     "                    };\n" <>
     "                    *__trmc_cur = __trmc_next;\n" <>
     "                }\n" <>
     "            } else {\n" <>
     "                let mut __trmc_kept: std::vec::Vec<" <> spec.headRustTy <> "> = std::vec::Vec::new();\n" <>
     "                let mut __trmc_scan: &" <> spec.innerAdt <> " = __trmc_cur.as_ref();\n" <>
     "                while let " <> spec.innerAdt <> "::" <> spec.consRust <> "(ref __trmc_h, ref __trmc_tl) = *__trmc_scan {\n" <>
     "                    let __trmc_keep: bool = {\n" <>
     "                        let " <> spec.paramName <> ": &" <> spec.innerAdt <> " = __trmc_scan;\n" <>
     "                        " <> predBool <> "\n" <>
     "                    };\n" <>
     "                    if __trmc_keep {\n" <>
     "                        __trmc_kept.push(__trmc_h.clone());\n" <>
     "                    }\n" <>
     "                    __trmc_scan = __trmc_tl.as_ref();\n" <>
     "                }\n" <>
     "                let mut __trmc_res: std::rc::Rc<" <> spec.innerAdt <> "> = std::rc::Rc::new(" <> spec.innerAdt <> "::" <> spec.nilRust <> ");\n" <>
     "                for __trmc_el in __trmc_kept.into_iter().rev() {\n" <>
     "                    __trmc_res = std::rc::Rc::new(" <> spec.innerAdt <> "::" <> spec.consRust <> "(__trmc_el, __trmc_res));\n" <>
     "                }\n" <>
     "                *__trmc_cur = __trmc_res;\n" <>
     "                break;\n" <>
     "            }\n" <>
     "        }\n" <>
     "        __trmc_head\n" <>
     "    }"

tryEmitRevAccListFold
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> ExprType
  -> ExprType
  -> String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitRevAccListFold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy accTy elTy accP elP initExpr stepBody listExpr =
  case stripCodegenWrappers listExpr of
    NeutralExpr (App lFn lArgs) ->
      tryMatch lFn (NonEmptyArray.toArray lArgs)
    NeutralExpr (UncurriedApp lFn lArgs) ->
      tryMatch lFn lArgs
    _ -> Nothing
  where
  hasRaPrefix s = String.indexOf (Pattern "__ra_") s == Just 0
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  isListMod mbM = case mbM of
    Just (ModuleName "Data.List.Types") -> true
    Nothing -> currentMod == "Data_List_Types"
    _ -> false
  matchConsOf accParam e = case stripCodegenWrappers e of
    NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ])
      | isListMod mbM && localVarName rest == Just accParam -> Just el
    NeutralExpr (App cFn cArgs)
      | directCallName currentMod cFn == Just "Data_List_Types_Cons"
      , [ el, rest ] <- NonEmptyArray.toArray cArgs
      , localVarName rest == Just accParam -> Just el
    _ -> Nothing
  isReverseOf accParam e = case stripCodegenWrappers e of
    NeutralExpr (App rFn rArgs)
      | directCallName currentMod rFn == Just "Data_List_reverse"
      , [ a ] <- NonEmptyArray.toArray rArgs
      , localVarName a == Just accParam -> true
    NeutralExpr (UncurriedApp rFn [ a ])
      | directCallName currentMod rFn == Just "Data_List_reverse"
      , localVarName a == Just accParam -> true
    _ -> false
  alphaRenameClosed env e@(NeutralExpr syn) = case syn of
    Local mbId lvl ->
      let nm = identOf mbId lvl
      in case Map.lookup nm env of
        Just newNm -> NeutralExpr (Local (Just (Ident newNm)) (Level (-985)))
        Nothing -> e
    Let mbId lvl v b ->
      let nm = identOf mbId lvl
          newNm = if nm == "_" then "_" else "__ra_" <> nm
      in NeutralExpr (Let (Just (Ident newNm)) lvl (alphaRenameClosed env v) (alphaRenameClosed (Map.insert nm newNm env) b))
    EffectBind mbId lvl v b ->
      let nm = identOf mbId lvl
          newNm = if nm == "_" then "_" else "__ra_" <> nm
      in NeutralExpr (EffectBind (Just (Ident newNm)) lvl (alphaRenameClosed env v) (alphaRenameClosed (Map.insert nm newNm env) b))
    Abs ps b ->
      let psArr = NonEmptyArray.toArray ps
          newPs = map (\(Tuple m l) ->
            let nm = identOf m l
            in Tuple (Just (Ident (if nm == "_" then "_" else "__ra_" <> nm))) l) psArr
          env' = Array.foldl (\acc (Tuple m l) ->
            let nm = identOf m l
            in if nm == "_" then acc else Map.insert nm ("__ra_" <> nm) acc) env psArr
      in case NonEmptyArray.fromArray newPs of
        Just nea -> NeutralExpr (Abs nea (alphaRenameClosed env' b))
        Nothing -> e
    UncurriedAbs ps b ->
      let newPs = map (\(Tuple m l) ->
            let nm = identOf m l
            in Tuple (Just (Ident (if nm == "_" then "_" else "__ra_" <> nm))) l) ps
          env' = Array.foldl (\acc (Tuple m l) ->
            let nm = identOf m l
            in if nm == "_" then acc else Map.insert nm ("__ra_" <> nm) acc) env ps
      in NeutralExpr (UncurriedAbs newPs (alphaRenameClosed env' b))
    UncurriedEffectAbs ps b ->
      let newPs = map (\(Tuple m l) ->
            let nm = identOf m l
            in Tuple (Just (Ident (if nm == "_" then "_" else "__ra_" <> nm))) l) ps
          env' = Array.foldl (\acc (Tuple m l) ->
            let nm = identOf m l
            in if nm == "_" then acc else Map.insert nm ("__ra_" <> nm) acc) env ps
      in NeutralExpr (UncurriedEffectAbs newPs (alphaRenameClosed env' b))
    LetRec l bs b ->
      let bsArr = NonEmptyArray.toArray bs
          env' = Array.foldl (\acc (Tuple (Ident n) _) -> Map.insert (sanitizeIdent n) ("__ra_" <> sanitizeIdent n) acc) env bsArr
          newBs = map (\(Tuple (Ident n) v) -> Tuple (Ident ("__ra_" <> sanitizeIdent n)) (alphaRenameClosed env' v)) bs
      in NeutralExpr (LetRec l newBs (alphaRenameClosed env' b))
    _ -> NeutralExpr (map (alphaRenameClosed env) syn)
  tryMatch lFn callArgs = case directCallName currentMod lFn of
    Nothing -> Nothing
    Just fnNm -> case Map.lookup fnNm reuseContext.revAccListBuilders of
      Nothing -> Nothing
      Just b | Array.length callArgs /= Array.length b.outerParams -> Nothing
      Just b ->
        let stepNames = Set.union (freeVariables stepBody) (boundNames stepBody)
            callerNames = Set.union stepNames (Set.union (Map.keys bound) (Set.union alive (freeVariables initExpr)))
        in if Array.any hasRaPrefix (Array.fromFoldable callerNames) then Nothing
           else
             let
               outerNames = Array.mapWithIndex (\i _ -> "__ra_o_" <> show i) b.outerParams
               lrParamNames = Array.mapWithIndex (\i _ -> "__ra_p_" <> show i) b.lrParams
               lrNameNew = "__ra_lr"
               accParamNew = fromMaybe "__ra_p_0" (Array.index lrParamNames b.accIdx)
               outerEnv = Map.fromFoldable (Array.zipWith (\(Tuple p _) nw -> Tuple p nw) b.outerParams outerNames)
               entryEnv = Map.insert b.lrName lrNameNew outerEnv
               bodyEnv = Array.foldl (\acc (Tuple (Tuple p _) nw) -> Map.insert p nw acc) entryEnv (Array.zip b.lrParams lrParamNames)
               renamedEntryArgs = map (alphaRenameClosed entryEnv) b.entryArgs
               renamedLrBody = alphaRenameClosed bodyEnv b.lrBody
               lrArity = Array.length b.lrParams
               accRefExpr = NeutralExpr (Typed accTy (NeutralExpr (Local (Just (Ident accParamNew)) (Level (-980)))))
               stepForElem elemExpr =
                 let bodyWithAcc =
                       if accP == "_" then stepBody
                       else if not (Set.member accP (boundNames stepBody)) && not (Set.member accParamNew (boundNames stepBody)) then
                         substLocalVar accP accRefExpr stepBody
                       else
                         NeutralExpr (Let (Just (Ident accP)) (Level (-981)) accRefExpr stepBody)
                     typedElem = case unwrapType elTy of
                       Any -> elemExpr
                       _ -> NeutralExpr (Typed elTy elemExpr)
                 in NeutralExpr (Typed accTy (NeutralExpr (Let (Just (Ident elP)) (Level (-982)) typedElem bodyWithAcc)))
               rewriteTail e@(NeutralExpr syn) = case syn of
                 Typed _ inner -> rewriteTail inner
                 Syn.TypeApp inner _ -> rewriteTail inner
                 Fail _ -> e
                 Branch bs def ->
                   NeutralExpr (Branch (map (\(Pair c arm) -> Pair c (rewriteTail arm)) bs) (rewriteTail def))
                 Let mbId lvl v cont ->
                   let nm = identOf mbId lvl
                   in case inlineJoinThunk nm v cont of
                     Just inlined -> rewriteTail inlined
                     Nothing -> NeutralExpr (Let mbId lvl v (rewriteTail cont))
                 App fn args
                   | localVarName fn == Just lrNameNew && NonEmptyArray.length args == lrArity ->
                       let newArgs = Array.mapWithIndex (\i a ->
                             if i == b.accIdx then case matchConsOf accParamNew a of
                               Just el -> stepForElem el
                               Nothing -> accRefExpr
                             else a) (NonEmptyArray.toArray args)
                       in case NonEmptyArray.fromArray newArgs of
                         Just nea -> NeutralExpr (App lrRef nea)
                         Nothing -> e
                 UncurriedApp fn args
                   | localVarName fn == Just lrNameNew && Array.length args == lrArity ->
                       let newArgs = Array.mapWithIndex (\i a ->
                             if i == b.accIdx then case matchConsOf accParamNew a of
                               Just el -> stepForElem el
                               Nothing -> accRefExpr
                             else a) args
                       in NeutralExpr (UncurriedApp lrRef newArgs)
                 _ ->
                   if isReverseOf accParamNew e then accRefExpr else e
               rewrittenBody = rewriteTail renamedLrBody
               newLrArgTypes = Array.mapWithIndex (\i (Tuple _ t) -> if i == b.accIdx then accTy else t) b.lrParams
               newLrFnTy = Func newLrArgTypes accTy
               lrParamBinders = Array.mapWithIndex (\i nm -> Tuple (Just (Ident nm)) (Level (-970 - i))) lrParamNames
               newLrAbsMb =
                 if b.lrIsUncurried then
                   Just (NeutralExpr (Typed newLrFnTy (NeutralExpr (UncurriedAbs lrParamBinders (NeutralExpr (Typed accTy rewrittenBody))))))
                 else
                   map (\nea -> NeutralExpr (Typed newLrFnTy (NeutralExpr (Abs nea (NeutralExpr (Typed accTy rewrittenBody))))))
                     (NonEmptyArray.fromArray lrParamBinders)
               initVarExpr = NeutralExpr (Typed accTy (NeutralExpr (Local (Just (Ident "__ra_init")) (Level (-983)))))
               newEntryArgs = Array.mapWithIndex (\i a -> if i == b.accIdx then initVarExpr else a) renamedEntryArgs
               lrRef = NeutralExpr (Typed newLrFnTy (NeutralExpr (Local (Just (Ident lrNameNew)) (Level (-984)))))
               entryCallMb =
                 if b.lrIsUncurried then Just (NeutralExpr (Typed accTy (NeutralExpr (UncurriedApp lrRef newEntryArgs))))
                 else map (\nea -> NeutralExpr (Typed accTy (NeutralExpr (App lrRef nea)))) (NonEmptyArray.fromArray newEntryArgs)
             in case newLrAbsMb, entryCallMb of
               Just newLrAbs, Just entryCall ->
                 let lrExpr = NeutralExpr (LetRec (Level (-986)) (NonEmptyArray.singleton (Tuple (Ident lrNameNew) newLrAbs)) entryCall)
                     withOuters = Array.foldr (\(Tuple i (Tuple (Tuple _ oTy) argE)) acc ->
                       let oNm = fromMaybe ("__ra_o_" <> show i) (Array.index outerNames i)
                       in NeutralExpr (Let (Just (Ident oNm)) (Level (-960 - i)) (NeutralExpr (Typed oTy argE)) acc)
                     ) lrExpr (Array.mapWithIndex Tuple (Array.zip b.outerParams callArgs))
                     fullExpr = NeutralExpr (Let (Just (Ident "__ra_init")) (Level (-983)) (NeutralExpr (Typed accTy initExpr)) withOuters)
                     rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false fullExpr
                 in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy rawCode)
               _, _ -> Nothing
