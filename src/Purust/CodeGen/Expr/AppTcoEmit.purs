-- | Tail-call loop jump (TCO temps/assigns) and direct local recursive worker call emission.
module Purust.CodeGen.Expr.AppTcoEmit
  ( AppTcoEnv
  , emitTcoTemps
  , emitTcoAssigns
  , tryEmitDirectLocalCall
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Expr.AppBorrowArgs (BorrowArgEnv, emitBorrowedAdtArg, emitBorrowedAdtArgWith, emitBorrowedRefValArg, emitBorrowedStrArg, emitDirectRecArg)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.List.Analysis (matchTwoListQueueUpdate, queueAliasesFor)
import Purust.CodeGen.List.Emit (emitStackListUpdate, emitTwoListQueueUpdate)
import Purust.CodeGen.Map.BatchEmit (emitLinearMapUpdate)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, fieldBase, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, FlatMapKind(..), LinearLoopMapKind(..), LoopContext, ReuseContext, ScopedEnvKeyKind(..), TwoListQueueUpdate(..), UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.LoopVecOpt (matchArraySnoc, matchStackStrAppend)
import Purust.Opt.ArenaRegion.Emit (emitArenaRcInRef, emitArenaValueArg)
import Purust.Opt.ScopedEnvMap (extractScopedInsertChain, scopedEnvValExprType, scopedEnvValRustType)
import Purust.Opt.UnboxedRecState (computeMovableRecFields)
import Purust.Utf16 (rustStrLiteral)

type AppTcoEnv =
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
  , borrowEnv :: BorrowArgEnv
  , argsArray :: Array NeutralExpr
  , argsCodeArray :: Array String
  , argTypeAt :: Int -> ExprType
  , effectiveArgsFree :: Array (Set.Set String)
  , invariantTcoVars :: Set.Set String
  , borrowedFnVars :: Set.Set String
  , isInvariantTcoArg :: Array String -> Int -> Boolean
  }

emitTcoTemps :: AppTcoEnv -> Array String -> Array String
emitTcoTemps env@{ emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, borrowEnv, argsArray, argsCodeArray, argTypeAt, effectiveArgsFree, invariantTcoVars, borrowedFnVars, isInvariantTcoArg } params =
  Array.mapWithIndex (\i argCode ->
    if isInvariantTcoArg params i then ""
    else
      let
        argExprMb = Array.index argsArray i
        argTy = argTypeAt i
        paramNameMb = Array.index params i
        paramTy = case paramNameMb of
          Just name -> fromMaybe argTy (Map.lookup (sanitizeIdent name) bound)
          Nothing -> argTy
        subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
        aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
        isInt32Param = case paramNameMb of
          Just name -> Set.member (sanitizeIdent name) (activeInt32Vars reuseContext mbLoop) && unwrapType paramTy == Int
          Nothing -> false
        isBorrowedStrParam = case paramNameMb of
          Just name -> Set.member (sanitizeIdent name) reuseContext.borrowedStrVars
          Nothing -> false
        isBorrowedAdtParam = case paramNameMb of
          Just name -> Set.member (sanitizeIdent name) reuseContext.borrowedAdtVars || Set.member (sanitizeIdent name) reuseContext.borrowedRcAdtVars
          Nothing -> false
        isArenaRcInParam = case reuseContext.activeArena, paramNameMb of
          Just ar, Just name -> Set.member (sanitizeIdent name) ar.rcInParams
          _, _ -> false
        isArenaLocalParam = case reuseContext.activeArena, paramNameMb of
          Just ar, Just name -> Set.member (sanitizeIdent name) ar.localArenaVars
          _, _ -> false
        linearMapParamMb = paramNameMb >>= \name -> Map.lookup (sanitizeIdent name) reuseContext.linearLoopMaps
        stackListParamMb = paramNameMb >>= \name -> Map.lookup (sanitizeIdent name) reuseContext.stackListParams
        twoListQueueMb = paramNameMb >>= \name -> Map.lookup (sanitizeIdent name) reuseContext.twoListQueues
        snocVecParamMb = paramNameMb >>= \name -> map (Tuple (sanitizeIdent name)) (Map.lookup (sanitizeIdent name) reuseContext.snocVecParams)
        snocStrParamMb = paramNameMb >>= \name -> map (Tuple (sanitizeIdent name)) (Map.lookup (sanitizeIdent name) reuseContext.snocStrParams)
        worklistParamMb = paramNameMb >>= \name -> Map.lookup (sanitizeIdent name) reuseContext.worklistTupleParams
        stackStrAccMb = paramNameMb >>= \name -> let sn = sanitizeIdent name in if Set.member sn reuseContext.stackStrAccParams then Just sn else Nothing
        urecStateParamMb = paramNameMb >>= \name -> map (Tuple (sanitizeIdent name)) (Map.lookup (sanitizeIdent name) reuseContext.unboxedRecStateVars)
        ownedClosedRecMb = do
          name <- paramNameMb
          let pSan = sanitizeIdent name
          ov <- Map.lookup pSan reuseContext.ownedDirectRecVars
          dr <- Map.lookup pSan reuseContext.directRecPtrVars
          pure { pSan, ov, dr }
        scopedEnvMb = case reuseContext.activeScopedEnv, mbLoop of
          Just ase, Just l | l.tco && l.name == ase.fnName && i == ase.envIdx -> Just ase
          _, _ -> Nothing
        scopedEnvTempCode = case scopedEnvMb, argExprMb of
          Just ase, Just argExpr ->
            let mapPrefix = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                inserts = fromMaybe [] (extractScopedInsertChain modNameStr reuseContext.localOrdKinds ase.keyKind ase.envParam argExpr)
            in String.joinWith "" $ Array.mapWithIndex (\j ins ->
              let restFree = Array.foldl (\s x -> Set.union s (Set.union (freeVariables x.key) (freeVariables x.val))) Set.empty (Array.drop (j + 1) inserts)
                  vAlive = Set.union aliveForArg restFree
                  kAlive = Set.union vAlive (freeVariables ins.val)
                  kDecl = case ase.keyKind of
                    ScopedKeyString ->
                      "        let _tco_se_k_" <> show i <> "_" <> show j <> " = " <> mapPrefix <> "__PurustScopedKey::from_str(" <> emitBorrowedStrArg borrowEnv true ins.key kAlive <> ");\n"
                    ScopedKeyInt ->
                      let kRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound kAlive false ins.key
                          kConv = boxUnbox renames valueEnums globalClassFields modNameStr Int (inferTypeExpr modNameStr aritiesMap globalClassFields bound ins.key) kRaw
                      in "        let _tco_se_k_" <> show i <> "_" <> show j <> ": i64 = " <> kConv <> ";\n"
                  vRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound vAlive false ins.val
                  vTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound ins.val
                  vConv = boxUnbox renames valueEnums globalClassFields modNameStr (scopedEnvValExprType ase.valKind) vTy vRaw
                  vTyAnn = ": " <> scopedEnvValRustType ase.valKind
              in kDecl <>
                 "        let _tco_se_v_" <> show i <> "_" <> show j <> vTyAnn <> " = " <> vConv <> ";\n"
            ) inserts
          _, _ -> ""
        urecTempMb = case urecStateParamMb, argExprMb of
          Just (Tuple pSan rs), Just argExpr ->
            Just $
              if localVarName argExpr == Just pSan then ""
              else case stripCodegenWrappers argExpr of
                NeutralExpr (Update uBase props)
                  | localVarName uBase == Just pSan
                  , Array.all (\(Prop k _) -> Array.any (\f -> f.prop == k) rs.fields) props ->
                      let baseAlive = Set.member pSan aliveForArg
                      in String.joinWith "" $ Array.mapWithIndex (\pi (Prop k v) ->
                           let fTy = fromMaybe Any (map _.ty (Array.find (\x -> x.prop == k) rs.fields))
                               movable = computeMovableRecFields pSan baseAlive props pi
                               propReuse = argBaseCtx { unboxedRecStateVars = Map.insert pSan (rs { movableFields = movable }) argBaseCtx.unboxedRecStateVars }
                               laterProps = Array.foldl (\s (Prop _ sv) -> Set.union s (freeVariables sv)) aliveForArg (Array.drop (pi + 1) props)
                               raw = emitExpr renames valueEnums modNameStr allZeroArity propReuse (argLoopContext mbLoop) aritiesMap globalClassFields bound laterProps false v
                               vTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound v
                               conv = boxUnbox renames valueEnums globalClassFields modNameStr fTy vTy raw
                           in "        let _tco_urec_" <> show i <> "_" <> fieldBase renames k <> " = " <> conv <> ";\n"
                         ) props
                _ ->
                  let stateFs = map (\f -> Tuple f.prop f.ty) rs.fields
                      raw = emitExpr renames valueEnums modNameStr allZeroArity (argBaseCtx { targetUnboxedRet = Just (UnboxedRecord stateFs) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false argExpr
                      pat = "(" <> String.joinWith ", " (Array.mapWithIndex (\fi _ -> "_tco_urec_" <> show i <> "_" <> show fi) rs.fields) <> ")"
                  in "        let " <> pat <> " = " <> raw <> ";\n"
          _, _ -> Nothing
        stArrSwapArgMb = do
          name <- paramNameMb
          _ <- Map.lookup (sanitizeIdent name) reuseContext.intSTArrVars
          argExpr <- argExprMb
          aNm <- localVarName argExpr
          stA <- Map.lookup aNm reuseContext.intSTArrVars
          pure stA.vecVar
        _ = env
      in if isJust scopedEnvMb then scopedEnvTempCode
         else if isJust worklistParamMb then ""
         else if isJust urecTempMb then fromMaybe "" urecTempMb
         else case stArrSwapArgMb, snocStrParamMb, stackStrAccMb, snocVecParamMb, argExprMb of
           Just aVecVar, _, _, _, _ -> "        let _tco_temp_" <> show i <> " = " <> aVecVar <> ";\n"
           Nothing, Just (Tuple pSan _), _, _, Just argExpr ->
             case matchArraySnoc modNameStr pSan argExpr of
               Just elE -> case stripCodegenWrappers elE of
                 NeutralExpr (Lit (LitString _)) -> ""
                 _ -> case localVarName elE of
                   Just nm | Set.member nm reuseContext.stackStrVars || Set.member nm reuseContext.borrowedStrVars -> ""
                   _ ->
                     let elRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false elE
                         elTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound elE
                         elCode = boxUnbox renames valueEnums globalClassFields modNameStr String elTy elRaw
                     in "        let _tco_svs_" <> show i <> ": purust_core::PursString = " <> elCode <> ";\n"
               Nothing -> ""
           Nothing, Nothing, Just pSan, _, Just argExpr ->
             case matchStackStrAppend modNameStr pSan argExpr of
               Just { kind: "lit" } -> ""
               Just { kind: "char", rhs } ->
                 let chRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false rhs
                     chTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound rhs
                     chCode = boxUnbox renames valueEnums globalClassFields modNameStr Char chTy chRaw
                 in "        let _tco_ssc_" <> show i <> ": char = " <> chCode <> ";\n"
               Just { kind: "str", rhs } ->
                 let sRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false rhs
                     sTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound rhs
                     sCode = boxUnbox renames valueEnums globalClassFields modNameStr String sTy sRaw
                 in "        let _tco_sss_" <> show i <> ": purust_core::PursString = " <> sCode <> ";\n"
               _ -> ""
           Nothing, Nothing, Nothing, Just (Tuple pSan _), Just argExpr ->
             case matchArraySnoc modNameStr pSan argExpr of
               Just elE ->
                 let elRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false elE
                     elTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound elE
                     elCode = boxUnbox renames valueEnums globalClassFields modNameStr Any elTy elRaw
                 in "        let _tco_sv_" <> show i <> ": crate::UnknownType = " <> elCode <> ";\n"
               Nothing -> ""
           _, _, _, _, _ -> case linearMapParamMb, stackListParamMb, twoListQueueMb, argExprMb of
             Just lm, _, _, Just argExpr ->
               case emitLinearMapUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg lm ("tco_" <> show i) argExpr of
                 Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                 Nothing -> ""
             _, Just sl, _, Just argExpr ->
               case emitStackListUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg sl ("tco_" <> show i) argExpr of
                 Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                 Nothing -> ""
             _, _, Just ql, Just argExpr ->
               case emitTwoListQueueUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg ql ("tco_" <> show i) argExpr of
                 Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                 Nothing -> ""
             _, _, _, _ ->
               if isInt32Param then case argExprMb of
                 Just argExpr ->
                   let i32Code = emitInt32Expr emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForArg argExpr
                   in "        let _tco_temp_" <> show i <> ": i32 = " <> i32Code <> ";\n"
                 Nothing -> "        let _tco_temp_" <> show i <> ": i32 = (" <> argCode <> ") as i32;\n"
               else if isBorrowedStrParam then case argExprMb of
                 Just argExpr -> "        let _tco_temp_" <> show i <> ": &str = " <> emitBorrowedStrArg borrowEnv false argExpr aliveForArg <> ";\n"
                 Nothing -> "        let _tco_temp_" <> show i <> " = " <> argCode <> ";\n"
               else if isArenaRcInParam then case reuseContext.activeArena, argExprMb of
                 Just ar, Just argExpr ->
                   let rcRef = fromMaybe argCode (emitArenaRcInRef ar valueEnums modNameStr bound argExpr)
                   in "        let _tco_temp_" <> show i <> " = " <> rcRef <> ";\n"
                 _, _ -> "        let _tco_temp_" <> show i <> " = " <> argCode <> ";\n"
               else if isArenaLocalParam then case reuseContext.activeArena, argExprMb of
                 Just ar, Just argExpr ->
                   let arVal = emitArenaValueArg ar emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx mbLoop aritiesMap globalClassFields bound aliveForArg paramTy argExpr
                   in "        let _tco_temp_" <> show i <> " = " <> arVal <> ";\n"
                 _, _ -> "        let _tco_temp_" <> show i <> " = " <> argCode <> ";\n"
               else if isBorrowedAdtParam then
                 let mbAb = mbLoop >>= \l -> case Map.lookup l.name reuseContext.adtBorrowFns of
                       Just ab -> Just ab
                       Nothing -> case Map.lookup l.name reuseContext.localAdtBorrowLoops of
                         Just a -> Just { paramIdx: a.paramIdx, adtRepr: a.adtRepr, innerAdt: a.innerAdt, rcBorrow: false }
                         Nothing -> Map.lookup l.name reuseContext.localDirectFns >>= \lf ->
                           map (\rcRepr -> { paramIdx: i, adtRepr: rcRepr, innerAdt: SCU.dropRight 1 (SCU.drop 12 rcRepr), rcBorrow: true }) (Map.lookup i lf.borrowedRcParams)
                 in case mbAb, argExprMb of
                   Just ab, Just argExpr -> "        let _tco_temp_" <> show i <> " = " <> emitBorrowedAdtArgWith borrowEnv false ab argExpr aliveForArg <> ";\n"
                   _, _ -> "        let _tco_temp_" <> show i <> " = " <> argCode <> ";\n"
               else if isJust ownedClosedRecMb then case ownedClosedRecMb, argExprMb of
                 Just ocr, Just argExpr ->
                   if localVarName argExpr == Just ocr.pSan then ""
                   else
                     let recRaw = emitExpr renames valueEnums modNameStr allZeroArity (argBaseCtx { targetUnboxedRet = Just (UnboxedClosedRecord ocr.dr.structName) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false argExpr
                     in "        let _tco_temp_" <> show i <> ": purust_core::" <> ocr.dr.structName <> " = " <> recRaw <> ";\n"
                 _, _ -> "        let _tco_temp_" <> show i <> " = " <> argCode <> ";\n"
               else if maybe false (\name -> Map.member (sanitizeIdent name) reuseContext.unboxedVars) paramNameMb then
                 "        let _tco_temp_" <> show i <> " = " <> argCode <> ";\n"
               else
                 let converted = boxUnbox renames valueEnums globalClassFields modNameStr paramTy argTy argCode
                 in "        let _tco_temp_" <> show i <> " = " <> converted <> ";\n"
  ) argsCodeArray

emitTcoAssigns :: AppTcoEnv -> Array String -> Array String
emitTcoAssigns { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, argsArray, effectiveArgsFree, invariantTcoVars, borrowedFnVars, isInvariantTcoArg } params =
  let
    snocStrFirst = Array.mapWithIndex (\i pName ->
      if isInvariantTcoArg params i then ""
      else case Map.lookup (sanitizeIdent pName) reuseContext.snocStrParams of
        Just vecVar ->
          case Array.index argsArray i >>= matchArraySnoc modNameStr (sanitizeIdent pName) of
            Just elE -> case reuseContext.fusedInlineStr of
              Just fis | sanitizeIdent pName == fis.accParam && localVarName elE == Just fis.curParam ->
                "        if __fia_cnt < 8 { __fia_ends[__fia_cnt] = __fia_blen as u8; __fia_cnt += 1; } else { break '" <> fis.spillLabel <> "; }\n"
              _ -> case stripCodegenWrappers elE of
                NeutralExpr (Lit (LitString s)) -> "        " <> vecVar <> ".push_str_ascii(" <> rustStrLiteral s <> ", " <> rustStrLiteral s <> ".is_ascii());\n"
                _ -> case localVarName elE of
                  Just nm | Set.member nm reuseContext.borrowedStrVars ->
                    case Map.lookup nm reuseContext.knownAsciiStrVars of
                      Just av -> "        " <> vecVar <> ".push_str_ascii(" <> nm <> ", " <> av <> ");\n"
                      Nothing -> "        " <> vecVar <> ".push_str(" <> nm <> ");\n"
                  Just nm | Set.member nm reuseContext.stackStrVars ->
                    "        " <> vecVar <> ".push_str_ascii(" <> nm <> ".as_str(), " <> nm <> ".is_ascii());\n"
                  _ -> "        " <> vecVar <> ".push_str(_tco_svs_" <> show i <> ".as_str());\n"
            Nothing -> ""
        Nothing -> ""
    ) params
    restAssigns = Array.mapWithIndex (\i pName ->
      let pSan = sanitizeIdent pName
          scopedEnvMb = case reuseContext.activeScopedEnv, mbLoop of
            Just ase, Just l | l.tco && l.name == ase.fnName && i == ase.envIdx -> Just ase
            _, _ -> Nothing
      in if isInvariantTcoArg params i || Map.member pSan reuseContext.snocStrParams then ""
      else if isJust scopedEnvMb then
        case scopedEnvMb of
          Just ase ->
            let inserts = fromMaybe [] (Array.index argsArray i >>= extractScopedInsertChain modNameStr reuseContext.localOrdKinds ase.keyKind ase.envParam)
            in String.joinWith "" $ Array.mapWithIndex (\j _ ->
              "        " <> ase.seVar <> ".push_key(_tco_se_k_" <> show i <> "_" <> show j <> ", _tco_se_v_" <> show i <> "_" <> show j <> ");\n"
            ) inserts
          Nothing -> ""
      else if Map.member pSan reuseContext.unboxedRecStateVars then
        case Map.lookup pSan reuseContext.unboxedRecStateVars, Array.index argsArray i of
          Just rs, Just argExpr ->
            if localVarName argExpr == Just pSan then ""
            else case stripCodegenWrappers argExpr of
              NeutralExpr (Update uBase props)
                | localVarName uBase == Just pSan
                , Array.all (\(Prop k _) -> Array.any (\f -> f.prop == k) rs.fields) props ->
                    String.joinWith "" $ Array.mapMaybe (\(Prop k _) ->
                      map (\f -> "        " <> f.varName <> " = _tco_urec_" <> show i <> "_" <> fieldBase renames k <> ";\n") (Array.find (\x -> x.prop == k) rs.fields)
                    ) props
              _ -> String.joinWith "" $ Array.mapWithIndex (\fi f -> "        " <> f.varName <> " = _tco_urec_" <> show i <> "_" <> show fi <> ";\n") rs.fields
          _, _ -> ""
      else if Map.member pSan reuseContext.worklistTupleParams then
        case Map.lookup pSan reuseContext.worklistTupleParams, Array.index argsArray i >>= localVarName of
          Just wl, Just vNm | Map.lookup vNm reuseContext.worklistNextVars == Just pSan ->
            "        std::mem::swap(&mut " <> wl.curVar <> ", &mut " <> wl.nextVar <> ");\n"
          _, _ -> ""
      else if Set.member pSan reuseContext.stackStrAccParams then
        case reuseContext.fusedInlineStr, Array.index argsArray i of
          Just fis, Just argExpr | pSan == fis.curParam ->
            if localVarName argExpr == Just pSan then ""
            else case stripCodegenWrappers argExpr of
              NeutralExpr (Lit (LitString "")) -> ""
              _ -> case matchStackStrAppend modNameStr pSan argExpr of
                Just { kind: "lit", rhs } -> case stripCodegenWrappers rhs of
                  NeutralExpr (Lit (LitString lit)) ->
                    "        { let __fb = " <> rustStrLiteral lit <> ".as_bytes(); if " <> rustStrLiteral lit <> ".is_ascii() && __fia_blen + __fb.len() <= 128 { unsafe { std::ptr::copy_nonoverlapping(__fb.as_ptr(), __fia_buf.add(__fia_blen), __fb.len()); } __fia_blen += __fb.len(); } else { break '" <> fis.spillLabel <> "; } }\n"
                  _ -> ""
                Just { kind: "char", rhs } ->
                  let asciiCond = case localVarName rhs of
                        Just cnm | Set.member cnm reuseContext.knownAsciiCharVars -> ""
                        _ -> "(_tco_ssc_" <> show i <> " as u32) < 128 && "
                  in "        if " <> asciiCond <> "__fia_blen < 128 { unsafe { *__fia_buf.add(__fia_blen) = _tco_ssc_" <> show i <> " as u8; } __fia_blen += 1; } else { break '" <> fis.spillLabel <> "; }\n"
                Just { kind: "str" } ->
                  "        { let __fb = _tco_sss_" <> show i <> ".as_bytes(); if _tco_sss_" <> show i <> ".is_ascii_fast() && __fia_blen + __fb.len() <= 128 { unsafe { std::ptr::copy_nonoverlapping(__fb.as_ptr(), __fia_buf.add(__fia_blen), __fb.len()); } __fia_blen += __fb.len(); } else { break '" <> fis.spillLabel <> "; } }\n"
                _ -> ""
          _, Just argExpr ->
            if localVarName argExpr == Just pSan then ""
            else case stripCodegenWrappers argExpr of
              NeutralExpr (Lit (LitString "")) -> "        " <> pSan <> ".clear();\n"
              _ -> case matchStackStrAppend modNameStr pSan argExpr of
                Just { kind: "lit", rhs } -> case stripCodegenWrappers rhs of
                  NeutralExpr (Lit (LitString lit)) -> "        " <> pSan <> ".push_str(" <> rustStrLiteral lit <> ");\n"
                  _ -> ""
                Just { kind: "char" } -> "        " <> pSan <> ".push(_tco_ssc_" <> show i <> ");\n"
                Just { kind: "str" } -> "        " <> pSan <> ".push_str(_tco_sss_" <> show i <> ".as_str());\n"
                _ -> ""
          _, Nothing -> ""
      else case Map.lookup pSan reuseContext.intSTArrVars, Map.lookup pSan reuseContext.snocVecParams of
        Just stP, _ -> "        " <> stP.vecVar <> " = _tco_temp_" <> show i <> ";\n"
        Nothing, Just vecVar ->
          case Array.index argsArray i >>= matchArraySnoc modNameStr pSan of
            Just _ -> case reuseContext.inPlaceCompact of
              Just ip | ip.svParam == pSan ->
                "        if " <> ip.writeVar <> " < " <> ip.vecVar <> ".len() { std::mem::forget(std::mem::replace(&mut " <> ip.vecVar <> "[" <> ip.writeVar <> "], _tco_sv_" <> show i <> ")); } else { " <> ip.vecVar <> ".push(_tco_sv_" <> show i <> "); }\n        " <> ip.writeVar <> " += 1;\n"
              _ -> "        " <> vecVar <> ".push(_tco_sv_" <> show i <> ");\n"
            Nothing -> ""
        Nothing, Nothing -> case Map.lookup pSan reuseContext.linearLoopMaps, Map.lookup pSan reuseContext.stackListParams, Map.lookup pSan reuseContext.twoListQueues, Array.index argsArray i of
          Just lm, _, _, Just argExpr ->
            let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
            in case emitLinearMapUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg lm ("tco_" <> show i) argExpr of
              Just upd -> if upd.apply == "" then "" else "        " <> upd.apply <> "\n"
              Nothing -> ""
          _, Just sl, _, Just argExpr ->
            let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                aliveForArg = Set.union invariantTcoVars (Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)))
            in case emitStackListUpdate emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg sl ("tco_" <> show i) argExpr of
              Just upd -> if upd.apply == "" then "" else "        " <> upd.apply <> "\n"
              Nothing -> ""
          _, _, Just ql, Just argExpr ->
            case matchTwoListQueueUpdate modNameStr (queueAliasesFor ql reuseContext.twoListQueues) ql.frontField ql.backField argExpr of
              Just QueueUpdSame -> ""
              Just (QueueUpdPush _) -> "        " <> ql.varName <> ".push_back(__vd_el_tco_" <> show i <> ");\n"
              Nothing -> ""
          _, _, _, _ -> case Map.lookup pSan reuseContext.ownedDirectRecVars of
            Just ov ->
              if maybe false (\argExpr -> localVarName argExpr == Just pSan) (Array.index argsArray i) then ""
              else "        " <> ov <> " = _tco_temp_" <> show i <> ";\n"
            Nothing -> "        " <> pSan <> " = _tco_temp_" <> show i <> ";\n"
    ) params
  in snocStrFirst <> restAssigns

tryEmitDirectLocalCall :: AppTcoEnv -> Maybe String -> Maybe (Tuple ExprType String)
tryEmitDirectLocalCall { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, borrowEnv, argsArray, argsCodeArray, argTypeAt, effectiveArgsFree } mbFnName =
  let m = Array.length argsArray
  in case mbLoop, mbFnName of
    Just loop, Just n | n == loop.name && m == Array.length loop.params && not loop.tco, Just implName <- loop.impl ->
      let
        resultTy = implName.result
        localStrIdxs = fromMaybe Set.empty (Map.lookup n reuseContext.localStrBorrowLoops)
        localAdtMb = Map.lookup n reuseContext.localAdtBorrowLoops
        localFlatMapIdxMb = Map.lookup n reuseContext.flatMapFoldLoops
        localArenaMb = case reuseContext.activeArena, Map.lookup n reuseContext.localArenaRecLoops of
          Just ar, Just lr -> Just { ar, lr }
          _, _ -> Nothing
        localDirectMb = Map.lookup n reuseContext.localDirectFns
        convertArg i =
          if Set.member i localStrIdxs then
            case Array.index argsArray i of
              Just argExpr ->
                let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                    aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)
                in { preamble: "", expr: emitBorrowedStrArg borrowEnv true argExpr aliveForArg }
              Nothing -> { preamble: "", expr: "" }
          else case localDirectMb >>= \lf -> Map.lookup i lf.directRecParams of
            Just rp -> case Array.index argsArray i of
              Just argExpr ->
                let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                    aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)
                in emitDirectRecArg borrowEnv i rp.structName argExpr aliveForArg
              Nothing -> { preamble: "", expr: "" }
            Nothing -> case localDirectMb >>= \lf -> Map.lookup i lf.borrowedRcParams of
              Just rcRepr -> case Array.index argsArray i of
                Just argExpr ->
                  let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                      aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)
                  in { preamble: "", expr: emitBorrowedAdtArgWith borrowEnv true { paramIdx: i, adtRepr: rcRepr, innerAdt: SCU.dropRight 1 (SCU.drop 12 rcRepr), rcBorrow: true } argExpr aliveForArg }
                Nothing -> { preamble: "", expr: "" }
              Nothing ->
                if maybe false (\lf -> Set.member i lf.borrowedRefParams) localDirectMb then
                  case Array.index argsArray i of
                    Just argExpr ->
                      let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                          aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)
                      in { preamble: "", expr: emitBorrowedRefValArg borrowEnv argExpr aliveForArg }
                    Nothing -> { preamble: "", expr: "" }
                else case localArenaMb of
                  Just { ar, lr } | Set.member i lr.arenaParamIdxs -> case Array.index argsArray i of
                    Just argExpr ->
                      let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                          aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)
                          paramTy = fromMaybe Any (Array.index implName.paramTypes i)
                      in { preamble: "", expr: emitArenaValueArg ar emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx mbLoop aritiesMap globalClassFields bound aliveForArg paramTy argExpr }
                    Nothing -> { preamble: "", expr: "" }
                  _ -> if map _.paramIdx localAdtMb == Just i then
                    case localAdtMb, Array.index argsArray i of
                      Just ab, Just argExpr ->
                        let subsequentArgsFree = Array.drop (i + 1) effectiveArgsFree
                            aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree)
                        in { preamble: "", expr: emitBorrowedAdtArg borrowEnv { paramIdx: ab.paramIdx, adtRepr: ab.adtRepr, innerAdt: ab.innerAdt, rcBorrow: false } argExpr aliveForArg }
                      _, _ -> { preamble: "", expr: "" }
                  else if map _.mapIdx localFlatMapIdxMb == Just i then
                    case localFlatMapIdxMb, Array.index argsArray i >>= localVarName of
                      Just fm, Just fmNm -> { preamble: "", expr: if fm.flatKind == FlatSortedMap then fmNm <> ".as_slice()" else "&" <> fmNm }
                      _, _ -> { preamble: "", expr: "" }
                  else
                    let argTy = argTypeAt i
                        paramTy = fromMaybe argTy (Array.index implName.paramTypes i)
                    in { preamble: "", expr: boxUnbox renames valueEnums globalClassFields modNameStr paramTy argTy (fromMaybe "" (Array.index argsCodeArray i)) }
        capturedArgs = map (\c ->
          if Set.member c loop.int32Vars then "(" <> c <> " as i64)"
          else if Set.member c implName.borrowedStrCaps then
            if Set.member c reuseContext.borrowedStrVars then c else c <> ".as_str()"
          else if Set.member c implName.borrowedRefCaps then
            if Set.member c reuseContext.borrowedRefValVars then c else "&" <> c
          else if Set.member c implName.borrowedRcCaps then
            if Set.member c reuseContext.borrowedRcAdtVars then c else "&" <> c
          else if Set.member c implName.borrowedFuncCaps then
            if Set.member c reuseContext.borrowedFuncVars then c else "&" <> c
          else if Set.member c reuseContext.borrowedStrVars then c
          else if maybe false (\ar -> Set.member c ar.localArenaVars) reuseContext.activeArena then c
          else if (case Map.lookup c reuseContext.linearLoopMaps of
            Just lm -> lm.kind == LinearRoStrHashMap && lm.varName == c
            Nothing -> false) then c
          else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars || Set.member c reuseContext.borrowedPursStrVars then "(*" <> c <> ").clone()"
          else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> c <> ")"
          else case Map.lookup c reuseContext.directRecPtrVars of
            Just dr -> dr.ptrVar
            Nothing -> c <> ".clone()") loop.captures
        arenaLead = case localArenaMb of
          Just { ar, lr } | lr.takesArena -> [ ar.arenaVar ]
          _ -> []
        localAsciiIdxs = fromMaybe [] (Map.lookup n reuseContext.localStrAsciiLoops)
        localCapAsciis = fromMaybe [] (Map.lookup n reuseContext.localCapAsciiLoops)
        fastAsciiVar c = case Map.lookup c reuseContext.knownAsciiStrVars of
          Just av -> av
          Nothing ->
            if Set.member c reuseContext.borrowedStrVars || Set.member c reuseContext.stackStrVars then c <> ".is_ascii()"
            else if not (Map.member c reuseContext.unboxedVars) && not (Map.member c reuseContext.packedStr7Vars) && not (Set.member c reuseContext.stackStrAccParams) && map unwrapType (Map.lookup c bound) == Just String then
              "(" <> c <> ").is_ascii_fast()"
            else if not (Map.member c reuseContext.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup c bound) == Just "crate::UnknownType" then
              "(" <> c <> ").str_is_ascii_fast()"
            else c <> ".is_ascii()"
        fastAsciiArg i = Array.index argsArray i >>= \argE -> case stripCodegenWrappers argE of
          NeutralExpr (Lit (LitString s)) -> Just (rustStrLiteral s <> ".is_ascii()")
          _ -> case localVarName argE of
            Just nm | Just av <- Map.lookup nm reuseContext.knownAsciiStrVars -> Just av
            Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams) && not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String ->
              Just ("(" <> nm <> ").is_ascii_fast()")
            Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType" ->
              Just ("(" <> nm <> ").str_is_ascii_fast()")
            _ -> Nothing
        capAsciiArgs = map fastAsciiVar localCapAsciis
        isConstAsciiExpr s = s == "true" || s == "false" || String.indexOf (Pattern "__PURUST_ASCII_") s == Just 0
        convertedParts = Array.mapWithIndex (\i _ -> convertArg i) argsCodeArray
        convertedPreambles = String.joinWith "" (map _.preamble convertedParts)
        convertedArgs = map _.expr convertedParts
        callWithAscii = case localCapAsciis, localAsciiIdxs of
          [ _ ], [] ->
            let baseArgs = arenaLead <> capturedArgs <> convertedArgs
                ascExpr = fromMaybe "false" (Array.head capAsciiArgs)
            in if isConstAsciiExpr ascExpr then implName.name <> "::<" <> ascExpr <> ">(" <> String.joinWith ", " baseArgs <> ")"
               else
                 let pList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_lc_a_" <> show i) baseArgs)
                     aList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_lc_a_" <> show i) baseArgs)
                 in "((|__purust_lc_asc: bool, " <> pList <> "| if __purust_lc_asc { " <> implName.name <> "::<true>(" <> aList <> ") } else { " <> implName.name <> "::<false>(" <> aList <> ") })(" <> ascExpr <> ", " <> String.joinWith ", " baseArgs <> "))"
          [], [ i0 ] ->
            let mbAv = fastAsciiArg i0
                baseArgs = arenaLead <> capturedArgs <> convertedArgs
                strPos = Array.length arenaLead + Array.length capturedArgs + i0
            in case mbAv of
              Just av | isConstAsciiExpr av ->
                implName.name <> "::<" <> av <> ">(" <> String.joinWith ", " baseArgs <> ")"
              Just av ->
                let pList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_lc_a_" <> show i <> (if i == strPos then ": &str" else "")) baseArgs)
                    aList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_lc_a_" <> show i) baseArgs)
                in "((|__purust_lc_asc: bool, " <> pList <> "| if __purust_lc_asc { " <> implName.name <> "::<true>(" <> aList <> ") } else { " <> implName.name <> "::<false>(" <> aList <> ") })(" <> av <> ", " <> String.joinWith ", " baseArgs <> "))"
              Nothing ->
                let pList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_lc_a_" <> show i <> (if i == strPos then ": &str" else "")) baseArgs)
                    aList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_lc_a_" <> show i) baseArgs)
                in "((|" <> pList <> "| if __purust_lc_a_" <> show strPos <> ".is_ascii() { " <> implName.name <> "::<true>(" <> aList <> ") } else { " <> implName.name <> "::<false>(" <> aList <> ") })(" <> String.joinWith ", " baseArgs <> "))"
          _, [] ->
            implName.name <> "(" <> String.joinWith ", " (arenaLead <> capturedArgs <> convertedArgs <> capAsciiArgs) <> ")"
          _, _ ->
            let bindAndPass = Array.mapWithIndex (\i argC ->
                  if Array.elem i localAsciiIdxs then
                    case fastAsciiArg i of
                      Just av -> { pre: "", arg: argC, asc: Just (Tuple i av) }
                      Nothing ->
                        let tmp = "__purust_lc_as_" <> show i
                        in { pre: "let " <> tmp <> ": &str = " <> argC <> "; ", arg: tmp, asc: Just (Tuple i (tmp <> ".is_ascii()")) }
                  else { pre: "", arg: argC, asc: Nothing }
                ) convertedArgs
                preCode = String.joinWith "" (map _.pre bindAndPass)
                ascMap = Map.fromFoldable (Array.mapMaybe _.asc bindAndPass)
                ascArgs = map (\i -> fromMaybe "false" (Map.lookup i ascMap)) localAsciiIdxs
                finalArgs = arenaLead <> capturedArgs <> map _.arg bindAndPass <> capAsciiArgs <> ascArgs
            in if preCode == "" then implName.name <> "(" <> String.joinWith ", " finalArgs <> ")"
               else "{ " <> preCode <> implName.name <> "(" <> String.joinWith ", " finalArgs <> ") }"
      in Just (Tuple resultTy (if convertedPreambles == "" then callWithAscii else "{ " <> convertedPreambles <> callWithAscii <> " }"))
    _, _ -> Nothing
