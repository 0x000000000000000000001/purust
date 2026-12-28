-- | Specialized top-level call lowering (unboxed return, HO companions, unboxed rec state, TCO rec-val).
module Purust.CodeGen.Expr.AppSpecialCalls
  ( SpecialCallEnv
  , tryEmitDirectUnboxedTopCall
  , tryEmitHoParamVarCall
  , tryEmitDirectHoTopCall
  , tryEmitDirectUrecTopCall
  , tryEmitDirectTcoRecValCall
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Expr.AppBorrowArgs (BorrowArgEnv, emitBorrowedAdtArg, emitBorrowedStrArg)
import Purust.CodeGen.Expr.AppBorrowDirect (directPborrowArg, directVborrowArg)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext)
import Purust.CodeGen.Ir.Core (dedupArgs, inferTypeExpr, unsafeInt32Vars)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures)
import Purust.CodeGen.Loop.Analysis (convertUnboxedRet)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..))
import Purust.DataLayout (ValueEnums)

type SpecialCallEnv =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , modNameStr :: String
  , allZeroArity :: Set.Set String
  , reuseContext :: ReuseContext
  , argBaseCtx :: ReuseContext
  , targetUnboxed :: Maybe UnboxedRetKind
  , mbLoop :: Maybe LoopContext
  , aritiesMap :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , alive :: Set.Set String
  , invariantTcoVars :: Set.Set String
  , appTy :: ExprType
  , fn :: NeutralExpr
  , argsArray :: Array NeutralExpr
  , argsCodeArray :: Array String
  , argsFree :: Array (Set.Set String)
  , argTypeAt :: Int -> ExprType
  , borrowEnv :: BorrowArgEnv
  , directValLocal :: NeutralExpr -> Maybe String
  , lookupArity :: String -> Int
  , isAnyTcoCall :: Boolean
  , isRoStrMapCall :: Boolean
  }

tryEmitDirectUnboxedTopCall :: SpecialCallEnv -> Maybe String
tryEmitDirectUnboxedTopCall { renames, valueEnums, modNameStr, reuseContext, targetUnboxed, mbLoop, aritiesMap, globalClassFields, bound, alive, fn, argsArray, argsCodeArray, argsFree, argTypeAt, borrowEnv, lookupArity, isRoStrMapCall } =
  let m = Array.length argsArray
  in case targetUnboxed, stripCodegenWrappers fn of
    Just uk, NeutralExpr (Var (Qualified mbMod (Ident name))) ->
      let modPrefix = case mbMod of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
            Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
          fullName = modPrefix <> sanitizeIdent name
          isTopTco = case mbLoop of
            Just { name: ln, params: lp, tco: true } -> fullName == ln && m == Array.length lp
            _ -> false
          n = lookupArity fullName
      in case Map.lookup fullName reuseContext.unboxedRetFns of
        Just fnUk | not isTopTco && not isRoStrMapCall && n > 0 && m == n ->
          let fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
              expectedArgTys = extractAllArgTypes fnTy
              boxedArgs = Array.mapWithIndex (\i argCode ->
                boxUnbox renames valueEnums globalClassFields modNameStr (fromMaybe Any (Array.index expectedArgTys i)) (argTypeAt i) argCode
              ) argsCodeArray
              isCrossMod = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn /= modNameStr
                Nothing -> false
              strBorrowArgs = case Map.lookup fullName reuseContext.strBorrowFns of
                Just sIdxs -> Array.mapWithIndex (\i bArg ->
                  if Set.member i sIdxs then
                    case Array.index argsArray i of
                      Just argExpr ->
                        let aAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                        in emitBorrowedStrArg borrowEnv false argExpr aAlive
                      Nothing -> bArg
                  else bArg) boxedArgs
                Nothing -> boxedArgs
              callArgs =
                if isCrossMod then
                  case Map.lookup fullName reuseContext.strBorrowFns of
                    Just _ -> strBorrowArgs
                    Nothing -> case Map.lookup fullName reuseContext.ffiPborrowFns of
                      Just pIdxs -> Array.mapWithIndex (\i bArg ->
                        if Set.member i pIdxs then
                          case Array.index argsArray i >>= directPborrowArg borrowEnv fullName i of
                            Just refE -> refE
                            Nothing -> "&(" <> bArg <> ")"
                        else bArg) boxedArgs
                      Nothing -> boxedArgs
                else case Map.lookup fullName reuseContext.strBorrowFns of
                  Just _ -> strBorrowArgs
                  Nothing -> case Map.lookup fullName reuseContext.adtBorrowFns of
                    Just ab | not ab.rcBorrow || codegenExprTypeWithValueEnums valueEnums modNameStr true (extractFinalRetType fnTy) /= ab.adtRepr -> Array.mapWithIndex (\i bArg ->
                      if i == ab.paramIdx then
                        case Array.index argsArray i of
                          Just argExpr ->
                            let aAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                            in emitBorrowedAdtArg borrowEnv ab argExpr aAlive
                          Nothing -> bArg
                      else bArg) boxedArgs
                    _ -> case Map.lookup fullName reuseContext.localPborrowFns of
                      Just pIdxs -> Array.mapWithIndex (\i bArg ->
                        if Set.member i pIdxs then
                          case Array.index argsArray i >>= directPborrowArg borrowEnv fullName i of
                            Just refE -> refE
                            Nothing -> "&(" <> bArg <> ")"
                        else bArg) boxedArgs
                      Nothing -> case Map.lookup fullName reuseContext.valBorrowFns of
                        Just vIdxs -> Array.mapWithIndex (\i bArg ->
                          if Set.member i vIdxs then
                            case Array.index argsArray i >>= directVborrowArg borrowEnv fullName i of
                              Just refE -> refE
                              Nothing -> "&(" <> bArg <> ")"
                          else bArg) boxedArgs
                        Nothing -> boxedArgs
              useCowCall = not isCrossMod && reuseContext.targetCowStr && Map.member fullName reuseContext.cowStrTupleFns
              calleeSuffix = if isCrossMod then "__xunboxed" else if useCowCall then "__unboxed_cow" else "__unboxed"
              isConstAsciiExpr s = s == "true" || s == "false" || String.indexOf (Pattern "__PURUST_ASCII_") s == Just 0
              mbSlArgs = if isCrossMod || useCowCall then Nothing else Map.lookup fullName reuseContext.sliceForwardFns >>= \slParams ->
                traverse (\sp ->
                  Array.index argsArray sp.paramIdx >>= localVarName >>= \nm ->
                    Map.lookup nm (if sp.isNum then reuseContext.numArraySliceVars else reuseContext.intArraySliceVars)
                ) slParams
              rawCall =
                if isCrossMod then fullName <> "__xunboxed(" <> String.joinWith ", " callArgs <> ")"
                else case mbSlArgs of
                  Just slArgs -> fullName <> "__sl(" <> String.joinWith ", " (callArgs <> slArgs) <> ")"
                  Nothing -> case Map.lookup fullName reuseContext.unboxedAsciiFns of
                    Just [ i0 ] ->
                      let mbAv = Array.index argsArray i0 >>= \argE -> case localVarName argE of
                            Just nm | Just av <- Map.lookup nm reuseContext.knownAsciiStrVars -> Just av
                            Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams) && not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String ->
                              Just ("(" <> nm <> ").is_ascii_fast()")
                            Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType" ->
                              Just ("(" <> nm <> ").str_is_ascii_fast()")
                            _ -> Nothing
                      in case mbAv of
                        Just av | isConstAsciiExpr av ->
                          fullName <> calleeSuffix <> "::<" <> av <> ">(" <> String.joinWith ", " callArgs <> ")"
                        Just av ->
                          let aList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_cg_a_" <> show i) callArgs)
                          in "(match (" <> av <> ", " <> String.joinWith ", " callArgs <> ",) { (__purust_cg_asc, " <> aList <> ",) => if __purust_cg_asc { " <> fullName <> calleeSuffix <> "::<true>(" <> aList <> ") } else { purust_core::cold_call(|| " <> fullName <> calleeSuffix <> "::<false>(" <> aList <> ")) } })"
                        Nothing ->
                          let aList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_cg_a_" <> show i) callArgs)
                          in "(match (" <> String.joinWith ", " callArgs <> ",) { (" <> aList <> ",) => if str::is_ascii(__purust_cg_a_" <> show i0 <> ") { " <> fullName <> calleeSuffix <> "::<true>(" <> aList <> ") } else { purust_core::cold_call(|| " <> fullName <> calleeSuffix <> "::<false>(" <> aList <> ")) } })"
                    Just aIdxs | not (Array.null aIdxs) ->
                      let knownAsc = Map.fromFoldable (Array.mapMaybe (\i ->
                            map (Tuple i) (Array.index argsArray i >>= \argE -> case localVarName argE of
                              Just nm | Just av <- Map.lookup nm reuseContext.knownAsciiStrVars -> Just av
                              Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams) && not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String ->
                                Just ("(" <> nm <> ").is_ascii_fast()")
                              Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType" ->
                                Just ("(" <> nm <> ").str_is_ascii_fast()")
                              _ -> Nothing)
                          ) aIdxs)
                          needBind = Array.any (\i -> not (Map.member i knownAsc)) aIdxs
                      in if not needBind then
                           let ascArgs = map (\i -> fromMaybe "false" (Map.lookup i knownAsc)) aIdxs
                           in fullName <> calleeSuffix <> "(" <> String.joinWith ", " (callArgs <> ascArgs) <> ")"
                         else
                           let aList = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__purust_ub_as_" <> show i) callArgs)
                               boundArgs = Array.mapWithIndex (\i _ -> "__purust_ub_as_" <> show i) callArgs
                               ascArgs = map (\i -> case Map.lookup i knownAsc of
                                 Just av -> av
                                 Nothing -> "str::is_ascii(__purust_ub_as_" <> show i <> ")") aIdxs
                           in "(match (" <> String.joinWith ", " callArgs <> ",) { (" <> aList <> ",) => " <> fullName <> calleeSuffix <> "(" <> String.joinWith ", " (boundArgs <> ascArgs) <> ") })"
                    _ -> fullName <> calleeSuffix <> "(" <> String.joinWith ", " callArgs <> ")"
          in Just (if useCowCall then rawCall else convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr fnUk uk rawCall)
        _ -> Nothing
    _, _ -> Nothing

tryEmitHoParamVarCall :: SpecialCallEnv -> Maybe (Tuple ExprType String)
tryEmitHoParamVarCall { renames, valueEnums, modNameStr, reuseContext, globalClassFields, fn, argsArray, argsCodeArray, argTypeAt } =
  let m = Array.length argsArray
  in case localVarName fn >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.hoParamVars) of
    Just (Tuple nm sig) | m == Array.length sig.argTys ->
      let isI32Ho = not sig.isBorrowedDyn && Array.all (\t -> unwrapType t == Int) sig.argTys && unwrapType sig.retTy == Int
          boxedArgs = Array.mapWithIndex (\i argCode ->
            let conv = boxUnbox renames valueEnums globalClassFields modNameStr (fromMaybe Any (Array.index sig.argTys i)) (argTypeAt i) argCode
            in if isI32Ho then "(" <> conv <> ") as i32" else conv
          ) argsCodeArray
          callRaw = "(" <> nm <> ")(" <> String.joinWith ", " boxedArgs <> ")"
      in Just (Tuple sig.retTy (if isI32Ho then "(" <> callRaw <> " as i64)" else callRaw))
    _ -> Nothing

tryEmitDirectHoTopCall :: SpecialCallEnv -> Maybe String
tryEmitDirectHoTopCall { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, targetUnboxed, mbLoop, aritiesMap, globalClassFields, bound, alive, invariantTcoVars, appTy, fn, argsArray, argsCodeArray, argsFree, argTypeAt, lookupArity } =
  let m = Array.length argsArray
  in case targetUnboxed, stripCodegenWrappers fn of
    Nothing, NeutralExpr (Var (Qualified mbMod (Ident name))) ->
      let
        modPrefix = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
          Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
        fullName = modPrefix <> sanitizeIdent name
        isTopTco = case mbLoop of
          Just { name: ln, params: lp, tco: true } -> fullName == ln && m == Array.length lp
          _ -> false
        n = lookupArity fullName
        blockedHoVars = Set.unions
          [ reuseContext.borrowedStrVars, reuseContext.borrowedPursStrVars, reuseContext.stackStrVars, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, reuseContext.borrowedRefValVars, reuseContext.borrowedFuncVars
          , activeInt32Vars reuseContext mbLoop, Map.keys reuseContext.linearLoopMaps, Map.keys reuseContext.stackListParams
          , Map.keys reuseContext.twoListQueues, Map.keys reuseContext.intRefVars, Map.keys reuseContext.valRefVars, Map.keys reuseContext.intSTArrVars
          , Map.keys reuseContext.intArraySliceVars, Map.keys reuseContext.numArraySliceVars, Map.keys reuseContext.boxedArraySliceVars
          , reuseContext.sliceOnlyIntVars, Map.keys reuseContext.scalarizedRecExitVars, Map.keys reuseContext.unboxedRecStateVars
          , Map.keys reuseContext.directRecPtrVars, Map.keys reuseContext.ownedDirectRecVars, Map.keys reuseContext.deferredDirectEffVars
          , Map.keys reuseContext.flatMapVars, Map.keys reuseContext.localDirectFns
          ]
        tyStr t = codegenExprTypeWithValueEnums valueEnums modNameStr true t
        sigMatches s1 s2 =
          Array.length s1.argTys == Array.length s2.argTys
            && Array.all (\(Tuple a b) -> tyStr a == tyStr b) (Array.zip s1.argTys s2.argTys)
            && tyStr s1.retTy == tyStr s2.retTy
        isBeneficialHoArg argExpr = case localVarName argExpr of
          Just nm -> Map.member nm reuseContext.hoParamVars
          Nothing -> case stripCodegenWrappers argExpr of
            NeutralExpr (Abs _ _) -> true
            NeutralExpr (App pFn pArgsNe)
              | Just pNm <- directCallName modNameStr pFn
              , Just pFnTy <- Map.lookup pNm aritiesMap
              , NonEmptyArray.length pArgsNe < Array.length (extractAllArgTypes pFnTy) -> true
            NeutralExpr (Var _) -> true
            _ -> false
        emitHoClosureArg allowDyn depth sig argExpr argAlive laterArgsFree fallbackBoxed =
          let nSig = Array.length sig.argTys
              isI32Ho = not allowDyn && Array.all (\t -> unwrapType t == Int) sig.argTys && unwrapType sig.retTy == Int
              hoTyStr t = if isI32Ho && unwrapType t == Int then "i32" else tyStr t
              etaNames = Array.mapWithIndex (\j _ -> "__ho_a_" <> show depth <> "_" <> show j) sig.argTys
              etaDecls = String.joinWith ", " (Array.zipWith (\en et -> "mut " <> en <> ": " <> hoTyStr et) etaNames sig.argTys)
              retTyStr = hoTyStr sig.retTy
              wrapFallback =
                if isI32Ho then
                  "{ let __ho_f = " <> fallbackBoxed <> "; move |" <> etaDecls <> "| -> i32 { ((__ho_f).invoke(" <> String.joinWith ", " (map (\en -> "(" <> en <> " as i64)") etaNames) <> ")) as i32 } }"
                else
                  "{ let __ho_f = " <> fallbackBoxed <> "; move |" <> etaDecls <> "| -> " <> retTyStr <> " { (__ho_f).invoke(" <> String.joinWith ", " etaNames <> ") } }"
          in if depth > 4 then { isAlreadyRef: false, code: wrapFallback }
             else case localVarName argExpr >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.hoParamVars) of
               Just (Tuple nm vSig) | sigMatches vSig sig ->
                 if allowDyn then
                   if vSig.isBorrowedDyn then { isAlreadyRef: true, code: nm }
                   else { isAlreadyRef: true, code: "&" <> nm }
                 else if vSig.isBorrowedDyn then { isAlreadyRef: false, code: wrapFallback }
                 else { isAlreadyRef: false, code: if Set.member nm argAlive then nm <> ".clone()" else nm }
               _ -> case extractAbsParams nSig argExpr of
                 Just (Tuple absPs absBody)
                   | dedupAbs <- dedupArgs absPs
                   , Array.length dedupAbs == nSig
                   , Array.all (_ /= "_") dedupAbs
                   , absFvs <- Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity) && not (Array.elem v dedupAbs)) (Array.fromFoldable (expandLocalFnCaptures reuseContext.localDirectFns (freeVariables absBody)))
                   , Array.all (\v -> not (Set.member v blockedHoVars)) absFvs ->
                       let needMoveForLater = not allowDyn || Array.any (\v -> Set.member v laterArgsFree) absFvs
                           outClones = if not needMoveForLater then "" else String.joinWith "" (Array.mapMaybe (\v -> if Set.member v argAlive then Just ("let mut " <> v <> " = " <> v <> ".clone(); ") else Nothing) absFvs)
                           inClones = String.joinWith "" (map (\v -> "let mut " <> v <> " = " <> v <> ".clone(); ") absFvs)
                           absBound = Array.foldl (\b (Tuple p t) -> Map.insert p t b) bound (Array.zip dedupAbs sig.argTys)
                           absReuse = reuseContext { hoParamVars = Array.foldl (\mp p -> Map.delete p mp) reuseContext.hoParamVars dedupAbs }
                           closKw = if needMoveForLater then "move |" else "|"
                       in if isI32Ho && Array.all (\p -> not (Set.member p (unsafeInt32Vars modNameStr "" absBody))) dedupAbs then
                            let i32Ctx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: Set.fromFoldable dedupAbs }
                                i32Body = emitInt32Expr emitExpr renames valueEnums modNameStr allZeroArity absReuse i32Ctx aritiesMap globalClassFields absBound Set.empty absBody
                                paramDecls = String.joinWith ", " (map (\p -> "mut " <> p <> ": i32") dedupAbs)
                            in { isAlreadyRef: false, code: "{ " <> outClones <> "move |" <> paramDecls <> "| -> i32 { " <> inClones <> i32Body <> " } }" }
                          else
                            let rawBody = emitExpr renames valueEnums modNameStr allZeroArity absReuse Nothing aritiesMap globalClassFields absBound Set.empty false absBody
                                bodyTy = inferTypeExpr modNameStr aritiesMap globalClassFields absBound absBody
                                convBody = boxUnbox renames valueEnums globalClassFields modNameStr sig.retTy bodyTy rawBody
                            in if isI32Ho then
                                 let pDecls = String.joinWith ", " (Array.mapWithIndex (\j _ -> "mut __ho_i_" <> show j <> ": i32") dedupAbs)
                                     pWiden = String.joinWith "" (Array.mapWithIndex (\j p -> "let mut " <> p <> ": i64 = __ho_i_" <> show j <> " as i64; ") dedupAbs)
                                 in { isAlreadyRef: false, code: "{ " <> outClones <> "move |" <> pDecls <> "| -> i32 { " <> inClones <> pWiden <> "(" <> convBody <> ") as i32 } }" }
                               else
                                 let paramDecls = String.joinWith ", " (Array.zipWith (\p t -> "mut " <> p <> ": " <> tyStr t) dedupAbs sig.argTys)
                                 in if needMoveForLater then
                                      { isAlreadyRef: false, code: "{ " <> outClones <> closKw <> paramDecls <> "| -> " <> retTyStr <> " { " <> inClones <> convBody <> " } }" }
                                    else
                                      { isAlreadyRef: false, code: closKw <> paramDecls <> "| -> " <> retTyStr <> " { " <> inClones <> convBody <> " }" }
                 _ -> case stripCodegenWrappers argExpr of
                   NeutralExpr (App pFn pArgsNe)
                     | Just pNm <- directCallName modNameStr pFn
                     , Just pFnTy <- Map.lookup pNm aritiesMap
                     , pArgTys <- extractAllArgTypes pFnTy
                     , pRetTy <- extractFinalRetType pFnTy
                     , pArgs <- NonEmptyArray.toArray pArgsNe
                     , pLen <- Array.length pArgs
                     , pLen + nSig == Array.length pArgTys
                     , not (Map.member pNm reuseContext.strBorrowFns)
                     , not (Map.member pNm reuseContext.adtBorrowFns)
                     , not (Map.member pNm reuseContext.unboxedRetFns) ->
                         let pArgsFree = map (expandLocalFnCaptures reuseContext.localDirectFns <<< freeVariables) pArgs
                             mbPHo = case Map.lookup pNm reuseContext.hoSpecFns of
                               Just pHo | not pHo.isBorrowedDyn
                                        , Array.all (\k -> k < pLen) (Array.fromFoldable (Map.keys pHo.hoParams))
                                        , Array.all (\k -> case Array.index pArgs k of
                                            Just pa -> Set.isEmpty (Set.intersection (expandLocalFnCaptures reuseContext.localDirectFns (freeVariables pa)) blockedHoVars)
                                            Nothing -> false) (Array.fromFoldable (Map.keys pHo.hoParams)) -> Just pHo
                               _ -> Nothing
                             evalVars = Array.mapWithIndex (\k _ -> "__ho_e_" <> show depth <> "_" <> show k) pArgs
                             evalDecls = String.joinWith "" (Array.mapWithIndex (\k pa ->
                               let subF = Array.drop (k + 1) pArgsFree
                                   paLater = Array.foldl Set.union Set.empty subF
                                   paAlive = Set.union argAlive paLater
                                   expPTy = fromMaybe Any (Array.index pArgTys k)
                                   plainCode =
                                     let r = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound paAlive false pa
                                         t = inferTypeExpr modNameStr aritiesMap globalClassFields bound pa
                                     in boxUnbox renames valueEnums globalClassFields modNameStr expPTy t r
                                   valCode = case mbPHo >>= \pHo -> Map.lookup k pHo.hoParams of
                                     Just pSig -> (emitHoClosureArg false (depth + 1) pSig pa paAlive paLater plainCode).code
                                     Nothing -> plainCode
                               in "let mut __ho_e_" <> show depth <> "_" <> show k <> " = " <> valCode <> "; "
                             ) pArgs)
                             inClones = String.joinWith "" (map (\ev -> "let mut " <> ev <> " = " <> ev <> ".clone(); ") evalVars)
                             etaConvArgs = Array.mapWithIndex (\j en ->
                               let srcTy = fromMaybe Any (Array.index sig.argTys j)
                                   dstTy = fromMaybe Any (Array.index pArgTys (pLen + j))
                                   enWide = if isI32Ho then "(" <> en <> " as i64)" else en
                               in boxUnbox renames valueEnums globalClassFields modNameStr dstTy srcTy enWide
                             ) etaNames
                             calleeSym = if isJust mbPHo then pNm <> "__ho" else pNm
                             callExpr = calleeSym <> "(" <> String.joinWith ", " (evalVars <> etaConvArgs) <> ")"
                             convRetRaw = boxUnbox renames valueEnums globalClassFields modNameStr sig.retTy pRetTy callExpr
                             convRet = if isI32Ho then "(" <> convRetRaw <> ") as i32" else convRetRaw
                         in { isAlreadyRef: false, code: "{ " <> evalDecls <> "move |" <> etaDecls <> "| -> " <> retTyStr <> " { " <> inClones <> convRet <> " } }" }
                   _ -> { isAlreadyRef: false, code: wrapFallback }
      in case Map.lookup fullName reuseContext.hoSpecFns of
        Just hoInfo
          | not isTopTco && n > 0 && m == n
          , hoIdxs <- Array.fromFoldable (Map.keys hoInfo.hoParams)
          , Array.all (\i -> case Array.index argsArray i of
              Just a -> Set.isEmpty (Set.intersection (expandLocalFnCaptures reuseContext.localDirectFns (freeVariables a)) blockedHoVars)
              Nothing -> false) hoIdxs
          , Array.any (\i -> case Array.index argsArray i of
              Just a -> isBeneficialHoArg a
              Nothing -> false) hoIdxs ->
              let fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
                  expectedArgTys = extractAllArgTypes fnTy
                  resolveArg i argCode =
                    let expTy = fromMaybe Any (Array.index expectedArgTys i)
                        Tuple actualTy actualCode =
                          if argCode == "" then
                            case Array.index argsArray i of
                              Just aExpr ->
                                let laterF = Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)
                                    aAlive = Set.union invariantTcoVars (Set.union alive laterF)
                                    aTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound aExpr
                                    aCode = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aAlive false aExpr
                                in Tuple aTy aCode
                              Nothing -> Tuple (argTypeAt i) argCode
                          else Tuple (argTypeAt i) argCode
                    in boxUnbox renames valueEnums globalClassFields modNameStr expTy actualTy actualCode
              in if hoInfo.isBorrowedDyn then
                   let argItems = Array.mapWithIndex (\i argCode ->
                         let bArg = resolveArg i argCode
                             bindNm = "__ho_arg_" <> show i
                         in case Map.lookup i hoInfo.hoParams, Array.index argsArray i of
                           Just sig, Just argExpr ->
                             let laterF = Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)
                                 aAlive = Set.union invariantTcoVars (Set.union alive laterF)
                                 res = emitHoClosureArg true 0 sig argExpr aAlive laterF bArg
                             in if res.isAlreadyRef then
                                  { decl: "", pass: res.code }
                                else
                                  { decl: "let " <> bindNm <> " = " <> res.code <> "; ", pass: "&" <> bindNm }
                           _, _ ->
                             { decl: "let " <> bindNm <> " = " <> bArg <> "; ", pass: bindNm }
                       ) argsCodeArray
                       allDecls = String.joinWith "" (map _.decl argItems)
                       allPasses = String.joinWith ", " (map _.pass argItems)
                       callBlock = if allDecls == "" then fullName <> "__ho(" <> allPasses <> ")" else "{ " <> allDecls <> fullName <> "__ho(" <> allPasses <> ") }"
                   in Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) callBlock)
                 else
                   let hoCallArgs = Array.mapWithIndex (\i argCode ->
                         let bArg = resolveArg i argCode
                         in case Map.lookup i hoInfo.hoParams, Array.index argsArray i of
                           Just sig, Just argExpr ->
                             let laterF = Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)
                                 aAlive = Set.union invariantTcoVars (Set.union alive laterF)
                             in (emitHoClosureArg false 0 sig argExpr aAlive laterF bArg).code
                           _, _ -> bArg
                       ) argsCodeArray
                   in Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fullName <> "__ho(" <> String.joinWith ", " hoCallArgs <> ")"))
        _ -> Nothing
    _, _ -> Nothing

tryEmitDirectUrecTopCall :: SpecialCallEnv -> Maybe String
tryEmitDirectUrecTopCall { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, targetUnboxed, mbLoop, aritiesMap, globalClassFields, bound, alive, fn, argsArray, argsCodeArray, argsFree, argTypeAt, isAnyTcoCall } =
  let m = Array.length argsArray
  in case targetUnboxed, directCallName modNameStr fn of
    Just (UnboxedRecord targetFs), Just fullName | not isAnyTcoCall -> do
      sp <- Map.lookup fullName reuseContext.unboxedRecStateFns
      guard (m == sp.arity && Array.length targetFs == Array.length sp.stateFields)
      guard (Array.all (\(Tuple (Tuple k _) f) -> k == f.prop) (Array.zip targetFs sp.stateFields))
      stArg <- Array.index argsArray sp.stateParamIdx
      stNm <- localVarName stArg
      rs <- Map.lookup stNm reuseContext.unboxedRecStateVars
      guard (rs.structName == sp.stateStructName)
      let fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
          expectedArgTys = extractAllArgTypes fnTy
          flatArgs = Array.concat $ Array.mapWithIndex (\i argExpr ->
            if i == sp.stateParamIdx then
              map (\f -> f.varName) rs.fields
            else if Set.member i sp.borrowedRefParamIdxs then
              case localVarName argExpr of
                Just nm -> [ if Set.member nm reuseContext.borrowedRefValVars then nm else "&" <> nm ]
                Nothing ->
                  let aAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                      raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aAlive false argExpr
                      aTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                  in [ "&(" <> boxUnbox renames valueEnums globalClassFields modNameStr Any aTy raw <> ")" ]
            else
              [ boxUnbox renames valueEnums globalClassFields modNameStr (fromMaybe Any (Array.index expectedArgTys i)) (argTypeAt i) (fromMaybe "" (Array.index argsCodeArray i)) ]
          ) argsArray
      pure (sp.urecName <> "(" <> String.joinWith ", " flatArgs <> ")")
    _, _ -> Nothing

tryEmitDirectTcoRecValCall :: SpecialCallEnv -> Maybe String
tryEmitDirectTcoRecValCall { renames, valueEnums, modNameStr, reuseContext, targetUnboxed, aritiesMap, globalClassFields, bound, fn, argsArray, argsCodeArray, argTypeAt, isAnyTcoCall } =
  let m = Array.length argsArray
  in case targetUnboxed, directCallName modNameStr fn of
    Just tk, Just fullName | not isAnyTcoCall -> do
      info <- Map.lookup fullName reuseContext.tcoRecValFns
      guard (m == info.arity)
      guard (case tk of
        UnboxedScalarDelta _ -> isJust info.deltaFields
        UnboxedClosedRecord targetSn -> isNothing info.deltaFields && info.structName == Just targetSn
        _ -> false)
      let fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
          expectedArgTys = extractAllArgTypes fnTy
          callArgs = Array.mapWithIndex (\i argExpr ->
            if i == info.recIdx then
              case localVarName argExpr of
                Just nm | not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.unboxedRecStateVars) && not (Map.member nm reuseContext.scalarizedRecExitVars) && not (Map.member nm reuseContext.directRecPtrVars) && codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Map.lookup nm bound)) == "crate::UnknownType" ->
                  if Set.member nm reuseContext.borrowedRefValVars then nm else "&" <> nm
                _ -> "&(" <> boxUnbox renames valueEnums globalClassFields modNameStr Any (argTypeAt i) (fromMaybe "" (Array.index argsCodeArray i)) <> ")"
            else boxUnbox renames valueEnums globalClassFields modNameStr (fromMaybe Any (Array.index expectedArgTys i)) (argTypeAt i) (fromMaybe "" (Array.index argsCodeArray i))
          ) argsArray
      pure (fullName <> "__rec_val(" <> String.joinWith ", " callArgs <> ")")
    _, _ -> Nothing
