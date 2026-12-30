-- | Linear string-keyed map key encoding, chained update loops, and fused leaf emitters.
module Purust.CodeGen.Map.EmitStringChain
  ( emitLinearStringMapStrKey
  , emitLinearStringMapChain
  , tryEmitFusedLetLeaf
  , emitLinearStringMapStandaloneLeaf
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Either (Either(..))
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)
import Purust.CodeGen.Types (EmitExprFn, FusedOptCall(..), LinearLoopMapKind(..), LinearStrMapOp(..), ReuseContext, UnboxedRetKind(..))
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, intSliceGetOptExpr, isArenaLocalVar, isArenaRcInVar)
import Purust.Opt.LoopVecOpt (onlyBorrowingArrayReads)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, freeVariables, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (allDirectRecPropsValid, eqPureKeyExpr, inferTypeExpr)
import Purust.CodeGen.Loop.Analysis (onlyBorrowedRefPropUses)
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch, extractFusedPeekLet, matchFusedOptCall, varUsesTagOrField)
import Purust.CodeGen.Map.Analysis (extractMapAlterOpt, unrollLinearStringMapChain)

emitLinearStringMapStrKey
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> { bind :: String, ref :: String }
emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound argAlive tag e =
  let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
      emitBox expectedTy =
        let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound argAlive false e
        in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
  in case stripCodegenWrappers e of
    NeutralExpr (Lit (LitString s)) -> { bind: "", ref: rustStrLiteral s }
    NeutralExpr (Local (Just (Ident n)) _) ->
      let nSan = sanitizeIdent n
          localTy = fromMaybe Any (Map.lookup nSan bound)
      in if Set.member nSan reuseContext.borrowedStrVars then { bind: "", ref: nSan }
         else if unwrapType localTy == String then { bind: "", ref: nSan <> ".as_str()" }
         else if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == "crate::UnknownType" then { bind: "", ref: nSan <> ".unwrap_string_ref()" }
         else { bind: "let __lsm_ks_" <> tag <> ": purust_core::PursString = " <> emitBox String <> "; ", ref: "__lsm_ks_" <> tag <> ".as_str()" }
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
      | Just bNm <- localVarName base
      , not (Map.member bNm reuseContext.stackListParams)
      , not (Map.member bNm reuseContext.unboxedVars)
      , Just bTy <- Map.lookup bNm bound ->
          let modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              baseEnumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
              enumName = arenaEnumForVar reuseContext.activeArena bNm baseEnumName
              cName = sanitizeIdent ctorName
              ctorFqn = modName <> "_" <> cName
              fieldTy = case Map.lookup ctorFqn aritiesMap of
                Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                Nothing -> Any
              fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
              bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
              isRc = bRepr == ("std::rc::Rc<" <> baseEnumName <> ">")
              isBorrowed = Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm
              isBorrowedRc = Set.member bNm reuseContext.borrowedRcAdtVars
              fExpr = if fieldRepr == "purust_core::PursString" || fieldRepr == "String" then "(&**__f)"
                      else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "__f.unwrap_string_ref()"
                      else ""
          in if fExpr /= "" && not (modName == "Data_Map_Internal" && tyNameStr == "Map") && lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx == EnumFieldDefault && (isRc || isBorrowed || isBorrowedRc) then
               let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                   baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
               in { bind: "", ref: "{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExpr <> ", _ => unreachable!() } }" }
             else { bind: "let __lsm_ks_" <> tag <> ": purust_core::PursString = " <> emitBox String <> "; ", ref: "__lsm_ks_" <> tag <> ".as_str()" }
    _ -> { bind: "let __lsm_ks_" <> tag <> ": purust_core::PursString = " <> emitBox String <> "; ", ref: "__lsm_ks_" <> tag <> ".as_str()" }

emitLinearStringMapChain
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> Set.Set String
  -> String
  -> String
  -> String
  -> NeutralExpr
  -> { prep :: String, apply :: String }
emitLinearStringMapChain emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive otherLmVars targetVar lmVar tag leafExpr =
  case unrollLinearStringMapChain currentMod reuseContext.localOrdKinds targetVar leafExpr of
    Nothing -> { prep: "", apply: "" }
    Just { ops: [] } -> { prep: "", apply: "" }
    Just { ops: [ LsmInsert key val ] } ->
      let embeddedAlter = case stripCodegenWrappers val of
            NeutralExpr (Let lkMbId lkLvl lkVal lkBody) ->
              let lkNm = case lkMbId of
                    Just (Ident s) -> sanitizeIdent s
                    Nothing -> "lvl_" <> show (unwrap lkLvl)
                  lkCall = case stripCodegenWrappers lkVal of
                    NeutralExpr (App lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn (NonEmptyArray.toArray lAs)
                    NeutralExpr (UncurriedApp lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn lAs
                    _ -> Nothing
              in case lkCall of
                Just (MapLookup lr)
                  | lr.keyKind == Just OrdString
                  , localVarName lr.map == Just targetVar
                  , eqPureKeyExpr lr.key key ->
                      let fVar = "__lsm_alt_" <> tag <> "_" <> lkNm
                      in case extractFusedPeekBranch lkNm fVar lkBody of
                        Just br
                          | not (Set.member targetVar (freeVariables br.justArm))
                          , not (Set.member targetVar (freeVariables br.nothingArm))
                          , Set.isEmpty (Set.intersection otherLmVars (Set.union (freeVariables br.justArm) (freeVariables br.nothingArm))) ->
                              let isIntMap = map _.kind (Map.lookup targetVar reuseContext.linearLoopMaps) == Just LinearStringIntMap
                                  fTy = if isIntMap then Int else Any
                                  alterFnNm = if isIntMap then "alter_str_copy" else "alter_str"
                                  jBound = Map.insert fVar fTy bound
                                  armFvs = Set.union (Set.delete fVar (freeVariables br.justArm)) (freeVariables br.nothingArm)
                                  kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.union alive armFvs) (tag <> "_a") key
                                  jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound (Set.delete fVar (Set.union alive armFvs)) false br.justArm
                                  jBox = boxUnbox renames valueEnums globalClassFields currentMod fTy (inferTypeExpr currentMod aritiesMap globalClassFields jBound br.justArm) jRaw
                                  nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive armFvs) false br.nothingArm
                                  nBox = boxUnbox renames valueEnums globalClassFields currentMod fTy (inferTypeExpr currentMod aritiesMap globalClassFields bound br.nothingArm) nRaw
                              in Just
                                { prep: kRes.bind
                                , apply: lmVar <> "." <> alterFnNm <> "(" <> kRes.ref <> ", |__lsm_opt| match __lsm_opt { std::option::Option::Some(mut " <> fVar <> ") => std::option::Option::Some(" <> jBox <> "), std::option::Option::None => std::option::Option::Some(" <> nBox <> ") }); "
                                }
                        _ -> Nothing
                _ -> Nothing
            _ -> Nothing
      in case embeddedAlter of
        Just r -> r
        Nothing ->
          let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.union alive (freeVariables val)) (tag <> "_0") key
              isIntMap = map _.kind (Map.lookup targetVar reuseContext.linearLoopMaps) == Just LinearStringIntMap
          in case Map.lookup targetVar reuseContext.linearMapScalarRec of
            Just sRec ->
              let vRec = emitExpr renames valueEnums currentMod allZeroArity (reuseContext { targetUnboxedRet = Just (UnboxedClosedRecord sRec.structName) }) Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables key)) false val
              in { prep: kRes.bind <> "let __lsm_v_" <> tag <> "_0: " <> sRec.structName <> " = " <> vRec <> "; "
                 , apply: lmVar <> ".insert_str(" <> kRes.ref <> ", __lsm_v_" <> tag <> "_0); "
                 }
            Nothing ->
              let vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables key)) false val
                  vTarget = if isIntMap then Int else Any
                  vRustTy = if isIntMap then "i64" else "crate::UnknownType"
                  vBox = boxUnbox renames valueEnums globalClassFields currentMod vTarget (inferTypeExpr currentMod aritiesMap globalClassFields bound val) vRaw
              in { prep: kRes.bind <> "let __lsm_v_" <> tag <> "_0: " <> vRustTy <> " = " <> vBox <> "; "
                 , apply: lmVar <> ".insert_str(" <> kRes.ref <> ", __lsm_v_" <> tag <> "_0); "
                 }
    Just { ops: [ LsmAlter key alterFn ] } ->
      case extractMapAlterOpt alterFn of
        Just optInfo ->
          let isIntMap = map _.kind (Map.lookup targetVar reuseContext.linearLoopMaps) == Just LinearStringIntMap
              fTy = if isIntMap then Int else Any
              alterFnNm = if isIntMap then "alter_str_copy" else "alter_str"
              someBound = Map.insert optInfo.fieldVar fTy bound
              armFvs = Set.union (fromMaybe Set.empty (map (Set.delete optInfo.fieldVar <<< freeVariables) optInfo.someArm)) (fromMaybe Set.empty (map freeVariables optInfo.noneArm))
              kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.union alive armFvs) (tag <> "_al") key
              emitArm armB mbE = case mbE of
                Nothing -> "std::option::Option::None"
                Just e ->
                  let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields armB (Set.delete optInfo.fieldVar (Set.union alive armFvs)) false e
                      ty = inferTypeExpr currentMod aritiesMap globalClassFields armB e
                  in "std::option::Option::Some(" <> boxUnbox renames valueEnums globalClassFields currentMod fTy ty raw <> ")"
          in { prep: kRes.bind
             , apply: lmVar <> "." <> alterFnNm <> "(" <> kRes.ref <> ", |__lsm_opt| match __lsm_opt { std::option::Option::Some(mut " <> optInfo.fieldVar <> ") => " <> emitArm someBound optInfo.someArm <> ", std::option::Option::None => " <> emitArm bound optInfo.noneArm <> " }); "
             }
        Nothing -> { prep: "", apply: "" }
    Just { ops: [ LsmInsertWith combine key val ] } ->
      let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables val, freeVariables combine ]) (tag <> "_iw") key
          vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables key, freeVariables combine ]) false val
          vBox = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound val) vRaw
          cCode = case directCallName currentMod combine of
            Just "Data_Semiring_intAdd" ->
              { bind: "", body: "crate::mk_int(((__lsm_old.unwrap_int() as i32).wrapping_add(__lsm_nw.unwrap_int() as i32)) as i64)" }
            _ ->
              let fRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.unions [ alive, freeVariables key, freeVariables val ]) false combine
                  fBox = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any, Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound combine) fRaw
              in { bind: "let __lsm_comb_" <> tag <> " = " <> fBox <> "; ", body: "__lsm_comb_" <> tag <> "(__lsm_old, __lsm_nw)" }
      in { prep: kRes.bind <> "let __lsm_v_" <> tag <> "_iw: crate::UnknownType = " <> vBox <> "; " <> cCode.bind
         , apply: lmVar <> ".alter_str(" <> kRes.ref <> ", |__lsm_opt| { let __lsm_nw = __lsm_v_" <> tag <> "_iw; match __lsm_opt { std::option::Option::Some(__lsm_old) => std::option::Option::Some(" <> cCode.body <> "), std::option::Option::None => std::option::Option::Some(__lsm_nw) } }); "
         }
    Just { ops } ->
      let opFrees = map (\op -> case op of
            LsmInsert k v -> Set.union (freeVariables k) (freeVariables v)
            LsmDelete k -> freeVariables k
            LsmAlter k f -> Set.union (freeVariables k) (freeVariables f)
            LsmInsertWith c k v -> Set.unions [ freeVariables c, freeVariables k, freeVariables v ]) ops
          allOpFvs = Array.foldl Set.union Set.empty opFrees
          emitted = Array.mapWithIndex (\i op ->
            let opAlive = Set.union alive allOpFvs
                t = tag <> "_" <> show i
            in case op of
              LsmInsert key val ->
                let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound opAlive t key
                    isIntMap = map _.kind (Map.lookup targetVar reuseContext.linearLoopMaps) == Just LinearStringIntMap
                in case Map.lookup targetVar reuseContext.linearMapScalarRec of
                  Just sRec ->
                    let vRec = emitExpr renames valueEnums currentMod allZeroArity (reuseContext { targetUnboxedRet = Just (UnboxedClosedRecord sRec.structName) }) Nothing aritiesMap globalClassFields bound opAlive false val
                    in { prep: kRes.bind <> "let __lsm_v_" <> t <> ": " <> sRec.structName <> " = " <> vRec <> "; "
                       , apply: lmVar <> ".insert_str(" <> kRes.ref <> ", __lsm_v_" <> t <> "); "
                       }
                  Nothing ->
                    let vRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound opAlive false val
                        vTarget = if isIntMap then Int else Any
                        vRustTy = if isIntMap then "i64" else "crate::UnknownType"
                        vBox = boxUnbox renames valueEnums globalClassFields currentMod vTarget (inferTypeExpr currentMod aritiesMap globalClassFields bound val) vRaw
                    in { prep: kRes.bind <> "let __lsm_v_" <> t <> ": " <> vRustTy <> " = " <> vBox <> "; "
                       , apply: lmVar <> ".insert_str(" <> kRes.ref <> ", __lsm_v_" <> t <> "); "
                       }
              LsmDelete key ->
                let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound opAlive t key
                in { prep: kRes.bind
                   , apply: lmVar <> ".remove(" <> kRes.ref <> "); "
                   }
              _ -> { prep: "", apply: "" }
          ) ops
      in { prep: String.joinWith "" (map _.prep emitted)
         , apply: String.joinWith "" (map _.apply emitted)
         }

tryEmitFusedLetLeaf
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Boolean
  -> (ReuseContext -> Map.Map String ExprType -> NeutralExpr -> String)
  -> Maybe String
tryEmitFusedLetLeaf emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound vAlive lName lVal lBody allowBorrowStr emitRest =
  let
    lkCall = case stripCodegenWrappers lVal of
      NeutralExpr (App lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn (NonEmptyArray.toArray lAs)
      NeutralExpr (UncurriedApp lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn lAs
      _ -> Nothing
    emitBranchLet bindPre optExpr fVar fVarTy pl =
      let jBound = Map.insert fVar fVarTy curBound
          jAlive = Set.union vAlive (freeVariables pl.rest)
          nAlive = Set.union vAlive (freeVariables pl.rest)
          jRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields jBound jAlive false pl.justVal
          nRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound nAlive false pl.nothingVal
          jTy = inferTypeExpr currentMod aritiesMap globalClassFields jBound pl.justVal
          nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
          letTy =
            if unwrapType jTy == unwrapType nTy then jTy
            else if unwrapType jTy == Any then nTy
            else if unwrapType nTy == Any then jTy
            else Any
          jCode = boxUnbox renames valueEnums globalClassFields currentMod letTy jTy jRaw
          nCode = boxUnbox renames valueEnums globalClassFields currentMod letTy nTy nRaw
          nextBound = Map.insert pl.letName letTy curBound
      in "{ " <> bindPre <> "let mut " <> pl.letName <> " = if let std::option::Option::Some(mut " <> fVar <> ") = " <> optExpr <> " { " <> jCode <> " } else { " <> nCode <> " }; " <> emitRest reuseContext nextBound pl.rest <> " }"
    mapLookupCase = case lkCall of
      Just (MapLookup lr)
        | Just mNm <- localVarName lr.map
        , Just lm <- Map.lookup mNm reuseContext.linearLoopMaps ->
            let fVar = "__purust_mlookup_" <> lName
            in case extractFusedPeekLet lName fVar lBody of
              Just pl
                | lm.kind == LinearStringMap && lr.keyKind == Just OrdString ->
                    let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound vAlive lName lr.key
                        getE = case Map.lookup mNm reuseContext.linearMapScalarRec of
                          Just sRec -> lm.varName <> ".get(" <> kRes.ref <> ").map(|__r| purust_core::" <> sRec.structName <> "::into_value(*__r))"
                          Nothing -> lm.varName <> ".get(" <> kRes.ref <> ").cloned()"
                    in Just (emitBranchLet kRes.bind getE fVar Any pl)
                | lm.kind == LinearStringIntMap && lr.keyKind == Just OrdString ->
                    let kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound vAlive lName lr.key
                    in Just (emitBranchLet kRes.bind (lm.varName <> ".get(" <> kRes.ref <> ").copied()") fVar Int pl)
                | lm.kind == LinearIntMap && lr.keyKind == Just OrdInt ->
                    let kRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound vAlive false lr.key
                        kCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound lr.key) kRaw
                    in Just (emitBranchLet "" (lm.varName <> ".get(&(" <> kCode <> ")).cloned()") fVar Any pl)
              _ -> Nothing
      _ -> Nothing
    optArrayIndexCase = case matchFusedOptCall currentMod lVal of
      Just (OptArrayIndex arrExpr idxExpr) ->
        let fVar = "__purust_opt_" <> lName
        in case extractFusedPeekLet lName fVar lBody of
          Just pl ->
            let idxRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound vAlive false idxExpr
                idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
            in case localVarName arrExpr >>= \aNm -> map (Tuple aNm) (Map.lookup aNm reuseContext.intArraySliceVars) of
              Just (Tuple aNm slVar) ->
                let optE = "{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> intSliceGetOptExpr reuseContext aNm slVar "__ia_i as usize" <> " } else { std::option::Option::None } }"
                in Just (emitBranchLet "" optE fVar Int pl)
              Nothing -> case localVarName arrExpr of
                Just aNm ->
                  let refE = if Set.member aNm reuseContext.borrowedRefValVars then aNm else "(&" <> aNm <> ")"
                      isUnboxedStrArr = Map.lookup aNm reuseContext.unboxedVars == Just UnboxedStrArray
                      mbBorrowStr = case stripCodegenWrappers pl.nothingVal of
                        NeutralExpr (Lit (LitString litStr))
                          | allowBorrowStr
                          , localVarName pl.justVal == Just fVar
                          , aNm /= pl.letName
                          , isUnboxedStrArr || (codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup aNm curBound)) == "crate::UnknownType"
                              && not (Set.member aNm reuseContext.borrowedRefValVars)
                              && not (Map.member aNm reuseContext.unboxedVars))
                          , onlyBorrowingArrayReads currentMod aNm pl.rest
                          , strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing pl.letName pl.rest ->
                              let cowVar = "__purust_cow_" <> pl.letName
                                  nextBound = Map.insert pl.letName String curBound
                                  nextAscii =
                                    if isUnboxedStrArr then
                                      Map.insert pl.letName ("(" <> aNm <> ".is_ascii() && " <> rustStrLiteral litStr <> ".is_ascii())") reuseContext.knownAsciiStrVars
                                    else Map.delete pl.letName reuseContext.knownAsciiStrVars
                                  nextReuse = reuseContext
                                    { borrowedStrVars = Set.insert pl.letName reuseContext.borrowedStrVars
                                    , stackStrVars = Set.delete pl.letName reuseContext.stackStrVars
                                    , knownAsciiStrVars = nextAscii
                                    }
                              in if isUnboxedStrArr then
                                   Just ("{ let mut " <> pl.letName <> ": &str = " <> aNm <> ".get_str(" <> idxCode <> ").unwrap_or(" <> rustStrLiteral litStr <> "); " <> emitRest nextReuse nextBound pl.rest <> " }")
                                 else
                                   Just ("{ let " <> cowVar <> " = " <> refE <> ".array_get_str_cow(" <> idxCode <> "); let mut " <> pl.letName <> ": &str = " <> cowVar <> ".as_deref().unwrap_or(" <> rustStrLiteral litStr <> "); " <> emitRest nextReuse nextBound pl.rest <> " }")
                        _ -> Nothing
                  in case mbBorrowStr of
                    Just bsCode -> Just bsCode
                    Nothing -> Just (emitBranchLet "" (refE <> ".array_get_opt(" <> idxCode <> ")") fVar Any pl)
                Nothing ->
                  let arrRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union vAlive (freeVariables idxExpr)) false arrExpr
                  in Just (emitBranchLet "" ("(&(" <> arrRaw <> ")).array_get_opt(" <> idxCode <> ")") fVar Any pl)
          Nothing -> Nothing
      _ -> Nothing
  in case mapLookupCase of
    Just r -> Just r
    Nothing -> optArrayIndexCase

emitLinearStringMapStandaloneLeaf
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> String
  -> NeutralExpr
  -> String
emitLinearStringMapStandaloneLeaf emitExpr renames valueEnums currentMod allZeroArity initReuseContext aritiesMap globalClassFields = go initReuseContext
  where
  go reuseContext curBound curAlive targetVar lmVar e = case stripCodegenWrappers e of
    NeutralExpr (Fail _) -> "unreachable!();"
    NeutralExpr (Branch pairs def) ->
      let pArr = NonEmptyArray.toArray pairs
          emitB idx = case Array.index pArr idx of
            Nothing -> go reuseContext curBound curAlive targetVar lmVar def
            Just (Pair cond arm) ->
              let restFvs = Set.union (freeVariables arm) (Set.union (freeVariables def) (Array.foldl (\a (Pair c2 b2) -> Set.union a (Set.union (freeVariables c2) (freeVariables b2))) Set.empty (Array.drop (idx + 1) pArr)))
                  cAlive = Set.insert targetVar (Set.union curAlive restFvs)
                  cRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound cAlive false cond
                  cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields curBound cond) cRaw
              in "if " <> cCode <> " { " <> go reuseContext curBound curAlive targetVar lmVar arm <> " } else { " <> emitB (idx + 1) <> " }"
      in emitB 0
    NeutralExpr (Let lId lLvl lVal lBody) ->
      let lName = case lId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lLvl)
          -- Fuse `let m = Map.lookup k acc in case m of Just v -> insert k j acc / delete k acc / acc; Nothing -> insert k n acc / acc`
          -- into a single in-place `alter_str` call (zero key alloc + Perceus refcount-1 record reuse!).
          lkCall = case stripCodegenWrappers lVal of
            NeutralExpr (App lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn (NonEmptyArray.toArray lAs)
            NeutralExpr (UncurriedApp lFn lAs) -> MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds true true lFn lAs
            _ -> Nothing
          fusedAlter = case lkCall of
            Just (MapLookup lr)
              | lr.keyKind == Just OrdString
              , localVarName lr.map == Just targetVar ->
                  let fVar = "__purust_mlookup_" <> lName
                      matchSameKeyArm armExpr = case stripCodegenWrappers armExpr of
                        NeutralExpr (Local _ _) | localVarName armExpr == Just targetVar -> Just (Right unit)
                        _ -> case unrollLinearStringMapChain currentMod reuseContext.localOrdKinds targetVar armExpr of
                          Just { ops: [ LsmInsert k2 v2 ] }
                            | eqPureKeyExpr k2 lr.key && not (Set.member targetVar (freeVariables v2)) ->
                                Just (Left (Just v2))
                          Just { ops: [ LsmDelete k2 ] }
                            | eqPureKeyExpr k2 lr.key ->
                                Just (Left Nothing)
                          _ -> Nothing
                  in case extractFusedPeekBranch lName fVar lBody of
                    Just br -> do
                      jAct <- matchSameKeyArm br.justArm
                      nAct <- matchSameKeyArm br.nothingArm
                      let armFvs = Set.union (Set.delete fVar (freeVariables br.justArm)) (freeVariables br.nothingArm)
                          kRes = emitLinearStringMapStrKey emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound (Set.union curAlive armFvs) lName lr.key
                          jValTy =
                            let stripFA (ForAll _ inner) = stripFA inner
                                stripFA t = t
                                fromMapTy mt = case stripFA mt of
                                  ADT "Map" _ [ _, vt ] -> vt
                                  CoreFn.TypeApp f [ _, vt ] -> case unwrapType f of
                                    ADT "Map" _ _ -> vt
                                    _ -> Any
                                  CoreFn.TypeApp f [ vt ] -> case stripFA f of
                                    CoreFn.TypeApp g _ -> case unwrapType g of
                                      ADT "Map" _ _ -> vt
                                      _ -> Any
                                    _ -> Any
                                  _ -> Any
                                fromMaybeTy mt = case stripFA mt of
                                  ADT "Maybe" _ [ vt ] -> vt
                                  CoreFn.TypeApp f [ vt ] -> case unwrapType f of
                                    ADT "Maybe" _ _ -> vt
                                    _ -> Any
                                  _ -> Any
                                fromFnTypeApps = case stripCodegenWrappers lVal of
                                  NeutralExpr (App lFn _) -> goTA lFn
                                  NeutralExpr (UncurriedApp lFn _) -> goTA lFn
                                  _ -> Any
                                  where
                                  goTA e0 = case e0 of
                                    NeutralExpr (Typed _ inner) -> goTA inner
                                    NeutralExpr (Syn.TypeApp _ vt) -> vt
                                    _ -> Any
                                t0 = fromMaybe Any (map fromMapTy (Map.lookup targetVar curBound))
                                t1 = if unwrapType t0 /= Any then t0 else fromMaybeTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal)
                                t2 = if unwrapType t1 /= Any then t1 else fromFnTypeApps
                                t3 = if unwrapType t2 /= Any then t2
                                     else case nAct of
                                       Left (Just nE) ->
                                         let nt = inferTypeExpr currentMod aritiesMap globalClassFields curBound nE
                                         in if isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes nt) then nt else Any
                                       _ -> case jAct of
                                         Left (Just jE) ->
                                           let jt = inferTypeExpr currentMod aritiesMap globalClassFields curBound jE
                                           in if isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes jt) then jt else Any
                                         _ -> Any
                            in t3
                          jClosedRecTy =
                            if isJust (closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes jValTy)
                            then jValTy
                            else Any
                          jBoundScalar = Map.insert fVar jValTy curBound
                          jBoundBoxed = Map.insert fVar jClosedRecTy curBound
                          jReuseBoxed =
                            if unwrapType jValTy /= Any && unwrapType jClosedRecTy == Any
                            then reuseContext { knownValPayloadTys = Map.insert fVar jValTy reuseContext.knownValPayloadTys }
                            else reuseContext
                      case Map.lookup targetVar reuseContext.linearMapScalarRec of
                        Just sRec ->
                          let unboxCtx = reuseContext { targetUnboxedRet = Just (UnboxedClosedRecord sRec.structName) }
                              jCode = case jAct of
                                Right _ -> "std::option::Option::Some(" <> fVar <> ")"
                                Left Nothing -> "std::option::Option::None"
                                Left (Just vE) ->
                                  let canDirect = onlyBorrowedRefPropUses fVar vE && allDirectRecPropsValid fVar sRec.fieldSet vE
                                      jReuse = if canDirect then unboxCtx { directRecPtrVars = Map.insert fVar { structName: sRec.structName, fieldSet: sRec.fieldSet, ptrVar: "__lsm_rv", isMut: false, stSlot: Nothing } unboxCtx.directRecPtrVars } else unboxCtx
                                      jRecCode = emitExpr renames valueEnums currentMod allZeroArity jReuse Nothing aritiesMap globalClassFields jBoundScalar (Set.delete fVar (Set.union curAlive armFvs)) false vE
                                  in if canDirect then
                                       "std::option::Option::Some({ let __lsm_rv = &" <> fVar <> "; " <> jRecCode <> " })"
                                     else
                                       "std::option::Option::Some({ let mut " <> fVar <> " = purust_core::" <> sRec.structName <> "::into_value(" <> fVar <> "); " <> jRecCode <> " })"
                              nCode = case nAct of
                                Right _ -> "std::option::Option::None"
                                Left Nothing -> "std::option::Option::None"
                                Left (Just vE) ->
                                  let nRecCode = emitExpr renames valueEnums currentMod allZeroArity unboxCtx Nothing aritiesMap globalClassFields curBound (Set.union curAlive armFvs) false vE
                                  in "std::option::Option::Some(" <> nRecCode <> ")"
                          in pure ("{ " <> kRes.bind <> lmVar <> ".alter_str_copy(" <> kRes.ref <> ", |__lsm_opt| match __lsm_opt { std::option::Option::Some(mut " <> fVar <> ") => " <> jCode <> ", std::option::Option::None => " <> nCode <> " }); }")
                        Nothing ->
                          let jCode = case jAct of
                                Right _ -> "std::option::Option::Some(" <> fVar <> ")"
                                Left Nothing -> "std::option::Option::None"
                                Left (Just vE) ->
                                  let raw = emitExpr renames valueEnums currentMod allZeroArity jReuseBoxed Nothing aritiesMap globalClassFields jBoundBoxed (Set.delete fVar (Set.union curAlive armFvs)) false vE
                                      box = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields jBoundBoxed vE) raw
                                  in "std::option::Option::Some(" <> box <> ")"
                              nCode = case nAct of
                                Right _ -> "std::option::Option::None"
                                Left Nothing -> "std::option::Option::None"
                                Left (Just vE) ->
                                  let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive armFvs) false vE
                                      box = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound vE) raw
                                  in "std::option::Option::Some(" <> box <> ")"
                          in pure ("{ " <> kRes.bind <> lmVar <> ".alter_str(" <> kRes.ref <> ", |__lsm_opt| match __lsm_opt { std::option::Option::Some(mut " <> fVar <> ") => " <> jCode <> ", std::option::Option::None => " <> nCode <> " }); }")
                    Nothing -> Nothing
            _ -> Nothing
      in case fusedAlter of
        Just fc -> fc
        Nothing ->
          let vAlive = Set.insert targetVar (Set.union curAlive (freeVariables lBody))
          in case tryEmitFusedLetLeaf emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound vAlive lName lVal lBody true (\nr nb b -> go nr nb curAlive targetVar lmVar b) of
            Just fused -> fused
            Nothing ->
              let mbUnbMaybeStr = case matchFusedOptCall currentMod lVal of
                    Just (OptArrayIndex arrExpr idxExpr)
                      | Just arrNm <- localVarName arrExpr
                      , arrNm /= lName
                      , Map.lookup arrNm reuseContext.unboxedVars == Just UnboxedStrArray
                      , Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap
                      , varUsesTagOrField lName lBody ->
                          let idxRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.insert arrNm vAlive) false idxExpr
                              idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                          in Just (arrNm <> ".get_str(" <> idxCode <> ")")
                    _ -> Nothing
                  mbUnbStr = case stripCodegenWrappers lVal of
                    NeutralExpr (App f as)
                      | Just fnNm <- directCallName currentMod f
                      , Map.lookup fnNm reuseContext.unboxedRetFns == Just UnboxedStrArray
                      , Just fnTy <- Map.lookup fnNm aritiesMap
                      , NonEmptyArray.length as == Array.length (extractAllArgTypes fnTy)
                      , onlyBorrowingArrayReads currentMod lName lBody -> true
                    _ -> false
                  vReuse = if mbUnbStr then reuseContext { targetUnboxedRet = Just UnboxedStrArray } else reuseContext
                  vRaw = case mbUnbMaybeStr of
                    Just optStrCode -> optStrCode
                    Nothing -> emitExpr renames valueEnums currentMod allZeroArity vReuse Nothing aritiesMap globalClassFields curBound vAlive false lVal
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound lVal
                  nextBound = Map.insert lName vTy curBound
                  nextUnboxed = case mbUnbMaybeStr of
                    Just _ -> Map.insert lName UnboxedMaybeStrRef reuseContext.unboxedVars
                    Nothing -> if mbUnbStr then Map.insert lName UnboxedStrArray reuseContext.unboxedVars else Map.delete lName reuseContext.unboxedVars
                  nextReuse = reuseContext
                    { borrowedStrVars = Set.delete lName reuseContext.borrowedStrVars
                    , stackStrVars = Set.delete lName reuseContext.stackStrVars
                    , unboxedVars = nextUnboxed
                    }
              in "{ let mut " <> lName <> " = " <> vRaw <> "; " <> go nextReuse nextBound curAlive targetVar lmVar lBody <> " }"
    _ ->
      let res = emitLinearStringMapChain emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields curBound curAlive Set.empty targetVar lmVar "st" e
      in if res.prep == "" && res.apply == "" then "" else "{ " <> res.prep <> res.apply <> "}"

-- | Fuse `let r = foldl step { f1, f2, ... } arr in cont(r.f1, r.f2, ...)` so the
-- | scalarized record accumulator variables feed directly into `cont` without
-- | allocating and immediately dropping an intermediate `PerceusPtr<Record>`.
