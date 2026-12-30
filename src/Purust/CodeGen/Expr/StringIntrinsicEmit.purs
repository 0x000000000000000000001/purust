-- | String CodeUnits, CodePoints, Regex, and ASCII case intrinsic emission.
module Purust.CodeGen.Expr.StringIntrinsicEmit
  ( emitStringIntrinsicCall
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (EmitExprFn, FusedOptCall(..), LoopContext, ReuseContext, UnboxedRetKind(..), WorklistSlotKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Analysis (argLoopContext, extractFusedPeekBranch, matchFusedOptCall)
import Purust.CodeGen.Loop.Analysis (isBorrowableLocal)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, canBorrowLocalExpr, isDirectValueLocal)
import Purust.CodeGen.Expr.AbsEmit (tryEmitAdaptedAbs)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

emitStringIntrinsicCall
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
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitStringIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    rePrefix = if currentMod == "Data_String_Regex" then "crate::" else "Purs_Data_String_Regex::"
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    reTy = ADT "Regex" [ "Data", "String", "Regex", "Regex" ] []
    reRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false reTy
    maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    emitBoxed expectedTy argAlive e =
      let raw = emitExpr renames valueEnums currentMod allZeroArity (if reuseContext.targetCowStr then reuseContext { targetCowStr = false } else reuseContext) (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false e
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound e
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
    reInnerType = if currentMod == "Data_String_Regex" then "crate::Regex" else "Purs_Data_String_Regex::Regex"
    emitBorrowedRegex tag argAlive e = case localVarName e of
      Just nm ->
        let nmRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup nm bound))
        in if nmRepr == reRustRepr then Tuple "" (nm <> ".as_ref()")
           else if nmRepr == "crate::UnknownType" then Tuple "" ("(" <> nm <> ").unwrap_class::<" <> reInnerType <> ">()")
           else Tuple ("let " <> tag <> " = " <> emitBoxed reTy argAlive e <> "; ") (tag <> ".as_ref()")
      Nothing -> Tuple ("let " <> tag <> " = " <> emitBoxed reTy argAlive e <> "; ") (tag <> ".as_ref()")
    emitBorrowedStr tag argAlive e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
      _ -> case localVarName e of
        Just nm | Set.member nm reuseContext.borrowedStrVars -> Tuple "" nm
        Just nm -> case map unwrapType (Map.lookup nm bound) of
          Just String -> Tuple "" (nm <> ".as_str()")
          Just Any -> Tuple "" (nm <> ".unwrap_string_ref()")
          _ -> Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
        Nothing ->
          let ty = inferTypeExpr currentMod aritiesMap globalClassFields bound e
          in if unwrapType ty == String then
               Tuple ("let " <> tag <> " = " <> emitBoxed String argAlive e <> "; ") (tag <> ".as_str()")
             else
               Tuple ("let " <> tag <> " = " <> emitBoxed Any argAlive e <> "; ") (tag <> ".unwrap_string_ref()")
    isDirectPursStrLocal nm =
      not (Set.member nm reuseContext.borrowedStrVars)
        && not (Set.member nm reuseContext.stackStrVars)
        && not (Map.member nm reuseContext.packedStr7Vars)
        && not (Set.member nm reuseContext.stackStrAccParams)
        && not (Map.member nm reuseContext.unboxedVars)
        && map unwrapType (Map.lookup nm bound) == Just String
    isDirectValLocal nm =
      isDirectValueLocal reuseContext nm
        && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup nm bound) == Just "crate::UnknownType"
    emitBorrowedStrAscii tag argAlive e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitString s)) ->
        let lit = rustStrLiteral s
        in { bind: "", ref: lit, ascii: lit <> ".is_ascii()" }
      _ -> case localVarName e of
        Just nm | Set.member nm reuseContext.borrowedStrVars ->
          { bind: "", ref: nm, ascii: fromMaybe (nm <> ".is_ascii()") (Map.lookup nm reuseContext.knownAsciiStrVars) }
        Just nm | Set.member nm reuseContext.stackStrVars ->
          { bind: "", ref: nm <> ".as_str()", ascii: nm <> ".is_ascii()" }
        Just nm | isDirectPursStrLocal nm ->
          { bind: "", ref: nm <> ".as_str()", ascii: fromMaybe ("(" <> nm <> ").is_ascii_fast()") (Map.lookup nm reuseContext.knownAsciiStrVars) }
        Just nm | isDirectValLocal nm ->
          let vRef = borrowValueLocalExpr reuseContext nm
          in { bind: "", ref: "(" <> vRef <> ").unwrap_string_ref()", ascii: fromMaybe ("(" <> vRef <> ").str_is_ascii_fast()") (Map.lookup nm reuseContext.knownAsciiStrVars) }
        _ ->
          { bind: "let " <> tag <> ": purust_core::PursString = " <> emitBoxed String argAlive e <> "; ", ref: tag <> ".as_str()", ascii: tag <> ".is_ascii_fast()" }
    emitBorrowedVal tag argAlive e = case localVarName e of
      Just nm | isDirectValLocal nm -> Tuple "" (borrowValueLocalExpr reuseContext nm)
      _ -> Tuple ("let " <> tag <> ": crate::UnknownType = " <> emitBoxed Any argAlive e <> "; ") ("&" <> tag)
    matchSliceCall e = case stripCodegenWrappers e of
      NeutralExpr (App sf sArgs)
        | fnm <- directCallName currentMod sf
        , fnm == Just "Data_Array_slice" || fnm == Just "Data_Array_sliceImpl"
        , [ s0, s1, src ] <- NonEmptyArray.toArray sArgs -> Just { s0, s1, src }
      NeutralExpr (UncurriedApp sf [ s0, s1, src ])
        | directCallName currentMod sf == Just "Data_Array_sliceImpl" -> Just { s0, s1, src }
      _ -> Nothing
    emitFromCodePointArr arrArg = case localVarName arrArg >>= \fnm -> Map.lookup fnm reuseContext.cpBuilderFrozenVars of
      Just cpVar ->
        boxUnbox renames valueEnums globalClassFields currentMod appTy String ("(" <> cpVar <> ").finish()")
      Nothing -> case matchSliceCall arrArg of
        Just sl ->
          let s0Code = emitBoxed Int (Set.unions [ alive, freeVariables sl.s1, freeVariables sl.src ]) sl.s0
              s1Code = emitBoxed Int (Set.union alive (freeVariables sl.src)) sl.s1
              exprCode = case localVarName sl.src >>= \nm -> if Set.member nm reuseContext.polyIntSliceVars then Nothing else map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars) of
                Just (Tuple nm sv) ->
                  let fnNm = if Set.member nm reuseContext.byteSliceVars then "purust_from_code_point_u8_slice" else if Set.member nm reuseContext.int32SliceVars then "purust_from_code_point_i32_slice" else "purust_from_code_point_i64_slice"
                  in "{ let __fcp_len: i64 = " <> sv <> ".len() as i64; let __fcp_s0: i64 = " <> s0Code <> "; let __fcp_e0: i64 = " <> s1Code <> "; let __fcp_s = (if __fcp_s0 < 0 { (__fcp_len + __fcp_s0).max(0) } else { __fcp_s0.min(__fcp_len) }) as usize; let __fcp_e = (if __fcp_e0 < 0 { (__fcp_len + __fcp_e0).max(0) } else { __fcp_e0.min(__fcp_len) }) as usize; if __fcp_s >= __fcp_e { purust_core::PursString::EMPTY } else { purust_core::" <> fnNm <> "(&" <> sv <> "[__fcp_s..__fcp_e]) } }"
                Nothing ->
                  let Tuple srcBind srcRef = emitBorrowedVal "__fcp_src" alive sl.src
                  in "{ let __fcp_s: i64 = " <> s0Code <> "; let __fcp_e: i64 = " <> s1Code <> "; " <> srcBind <> "purust_core::purust_from_code_point_array_slice(" <> srcRef <> ", __fcp_s, __fcp_e) }"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy String exprCode
        Nothing -> case localVarName arrArg >>= \nm -> if Set.member nm reuseContext.polyIntSliceVars then Nothing else map (Tuple nm) (Map.lookup nm reuseContext.intArraySliceVars) of
          Just (Tuple nm sv) ->
            let fnNm = if Set.member nm reuseContext.byteSliceVars then "purust_from_code_point_u8_slice" else if Set.member nm reuseContext.int32SliceVars then "purust_from_code_point_i32_slice" else "purust_from_code_point_i64_slice"
            in boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::" <> fnNm <> "(" <> sv <> ")")
          Nothing ->
            let Tuple aBind aRef = emitBorrowedVal "__fcp_arr" alive arrArg
                call = "purust_core::purust_from_code_point_array(" <> aRef <> ")"
                exprCode = if String.null aBind then call else "{ " <> aBind <> call <> " }"
            in boxUnbox renames valueEnums globalClassFields currentMod appTy String exprCode
    emitToCodePointArr sArg =
      let exprCode = case stripCodegenWrappers sArg of
            NeutralExpr (Lit (LitString s)) ->
              let lit = rustStrLiteral s
              in "purust_core::purust_str_to_code_point_array(" <> lit <> ", " <> lit <> ".is_ascii())"
            _ -> case localVarName sArg of
              Just nm | Set.member nm reuseContext.borrowedStrVars ->
                let asc = fromMaybe (nm <> ".is_ascii()") (Map.lookup nm reuseContext.knownAsciiStrVars)
                in "purust_core::purust_str_to_code_point_array(" <> nm <> ", " <> asc <> ")"
              Just nm | Set.member nm reuseContext.stackStrVars ->
                "purust_core::purust_str_to_code_point_array(" <> nm <> ".as_str(), " <> nm <> ".is_ascii())"
              Just nm | isDirectPursStrLocal nm ->
                "purust_core::purust_to_code_point_array(&" <> nm <> ")"
              Just nm | isDirectValLocal nm ->
                let vRef = borrowValueLocalExpr reuseContext nm
                in "{ let __tcp_v = " <> vRef <> "; purust_core::purust_str_to_code_point_array(__tcp_v.unwrap_string_ref(), __tcp_v.str_is_ascii_fast()) }"
              _ ->
                "{ let __tcp_s: purust_core::PursString = " <> emitBoxed String alive sArg <> "; purust_core::purust_to_code_point_array(&__tcp_s) }"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any exprCode
  in case directCallName currentMod fn, argsArr of
    Just "Data_Enum_toCharCode", [ cArg ] ->
      case localVarName cArg of
        Just cNm | Set.member cNm reuseContext.knownAsciiCharVars ->
          Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(((" <> cNm <> " as u32) & 0x7F) as i64)"))
        _ ->
          let cCode = emitBoxed Char alive cArg
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(purust_core::purust_char_to_code_unit(" <> cCode <> ") as i64)"))
    Just "Data_String_CodeUnits_countPrefix", [ predArg, sArg ] ->
      let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
          predTy = Func [ Char ] Boolean
          predAlive = Set.union alive (freeVariables sArg)
          Tuple sBind sRef = emitBorrowedStr "__cp_s" alive sArg
          inlineCall = case directCallName currentMod predArg of
            Just fnName
              | Just fTy <- Map.lookup fnName aritiesMap
              , extractAllArgTypes fTy == [ Char ]
              , extractFinalRetType fTy == Boolean ->
                  Just ("{ " <> sBind <> "purust_core::purust_str_count_prefix(" <> sRef <> ", " <> fnName <> ") }")
            _ -> case extractDirectAbsParams 1 predArg of
              Just (Tuple [ cP ] pBody) ->
                let cBound = if cP /= "_" then Map.insert cP Char bound else bound
                    cReuse = if cP /= "_" then shadowReuseVars [ cP ] reuseContext else reuseContext
                    cOuterFree = Set.delete cP (freeVariables pBody)
                    cAlive = Set.delete cP (Set.union predAlive cOuterFree)
                    cPat = if cP == "_" then "_cp_c: char" else "mut " <> cP <> ": char"
                    pRaw = emitExpr renames valueEnums currentMod allZeroArity cReuse Nothing aritiesMap globalClassFields cBound cAlive false pBody
                    pCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields cBound pBody) pRaw
                in Just ("{ " <> sBind <> "purust_core::purust_str_count_prefix(" <> sRef <> ", |" <> cPat <> "| -> bool { " <> pCode <> " }) }")
              _ -> Nothing
          call = case inlineCall of
            Just ic -> ic
            Nothing ->
              let predCode = case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound predAlive predTy predArg of
                    Just adapted -> adapted
                    Nothing -> emitBoxed predTy predAlive predArg
              in "{ let __cp_pred = " <> predCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_countPrefix_ref(__cp_pred, " <> sRef <> ") }"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int call)
    Just "Data_String_CodeUnits_singleton", [ cArg ] ->
      let cCode = emitBoxed Char alive cArg
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::PursString::from_char(" <> cCode <> ")"))
    Just "Data_String_CodeUnits_drop", [ nArg, sArg ] ->
      let nCode = emitBoxed Int (Set.union alive (freeVariables sArg)) nArg
          sCode = emitBoxed String alive sArg
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("{ let __cu_n: i64 = " <> nCode <> "; (" <> sCode <> ").drop_cu(__cu_n) }"))
    Just "Data_String_CodeUnits_take", [ nArg, sArg ] ->
      let nCode = emitBoxed Int (Set.union alive (freeVariables sArg)) nArg
          sCode = emitBoxed String alive sArg
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("{ let __cu_n: i64 = " <> nCode <> "; (" <> sCode <> ").take_cu(__cu_n) }"))
    Just "Data_String_CodeUnits_slice", [ bArg, eArg, sArg ] ->
      let bAlive = Set.unions [ alive, freeVariables eArg, freeVariables sArg ]
          eAlive = Set.union alive (freeVariables sArg)
          bCode = emitBoxed Int bAlive bArg
          eCode = emitBoxed Int eAlive eArg
      in if reuseContext.targetCowStr then
           let cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
               Tuple sBind sRef = emitBorrowedStr "__sl_s" alive sArg
               av = fromMaybe "false" (localVarName sArg >>= \nm -> Map.lookup nm reuseContext.knownAsciiStrVars)
           in Just ("{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sBind <> cuPrefix <> "Data_String_CodeUnits_slice_cow_ascii(__sl_b, __sl_e, " <> sRef <> ", " <> av <> ") }")
         else case localVarName sArg of
           Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams), map unwrapType (Map.lookup nm bound) == Just String ->
             Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; (" <> nm <> ").slice_cu(__sl_b, __sl_e) }"))
           _ ->
             let sCode = emitBoxed String alive sArg
             in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; (" <> sCode <> ").slice_cu(__sl_b, __sl_e) }"))
    Just "Data_String_CodeUnits_fromCharArray", [ arrArg ] ->
      let matchMapToChar e =
            let matchMap mFn mArgs = case directCallName currentMod mFn, mArgs of
                  Just "Data_Functor_arrayMap", [ fArg, toCharE ] ->
                    case stripCodegenWrappers toCharE of
                      NeutralExpr (App tFn tArgs) | directCallName currentMod tFn == Just "Data_String_CodeUnits_toCharArray", [ sArg ] <- NonEmptyArray.toArray tArgs -> Just { fArg, sArg }
                      NeutralExpr (UncurriedApp tFn tArgs) | directCallName currentMod tFn == Just "Data_String_CodeUnits_toCharArray", [ sArg ] <- tArgs -> Just { fArg, sArg }
                      _ -> Nothing
                  _, _ -> Nothing
            in case stripCodegenWrappers e of
              NeutralExpr (App mFn mArgs) -> matchMap mFn (NonEmptyArray.toArray mArgs)
              NeutralExpr (UncurriedApp mFn mArgs) -> matchMap mFn mArgs
              _ -> Nothing
      in case matchMapToChar arrArg of
        Just { fArg, sArg } ->
          let Tuple sBind sRef = emitBorrowedStr "__fc_s_owned" (Set.union alive (freeVariables fArg)) sArg
              directCharFn = case directCallName currentMod fArg of
                Just fNm | Just fTy <- Map.lookup fNm aritiesMap ->
                  case extractAllArgTypes fTy, unwrapType (extractFinalRetType fTy) of
                    [ pTy ], Char | unwrapType pTy == Char -> Just fNm
                    _, _ -> Nothing
                _ -> Nothing
              loopExpr = case directCharFn of
                Just fNm ->
                  "{ " <> sBind <> "let __fc_s: &str = " <> sRef <> "; let mut __fc_out = String::with_capacity(__fc_s.len()); for __fc_c in __fc_s.chars() { __fc_out.push(" <> fNm <> "(__fc_c)); } purust_core::PursString::from_std_string(__fc_out) }"
                Nothing ->
                  let fTy = Func [ Char ] Char
                      fCode = case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive fTy fArg of
                        Just adapted -> adapted
                        Nothing -> emitBoxed fTy alive fArg
                  in "{ " <> sBind <> "let __fc_f = " <> fCode <> "; let __fc_s: &str = " <> sRef <> "; let mut __fc_out = String::with_capacity(__fc_s.len()); for __fc_c in __fc_s.chars() { __fc_out.push(__fc_f(__fc_c)); } purust_core::PursString::from_std_string(__fc_out) }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String loopExpr)
        Nothing -> Nothing
    Just "Data_String_Regex_test", [ rArg, sArg ] ->
      let Tuple rBind rRef = emitBorrowedRegex "__re_r" (Set.union alive (freeVariables sArg)) rArg
          call = case localVarName sArg of
            Just nm | not (Set.member nm reuseContext.borrowedStrVars), map unwrapType (Map.lookup nm bound) == Just String ->
              "{ " <> rBind <> rePrefix <> "Data_String_Regex_test_purs(" <> rRef <> ", &" <> nm <> ") }"
            _ ->
              let Tuple sBind sRef = emitBorrowedStr "__re_s" alive sArg
              in "{ " <> rBind <> sBind <> rePrefix <> "Data_String_Regex_test_ref(" <> rRef <> ", " <> sRef <> ") }"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean call)
    Just "Data_String_Regex_replace", [ rArg, repArg, sArg ] ->
      let Tuple rBind rRef = emitBorrowedRegex "__re_r" (Set.union alive (Set.union (freeVariables repArg) (freeVariables sArg))) rArg
          Tuple repBind repRef = emitBorrowedStr "__re_rep" (Set.union alive (freeVariables sArg)) repArg
          Tuple sBind sRef = emitBorrowedStr "__re_s" alive sArg
          call = "{ " <> rBind <> repBind <> sBind <> "purust_core::PursString::from_std_string(" <> rePrefix <> "Data_String_Regex_replace_ref(" <> rRef <> ", " <> repRef <> ", " <> sRef <> ")) }"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String call)
    Just "Data_String_Regex_match", [ rArg, sArg ] | Map.member "Data_Maybe_Just" aritiesMap ->
      let Tuple rBind rRef = emitBorrowedRegex "__re_r" (Set.union alive (freeVariables sArg)) rArg
          Tuple sBind sRef = emitBorrowedStr "__re_s" alive sArg
          call = "{ " <> rBind <> sBind <> rePrefix <> "Data_String_Regex__match_ref(purust_core::Func1::Static(" <> maybePrefix <> "Data_Maybe_Just), " <> maybePrefix <> "Maybe::__purust_ctor_Nothing(), " <> rRef <> ", " <> sRef <> ") }"
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy maybeTy call)
    Just "Data_String_Regex_replace_prime", [ rArg, cbArg, sArg ] | Map.member "Data_Maybe_Just" aritiesMap ->
      let Tuple rBind rRef = emitBorrowedRegex "__re_r" (Set.union alive (Set.union (freeVariables cbArg) (freeVariables sArg))) rArg
          cbTy = Func [ String, Any ] String
          cbAlive = Set.union alive (freeVariables sArg)
          Tuple sBind sRef = emitBorrowedStr "__re_s" alive sArg
          mbSlicesCall = case extractAbsParams 2 cbArg of
            Just (Tuple [ mRaw, gRaw ] cbBody) ->
              let mName = sanitizeIdent mRaw
                  gName = sanitizeIdent gRaw
                  identOf mbId lvl = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  isNothingCtor e = case stripCodegenWrappers e of
                    NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
                    _ -> directCallName currentMod e == Just "Data_Maybe_Nothing"
                  isIdentityMaybeBranch tmpNm rhs =
                    let fv = "__re_fv_" <> tmpNm
                    in case extractFusedPeekBranch tmpNm fv rhs of
                      Just br | localVarName br.justArm == Just fv && isNothingCtor br.nothingArm -> true
                      _ -> false
                  peelGroupLets acc e = case stripCodegenWrappers e of
                    NeutralExpr (Let tmpId tmpLvl tmpVal tmpBody)
                      | Just (OptArrayIndex arrE idxE) <- matchFusedOptCall currentMod tmpVal
                      , localVarName arrE == Just gName
                      , not (Set.member gName (freeVariables idxE)) ->
                          let tmpNm = identOf tmpId tmpLvl
                          in case stripCodegenWrappers tmpBody of
                            NeutralExpr (Let outId outLvl outVal outBody)
                              | not (Set.member tmpNm (freeVariables outBody))
                              , isIdentityMaybeBranch tmpNm outVal ->
                                  peelGroupLets (Array.snoc acc { name: identOf outId outLvl, idxExpr: idxE }) outBody
                            _ -> Tuple acc e
                    NeutralExpr (Let outId outLvl outVal outBody) ->
                      case stripCodegenWrappers outVal of
                        NeutralExpr (Let tmpId tmpLvl tmpVal tmpBody)
                          | Just (OptArrayIndex arrE idxE) <- matchFusedOptCall currentMod tmpVal
                          , localVarName arrE == Just gName
                          , not (Set.member gName (freeVariables idxE))
                          , isIdentityMaybeBranch (identOf tmpId tmpLvl) tmpBody ->
                              peelGroupLets (Array.snoc acc { name: identOf outId outLvl, idxExpr: idxE }) outBody
                        _ -> Tuple acc e
                    _ -> Tuple acc e
                  Tuple groupBinds innerBody = peelGroupLets [] cbBody
                  mOk = mName == "_" || (mName /= gName && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing mName innerBody)
                  gOk = gName == "_" || not (Set.member gName (freeVariables innerBody))
                  optNames = Set.fromFoldable (map _.name groupBinds)
                  matchIsTag varNm ctorNm cond = case stripCodegenWrappers cond of
                    NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident cn))) scrut))
                      | cn == ctorNm && localVarName scrut == Just varNm -> true
                    _ -> false
                  rewriteJustStr optVar strVar = goRw
                    where
                    strLocal = NeutralExpr (Typed String (NeutralExpr (Local (Just (Ident strVar)) (Level (-945)))))
                    goRw e@(NeutralExpr syn) = case stripCodegenWrappers e of
                      NeutralExpr (Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
                        | localVarName base == Just optVar -> Just strLocal
                      _ -> case syn of
                        Typed ty inner -> map (\i' -> NeutralExpr (Typed ty i')) (goRw inner)
                        Syn.TypeApp inner t -> map (\i' -> NeutralExpr (Syn.TypeApp i' t)) (goRw inner)
                        Local mbId lvl -> if identOf mbId lvl == optVar then Nothing else Just e
                        Var _ -> Just e
                        CtorDef _ _ _ _ -> Just e
                        PrimUndefined -> Just e
                        Fail _ -> Just e
                        Lit (LitArray xs) -> map (\xs' -> NeutralExpr (Lit (LitArray xs'))) (traverse goRw xs)
                        Lit (LitRecord ps) -> map (\ps' -> NeutralExpr (Lit (LitRecord ps'))) (traverse (\(Prop k v) -> map (Prop k) (goRw v)) ps)
                        Lit _ -> Just e
                        Accessor base acc -> map (\b' -> NeutralExpr (Accessor b' acc)) (goRw base)
                        Update base ps -> (\b' ps' -> NeutralExpr (Update b' ps')) <$> goRw base <*> traverse (\(Prop k v) -> map (Prop k) (goRw v)) ps
                        App f as -> (\f' as' -> NeutralExpr (App f' as')) <$> goRw f <*> traverse goRw as
                        UncurriedApp f as -> (\f' as' -> NeutralExpr (UncurriedApp f' as')) <$> goRw f <*> traverse goRw as
                        PrimOp (Op1 op1 a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) (goRw a)
                        PrimOp (Op2 op2 a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> goRw a <*> goRw b
                        CtorSaturated q ct tn cn fs -> map (\fs' -> NeutralExpr (CtorSaturated q ct tn cn fs')) (traverse (\(Tuple k v) -> map (Tuple k) (goRw v)) fs)
                        Branch pairs def -> (\ps' d' -> NeutralExpr (Branch ps' d')) <$> traverse (\(Pair c b) -> Pair <$> goRw c <*> goRw b) pairs <*> goRw def
                        Let mbId lvl v b ->
                          let nm = identOf mbId lvl
                          in if nm == optVar then map (\v' -> NeutralExpr (Let mbId lvl v' b)) (goRw v)
                             else (\v' b' -> NeutralExpr (Let mbId lvl v' b')) <$> goRw v <*> goRw b
                        _ -> if Set.member optVar (freeVariables e) then Nothing else Just e
                  emitPush curReuse curBound curAlive e = case stripCodegenWrappers e of
                    NeutralExpr (Lit (LitString s)) ->
                      if s == "" then Just "" else Just ("__re_out.push_str(" <> rustStrLiteral s <> ");")
                    NeutralExpr (PrimOp (Op2 OpStringAppend a b)) -> do
                      pa <- emitPush curReuse curBound (Set.union curAlive (freeVariables b)) a
                      pb <- emitPush curReuse curBound curAlive b
                      pure (pa <> " " <> pb)
                    NeutralExpr (Local mbId lvl)
                      | nm <- identOf mbId lvl
                      , Set.member nm curReuse.borrowedStrVars ->
                          Just ("__re_out.push_str(" <> nm <> ");")
                    NeutralExpr (Branch pairs def) ->
                      case NonEmptyArray.toArray pairs of
                        [ Pair c1 a1, Pair c2 a2 ]
                          | Just optVar <- Array.find (\ov ->
                              (matchIsTag ov "Nothing" c1 && matchIsTag ov "Just" c2)
                                || (matchIsTag ov "Just" c1 && matchIsTag ov "Nothing" c2)) (Array.fromFoldable optNames) ->
                              let Tuple justArm nothingArm = if matchIsTag optVar "Just" c1 then Tuple a1 a2 else Tuple a2 a1
                                  sv = "__re_g_" <> optVar
                              in if Set.member optVar (freeVariables nothingArm) || Set.member optVar (freeVariables def) then Nothing
                                 else do
                                   rwJust <- rewriteJustStr optVar sv justArm
                                   let justReuse = curReuse { borrowedStrVars = Set.insert sv curReuse.borrowedStrVars }
                                       justBound = Map.insert sv String curBound
                                   jp <- emitPush justReuse justBound curAlive rwJust
                                   np <- emitPush curReuse curBound curAlive nothingArm
                                   pure ("if let std::option::Option::Some(" <> sv <> ") = " <> optVar <> " { " <> jp <> " } else { " <> np <> " }")
                        _ ->
                          if not (Set.isEmpty (Set.intersection optNames (freeVariables e))) then Nothing
                          else
                            let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false e
                                ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound e
                                sCode = boxUnbox renames valueEnums globalClassFields currentMod String ty raw
                            in Just ("__re_out.push_str(&(" <> sCode <> "));")
                    _ ->
                      if not (Set.isEmpty (Set.intersection optNames (freeVariables e))) then Nothing
                      else
                        let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false e
                            ty = inferTypeExpr currentMod aritiesMap globalClassFields curBound e
                            sCode = boxUnbox renames valueEnums globalClassFields currentMod String ty raw
                        in Just ("__re_out.push_str(&(" <> sCode <> "));")
              in if not mOk || not gOk then Nothing
                 else
                   let baseReuse0 = reuseContext { borrowedStrVars = Set.delete gName (Set.delete mName reuseContext.borrowedStrVars), borrowedAdtVars = Set.delete gName (Set.delete mName reuseContext.borrowedAdtVars) }
                       cbReuse = if mName /= "_" then baseReuse0 { borrowedStrVars = Set.insert mName baseReuse0.borrowedStrVars } else baseReuse0
                       cbBound0 = if mName /= "_" then Map.insert mName String bound else bound
                       cbFree = Set.difference (freeVariables cbBody) (Set.fromFoldable [ mName, gName ])
                       cbInnerAlive = Set.union cbAlive cbFree
                       idxBinds = String.joinWith " " (map (\gb ->
                         let idxRaw = emitExpr renames valueEnums currentMod allZeroArity cbReuse Nothing aritiesMap globalClassFields cbBound0 cbInnerAlive false gb.idxExpr
                             idxTy = inferTypeExpr currentMod aritiesMap globalClassFields cbBound0 gb.idxExpr
                             idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int idxTy idxRaw
                         in "let " <> gb.name <> ": std::option::Option<&str> = { let __re_i: i64 = " <> idxCode <> "; if __re_i >= 0 { __re_groups.get(__re_i as usize).copied().flatten() } else { std::option::Option::None } };"
                       ) groupBinds)
                       mParamDecl = if mName == "_" then "_: &str" else mName <> ": &str"
                   in map (\pushCode ->
                        "{ " <> rBind <> sBind <> "purust_core::PursString::from_std_string(" <> rePrefix <> "Data_String_Regex_replaceBy_slices_ref(" <> rRef <> ", " <> sRef <> ", |" <> mParamDecl <> ", __re_groups: &[std::option::Option<&str>], __re_out: &mut String| { " <> idxBinds <> " " <> pushCode <> " })) }"
                      ) (emitPush cbReuse cbBound0 cbInnerAlive innerBody)
            _ -> Nothing
      in case mbSlicesCall of
        Just slicesCall -> Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String slicesCall)
        Nothing ->
          let cbCode = case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound cbAlive cbTy cbArg of
                Just adapted -> adapted
                Nothing -> emitBoxed cbTy cbAlive cbArg
              call = "{ " <> rBind <> "let __re_cb = " <> cbCode <> "; " <> sBind <> "purust_core::PursString::from_std_string(" <> rePrefix <> "Data_String_Regex__replaceBy_ref(purust_core::Func1::Static(" <> maybePrefix <> "Data_Maybe_Just), " <> maybePrefix <> "Maybe::__purust_ctor_Nothing(), " <> rRef <> ", purust_core::Func2::Shared(std::rc::Rc::new(move |__m: String, __g: crate::UnknownType| -> String { (__re_cb).invoke(purust_core::PursString::from_std_string(__m), __g).into_std_string() })), " <> sRef <> ")) }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String call)
    Just "Data_Show_showNumberImpl", [ numArg ] ->
      let nCode = emitBoxed Number alive numArg
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::purust_show_number_purs_string(" <> nCode <> ")"))
    Just "Data_Show_showIntImpl", [ intArg ] ->
      let iCode = emitBoxed Int alive intArg
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::purust_show_int_purs_string(" <> iCode <> ")"))
    Just "Data_String_CodeUnits_length", [ sArg ] ->
      case stripCodegenWrappers sArg of
        NeutralExpr (App innerFn innerArgs)
          | directCallName currentMod innerFn == Just "Data_Show_showNumberImpl"
          , [ numArg ] <- NonEmptyArray.toArray innerArgs ->
              let nCode = emitBoxed Number alive numArg
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("purust_core::purust_show_number_len(" <> nCode <> ")"))
          | directCallName currentMod innerFn == Just "Data_Show_showIntImpl"
          , [ intArg ] <- NonEmptyArray.toArray innerArgs ->
              let iCode = emitBoxed Int alive intArg
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("purust_core::purust_show_int_len(" <> iCode <> ")"))
        NeutralExpr (Local mbId lvl) ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
              sTy = fromMaybe Any (Map.lookup nm bound)
              sRepr = codegenExprTypeWithValueEnums valueEnums currentMod false sTy
          in if Set.member nm reuseContext.borrowedStrVars then
               let lenCode = case Map.lookup nm reuseContext.knownAsciiStrVars of
                     Just asciiFlag -> "(if " <> asciiFlag <> " { " <> nm <> ".len() as i64 } else { purust_core::str_cu_length(" <> nm <> ") })"
                     Nothing -> "purust_core::str_cu_length(" <> nm <> ")"
               in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int lenCode)
             else if sRepr == "purust_core::PursString" || sRepr == "String" then
               let lenCode = case Map.lookup nm reuseContext.knownAsciiStrVars of
                     Just asciiFlag -> "(if " <> asciiFlag <> " { " <> nm <> ".len() as i64 } else { (" <> nm <> ").cu_len() })"
                     Nothing -> "(" <> nm <> ").cu_len()"
               in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int lenCode)
             else if sRepr == "crate::UnknownType" || sRepr == "purust_core::Value" then
               let method = if Set.member nm alive || Set.member nm reuseContext.borrowedRefValVars then "str_cu_length" else "into_str_cu_length"
               in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> nm <> ")." <> method <> "()"))
             else Nothing
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx)) ->
          case localVarName base >>= \bNm -> Map.lookup bNm reuseContext.unboxedTupleElemVars of
            Just wlEl | fieldIdx == 0 && wlEl.fstKind == WlString ->
              Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("purust_core::str_cu_length((" <> wlEl.fstVar <> ").as_str())"))
            Just wlEl | fieldIdx == 1 && wlEl.sndKind == WlString ->
              Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("purust_core::str_cu_length((" <> wlEl.sndVar <> ").as_str())"))
            Just _ -> Nothing
            Nothing ->
              let modName = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                  cName = sanitizeIdent ctorName
                  matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref f" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
                  ctorFqn = modName <> "_" <> cName
                  fieldTy = case Map.lookup ctorFqn aritiesMap of
                    Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                    Nothing -> Any
                  fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                  lenExpr = if lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields modName tyNameStr ctorName fieldIdx /= EnumFieldDefault then ""
                            else if fieldRepr == "purust_core::PursString" || fieldRepr == "String" then "f.cu_len()"
                            else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "f.str_cu_length()"
                            else ""
                  baseRef = case localVarName base of
                    Just bNm | Set.member bNm reuseContext.borrowedAdtVars -> bNm
                    Just bNm | Just (UnboxedAdt _) <- Map.lookup bNm reuseContext.unboxedVars -> "&" <> bNm
                    _ ->
                      let operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
                            (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
                          aliveForBase = if isBorrowableLocal operandType base && canBorrowLocalExpr reuseContext base
                            then Set.difference alive (freeVariables base)
                            else alive
                          baseRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base
                          baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
                          expectedBaseTy = ADT tyNameStr [ modName, tyNameStr ] []
                          baseStr = boxUnbox renames valueEnums globalClassFields currentMod expectedBaseTy baseTy baseRaw
                      in "(" <> baseStr <> ").as_ref()"
              in if lenExpr == "" then Nothing
                 else Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int
                   ("{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> lenExpr <> ", _ => unreachable!() } }"))
        _ -> Nothing
    Just "Data_String_CodePoints_take", [ nArg, sArg ] ->
      let nCode = emitBoxed Int (Set.union alive (freeVariables sArg)) nArg
      in case localVarName sArg of
        Just nm | Set.member nm reuseContext.borrowedStrVars ->
          Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::PursString::from_str_slice(purust_core::str_cp_take_slice(" <> nCode <> ", " <> nm <> "))"))
        Just nm | Set.member nm alive ->
          let sTy = fromMaybe Any (Map.lookup nm bound)
              sRepr = codegenExprTypeWithValueEnums valueEnums currentMod false sTy
          in if sRepr == "purust_core::PursString" || sRepr == "String" then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::PursString::from_str_slice(purust_core::str_cp_take_slice(" <> nCode <> ", (" <> nm <> ").as_str()))"))
             else if sRepr == "crate::UnknownType" || sRepr == "purust_core::Value" then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::PursString::from_str_slice(purust_core::str_cp_take_slice(" <> nCode <> ", (" <> nm <> ").unwrap_string_ref()))"))
             else
               let sCode = emitBoxed String alive sArg
               in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::str_cp_take_purs(" <> nCode <> ", " <> sCode <> ")"))
        _ ->
          let sCode = emitBoxed String alive sArg
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String ("purust_core::str_cp_take_purs(" <> nCode <> ", " <> sCode <> ")"))
    Just "Data_String_CodePoints_fromCodePointArray", [ arrArg ] ->
      Just (emitFromCodePointArr arrArg)
    Just "Data_String_CodePoints__fromCodePointArray", [ _, arrArg ] ->
      Just (emitFromCodePointArr arrArg)
    Just "Data_String_CodePoints_toCodePointArray", [ sArg ] ->
      Just (emitToCodePointArr sArg)
    Just "Data_String_CodePoints__toCodePointArray", [ _, _, sArg ] ->
      Just (emitToCodePointArr sArg)
    Just "Data_String_Common_joinWith", [ sepArg, arrArg ] ->
      case localVarName arrArg >>= \fnm -> Map.lookup fnm reuseContext.strBuilderFrozenVars of
        Just fb ->
          let resCode = if fb.isDirectOut then "purust_core::PursString::EMPTY" else "purust_core::PursString::from_std_string(std::mem::take(&mut *" <> fb.sbVar <> "))"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String resCode)
        Nothing ->
          let sepInfo = emitBorrowedStrAscii "__jw_sep" (Set.union alive (freeVariables arrArg)) sepArg
              arrAlive = if String.null sepInfo.bind then Set.union alive (freeVariables sepArg) else alive
              Tuple arrBind arrRef = emitBorrowedVal "__jw_arr" arrAlive arrArg
              call = "purust_core::purust_str_join_with_ascii(" <> sepInfo.ref <> ", " <> sepInfo.ascii <> ", " <> arrRef <> ")"
              exprCode = if String.null sepInfo.bind && String.null arrBind then call else "{ " <> sepInfo.bind <> arrBind <> call <> " }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String exprCode)
    Just "Data_String_Common_toLower", [ sArg ] ->
      let commonPrefix = if currentMod == "Data_String_Common" then "crate::" else "Purs_Data_String_Common::"
      in case localVarName sArg of
        Just nm | Set.member nm reuseContext.borrowedStrVars ->
          Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String
            ("{ let __tl_s: &str = " <> nm <> "; if __tl_s.is_ascii() { purust_core::purust_ascii_to_lower_purs(__tl_s) } else { " <> commonPrefix <> "Data_String_Common_toLower(purust_core::PursString::from_str_slice(__tl_s)) } }"))
        Just nm ->
          let sTy = fromMaybe Any (Map.lookup nm bound)
              sRepr = codegenExprTypeWithValueEnums valueEnums currentMod false sTy
          in if sRepr == "crate::UnknownType" || sRepr == "purust_core::Value" then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String
                 ("{ let __tl_v = &(" <> nm <> "); if __tl_v.str_is_ascii_fast() { purust_core::purust_ascii_to_lower_purs(__tl_v.unwrap_string_ref()) } else { " <> commonPrefix <> "Data_String_Common_toLower(__tl_v.unwrap_string()) } }"))
             else if (sRepr == "purust_core::PursString" || sRepr == "String") && Set.member nm alive then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String
                 ("{ if (" <> nm <> ").is_ascii_fast() { purust_core::purust_ascii_to_lower_purs((" <> nm <> ").as_str()) } else { " <> commonPrefix <> "Data_String_Common_toLower(purust_core::PursString::from_str_slice((" <> nm <> ").as_str())) } }"))
             else Nothing
        Nothing -> Nothing
    Just "Data_String_Common_toUpper", [ sArg ] ->
      let commonPrefix = if currentMod == "Data_String_Common" then "crate::" else "Purs_Data_String_Common::"
      in case localVarName sArg of
        Just nm | Set.member nm reuseContext.borrowedStrVars ->
          Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String
            ("{ let __tu_s: &str = " <> nm <> "; if __tu_s.is_ascii() { purust_core::purust_ascii_to_upper_purs(__tu_s) } else { " <> commonPrefix <> "Data_String_Common_toUpper(purust_core::PursString::from_str_slice(__tu_s)) } }"))
        Just nm ->
          let sTy = fromMaybe Any (Map.lookup nm bound)
              sRepr = codegenExprTypeWithValueEnums valueEnums currentMod false sTy
          in if sRepr == "crate::UnknownType" || sRepr == "purust_core::Value" then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String
                 ("{ let __tu_v = &(" <> nm <> "); if __tu_v.str_is_ascii_fast() { purust_core::purust_ascii_to_upper_purs(__tu_v.unwrap_string_ref()) } else { " <> commonPrefix <> "Data_String_Common_toUpper(__tu_v.unwrap_string()) } }"))
             else if (sRepr == "purust_core::PursString" || sRepr == "String") && Set.member nm alive then
               Just (boxUnbox renames valueEnums globalClassFields currentMod appTy String
                 ("{ if (" <> nm <> ").is_ascii_fast() { purust_core::purust_ascii_to_upper_purs((" <> nm <> ").as_str()) } else { " <> commonPrefix <> "Data_String_Common_toUpper(purust_core::PursString::from_str_slice((" <> nm <> ").as_str())) } }"))
             else Nothing
        Nothing -> Nothing
    _, _ -> Nothing
