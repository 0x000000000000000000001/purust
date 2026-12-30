-- | Emits foldMap-to-String, sort, and sortWith array intrinsics.
module Purust.CodeGen.Array.EmitSort
  ( emitArraySort
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.StringLiteralEmit (emitPushLitIntoString)
import Purust.Utf16 (rustStrLiteral)
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LoopContext, ReuseContext, SortOrdKind(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractDirectAbsParams, freeVariables, isEffectNode, localVarName, sanitizeIdent, stripCodegenWrappers, strVarIsBorrowSafe, unwrapType)
import Purust.CodeGen.ReuseContextOps (shadowReuseVars)
import Purust.CodeGen.Expr.AppBorrowArgs (emitBorrowedStrArg, isLiveStrBase)
import Purust.CodeGen.Expr.StringIntoCall (tryEmitStringIntoCall)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

emitArraySort ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  ArrayIntrinsic ->
  String
emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  let
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in case spec of
    FoldMapStringArray { fn: fExpr, arr } ->
      emitJoinMapString emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy Nothing fExpr arr

    JoinWithMapArray { sep, fn: fExpr, arr } ->
      let mbSep = case stripCodegenWrappers sep of
            NeutralExpr (Lit (LitString "")) -> Nothing
            _ -> Just sep
      in emitJoinMapString emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy mbSep fExpr arr

    SortArray { isST, ordKind, cmp, ordDict, arr } ->
      let
        arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
        orderingPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        orderingAdt = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
        ordAdt = ADT "Ord" [ "Data", "Ord", "Ord" ] []
        numCmpExpr a b =
          "{ let __a = " <> a <> "; let __b = " <> b <> "; if __a < __b { std::cmp::Ordering::Less } else if __a > __b { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal } }"
        ordMatchExpr ordCode =
          "match " <> ordCode <> " { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }"
        emitResult code = boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
      in case ordKind of
        Just SortIntAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
              arm32 =
                if baseCtx.autoPar then
                  "if __sa_ints.len() >= 131072usize { crate::mk_int32_array(purust_core::purust_par::par_radix_sort_i32(__sa_ints.as_slice(), false)) } else { purust_core::sort_int32_array_asc(__sa_ints, __sa_xs) }"
                else "purust_core::sort_int32_array_asc(__sa_ints, __sa_xs)"
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_ints_asc_now(" <> arrCode <> ")")
          else
            emitResult ("{\n    let __sa_xs = " <> arrCode <> ";\n    if let std::option::Option::Some(__sa_bytes) = __sa_xs.byte_array() { purust_core::sort_byte_array_asc(__sa_bytes, __sa_xs) } else { match purust_core::IntItems::from(&__sa_xs) {\n        purust_core::IntItems::Ints32(__sa_ints) => " <> arm32 <> ",\n        purust_core::IntItems::Ints(__sa_ints) => purust_core::sort_int_array_asc(__sa_ints, __sa_xs),\n        _ => {\n            let mut __sa_out = __sa_xs.unwrap_array().as_ref().clone();\n            __sa_out.sort_by(|__sa_l, __sa_r| __sa_l.unwrap_int().cmp(&__sa_r.unwrap_int()));\n            crate::mk_array(__sa_out)\n        }\n    } }\n}")
        Just SortIntDesc ->
          let arrCode = boxToWithAlive Any bound alive arr
              arm32 =
                if baseCtx.autoPar then
                  "if __sa_ints.len() >= 131072usize { crate::mk_int32_array(purust_core::purust_par::par_radix_sort_i32(__sa_ints.as_slice(), true)) } else { purust_core::sort_int32_array_desc(__sa_ints, __sa_xs) }"
                else "purust_core::sort_int32_array_desc(__sa_ints, __sa_xs)"
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_ints_desc_now(" <> arrCode <> ")")
          else
            emitResult ("{\n    let __sa_xs = " <> arrCode <> ";\n    if let std::option::Option::Some(__sa_bytes) = __sa_xs.byte_array() { purust_core::sort_byte_array_desc(__sa_bytes, __sa_xs) } else { match purust_core::IntItems::from(&__sa_xs) {\n        purust_core::IntItems::Ints32(__sa_ints) => " <> arm32 <> ",\n        purust_core::IntItems::Ints(__sa_ints) => purust_core::sort_int_array_desc(__sa_ints, __sa_xs),\n        _ => {\n            let mut __sa_out = __sa_xs.unwrap_array().as_ref().clone();\n            __sa_out.sort_by(|__sa_l, __sa_r| __sa_r.unwrap_int().cmp(&__sa_l.unwrap_int()));\n            crate::mk_array(__sa_out)\n        }\n    } }\n}")
        Just SortStrAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(|__sa_l, __sa_r| __sa_l.unwrap_string_ref().cmp(__sa_r.unwrap_string_ref()), " <> arrCode <> ")")
          else
            emitResult ("{\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(|__sa_l, __sa_r| __sa_l.unwrap_string_ref().cmp(__sa_r.unwrap_string_ref()));\n    crate::mk_array(__sa_out)\n}")
        Just SortNumAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
              cmpBody = numCmpExpr "__sa_l.unwrap_number()" "__sa_r.unwrap_number()"
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(|__sa_l, __sa_r| " <> cmpBody <> ", " <> arrCode <> ")")
          else
            emitResult ("{\n    let __sa_xs = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__sa_xs) {\n        purust_core::IntItems::Numbers(__sa_nums) => purust_core::sort_number_array_asc(__sa_nums, __sa_xs),\n        _ => {\n            let mut __sa_out = __sa_xs.unwrap_array().as_ref().clone();\n            __sa_out.sort_by(|__sa_l, __sa_r| " <> cmpBody <> ");\n            crate::mk_array(__sa_out)\n        }\n    }\n}")
        Nothing ->
          case cmp of
            Just cmpExpr -> case extractAbsParams 2 cmpExpr of
              Just (Tuple params body) ->
                let p0 = fromMaybe "_" (Array.index params 0)
                    p1 = fromMaybe "_" (Array.index params 1)
                    fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound cmpExpr)
                    p0Ty = fromMaybe Any (Array.index fnArgTys 0)
                    p1Ty = fromMaybe Any (Array.index fnArgTys 1)
                    b0 = if p0 /= "_" then Map.insert p0 p0Ty bound else bound
                    cmpBound = if p1 /= "_" then Map.insert p1 p1Ty b0 else b0
                    outerFree = Set.delete p1 (Set.delete p0 (freeVariables body))
                    cmpAlive = Set.union alive outerFree
                    arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
                    isBorrowedScalarSortTy t = case unwrapType t of
                      Int -> true
                      Number -> true
                      Boolean -> true
                      Char -> true
                      Unit -> true
                      _ -> false
                    onlyRecordPropSort targetVar = goS
                      where
                      goS ex = case stripCodegenWrappers ex of
                        NeutralExpr (Accessor base (GetProp _)) | localVarName base == Just targetVar -> true
                        NeutralExpr (Local mbId lvl) ->
                          let nm = case mbId of
                                Just (Ident n) -> sanitizeIdent n
                                Nothing -> "lvl_" <> show (unwrap lvl)
                          in nm /= targetVar
                        NeutralExpr (Abs _ _) -> not (Set.member targetVar (freeVariables ex))
                        NeutralExpr (UncurriedAbs _ _) -> not (Set.member targetVar (freeVariables ex))
                        NeutralExpr (UncurriedEffectAbs _ _) -> not (Set.member targetVar (freeVariables ex))
                        NeutralExpr (LetRec _ _ _) -> not (Set.member targetVar (freeVariables ex))
                        _ -> Array.all goS (exprChildren ex)
                    p0Repr = codegenExprTypeWithValueEnums valueEnums currentMod true p0Ty
                    p1Repr = codegenExprTypeWithValueEnums valueEnums currentMod true p1Ty
                    p0IsRef = p0 /= "_" && p0Repr == "crate::UnknownType" && onlyRecordPropSort p0 body
                    p1IsRef = p1 /= "_" && p1Repr == "crate::UnknownType" && onlyRecordPropSort p1 body
                    bindSortParam p pTy isRef srcVar =
                      if p == "_" then ""
                      else if isRef then
                        "let " <> p <> " = " <> srcVar <> "; "
                      else
                        let srcExpr = if isBorrowedScalarSortTy pTy then srcVar else srcVar <> ".clone()"
                        in "let mut " <> p <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any srcExpr <> "; "
                    bindP0 = bindSortParam p0 p0Ty p0IsRef "__sa_l"
                    bindP1 = bindSortParam p1 p1Ty p1IsRef "__sa_r"
                    cmpReuse0 = shadowReuseVars [ p0, p1 ] baseCtx
                    cmpRefVars1 = if p0IsRef then Set.insert p0 cmpReuse0.borrowedRefValVars else cmpReuse0.borrowedRefValVars
                    cmpRefVars2 = if p1IsRef then Set.insert p1 cmpRefVars1 else cmpRefVars1
                    cmpReuse = cmpReuse0 { borrowedRefValVars = cmpRefVars2 }
                    bodyRaw = emitExpr renames valueEnums currentMod allZeroArity cmpReuse argLoop aritiesMap globalClassFields cmpBound cmpAlive false body
                    bodyCode = boxUnbox renames valueEnums globalClassFields currentMod orderingAdt (inferTypeExpr currentMod aritiesMap globalClassFields cmpBound body) bodyRaw
                    cmpClosure = "|__sa_l, __sa_r| { " <> bindP0 <> bindP1 <> ordMatchExpr bodyCode <> " }"
                in if isST then
                  emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")")
                else
                  emitResult ("{\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")
              Nothing ->
                let cmpCode = boxToWithAlive (Func [ Any, Any ] orderingAdt) bound (Set.union alive (freeVariables arr)) cmpExpr
                    arrCode = boxToWithAlive Any bound alive arr
                    cmpClosure = "|__sa_l, __sa_r| " <> ordMatchExpr "__sa_cmp(__sa_l.clone(), __sa_r.clone())"
                in if isST then
                  emitResult ("{\n    let __sa_cmp = " <> cmpCode <> ";\n    " <> arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")\n}")
                else
                  emitResult ("{\n    let __sa_cmp = " <> cmpCode <> ";\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")
            Nothing ->
              let dictExpr = fromMaybe arr ordDict
                  dictCode = boxToWithAlive ordAdt bound (Set.union alive (freeVariables arr)) dictExpr
                  arrCode = boxToWithAlive Any bound alive arr
                  cmpClosure = "|__sa_l, __sa_r| " <> ordMatchExpr "__sa_cmp(__sa_l.clone(), __sa_r.clone())"
              in if isST then
                emitResult ("{\n    let __sa_cmp = (" <> dictCode <> ").compare.clone();\n    " <> arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")\n}")
              else
                emitResult ("{\n    let __sa_cmp = (" <> dictCode <> ").compare.clone();\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")

    SortWithArray { isST, ordKind, ordDict, keyFn, arr } ->
      let
        arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
        orderingPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        ordAdt = ADT "Ord" [ "Data", "Ord", "Ord" ] []
        keyTy = case ordKind of
          Just SortIntAsc -> Int
          Just SortIntDesc -> Int
          Just SortStrAsc -> String
          Just SortNumAsc -> Number
          Nothing -> Any
        keyTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true keyTy
        ordFree = if isNothing ordKind then freeVariables ordDict else Set.empty
        keyFree = freeVariables keyFn
        arrCode = boxToWithAlive Any bound (Set.union alive (Set.union keyFree ordFree)) arr
        dictBind = case ordKind of
          Just _ -> ""
          Nothing -> "    let __sw_cmp = (" <> boxToWithAlive ordAdt bound (Set.union alive keyFree) ordDict <> ").compare.clone();\n"
        Tuple fnBind keyExpr = case extractAbsParams 1 keyFn of
          Just (Tuple params body) ->
            let p0 = fromMaybe "_" (Array.index params 0)
                elTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound keyFn)) 0)
                loopBound = if p0 /= "_" then Map.insert p0 elTy bound else bound
                outerFree = Set.delete p0 (freeVariables body)
                loopAlive = Set.delete p0 (Set.union alive outerFree)
                onlyRecPropSw targetVar = goSw
                  where
                  goSw ex = case stripCodegenWrappers ex of
                    NeutralExpr (Accessor base (GetProp _)) | localVarName base == Just targetVar -> true
                    NeutralExpr (Local mbId lvl) ->
                      let nm = case mbId of
                            Just (Ident n) -> sanitizeIdent n
                            Nothing -> "lvl_" <> show (unwrap lvl)
                      in nm /= targetVar
                    NeutralExpr (Abs _ _) -> not (Set.member targetVar (freeVariables ex))
                    NeutralExpr (UncurriedAbs _ _) -> not (Set.member targetVar (freeVariables ex))
                    NeutralExpr (UncurriedEffectAbs _ _) -> not (Set.member targetVar (freeVariables ex))
                    NeutralExpr (LetRec _ _ _) -> not (Set.member targetVar (freeVariables ex))
                    _ -> Array.all goSw (exprChildren ex)
                swElRepr = codegenExprTypeWithValueEnums valueEnums currentMod true elTy
                borrowSwEl = p0 /= "_" && swElRepr == "crate::UnknownType" && onlyRecPropSw p0 body
                swReuse = if borrowSwEl then baseCtx { borrowedRefValVars = Set.insert p0 baseCtx.borrowedRefValVars } else baseCtx
                swUnwrapExpr = case unwrapType elTy of
                  Int -> "__sw_el.unwrap_int()"
                  Number -> "__sw_el.unwrap_number()"
                  Boolean -> "__sw_el.unwrap_bool()"
                  Char -> "__sw_el.unwrap_char()"
                  Unit -> "()"
                  _ -> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__sw_el.clone()"
                bindP0 =
                  if p0 == "_" then ""
                  else if borrowSwEl then "let " <> p0 <> " = __sw_el; "
                  else "let mut " <> p0 <> " = " <> swUnwrapExpr <> "; "
                bodyCode =
                  let raw = emitExpr renames valueEnums currentMod allZeroArity swReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
                  in boxUnbox renames valueEnums globalClassFields currentMod keyTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) raw
            in Tuple "" ("{ " <> bindP0 <> bodyCode <> " }")
          Nothing ->
            let fnCode = boxToWithAlive (Func [ Any ] keyTy) bound alive keyFn
            in Tuple ("    let __sw_fn = " <> fnCode <> ";\n") "(__sw_fn)(__sw_el.clone())"
        emitResult code = boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
      in if isST then
        let cmpClosure = case ordKind of
              Just SortIntAsc -> "|__a: &i64, __b: &i64| __a.cmp(__b)"
              Just SortIntDesc -> "|__a: &i64, __b: &i64| __b.cmp(__a)"
              Just SortStrAsc -> "|__a: &String, __b: &String| __a.cmp(__b)"
              Just SortNumAsc -> "|__a: &f64, __b: &f64| if __a < __b { std::cmp::Ordering::Less } else if __a > __b { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }"
              Nothing -> "|__a: &crate::UnknownType, __b: &crate::UnknownType| match __sw_cmp(__a.clone(), __b.clone()) { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }"
        in emitResult ("{\n    let __sw_st = " <> arrCode <> ";\n" <> dictBind <> fnBind <> "    " <> arrStPrefix <> "Data_Array_ST_sort_with_inline(|__sw_el| " <> keyExpr <> ", " <> cmpClosure <> ", __sw_st)\n}")
      else case ordKind of
        Just SortIntAsc ->
          emitResult ("{\n    let __sw_arr = (" <> arrCode <> ").unwrap_array();\n" <> fnBind <> "    let __sw_len = __sw_arr.len();\n    let mut __sw_keys: Vec<i64> = Vec::with_capacity(__sw_len);\n    for __sw_el in __sw_arr.iter() {\n        __sw_keys.push(" <> keyExpr <> ");\n    }\n    purust_core::sort_with_int_keys(&__sw_arr, &__sw_keys, false)\n}")
        Just SortIntDesc ->
          emitResult ("{\n    let __sw_arr = (" <> arrCode <> ").unwrap_array();\n" <> fnBind <> "    let __sw_len = __sw_arr.len();\n    let mut __sw_keys: Vec<i64> = Vec::with_capacity(__sw_len);\n    for __sw_el in __sw_arr.iter() {\n        __sw_keys.push(" <> keyExpr <> ");\n    }\n    purust_core::sort_with_int_keys(&__sw_arr, &__sw_keys, true)\n}")
        _ ->
          let sortStmt = case ordKind of
                Just SortStrAsc -> "    __sw_pairs.sort_unstable();\n"
                Just SortNumAsc -> "    __sw_pairs.sort_unstable_by(|__a, __b| (if __a.0 < __b.0 { std::cmp::Ordering::Less } else if __a.0 > __b.0 { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }).then_with(|| __a.1.cmp(&__b.1)));\n"
                _ -> "    __sw_pairs.sort_unstable_by(|__a, __b| match __sw_cmp(__a.0.clone(), __b.0.clone()) { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => __a.1.cmp(&__b.1), " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater });\n"
          in emitResult ("{\n    let __sw_arr = (" <> arrCode <> ").unwrap_array();\n" <> dictBind <> fnBind <> "    let __sw_len = __sw_arr.len();\n    let mut __sw_pairs: Vec<(" <> keyTyStr <> ", usize)> = Vec::with_capacity(__sw_len);\n    for (__sw_i, __sw_el) in __sw_arr.iter().enumerate() {\n        __sw_pairs.push((" <> keyExpr <> ", __sw_i));\n    }\n" <> sortStmt <> "    let mut __sw_out = Vec::with_capacity(__sw_len);\n    for (_, __sw_i) in __sw_pairs {\n        __sw_out.push(__sw_arr[__sw_i].clone());\n    }\n    crate::mk_array(__sw_out)\n}")

    _ -> "unimplemented!()"

emitJoinMapString ::
  EmitExprFn ->
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  Maybe NeutralExpr ->
  NeutralExpr ->
  NeutralExpr ->
  String
emitJoinMapString emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy mbSep fExpr arr =
  let
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing, targetStrOut = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
    isDirectTarget = case reuseContext.targetStrOut of
      Just _ -> true
      Nothing -> false
    Tuple outDot outMut = case reuseContext.targetStrOut of
      Just t -> case String.stripPrefix (Pattern "&mut *") t of
        Just nm -> Tuple nm t
        Nothing -> case String.stripPrefix (Pattern "&mut ") t of
          Just nm -> Tuple nm t
          Nothing -> Tuple t ("&mut *" <> t)
      Nothing -> Tuple "__fm_out" "&mut __fm_out"
    sepFree = fromMaybe Set.empty (map freeVariables mbSep)
    Tuple sepDecl sepPush = case mbSep of
      Nothing -> Tuple "" ""
      Just sepE -> case stripCodegenWrappers sepE of
        NeutralExpr (Lit (LitString s)) ->
          Tuple "" ("if __jw_i > 0 { " <> emitPushLitIntoString outDot outMut s <> " }\n")
        _ ->
          let sepAlive = Set.unions [ alive, freeVariables fExpr, freeVariables arr ]
              sepCode = boxToWithAlive String bound sepAlive sepE
          in Tuple ("    let __jw_sep: purust_core::PursString = " <> sepCode <> ";\n") ("if __jw_i > 0 { " <> outDot <> ".push_str(__jw_sep.as_str()); }\n")
    hasSep = case mbSep of
      Just _ -> true
      Nothing -> false
    initOut capExpr =
      if isDirectTarget then ""
      else "    let mut __fm_out = String::with_capacity(" <> capExpr <> ");\n"
    retOut = if isDirectTarget then "()" else "purust_core::PursString::from_std_string(__fm_out)"
    mkBorrowEnv stepReuse stepBound stepAlive argsArr =
      { emitExpr, renames, valueEnums, modNameStr: currentMod, allZeroArity
      , reuseContext: stepReuse, argBaseCtx: stepReuse { targetArrayPush = Nothing, targetUnboxedRet = Nothing, targetStrOut = Nothing }
      , mbLoop: Nothing, aritiesMap, globalClassFields, bound: stepBound, alive: stepAlive
      , calleeDefArgs: []
      , argsArray: argsArr
      , argsFree: map freeVariables argsArr
      , isTco: false
      }
    flattenStrParts e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 OpStringAppend x y)) -> flattenStrParts x <> flattenStrParts y
      NeutralExpr (App fn as)
        | directCallName currentMod fn == Just "Data_Semigroup_concatString"
        , [ x, y ] <- NonEmptyArray.toArray as -> flattenStrParts x <> flattenStrParts y
      NeutralExpr (UncurriedApp fn as)
        | directCallName currentMod fn == Just "Data_Semigroup_concatString"
        , [ x, y ] <- as -> flattenStrParts x <> flattenStrParts y
      NeutralExpr (Lit (LitString "")) -> []
      _ -> [ e ]
    emitPushPart stepReuse stepBound partAlive p = case stripCodegenWrappers p of
      NeutralExpr (Lit (LitString s)) ->
        "        " <> emitPushLitIntoString outDot outMut s <> "\n"
      NeutralExpr (App f as) ->
        let asArr = NonEmptyArray.toArray as
            fNmMb = directCallName currentMod f
            calleeDefArgs = case fNmMb >>= \n -> Map.lookup n aritiesMap of
              Just fTy -> extractAllArgTypes fTy
              Nothing -> []
            bEnv = (mkBorrowEnv stepReuse stepBound partAlive asArr) { calleeDefArgs = calleeDefArgs }
            mbInto = fNmMb >>= \n -> tryEmitStringIntoCall bEnv outMut n
        in case arrayIntrinsicCall currentMod false f asArr of
          Just (FoldMapStringArray { fn: nf, arr: na }) ->
            "        " <> emitJoinMapString emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Just outMut }) Nothing aritiesMap globalClassFields stepBound partAlive String Nothing nf na <> ";\n"
          Just (JoinWithMapArray { sep: ns, fn: nf, arr: na }) ->
            let mbNSep = case stripCodegenWrappers ns of
                  NeutralExpr (Lit (LitString "")) -> Nothing
                  _ -> Just ns
            in "        " <> emitJoinMapString emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Just outMut }) Nothing aritiesMap globalClassFields stepBound partAlive String mbNSep nf na <> ";\n"
          _ -> case mbInto of
            Just intoStmt -> "        " <> intoStmt <> "\n"
            Nothing -> case fNmMb, asArr of
              Just "Data_Show_showIntImpl", [ a ] ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound partAlive false a
                    aCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
                in "        purust_core::purust_show_int_into(" <> outMut <> ", " <> aCode <> ");\n"
              Just "Data_Show_showNumberImpl", [ a ] ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound partAlive false a
                    aCode = boxUnbox renames valueEnums globalClassFields currentMod Number (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
                in "        purust_core::purust_show_number_into(" <> outMut <> ", " <> aCode <> ");\n"
              Just "Data_Show_showCharImpl", [ a ] ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound partAlive false a
                    aCode = boxUnbox renames valueEnums globalClassFields currentMod Char (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
                in "        purust_core::purust_show_char_into(" <> outMut <> ", " <> aCode <> ");\n"
              Just "Data_String_CodeUnits_singleton", [ a ] ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound partAlive false a
                    aCode = boxUnbox renames valueEnums globalClassFields currentMod Char (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
                in "        " <> outDot <> ".push(" <> aCode <> ");\n"
              Just "Data_Show_showStringImpl", [ a ] -> case localVarName a of
                Just nm | Set.member nm stepReuse.borrowedStrVars ->
                  "        purust_core::purust_show_string_into(" <> outMut <> ", " <> nm <> ");\n"
                Just nm | map unwrapType (Map.lookup nm stepBound) == Just String ->
                  "        purust_core::purust_show_string_into(" <> outMut <> ", " <> nm <> ".as_str());\n"
                _ ->
                  let raw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound partAlive false a
                      aCode = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields stepBound a) raw
                  in "        { let __fm_ps = " <> aCode <> "; purust_core::purust_show_string_into(" <> outMut <> ", __fm_ps.as_str()); }\n"
              _, _ ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound partAlive false p
                    sCode = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields stepBound p) raw
                in "        { let __fm_ps = " <> sCode <> "; " <> outDot <> ".push_str(__fm_ps.as_str()); }\n"
      _ -> case localVarName p of
        Just nm | Set.member nm stepReuse.borrowedStrVars ->
          "        " <> outDot <> ".push_str(" <> nm <> ");\n"
        Just nm | Set.member nm stepReuse.stackStrVars ->
          "        " <> outDot <> ".push_str(" <> nm <> ".as_str());\n"
        Just nm | map unwrapType (Map.lookup nm stepBound) == Just String ->
          "        " <> outDot <> ".push_str(" <> nm <> ".as_str());\n"
        _ ->
          let raw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound partAlive false p
              sCode = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields stepBound p) raw
          in "        { let __fm_ps = " <> sCode <> "; " <> outDot <> ".push_str(__fm_ps.as_str()); }\n"
    emitPushExpr stepReuse stepBound loopAlive bodyExpr = case stripCodegenWrappers bodyExpr of
      NeutralExpr (Let mbId lvl val b) ->
        let lNm = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
            valTy = inferTypeExpr currentMod aritiesMap globalClassFields stepBound val
            bFree = freeVariables b
            valRaw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound (Set.union loopAlive (Set.delete lNm bFree)) false val
            valCode = boxUnbox renames valueEnums globalClassFields currentMod valTy valTy valRaw
            bReuse = shadowReuseVars [ lNm ] stepReuse
            bBound = Map.insert lNm valTy stepBound
        in "        { let mut " <> lNm <> " = " <> valCode <> ";\n" <> emitPushExpr bReuse bBound loopAlive b <> "        }\n"
      NeutralExpr (Branch pairs def) ->
        let emitArm c arm =
              let cRaw = emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetStrOut = Nothing }) Nothing aritiesMap globalClassFields stepBound (Set.union loopAlive (freeVariables arm)) false c
                  cCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields stepBound c) cRaw
              in "if " <> cCode <> " {\n" <> emitPushExpr stepReuse stepBound loopAlive arm <> "        }"
            arms = map (\(Pair c arm) -> emitArm c arm) (NonEmptyArray.toArray pairs)
            defCode = case stripCodegenWrappers def of
              NeutralExpr (Fail _) -> "unimplemented!()"
              _ -> emitPushExpr stepReuse stepBound loopAlive def
        in "        " <> String.joinWith " else " arms <> " else {\n" <> defCode <> "        }\n"
      _ ->
        let parts = flattenStrParts bodyExpr
            partsFree = map freeVariables parts
        in String.joinWith "" (Array.mapWithIndex (\i p ->
             let subVars = Array.foldl Set.union Set.empty (Array.drop (i + 1) partsFree)
             in emitPushPart stepReuse stepBound (Set.union loopAlive subVars) p
           ) parts)
    onlyBorrowedAdtUse pName = goB
      where
      goB e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
        Typed _ inner -> goB inner
        Syn.TypeApp inner _ -> goB inner
        PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
        Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
        Local mbId lvl ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in nm /= pName
        Let mbId lvl v b ->
          let nm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in goB v && (nm == pName || goB b)
        Abs _ _ -> not (exprMentionsVar pName e)
        UncurriedAbs _ _ -> not (exprMentionsVar pName e)
        UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
        LetRec _ _ _ -> not (exprMentionsVar pName e)
        _ -> Array.all goB (exprChildren e)
    -- Borrow `&UnknownType` directly from a `&Adt` ctor field when `arr` is a field of a borrowed ADT.
    mbBorrowedArrField = case stripCodegenWrappers arr of
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident ctorNm) _ fIdx))
        | Just bNm <- localVarName base
        , Set.member bNm reuseContext.borrowedAdtVars ->
            let bMod = case mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> currentMod
                bEnum = if bMod == currentMod then "crate::" <> sanitizeIdent tyNm else "Purs_" <> bMod <> "::" <> sanitizeIdent tyNm
                bCtor = sanitizeIdent ctorNm
                bFqn = bMod <> "_" <> bCtor
                fTy = case Map.lookup bFqn aritiesMap of
                  Just cT -> fromMaybe Any (Array.index (extractAllArgTypes cT) fIdx)
                  Nothing -> Any
                fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                mArgs = String.joinWith ", " (map (\i -> if i == fIdx then "ref __f" else "_") (Array.range 0 fIdx)) <> ", .."
            in if fRepr == "crate::UnknownType" && not (bMod == "Data_Map_Internal" && tyNm == "Map") && lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields bMod tyNm ctorNm fIdx == EnumFieldDefault then
                 Just ("match " <> bNm <> " { " <> bEnum <> "::" <> bCtor <> "(" <> mArgs <> ") => __f, _ => unreachable!() }")
               else Nothing
      _ -> Nothing
    bindArr arrAlive = case mbBorrowedArrField of
      Just refExpr -> "    let __fm_arr: &crate::UnknownType = " <> refExpr <> ";\n"
      Nothing -> "    let __fm_arr_own = " <> boxToWithAlive Any bound arrAlive arr <> ";\n    let __fm_arr: &crate::UnknownType = &__fm_arr_own;\n"
    mbSplitSrc = case stripCodegenWrappers arr of
      NeutralExpr (App sFn sArgs)
        | directCallName currentMod sFn == Just "Data_String_Common_split"
        , [ patE, strE ] <- NonEmptyArray.toArray sArgs -> Just { patE, strE }
      NeutralExpr (UncurriedApp sFn sArgs)
        | directCallName currentMod sFn == Just "Data_String_Common_split"
        , [ patE, strE ] <- sArgs -> Just { patE, strE }
      _ -> Nothing
    emitSplitLoop elParam borrowStr pushCode patE strE outerAlive =
      let sAlive = Set.union outerAlive (freeVariables patE)
          bEnv = mkBorrowEnv baseCtx bound sAlive [ strE ]
          Tuple strBind strRef =
            if isLiveStrBase bEnv strE then Tuple "" (emitBorrowedStrArg bEnv true strE sAlive)
            else Tuple ("    let __jw_s_own: purust_core::PursString = " <> boxToWithAlive String bound sAlive strE <> ";\n") "__jw_s_own.as_str()"
          bindPart =
            if elParam == "_" then ""
            else if borrowStr then "        let " <> elParam <> ": &str = __jw_part;\n"
            else "        let mut " <> elParam <> ": purust_core::PursString = purust_core::PursString::from_str_slice(__jw_part);\n"
          iterBody = "        " <> sepPush <> bindPart <> pushCode
          charLoop =
            "    if !__jw_s.is_empty() {\n" <>
            "        for (__jw_i, __jw_ch) in __jw_s.chars().enumerate() {\n" <>
            "            let mut __jw_ch_buf = [0u8; 4];\n" <>
            "            let __jw_part: &str = __jw_ch.encode_utf8(&mut __jw_ch_buf);\n" <>
            iterBody <>
            "        }\n    }\n"
      in case stripCodegenWrappers patE of
        NeutralExpr (Lit (LitString "")) ->
          "{\n" <> sepDecl <> strBind <> "    let __jw_s: &str = " <> strRef <> ";\n" <> initOut "__jw_s.len()" <> charLoop <> "    " <> retOut <> "\n}"
        NeutralExpr (Lit (LitString patStr)) ->
          "{\n" <> sepDecl <> strBind <> "    let __jw_s: &str = " <> strRef <> ";\n" <> initOut "__jw_s.len()" <>
          "    for (__jw_i, __jw_part) in __jw_s.split(" <> rustStrLiteral patStr <> ").enumerate() {\n" <>
          iterBody <>
          "    }\n    " <> retOut <> "\n}"
        _ ->
          let patCode = boxToWithAlive String bound outerAlive patE
          in "{\n" <> sepDecl <> strBind <> "    let __jw_s: &str = " <> strRef <> ";\n    let __jw_pat_own: purust_core::PursString = " <> patCode <> ";\n    let __jw_pat: &str = __jw_pat_own.as_str();\n" <> initOut "__jw_s.len()" <>
             "    if __jw_pat.is_empty() {\n" <> charLoop <> "    } else {\n" <>
             "        for (__jw_i, __jw_part) in __jw_s.split(__jw_pat).enumerate() {\n" <>
             iterBody <>
             "        }\n    }\n    " <> retOut <> "\n}"
    loopIterHdr varName expr = if hasSep then "for (__jw_i, " <> varName <> ") in (" <> expr <> ").enumerate()" else "for " <> varName <> " in " <> expr
    directFnBody = case directCallName currentMod fExpr of
      Just "Data_Show_showIntImpl" ->
        Just ("{\n" <> sepDecl <> bindArr (Set.union alive sepFree) <> "    match purust_core::IntItemsRef::from(__fm_arr) {\n" <>
           "        purust_core::IntItemsRef::Bytes(__fm_ints) => {\n" <>
           initOut "__fm_ints.len().saturating_mul(4)" <>
           "            " <> loopIterHdr "&__fm_el" "__fm_ints.iter()" <> " { " <> sepPush <> "purust_core::purust_show_int_into(" <> outMut <> ", __fm_el as i64); }\n" <>
           "            " <> retOut <> "\n        }\n" <>
           "        purust_core::IntItemsRef::Ints32(__fm_ints) => {\n" <>
           initOut "__fm_ints.len().saturating_mul(8)" <>
           "            " <> loopIterHdr "&__fm_el" "__fm_ints.iter()" <> " { " <> sepPush <> "purust_core::purust_show_int_into(" <> outMut <> ", __fm_el as i64); }\n" <>
           "            " <> retOut <> "\n        }\n" <>
           "        purust_core::IntItemsRef::Ints(__fm_ints) => {\n" <>
           initOut "__fm_ints.len().saturating_mul(8)" <>
           "            " <> loopIterHdr "&__fm_el" "__fm_ints.iter()" <> " { " <> sepPush <> "purust_core::purust_show_int_into(" <> outMut <> ", __fm_el); }\n" <>
           "            " <> retOut <> "\n        }\n" <>
           "        _ => {\n" <>
           initOut "__fm_arr.array_len().saturating_mul(8)" <>
           "            " <> loopIterHdr "__fm_el" "__fm_arr.array_iter()" <> " { " <> sepPush <> "purust_core::purust_show_int_into(" <> outMut <> ", __fm_el.unwrap_int()); }\n" <>
           "            " <> retOut <> "\n        }\n    }\n}")
      Just "Data_Show_showNumberImpl" ->
        Just ("{\n" <> sepDecl <> bindArr (Set.union alive sepFree) <> "    match purust_core::IntItemsRef::from(__fm_arr) {\n" <>
           "        purust_core::IntItemsRef::Numbers(__fm_nums) => {\n" <>
           initOut "__fm_nums.len().saturating_mul(12)" <>
           "            " <> loopIterHdr "&__fm_el" "__fm_nums.iter()" <> " { " <> sepPush <> "purust_core::purust_show_number_into(" <> outMut <> ", __fm_el); }\n" <>
           "            " <> retOut <> "\n        }\n" <>
           "        _ => {\n" <>
           initOut "__fm_arr.array_len().saturating_mul(12)" <>
           "            " <> loopIterHdr "__fm_el" "__fm_arr.array_iter()" <> " { " <> sepPush <> "purust_core::purust_show_number_into(" <> outMut <> ", __fm_el.unwrap_number()); }\n" <>
           "            " <> retOut <> "\n        }\n    }\n}")
      Just fNm | Just spec <- Map.lookup fNm reuseContext.stringIntoFns, spec.arity == 1 ->
        let argTy = case Map.lookup fNm aritiesMap of
              Just fTy -> fromMaybe Any (Array.index (extractAllArgTypes fTy) 0)
              Nothing -> Any
            callOn isRef =
              let refSrc = if isRef then "__fm_el" else "&__fm_el"
                  ownSrc = if isRef then "__fm_el.clone()" else "__fm_el"
              in case spec.adtBorrow of
                Just ab -> spec.fnPath <> "((" <> refSrc <> ").unwrap_class::<" <> ab.innerAdt <> ">(), " <> outMut <> ");"
                Nothing -> case spec.strBorrow of
                  Just sIdxs | Set.member 0 sIdxs ->
                    if Array.null spec.asciiIdxs then spec.fnPath <> "((" <> refSrc <> ").unwrap_string_ref(), " <> outMut <> ");"
                    else "{ let __si_s = (" <> refSrc <> ").unwrap_string_ref(); " <> spec.fnPath <> "(__si_s, (" <> refSrc <> ").str_is_ascii_fast(), " <> outMut <> "); }"
                  _ ->
                    if Set.member 0 spec.valBorrow then spec.fnPath <> "(" <> refSrc <> ", " <> outMut <> ");"
                    else spec.fnPath <> "(" <> boxUnbox renames valueEnums globalClassFields currentMod argTy Any ownSrc <> ", " <> outMut <> ");"
        in case mbSplitSrc, spec.strBorrow of
          Just sp, Just sIdxs | Set.member 0 sIdxs ->
            let pushS = if Array.null spec.asciiIdxs then "        " <> spec.fnPath <> "(__jw_part, " <> outMut <> ");\n"
                        else "        " <> spec.fnPath <> "(__jw_part, __jw_part.is_ascii(), " <> outMut <> ");\n"
            in Just (emitSplitLoop "_" true pushS sp.patE sp.strE (Set.union alive sepFree))
          _, _ ->
            Just ("{\n" <> sepDecl <> bindArr (Set.union alive sepFree) <>
               initOut "__fm_arr.array_len().saturating_mul(8)" <>
               "    if let std::option::Option::Some(__fm_slice) = __fm_arr.boxed_array_slice_now() {\n" <>
               "        " <> loopIterHdr "__fm_el" "__fm_slice.iter()" <> " { " <> sepPush <> callOn true <> " }\n" <>
               "    } else {\n" <>
               "        " <> loopIterHdr "__fm_el" "__fm_arr.array_iter()" <> " { " <> sepPush <> callOn false <> " }\n" <>
               "    }\n    " <> retOut <> "\n}")
      Just fNm | Just ab <- Map.lookup fNm reuseContext.adtBorrowFns, not ab.rcBorrow, ab.paramIdx == 0 ->
        Just ("{\n" <> sepDecl <> bindArr (Set.union alive sepFree) <>
           initOut "__fm_arr.array_len().saturating_mul(8)" <>
           "    if let std::option::Option::Some(__fm_slice) = __fm_arr.boxed_array_slice_now() {\n" <>
           "        " <> loopIterHdr "__fm_el" "__fm_slice.iter()" <> " { " <> sepPush <> "let __fm_s = " <> fNm <> "__aborrow(__fm_el.unwrap_class::<" <> ab.innerAdt <> ">()); " <> outDot <> ".push_str(__fm_s.as_str()); }\n" <>
           "    } else {\n" <>
           "        " <> loopIterHdr "__fm_el" "__fm_arr.array_iter()" <> " { " <> sepPush <> "let __fm_s = " <> fNm <> "__aborrow((&__fm_el).unwrap_class::<" <> ab.innerAdt <> ">()); " <> outDot <> ".push_str(__fm_s.as_str()); }\n" <>
           "    }\n    " <> retOut <> "\n}")
      _ -> Nothing
    loopCode = case directFnBody of
      Just code -> code
      Nothing -> case extractDirectAbsParams 1 fExpr of
        Just (Tuple [ elParam ] body) ->
          let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr
              elTy = fromMaybe Any (Array.index (extractAllArgTypes fnTy) 0)
              outerFree = Set.delete elParam (freeVariables body)
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              loopAlive = Set.union alive (Set.union outerFree sepFree)
              borrowStr = elParam /= "_" && unwrapType elTy == String
                && strVarIsBorrowSafe currentMod aritiesMap reuseContext.strBorrowFns Nothing elParam body
              elRepr = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
              mbBorrowAdt =
                if elParam /= "_" && String.indexOf (Pattern "std::rc::Rc<") elRepr == Just 0 && SCU.takeRight 1 elRepr == ">" && onlyBorrowedAdtUse elParam body
                then Just (SCU.dropRight 1 (SCU.drop 12 elRepr))
                else Nothing
              baseStepReuse = shadowReuseVars [ elParam ] (reuseContext { targetStrOut = Nothing })
              stepReuse =
                if borrowStr then baseStepReuse { borrowedStrVars = Set.insert elParam baseStepReuse.borrowedStrVars }
                else case mbBorrowAdt of
                  Just _ -> baseStepReuse { borrowedAdtVars = Set.insert elParam baseStepReuse.borrowedAdtVars }
                  Nothing -> baseStepReuse
              pushCode = emitPushExpr stepReuse loopBound loopAlive body
          in case mbSplitSrc of
            Just sp | unwrapType elTy == String ->
              emitSplitLoop elParam borrowStr pushCode sp.patE sp.strE (Set.union alive (Set.union outerFree sepFree))
            _ ->
              let bindBoxedEl isRef =
                    let refSrc = if isRef then "__fm_el" else "&__fm_el"
                        ownSrc = if isRef then "__fm_el.clone()" else "__fm_el"
                    in if elParam == "_" then ""
                    else if borrowStr then "        let " <> elParam <> ": &str = (" <> refSrc <> ").unwrap_string_ref();\n"
                    else case mbBorrowAdt of
                      Just innerAdt -> "        let " <> elParam <> ": &" <> innerAdt <> " = (" <> refSrc <> ").unwrap_class::<" <> innerAdt <> ">();\n"
                      Nothing ->
                        if unwrapType elTy == Int then "        let mut " <> elParam <> ": i64 = (" <> refSrc <> ").unwrap_int();\n"
                        else if unwrapType elTy == Number then "        let mut " <> elParam <> ": f64 = (" <> refSrc <> ").unwrap_number();\n"
                        else "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any ownSrc <> ";\n"
                  boxedLoop =
                    initOut "__fm_arr.array_len().saturating_mul(8)" <>
                    "    if let std::option::Option::Some(__fm_slice) = __fm_arr.boxed_array_slice_now() {\n" <>
                    "        " <> loopIterHdr "__fm_el" "__fm_slice.iter()" <> " {\n        " <> sepPush <> bindBoxedEl true <> pushCode <> "        }\n" <>
                    "    } else {\n" <>
                    "        " <> loopIterHdr "__fm_el" "__fm_arr.array_iter()" <> " {\n        " <> sepPush <> bindBoxedEl false <> pushCode <> "        }\n" <>
                    "    }\n    " <> retOut
              in if unwrapType elTy == Int then
                   let bindI = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fm_el;\n" else ""
                   in "{\n" <> sepDecl <> bindArr (Set.union alive (Set.union outerFree sepFree)) <> "    match purust_core::IntItemsRef::from(__fm_arr) {\n" <>
                      "        purust_core::IntItemsRef::Bytes(__fm_ints) => {\n" <>
                      initOut "__fm_ints.len().saturating_mul(4)" <>
                      "            " <> loopIterHdr "&__fm_el8" "__fm_ints.iter()" <> " {\n            " <> sepPush <> "let __fm_el: i64 = __fm_el8 as i64;\n" <> bindI <> pushCode <> "            }\n" <>
                      "            " <> retOut <> "\n        }\n" <>
                      "        purust_core::IntItemsRef::Ints32(__fm_ints) => {\n" <>
                      initOut "__fm_ints.len().saturating_mul(8)" <>
                      "            " <> loopIterHdr "&__fm_el32" "__fm_ints.iter()" <> " {\n            " <> sepPush <> "let __fm_el: i64 = __fm_el32 as i64;\n" <> bindI <> pushCode <> "            }\n" <>
                      "            " <> retOut <> "\n        }\n" <>
                      "        purust_core::IntItemsRef::Ints(__fm_ints) => {\n" <>
                      initOut "__fm_ints.len().saturating_mul(8)" <>
                      "            " <> loopIterHdr "&__fm_el" "__fm_ints.iter()" <> " {\n            " <> sepPush <> bindI <> pushCode <> "            }\n" <>
                      "            " <> retOut <> "\n        }\n" <>
                      "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n}"
                 else if unwrapType elTy == Number then
                   let bindN = if elParam /= "_" then "            let mut " <> elParam <> ": f64 = __fm_el;\n" else ""
                   in "{\n" <> sepDecl <> bindArr (Set.union alive (Set.union outerFree sepFree)) <> "    match purust_core::IntItemsRef::from(__fm_arr) {\n" <>
                      "        purust_core::IntItemsRef::Numbers(__fm_nums) => {\n" <>
                      initOut "__fm_nums.len().saturating_mul(12)" <>
                      "            " <> loopIterHdr "&__fm_el" "__fm_nums.iter()" <> " {\n            " <> sepPush <> bindN <> pushCode <> "            }\n" <>
                      "            " <> retOut <> "\n        }\n" <>
                      "        _ => {\n" <> boxedLoop <> "\n        }\n    }\n}"
                 else
                   "{\n" <> sepDecl <> bindArr (Set.union alive (Set.union outerFree sepFree)) <> boxedLoop <> "\n}"
        _ ->
          let fCode = boxToWithAlive (Func [ Any ] String) bound (Set.union alive (Set.union (freeVariables arr) sepFree)) fExpr
          in "{\n" <> sepDecl <> "    let __fm_f = " <> fCode <> ";\n" <> bindArr (Set.union alive sepFree) <>
             initOut "__fm_arr.array_len().saturating_mul(8)" <>
             "    if let std::option::Option::Some(__fm_slice) = __fm_arr.boxed_array_slice_now() {\n" <>
             "        " <> loopIterHdr "__fm_el" "__fm_slice.iter()" <> " { " <> sepPush <> "let __fm_s = __fm_f(__fm_el.clone()); " <> outDot <> ".push_str(__fm_s.as_str()); }\n" <>
             "    } else {\n" <>
             "        " <> loopIterHdr "__fm_el" "__fm_arr.array_iter()" <> " { " <> sepPush <> "let __fm_s = __fm_f(__fm_el.clone()); " <> outDot <> ".push_str(__fm_s.as_str()); }\n" <>
             "    }\n    " <> retOut <> "\n}"
  in if isDirectTarget then loopCode else boxUnbox renames valueEnums globalClassFields currentMod appTy String loopCode
