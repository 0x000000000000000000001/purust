-- | Emits mapMaybe, bind, partition, span, zipWith, nub, and structural array equality intrinsics.
module Purust.CodeGen.Array.EmitMapMaybe
  ( emitArrayMapMaybe
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Utf16 (rustCharLiteral, rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ProperName(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Array.FlatRecFns (collectFlatRecSliceReads, exactSmallFlatBindLen, findReusableFlatRecSrc)
import Purust.CodeGen.Array.FlatRecords (resolveFlatRec)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayPushTarget(..), EmitExprFn, EqElemKind(..), LoopContext, PayloadGuess(..), ReuseContext, SortOrdKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, directCallName, extractAllArgTypes, extractDirectAbsParams, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.TypeRepr.Render (float32ExprType, isFloat32Type)
import Purust.CodeGen.Array.AutoGpuCompact (tryPlanGpuMapMaybe, wrapGpu3TierMapMaybeI32)
import Purust.CodeGen.Array.AutoGpuFloat (tryPlanGpuZipWithFloat, wrapGpu3TierZipWithFloat)
import Purust.CodeGen.Array.AutoGpuZip (tryPlanGpuZipWith, wrapGpu3TierZipWithBool, wrapGpu3TierZipWithI32)
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), analyzeParBody, parOutKind)
import Purust.CodeGen.Array.ExplainRouting (explainMapMaybeSite, explainZipWithSite)
import Purust.CodeGen.Ir.Core (enterClosureScope, inferTypeExpr, shadowReuseVars, shouldUseStackStr)
import Purust.CodeGen.Ir.Analysis (argLoopContext, mergePayload)
import Purust.CodeGen.Expr.PrimEmit (tryEmitStackStrAppend)
import Purust.CodeGen.Expr.StrTemplateOpt (collectStrCharTemplates, extractStrCharStr, onlyPacked7StrUses)

emitArrayMapMaybe ::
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
emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  let
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    maybeAdt = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in case spec of
    MapMaybeArray { fn: fExpr, arr } ->
      case extractDirectAbsParams 1 fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy0 = fromMaybe Any (Array.index argTys 0)
              elTy = case unwrapType elTy0 of
                Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
                  Array elemT -> case unwrapType elemT of
                    Record (Row _ Nothing) -> elemT
                    Int -> Int
                    Number -> Number
                    _ -> elTy0
                  _ -> elTy0
                _ -> elTy0
              -- The fused callback binds an owned element, even if its
              -- name shadows a borrowed capture of the enclosing helper.
              bodyReuse = shadowReuseVars [ elParam ] baseCtx
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              inferMaybeOut curB expr = case stripCodegenWrappers expr of
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
                  PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB v))
                NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> PayloadEmpty
                NeutralExpr (Branch bs def) ->
                  Array.foldl (\acc (Pair _ b) -> mergePayload acc (inferMaybeOut curB b)) (inferMaybeOut curB def) (NonEmptyArray.toArray bs)
                NeutralExpr (Let mbId lvl v b) ->
                  let nm = case mbId of
                        Just (Ident n) -> sanitizeIdent n
                        Nothing -> "lvl_" <> show (unwrap lvl)
                      vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB v
                  in inferMaybeOut (Map.insert nm vTy curB) b
                NeutralExpr (Fail _) -> PayloadEmpty
                _ -> PayloadOpaque
              outMaybePayload = case inferMaybeOut loopBound body of
                PayloadType t -> PayloadType t
                _ -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) of
                  ADT fqn _ [ inner ] | fqn == "Data.Maybe.Maybe" || fqn == "Maybe" -> PayloadType (unwrapType inner)
                  _ -> case unwrapType appTy of
                    Array inner -> case unwrapType inner of
                      Int -> PayloadType Int
                      Number -> PayloadType Number
                      _ -> PayloadOpaque
                    _ -> PayloadOpaque
              outIsInt = isNothing reuseContext.targetArrayPush && case outMaybePayload of
                PayloadType Int -> true
                _ -> false
              outIsNum = isNothing reuseContext.targetArrayPush && case outMaybePayload of
                PayloadType Number -> true
                _ -> false
              mmParMb = if isJust reuseContext.targetArrayPush then Nothing else analyzeParBody valueEnums currentMod baseCtx bound [ elParam ] ParFilter body
              gpuMmMb = mmParMb >>= \plan -> if outIsInt then tryPlanGpuMapMaybe currentMod aritiesMap baseCtx bound plan elParam elTy body else Nothing
              outElemTy = if outIsInt then Int else if outIsNum then Number else Any
              useRawPtr = isNothing reuseContext.targetArrayPush && (outIsInt || outIsNum)
              outDecl = if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int32_array(__mm_out)" else if outIsNum then "crate::mk_number_array(__mm_out)" else "crate::mk_array(__mm_out)"
              emitMmPush curCtx curBound curAlive v = case reuseContext.targetArrayPush of
                Just (PushVec pv) -> case localVarName v >>= \nm -> Map.lookup nm curCtx.packedStr7Vars of
                  Just pkVar | outElemTy == Any ->
                    "{ let __pk_b = " <> pkVar <> ".to_be_bytes(); let __pk_s = unsafe { std::str::from_utf8_unchecked(__pk_b.get_unchecked(..((__pk_b[7] as usize) - 1))) }; " <> pv <> ".push(purust_core::mk_shared_string(__pk_s.to_owned())); }"
                  _ ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound curAlive false v
                        act = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                    in pv <> ".push(" <> boxUnbox renames valueEnums globalClassFields currentMod outElemTy act raw <> ");"
                Just (PushFlatRec _ _) -> ""
                Just (PushFlatRecStack _ _ _ _) -> ""
                Just (YieldStr cb) -> case localVarName v of
                  Just nm | Just pkVar <- Map.lookup nm curCtx.packedStr7Vars ->
                    "{ let __pk_b = " <> pkVar <> ".to_be_bytes(); let __pk_s = unsafe { std::str::from_utf8_unchecked(__pk_b.get_unchecked(..((__pk_b[7] as usize) - 1))) }; " <> cb <> "(" <> pkVar <> ", __pk_s); }"
                  Just nm | Set.member nm curCtx.stackStrVars -> cb <> "(0u64, " <> nm <> ".as_str());"
                  Just nm | Set.member nm curCtx.borrowedStrVars -> cb <> "(0u64, " <> nm <> ");"
                  _ ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound curAlive false v
                        act = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                    in cb <> "(0u64, (" <> boxUnbox renames valueEnums globalClassFields currentMod String act raw <> ").as_str());"
                Nothing -> case localVarName v >>= \nm -> Map.lookup nm curCtx.packedStr7Vars of
                  Just pkVar | outElemTy == Any ->
                    "{ let __pk_b = " <> pkVar <> ".to_be_bytes(); let __pk_s = unsafe { std::str::from_utf8_unchecked(__pk_b.get_unchecked(..((__pk_b[7] as usize) - 1))) }; __mm_out.push(purust_core::mk_shared_string(__pk_s.to_owned())); }"
                  _ ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound curAlive false v
                        act = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                        valCode = boxUnbox renames valueEnums globalClassFields currentMod outElemTy act raw
                        storeExpr = if outIsInt then "(" <> valCode <> ") as i32" else valCode
                    in if useRawPtr then
                         "{ let __mm_v = " <> storeExpr <> "; unsafe { *__mm_ptr.add(__mm_len) = __mm_v; } __mm_len += 1; }"
                       else
                         "__mm_out.push(" <> storeExpr <> ");"
              emitMmPushVal valExpr = case reuseContext.targetArrayPush of
                Just (PushVec pv) -> pv <> ".push(" <> valExpr <> ".clone());"
                Just (PushFlatRec _ _) -> ""
                Just (PushFlatRecStack _ _ _ _) -> ""
                Just (YieldStr cb) -> cb <> "(0u64, " <> valExpr <> ".unwrap_string_ref());"
                Nothing ->
                  let storeExpr = if outIsInt then "(" <> valExpr <> ").unwrap_int() as i32" else if outIsNum then "(" <> valExpr <> ").unwrap_number()" else valExpr <> ".clone()"
                  in if useRawPtr then
                       "{ let __mm_v = " <> storeExpr <> "; unsafe { *__mm_ptr.add(__mm_len) = __mm_v; } __mm_len += 1; }"
                     else
                       "__mm_out.push(" <> storeExpr <> ");"
              genStep tplMap curCtx curBound curAlive stepExpr =
                let boxStepWith ty cb ca e =
                      let raw = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields cb ca false e
                          act = inferTypeExpr currentMod aritiesMap globalClassFields cb e
                      in boxUnbox renames valueEnums globalClassFields currentMod ty act raw
                in case stripCodegenWrappers stepExpr of
                  NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
                    emitMmPush curCtx curBound curAlive v
                  NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> "{}"
                  NeutralExpr (Branch bs def) ->
                    let bsArr = NonEmptyArray.toArray bs
                        parts = Array.mapWithIndex (\i (Pair c b) ->
                          let rest = Array.drop (i + 1) bsArr
                              vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                              cCode = boxStepWith Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                          in "if " <> cCode <> " { " <> genStep tplMap curCtx curBound curAlive b <> " }"
                        ) bsArr
                    in String.joinWith " else " parts <> " else { " <> genStep tplMap curCtx curBound curAlive def <> " }"
                  NeutralExpr (Let mbId lvl v b) ->
                    let nm = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                        bodyCtx = shadowReuseVars [ nm ] curCtx
                        bVars = freeVariables b
                        vAlive = Set.union curAlive bVars
                        isStrAppendV = case stripCodegenWrappers v of
                          NeutralExpr (PrimOp (Op2 OpStringAppend _ _)) -> true
                          _ -> false
                        mbSS =
                          if isStrAppendV && Set.member nm bVars && shouldUseStackStr currentMod aritiesMap curCtx.strBorrowFns nm b then
                            tryEmitStackStrAppend emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive v
                          else Nothing
                    in case mbSS, Map.lookup nm tplMap of
                      Just ssCode, Just tplVar
                        | Just t <- extractStrCharStr currentMod v
                        , localVarName t.ch == Just elParam
                        , onlyPacked7StrUses currentMod curCtx nm b ->
                            let pkVar = "__purust_pk_" <> nm
                                pkCtx = bodyCtx { packedStr7Vars = Map.insert nm pkVar bodyCtx.packedStr7Vars }
                                ssCtx = bodyCtx { stackStrVars = Set.insert nm bodyCtx.stackStrVars }
                                chExpr = if unwrapType elTy == Char then elParam else "(" <> elParam <> ").unwrap_char()"
                                fastArm = genStep Map.empty pkCtx (Map.insert nm String curBound) curAlive b
                                slowArm = genStep Map.empty ssCtx (Map.insert nm String curBound) curAlive b
                                coldShadow = if unwrapType elTy == Char then "let mut " <> elParam <> " = " <> elParam <> "; " else ""
                            in "{ let " <> pkVar <> ": u64 = " <> tplVar <> ".pack_char(" <> chExpr <> "); if " <> pkVar <> " != 0 { " <> fastArm <> " } else { " <> coldShadow <> "purust_core::cold_call(|| { let mut " <> nm <> " = " <> ssCode <> "; " <> slowArm <> " }); } }"
                      Just ssCode, _ ->
                        let nextCtx = bodyCtx { stackStrVars = Set.insert nm bodyCtx.stackStrVars }
                        in "{ let mut " <> nm <> " = " <> ssCode <> "; " <> genStep (Map.delete nm tplMap) nextCtx (Map.insert nm String curBound) curAlive b <> " }"
                      Nothing, _ ->
                        let vCode = emitExpr renames valueEnums currentMod allZeroArity curCtx Nothing aritiesMap globalClassFields curBound vAlive false v
                            vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                            dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
                        in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (Map.delete nm tplMap) bodyCtx (Map.insert nm vTy curBound) curAlive b <> " }"
                  NeutralExpr (Fail _) -> "unimplemented!()"
                  _ ->
                    let mCode = boxStepWith maybeAdt curBound curAlive stepExpr
                    in "{ let __mm_m: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; if let " <> maybePrefix <> "Maybe::Just(__mm_v) = __mm_m.as_ref() { " <> emitMmPushVal "__mm_v" <> " } }"
              stepCode = genStep Map.empty bodyReuse loopBound loopAlive body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __mm_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__mm_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__mm_el" <> ";\n" else ""
              mbConstChars = case directCallName currentMod arr >>= \fnNm -> Map.lookup fnNm reuseContext.constCharArrays of
                Just cs -> Just cs
                Nothing -> case stripCodegenWrappers arr of
                  NeutralExpr (Lit (LitArray xs)) | not (Array.null xs) && Array.length xs <= 64 ->
                    traverse (\x -> case stripCodegenWrappers x of
                      NeutralExpr (Lit (LitChar c)) -> Just c
                      _ -> Nothing) xs
                  _ -> Nothing
              mmScalarSliceUnwrap = case unwrapType elTy of
                Char -> Just "unwrap_char"
                Boolean -> Just "unwrap_bool"
                Int -> Just "unwrap_int"
                Number -> Just "unwrap_number"
                _ -> Nothing
              boxedLoopCode = case mmScalarSliceUnwrap of
                Just unw | elParam /= "_" ->
                  "    if let std::option::Option::Some(__mm_slice) = __mm_arr.boxed_array_slice_now() {\n" <>
                  "        for __mm_el in __mm_slice.iter() {\n" <>
                  "            let mut " <> elParam <> " = (__mm_el)." <> unw <> "();\n" <>
                  "            " <> stepCode <> "\n        }\n" <>
                  "    } else {\n" <>
                  "        for __mm_el in __mm_arr.array_iter() {\n" <> bindElBoxed <> "            " <> stepCode <> "\n        }\n    }\n"
                _ ->
                  "    if let std::option::Option::Some(__mm_slice) = __mm_arr.boxed_array_slice_now() {\n" <>
                  "        for __mm_el_r in __mm_slice.iter() {\n            let __mm_el = __mm_el_r.clone();\n" <> bindElBoxed <> "            " <> stepCode <> "\n        }\n" <>
                  "    } else {\n" <>
                  "        for __mm_el in __mm_arr.array_iter() {\n" <> bindElBoxed <> "            " <> stepCode <> "\n        }\n    }\n"
              loopCore =
                if unwrapType elTy == Int || unwrapType elTy == Any then
                  "    match purust_core::IntItemsRef::from(&__mm_arr) {\n        purust_core::IntItemsRef::Ints32(__mm_ints) => {\n            for &__mm_el32 in __mm_ints.iter() {\n                let __mm_el: i64 = __mm_el32 as i64;\n" <> bindElInt <> "                " <> stepCode <> "\n            }\n        }\n        purust_core::IntItemsRef::Ints(__mm_ints) => {\n            for &__mm_el in __mm_ints.iter() {\n" <> bindElInt <> "                " <> stepCode <> "\n            }\n        }\n        _ => {\n        " <> boxedLoopCode <> "        }\n    }\n"
                else boxedLoopCode
              code = case mbConstChars of
                Just cs | unwrapType elTy == Char || unwrapType elTy == Any ->
                  let emitTplStrRef e = case stripCodegenWrappers e of
                        NeutralExpr (Lit (LitString s)) -> Just (rustStrLiteral s)
                        _ -> case localVarName e of
                          Just nm | Set.member nm baseCtx.borrowedStrVars -> Just nm
                          Just nm | Set.member nm baseCtx.stackStrVars -> Just (nm <> ".as_str()")
                          Just nm | map unwrapType (Map.lookup nm bound) == Just String -> Just (nm <> ".as_str()")
                          _ -> Nothing
                      rawTpls = if elParam == "_" then [] else collectStrCharTemplates currentMod elParam body
                      nameCounts = Array.foldl (\m t -> Map.alter (\c -> Just (fromMaybe 0 c + 1)) t.letName m) Map.empty rawTpls
                      hoistedTpls = Array.mapMaybe (\t ->
                        if Map.lookup t.letName nameCounts /= Just 1 then Nothing
                        else do
                          preRef <- emitTplStrRef t.pre
                          sufRef <- emitTplStrRef t.suf
                          let tv = "__purust_tpl_" <> t.letName
                          pure { letName: t.letName, tv, decl: "    let " <> tv <> " = purust_core::StrCharTemplate::new(" <> preRef <> ", " <> sufRef <> ");\n" }
                      ) rawTpls
                      tplMap = Map.fromFoldable (map (\t -> Tuple t.letName t.tv) hoistedTpls)
                      tplDecls = String.joinWith "" (map _.decl hoistedTpls)
                      charStepCode = if Map.isEmpty tplMap then stepCode else genStep tplMap bodyReuse loopBound loopAlive body
                      charLoop =
                        tplDecls <>
                        "    for __mm_ch in [" <> String.joinWith ", " (map rustCharLiteral cs) <> "] {\n" <>
                        (if elParam /= "_" then
                           if unwrapType elTy == Char then "        let mut " <> elParam <> ": char = __mm_ch;\n"
                           else "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Char "__mm_ch" <> ";\n"
                         else "") <>
                        "        " <> charStepCode <> "\n    }\n"
                  in case reuseContext.targetArrayPush of
                    Just _ -> "{\n" <> charLoop <> "}"
                    Nothing ->
                      if useRawPtr then
                        "{\n    let mut __mm_out: " <> outDecl <> " = std::vec::Vec::with_capacity(" <> show (Array.length cs) <> ");\n    let __mm_ptr = __mm_out.as_mut_ptr();\n    let mut __mm_len: usize = 0;\n" <> charLoop <> "    unsafe { __mm_out.set_len(__mm_len); }\n    " <> outWrap <> "\n}"
                      else
                        "{\n    let mut __mm_out: " <> outDecl <> " = std::vec::Vec::with_capacity(" <> show (Array.length cs) <> ");\n" <> charLoop <> "    " <> outWrap <> "\n}"
                _ -> case reuseContext.targetArrayPush of
                  Just _ ->
                    "{\n    let __mm_arr = " <> arrCode <> ";\n" <> loopCore <> "}"
                  Nothing ->
                    let seqMm =
                          if useRawPtr then
                            "    let mut __mm_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__mm_arr.array_len());\n    let __mm_ptr = __mm_out.as_mut_ptr();\n    let mut __mm_len: usize = 0;\n" <> loopCore <> "    unsafe { __mm_out.set_len(__mm_len); }\n    " <> outWrap
                          else
                            "    let mut __mm_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__mm_arr.array_len());\n" <> loopCore <> "    " <> outWrap
                    in "{\n    let __mm_arr = " <> arrCode <> ";\n" <> wrapGpu3TierMapMaybeI32 gpuMmMb "__mm_arr" seqMm <> "\n}"
          in let mmExpl = explainMapMaybeSite valueEnums currentMod reuseContext bound [ elParam ] elTy outElemTy body mmParMb (map _.minLen gpuMmMb) code
             in if isJust reuseContext.targetArrayPush then mmExpl else boxUnbox renames valueEnums globalClassFields currentMod appTy Any mmExpl
        Nothing -> "unimplemented!()"

    ArrayBindArray { fn: fExpr, arr } ->
      case extractDirectAbsParams 1 fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy0 = fromMaybe Any (Array.index argTys 0)
              elTy = case unwrapType elTy0 of
                Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
                  Array elemT -> case unwrapType elemT of
                    Record (Row _ Nothing) -> elemT
                    Int -> Int
                    Number -> Number
                    _ -> elTy0
                  _ -> elTy0
                _ -> elTy0
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              inferArrayBindElem curB e = case stripCodegenWrappers e of
                NeutralExpr (Lit (LitArray [ single ])) ->
                  Just (inferTypeExpr currentMod aritiesMap globalClassFields curB single)
                NeutralExpr (Let lId lLvl lVal lBody) ->
                  let lNm = case lId of
                        Just (Ident s) -> sanitizeIdent s
                        Nothing -> "lvl_" <> show (unwrap lLvl)
                      lTy = inferTypeExpr currentMod aritiesMap globalClassFields curB lVal
                  in inferArrayBindElem (Map.insert lNm lTy curB) lBody
                NeutralExpr (Branch bs fb) -> case inferArrayBindElem curB fb of
                  Just t -> Just t
                  Nothing -> Array.findMap (\(Pair _ arm) -> inferArrayBindElem curB arm) (NonEmptyArray.toArray bs)
                NeutralExpr (App bFn bArgs)
                  | directCallName currentMod bFn == Just "Control_Bind_arrayBind"
                  , [ innerArr, innerCb ] <- NonEmptyArray.toArray bArgs
                  , Just (Tuple [ p ] innerBody) <- extractDirectAbsParams 1 innerCb ->
                      let pTy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB innerArr) of
                            Array et -> et
                            _ -> Int
                      in inferArrayBindElem (if p /= "_" then Map.insert p pTy curB else curB) innerBody
                NeutralExpr (UncurriedApp bFn [ innerArr, innerCb ])
                  | directCallName currentMod bFn == Just "Control_Bind_arrayBind"
                  , Just (Tuple [ p ] innerBody) <- extractDirectAbsParams 1 innerCb ->
                      let pTy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB innerArr) of
                            Array et -> et
                            _ -> Int
                      in inferArrayBindElem (if p /= "_" then Map.insert p pTy curB else curB) innerBody
                _ -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB e) of
                  Array et -> Just et
                  _ -> Nothing
              mbFlatOut = if isJust reuseContext.targetArrayPush then Nothing else case unwrapType appTy of
                Array el -> case resolveFlatRec baseCtx renames el of
                  Just r -> Just r
                  Nothing -> inferArrayBindElem loopBound body >>= resolveFlatRec baseCtx renames
                _ -> inferArrayBindElem loopBound body >>= resolveFlatRec baseCtx renames
              mbStackReuse = case reuseContext.targetArrayPush, mbFlatOut of
                Nothing, Just outRec -> do
                  cap <- exactSmallFlatBindLen currentMod arr body
                  srcVar <- findReusableFlatRecSrc currentMod baseCtx renames valueEnums mbLoop bound alive elParam outRec.structName arr body
                  pure { srcVar, structName: outRec.structName, cap }
                _, _ -> Nothing
              outTarget = case reuseContext.targetArrayPush, mbStackReuse, mbFlatOut of
                Just t, _, _ -> t
                Nothing, Just sr, _ -> PushFlatRecStack "__ab_buf" "__ab_idx" sr.structName sr.cap
                Nothing, Nothing, Just outRec -> PushFlatRec "__ab_out" outRec.structName
                Nothing, Nothing, Nothing -> PushVec "__ab_out"
              hoistedFlatReads =
                if isJust reuseContext.targetArrayPush then []
                else collectFlatRecSliceReads currentMod baseCtx renames valueEnums bound elParam body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __ab_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__ab_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__ab_el" <> ";\n" else ""
              mbRangeArr = case stripCodegenWrappers arr of
                NeutralExpr (UncurriedApp rFn [ loE, hiE ]) | directCallName currentMod rFn == Just "Data_Array_rangeImpl" ->
                  Just { loE, hiE }
                NeutralExpr (App rFn rArgs)
                  | directCallName currentMod rFn == Just "Data_Array_range"
                  , [ loE, hiE ] <- NonEmptyArray.toArray rArgs ->
                      Just { loE, hiE }
                _ -> Nothing
              constRangeCap :: NeutralExpr -> Maybe Int
              constRangeCap e = case stripCodegenWrappers e of
                NeutralExpr (UncurriedApp rFn [ loE, hiE ]) | directCallName currentMod rFn == Just "Data_Array_rangeImpl" ->
                  case stripCodegenWrappers loE, stripCodegenWrappers hiE of
                    NeutralExpr (Lit (LitInt a)), NeutralExpr (Lit (LitInt b)) ->
                      let d = if a <= b then b - a + 1 else a - b + 1
                      in if d > 0 && d <= 4096 then Just d else Nothing
                    _, _ -> Nothing
                NeutralExpr (App rFn rArgs)
                  | directCallName currentMod rFn == Just "Data_Array_range"
                  , [ loE, hiE ] <- NonEmptyArray.toArray rArgs ->
                      case stripCodegenWrappers loE, stripCodegenWrappers hiE of
                        NeutralExpr (Lit (LitInt a)), NeutralExpr (Lit (LitInt b)) ->
                          let d = if a <= b then b - a + 1 else a - b + 1
                          in if d > 0 && d <= 4096 then Just d else Nothing
                        _, _ -> Nothing
                _ -> Nothing
              estimateBodyCap :: NeutralExpr -> Int
              estimateBodyCap e = case stripCodegenWrappers e of
                NeutralExpr (Lit (LitArray xs)) -> Array.length xs
                NeutralExpr (App bFn bArgs)
                  | directCallName currentMod bFn == Just "Control_Bind_arrayBind"
                  , [ innerArr, innerCb ] <- NonEmptyArray.toArray bArgs ->
                      case constRangeCap innerArr of
                        Just n ->
                          let innerMult = case extractDirectAbsParams 1 innerCb of
                                Just (Tuple _ innerBody) -> max 1 (estimateBodyCap innerBody)
                                Nothing -> 1
                          in min 65536 (n * innerMult)
                        Nothing -> 1
                NeutralExpr (UncurriedApp bFn [ innerArr, innerCb ])
                  | directCallName currentMod bFn == Just "Control_Bind_arrayBind" ->
                      case constRangeCap innerArr of
                        Just n ->
                          let innerMult = case extractDirectAbsParams 1 innerCb of
                                Just (Tuple _ innerBody) -> max 1 (estimateBodyCap innerBody)
                                Nothing -> 1
                          in min 65536 (n * innerMult)
                        Nothing -> 1
                _ -> 1
              mbIntLitArr = case stripCodegenWrappers arr of
                NeutralExpr (Lit (LitArray xs)) | not (Array.null xs) && Array.all (\a -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound a) == Int) xs ->
                  Just xs
                _ -> Nothing
              outVecInit = case mbRangeArr, constRangeCap arr of
                Just _, Just n ->
                  let mult = max 1 (estimateBodyCap body)
                  in "std::vec::Vec::with_capacity(" <> show (min 65536 (n * mult)) <> ")"
                _, _ -> "std::vec::Vec::new()"
              emitLoopWith curBase =
                let pushCtx = curBase { targetArrayPush = Just outTarget }
                    bodyPushCode = emitExpr renames valueEnums currentMod allZeroArity pushCtx Nothing aritiesMap globalClassFields loopBound loopAlive false body
                in case mbRangeArr of
                  Just { loE, hiE } ->
                    let effElTy = if unwrapType elTy == Any then Int else elTy
                        rngLoopBound = if elParam /= "_" then Map.insert elParam effElTy bound else bound
                        rngBodyPushCode = if effElTy == elTy then bodyPushCode else emitExpr renames valueEnums currentMod allZeroArity pushCtx Nothing aritiesMap globalClassFields rngLoopBound loopAlive false body
                        rngBindEl = if elParam /= "_" then if unwrapType effElTy == Int then "            let mut " <> elParam <> ": i64 = __ab_el;\n" else bindElInt else ""
                        loCode = boxToWithAlive Int bound (Set.unions [ alive, outerFree, freeVariables hiE ]) loE
                        hiCode = boxToWithAlive Int bound (Set.union alive outerFree) hiE
                    in case stripCodegenWrappers loE, stripCodegenWrappers hiE of
                      NeutralExpr (Lit (LitInt loI)), NeutralExpr (Lit (LitInt hiI)) ->
                        if loI <= hiI then
                          "    for __ab_el in " <> show loI <> "i64..=" <> show hiI <> "i64 {\n" <> rngBindEl <> "        " <> rngBodyPushCode <> "\n    }\n"
                        else
                          "    for __ab_el in (" <> show hiI <> "i64..=" <> show loI <> "i64).rev() {\n" <> rngBindEl <> "        " <> rngBodyPushCode <> "\n    }\n"
                      _, _ ->
                        "    let __ab_lo: i64 = " <> loCode <> ";\n"
                        <> "    let __ab_hi: i64 = " <> hiCode <> ";\n"
                        <> "    if __ab_lo <= __ab_hi {\n"
                        <> "        for __ab_el in __ab_lo..=__ab_hi {\n" <> rngBindEl <> "            " <> rngBodyPushCode <> "\n        }\n"
                        <> "    } else {\n"
                        <> "        for __ab_el in (__ab_hi..=__ab_lo).rev() {\n" <> rngBindEl <> "            " <> rngBodyPushCode <> "\n        }\n"
                        <> "    }\n"
                  Nothing -> case mbIntLitArr of
                    Just xs ->
                      let effElTy = if unwrapType elTy == Any then Int else elTy
                          litLoopBound = if elParam /= "_" then Map.insert elParam effElTy bound else bound
                          litBodyPushCode = if effElTy == elTy then bodyPushCode else emitExpr renames valueEnums currentMod allZeroArity pushCtx Nothing aritiesMap globalClassFields litLoopBound loopAlive false body
                          litBindEl = if elParam /= "_" then if unwrapType effElTy == Int then "            let mut " <> elParam <> ": i64 = __ab_el;\n" else bindElInt else ""
                          elemCodes = Array.mapWithIndex (\i a ->
                            let subsequent = Array.drop (i + 1) xs
                                aAlive = Set.union (Set.union alive outerFree) (Array.foldl Set.union Set.empty (map freeVariables subsequent))
                            in boxToWithAlive Int bound aAlive a
                          ) xs
                      in "    for __ab_el in [" <> String.joinWith ", " elemCodes <> "] {\n" <> litBindEl <> "        " <> litBodyPushCode <> "\n    }\n"
                    Nothing ->
                      let arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
                      in "    let __ab_arr = " <> arrCode <> ";\n" <>
                         (if unwrapType elTy == Int || unwrapType elTy == Any then
                           "    match purust_core::IntItemsRef::from(&__ab_arr) {\n" <>
                           "        purust_core::IntItemsRef::Ints32(__ab_ints) => {\n" <>
                           "            for &__ab_el32 in __ab_ints.iter() {\n                let __ab_el: i64 = __ab_el32 as i64;\n" <> bindElInt <> "                " <> bodyPushCode <> "\n            }\n" <>
                           "        }\n" <>
                           "        purust_core::IntItemsRef::Ints(__ab_ints) => {\n" <>
                           "            for &__ab_el in __ab_ints.iter() {\n" <> bindElInt <> "                " <> bodyPushCode <> "\n            }\n" <>
                           "        }\n" <>
                           "        _ => {\n" <>
                           "            for __ab_el in __ab_arr.array_iter() {\n" <> bindElBoxed <> "                " <> bodyPushCode <> "\n            }\n" <>
                           "        }\n" <>
                           "    }\n"
                         else
                           "    for __ab_el in __ab_arr.array_iter() {\n" <> bindElBoxed <> "        " <> bodyPushCode <> "\n    }\n")
              loopBody = case hoistedFlatReads of
                [ f0 ] ->
                  let fastBase = baseCtx { flatRecSliceVars = Map.insert f0.varName { structName: f0.structName, fieldSet: f0.fieldSet, sliceVar: f0.sliceVar } baseCtx.flatRecSliceVars }
                  in "    if let std::option::Option::Some(" <> f0.sliceVar <> ") = (" <> f0.varName <> ").borrow_flat_records::<purust_core::" <> f0.structName <> ">() {\n" <> emitLoopWith fastBase <> "    } else {\n" <> emitLoopWith baseCtx <> "    }\n"
                [ f0, f1 ] ->
                  let fastBase = baseCtx { flatRecSliceVars = Map.insert f1.varName { structName: f1.structName, fieldSet: f1.fieldSet, sliceVar: f1.sliceVar } (Map.insert f0.varName { structName: f0.structName, fieldSet: f0.fieldSet, sliceVar: f0.sliceVar } baseCtx.flatRecSliceVars) }
                  in "    if let (std::option::Option::Some(" <> f0.sliceVar <> "), std::option::Option::Some(" <> f1.sliceVar <> ")) = ((" <> f0.varName <> ").borrow_flat_records::<purust_core::" <> f0.structName <> ">(), (" <> f1.varName <> ").borrow_flat_records::<purust_core::" <> f1.structName <> ">()) {\n" <> emitLoopWith fastBase <> "    } else {\n" <> emitLoopWith baseCtx <> "    }\n"
                _ -> emitLoopWith baseCtx
              code = case reuseContext.targetArrayPush, mbStackReuse, mbFlatOut of
                Just _, _, _ -> "{\n" <> loopBody <> "}"
                Nothing, Just sr, _ ->
                  "{\n    let mut __ab_buf: [purust_core::" <> sr.structName <> "; " <> show sr.cap <> "] = std::array::from_fn(|_| purust_core::" <> sr.structName <> "::default());\n"
                  <> "    let mut __ab_idx: usize = 0;\n"
                  <> loopBody
                  <> "    if __ab_idx == " <> show sr.cap <> " {\n"
                  <> "        let mut __ab_src = " <> sr.srcVar <> ";\n"
                  <> "        if let std::option::Option::Some(__ab_dst) = __ab_src.try_mut_flat_records::<purust_core::" <> sr.structName <> ">().filter(|__s| __s.len() == " <> show sr.cap <> ") {\n"
                  <> "            for (__ab_d, __ab_s) in __ab_dst.iter_mut().zip(__ab_buf) { *__ab_d = __ab_s; }\n"
                  <> "            __ab_src\n"
                  <> "        } else {\n"
                  <> "            purust_core::mk_flat_records(__ab_buf.into_iter().collect())\n"
                  <> "        }\n"
                  <> "    } else {\n"
                  <> "        purust_core::mk_flat_records(__ab_buf.into_iter().take(__ab_idx).collect())\n"
                  <> "    }\n}"
                Nothing, Nothing, Just outRec -> "{\n    let mut __ab_out: std::vec::Vec<purust_core::" <> outRec.structName <> "> = " <> outVecInit <> ";\n" <> loopBody <> "    purust_core::mk_flat_records(__ab_out)\n}"
                Nothing, Nothing, Nothing -> "{\n    let mut __ab_out: std::vec::Vec<crate::UnknownType> = " <> outVecInit <> ";\n" <> loopBody <> "    crate::mk_array(__ab_out)\n}"
          in if isJust reuseContext.targetArrayPush then code else boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    PartitionArray { pred, arr } ->
      case extractDirectAbsParams 1 pred of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy0 = fromMaybe Any (Array.index argTys 0)
              elTy = case unwrapType elTy0 of
                Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
                  Array elemT -> case unwrapType elemT of
                    Record (Row _ Nothing) -> elemT
                    Int -> Int
                    Number -> Number
                    _ -> elTy0
                  _ -> elTy0
                _ -> elTy0
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              predCode = boxToWithAlive Boolean loopBound loopAlive body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __pt_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__pt_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__pt_el.clone()" <> ";\n" else ""
              code =
                "{\n    let __pt_arr = " <> arrCode <> ";\n    let (__pt_yes, __pt_no) = match purust_core::IntItemsRef::from(&__pt_arr) {\n" <>
                (if unwrapType elTy == Int || unwrapType elTy == Any then
                  "        purust_core::IntItemsRef::Bytes(__pt_ints) => {\n            let mut __y: std::vec::Vec<u8> = std::vec::Vec::with_capacity(__pt_ints.len());\n            let mut __n: std::vec::Vec<u8> = std::vec::Vec::with_capacity(__pt_ints.len());\n            for &__pt_el8 in __pt_ints.iter() {\n                let __pt_el: i64 = __pt_el8 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { __y.push(__pt_el8); } else { __n.push(__pt_el8); }\n            }\n            (crate::mk_byte_array(__y), crate::mk_byte_array(__n))\n        }\n" <>
                  "        purust_core::IntItemsRef::Ints32(__pt_ints) => {\n            let mut __y: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__pt_ints.len());\n            let mut __n: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__pt_ints.len());\n            for &__pt_el32 in __pt_ints.iter() {\n                let __pt_el: i64 = __pt_el32 as i64;\n" <> bindElInt <> "                if " <> predCode <> " { __y.push(__pt_el32); } else { __n.push(__pt_el32); }\n            }\n            (crate::mk_int32_array(__y), crate::mk_int32_array(__n))\n        }\n" <>
                  "        purust_core::IntItemsRef::Ints(__pt_ints) => {\n            let mut __y: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__pt_ints.len());\n            let mut __n: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__pt_ints.len());\n            for &__pt_el in __pt_ints.iter() {\n" <> bindElInt <> "                if " <> predCode <> " { __y.push(__pt_el); } else { __n.push(__pt_el); }\n            }\n            (crate::mk_int_array(__y), crate::mk_int_array(__n))\n        }\n"
                else "") <>
                "        purust_core::IntItemsRef::Boxed(__pt_vals) => {\n            let mut __y: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__pt_vals.len());\n            let mut __n: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__pt_vals.len());\n            for __pt_el in __pt_vals.iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { __y.push(__pt_el.clone()); } else { __n.push(__pt_el.clone()); }\n            }\n            (crate::mk_array(__y), crate::mk_array(__n))\n        }\n" <>
                "        _ => {\n            let mut __y: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n            let mut __n: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n            for __pt_el in __pt_arr.array_iter() {\n" <> bindElBoxed <> "                if " <> predCode <> " { __y.push(__pt_el); } else { __n.push(__pt_el); }\n            }\n            (crate::mk_array(__y), crate::mk_array(__n))\n        }\n    };\n    let mut __pt_rec = purust_core::Record_a::default();\n    __pt_rec.set_field(\"yes\", __pt_yes);\n    __pt_rec.set_field(\"no\", __pt_no);\n    purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(__pt_rec))\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    SpanArray { pred, arr } ->
      case extractDirectAbsParams 1 pred of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound pred)
              elParam = fromMaybe "_" (Array.index params 0)
              elTy0 = fromMaybe Any (Array.index argTys 0)
              elTy = case unwrapType elTy0 of
                Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
                  Array elemT -> case unwrapType elemT of
                    Record (Row _ Nothing) -> elemT
                    Int -> Int
                    Number -> Number
                    _ -> elTy0
                  _ -> elTy0
                _ -> elTy0
              loopBound = if elParam /= "_" then Map.insert elParam elTy bound else bound
              outerFree = Set.delete elParam (freeVariables body)
              loopAlive = Set.delete elParam (Set.union alive outerFree)
              arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
              predCode = boxToWithAlive Boolean loopBound loopAlive body
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "                let mut " <> elParam <> ": i64 = __sp_el;\n" else "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__sp_el)" <> ";\n" else ""
              bindElBoxed = if elParam /= "_" then "                let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__sp_el.clone()" <> ";\n" else ""
              code =
                "{\n    let __sp_arr = " <> arrCode <> ";\n    let (__sp_init, __sp_rest) = match purust_core::IntItemsRef::from(&__sp_arr) {\n" <>
                (if unwrapType elTy == Int || unwrapType elTy == Any then
                  "        purust_core::IntItemsRef::Bytes(__sp_ints) => {\n            let mut __sp_idx = __sp_ints.len();\n            for (__sp_i, &__sp_el8) in __sp_ints.iter().enumerate() {\n                let __sp_el: i64 = __sp_el8 as i64;\n" <> bindElInt <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::Value::EmptyArray, __sp_arr.clone()) } else if __sp_idx == __sp_ints.len() { (__sp_arr.clone(), crate::Value::EmptyArray) } else { (crate::mk_byte_array(__sp_ints[..__sp_idx].to_vec()), crate::mk_byte_array(__sp_ints[__sp_idx..].to_vec())) }\n        }\n" <>
                  "        purust_core::IntItemsRef::Ints32(__sp_ints) => {\n            let mut __sp_idx = __sp_ints.len();\n            for (__sp_i, &__sp_el32) in __sp_ints.iter().enumerate() {\n                let __sp_el: i64 = __sp_el32 as i64;\n" <> bindElInt <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::mk_int32_array(std::vec::Vec::new()), __sp_arr.clone()) } else if __sp_idx == __sp_ints.len() { (__sp_arr.clone(), crate::mk_int32_array(std::vec::Vec::new())) } else { (crate::mk_int32_array(__sp_ints[..__sp_idx].to_vec()), crate::mk_int32_array(__sp_ints[__sp_idx..].to_vec())) }\n        }\n" <>
                  "        purust_core::IntItemsRef::Ints(__sp_ints) => {\n            let mut __sp_idx = __sp_ints.len();\n            for (__sp_i, &__sp_el) in __sp_ints.iter().enumerate() {\n" <> bindElInt <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::mk_int_array(std::vec::Vec::new()), __sp_arr.clone()) } else if __sp_idx == __sp_ints.len() { (__sp_arr.clone(), crate::mk_int_array(std::vec::Vec::new())) } else { (crate::mk_int_array(__sp_ints[..__sp_idx].to_vec()), crate::mk_int_array(__sp_ints[__sp_idx..].to_vec())) }\n        }\n"
                else "") <>
                "        purust_core::IntItemsRef::Boxed(__sp_vals) => {\n            let mut __sp_idx = __sp_vals.len();\n            for (__sp_i, __sp_el) in __sp_vals.iter().enumerate() {\n" <> bindElBoxed <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::mk_array(std::vec::Vec::new()), __sp_arr.clone()) } else if __sp_idx == __sp_vals.len() { (__sp_arr.clone(), crate::mk_array(std::vec::Vec::new())) } else { (crate::mk_array(__sp_vals[..__sp_idx].to_vec()), crate::mk_array(__sp_vals[__sp_idx..].to_vec())) }\n        }\n" <>
                "        _ => {\n            let __sp_vals = __sp_arr.unwrap_array();\n            let mut __sp_idx = __sp_vals.len();\n            for (__sp_i, __sp_el) in __sp_vals.iter().enumerate() {\n" <> bindElBoxed <> "                if !(" <> predCode <> ") { __sp_idx = __sp_i; break; }\n            }\n            if __sp_idx == 0 { (crate::mk_array(std::vec::Vec::new()), __sp_arr.clone()) } else if __sp_idx == __sp_vals.len() { (__sp_arr.clone(), crate::mk_array(std::vec::Vec::new())) } else { (crate::mk_array(__sp_vals[..__sp_idx].to_vec()), crate::mk_array(__sp_vals[__sp_idx..].to_vec())) }\n        }\n    };\n    let mut __sp_rec = purust_core::Record_a::default();\n    __sp_rec.set_field(\"init\", __sp_init);\n    __sp_rec.set_field(\"rest\", __sp_rest);\n    purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(__sp_rec))\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
        Nothing -> "unimplemented!()"

    ZipWithArray { fn: fExpr, xs, ys } ->
      case extractDirectAbsParams 2 fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              p0 = fromMaybe "_" (Array.index params 0)
              p1 = fromMaybe "_" (Array.index params 1)
              t0 = fromMaybe Any (Array.index argTys 0)
              t1 = fromMaybe Any (Array.index argTys 1)
              b0 = if p0 /= "_" then Map.insert p0 t0 bound else bound
              loopBound = if p1 /= "_" then Map.insert p1 t1 b0 else b0
              outerFree = Set.delete p1 (Set.delete p0 (freeVariables body))
              loopAlive = Set.delete p1 (Set.delete p0 (Set.union alive outerFree))
              xsCode = boxToWithAlive Any bound (Set.union alive (Set.union (freeVariables ys) outerFree)) xs
              ysCode = boxToWithAlive Any bound (Set.union alive outerFree) ys
              outZwTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body)
              outIsInt = outZwTy == Int
              outIsNum = outZwTy == Number
              outIsF32 = isFloat32Type outZwTy
              outElemTy = if outIsInt then Int else if outIsNum then Number else if outIsF32 then float32ExprType else Any
              outDecl = if outIsInt then "std::vec::Vec<i32>" else if outIsNum then "std::vec::Vec<f64>" else if outIsF32 then "std::vec::Vec<f32>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int32_array(__zw_out)" else if outIsNum then "crate::mk_number_array(__zw_out)" else if outIsF32 then "crate::mk_float32_array(__zw_out)" else "crate::mk_array(__zw_out)"
              bodyCode = boxToWithAlive outElemTy loopBound loopAlive body
              outElemPush = if outIsInt then "(" <> bodyCode <> ") as i32" else bodyCode
              bindP0Int = if p0 /= "_" then if unwrapType t0 == Int then "            let mut " <> p0 <> ": i64 = __zw_x;\n" else "            let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "crate::mk_int(__zw_x)" <> ";\n" else ""
              bindP1Int = if p1 /= "_" then if unwrapType t1 == Int then "            let mut " <> p1 <> ": i64 = __zw_y;\n" else "            let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "crate::mk_int(__zw_y)" <> ";\n" else ""
              bindP0Num = if p0 /= "_" then if unwrapType t0 == Number then "            let mut " <> p0 <> ": f64 = __zw_x;\n" else "            let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "crate::mk_number(__zw_x)" <> ";\n" else ""
              bindP1Num = if p1 /= "_" then if unwrapType t1 == Number then "            let mut " <> p1 <> ": f64 = __zw_y;\n" else "            let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "crate::mk_number(__zw_y)" <> ";\n" else ""
              bindP0F32 = if p0 /= "_" then if isFloat32Type t0 then "            let mut " <> p0 <> ": f32 = __zw_x;\n" else "            let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "crate::mk_float32(__zw_x)" <> ";\n" else ""
              bindP1F32 = if p1 /= "_" then if isFloat32Type t1 then "            let mut " <> p1 <> ": f32 = __zw_y;\n" else "            let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "crate::mk_float32(__zw_y)" <> ";\n" else ""
              bindP0Gen = if p0 /= "_" then "            let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "__zw_a.array_get(__zw_i)" <> ";\n" else ""
              bindP1Gen = if p1 /= "_" then "            let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "__zw_b.array_get(__zw_i)" <> ";\n" else ""
              bothIntFriendly = (unwrapType t0 == Int || unwrapType t0 == Any) && (unwrapType t1 == Int || unwrapType t1 == Any)
              bothNumFriendly = (unwrapType t0 == Number || unwrapType t0 == Any) && (unwrapType t1 == Number || unwrapType t1 == Any)
              bothF32Friendly = (isFloat32Type t0 || unwrapType t0 == Any) && (isFloat32Type t1 || unwrapType t1 == Any)
              zwParMb = analyzeParBody valueEnums currentMod baseCtx bound [ p0, p1 ] ParZipWith body >>= \plan ->
                map (\out -> { plan, out }) (parOutKind baseCtx.threadedMode valueEnums currentMod outZwTy)
              gpuZipMb = zwParMb >>= \{ plan } ->
                if bothIntFriendly then tryPlanGpuZipWith currentMod aritiesMap baseCtx bound plan p0 p1 t0 t1 outZwTy body else Nothing
              gpuZipFltMb = zwParMb >>= \{ plan } ->
                if isNothing gpuZipMb && (bothF32Friendly || bothNumFriendly) then tryPlanGpuZipWithFloat currentMod aritiesMap baseCtx bound plan p0 p1 t0 t1 outZwTy body else Nothing
              zwSeqBody =
                "    let mut __zw_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__zw_n);\n" <>
                (if bothIntFriendly || bothNumFriendly || bothF32Friendly then
                  "    match (purust_core::IntItemsRef::from(&__zw_a), purust_core::IntItemsRef::from(&__zw_b)) {\n" <>
                  (if bothIntFriendly then
                    "        (purust_core::IntItemsRef::Bytes(__zw_ai), purust_core::IntItemsRef::Bytes(__zw_bi)) => {\n            for (&__zw_x8, &__zw_y8) in __zw_ai[..__zw_n].iter().zip(__zw_bi[..__zw_n].iter()) {\n                let __zw_x: i64 = __zw_x8 as i64;\n                let __zw_y: i64 = __zw_y8 as i64;\n" <> bindP0Int <> bindP1Int <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n" <>
                    "        (purust_core::IntItemsRef::Ints32(__zw_ai), purust_core::IntItemsRef::Ints32(__zw_bi)) => {\n            for (&__zw_x32, &__zw_y32) in __zw_ai[..__zw_n].iter().zip(__zw_bi[..__zw_n].iter()) {\n                let __zw_x: i64 = __zw_x32 as i64;\n                let __zw_y: i64 = __zw_y32 as i64;\n" <> bindP0Int <> bindP1Int <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n" <>
                    "        (purust_core::IntItemsRef::Ints(__zw_ai), purust_core::IntItemsRef::Ints(__zw_bi)) => {\n            for (&__zw_x, &__zw_y) in __zw_ai[..__zw_n].iter().zip(__zw_bi[..__zw_n].iter()) {\n" <> bindP0Int <> bindP1Int <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n"
                  else "") <>
                  (if bothNumFriendly then "        (purust_core::IntItemsRef::Numbers(__zw_an), purust_core::IntItemsRef::Numbers(__zw_bn)) => {\n            for (&__zw_x, &__zw_y) in __zw_an[..__zw_n].iter().zip(__zw_bn[..__zw_n].iter()) {\n" <> bindP0Num <> bindP1Num <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n" else "") <>
                  (if bothF32Friendly then "        (purust_core::IntItemsRef::Float32s(__zw_af), purust_core::IntItemsRef::Float32s(__zw_bf)) => {\n            for (&__zw_x, &__zw_y) in __zw_af[..__zw_n].iter().zip(__zw_bf[..__zw_n].iter()) {\n" <> bindP0F32 <> bindP1F32 <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n" else "") <>
                  "        _ => {\n            for __zw_i in 0..__zw_n {\n" <> bindP0Gen <> bindP1Gen <> "                __zw_out.push(" <> outElemPush <> ");\n            }\n        }\n    }\n"
                else
                  "    for __zw_i in 0..__zw_n {\n" <> bindP0Gen <> bindP1Gen <> "        __zw_out.push(" <> outElemPush <> ");\n    }\n") <>
                "    " <> outWrap
              code = case zwParMb of
                Just { plan, out } | bothIntFriendly || bothNumFriendly || bothF32Friendly || baseCtx.threadedMode ->
                  let parReuse = enterClosureScope [ p0, p1 ] baseCtx
                      parRaw = emitExpr renames valueEnums currentMod allZeroArity parReuse Nothing aritiesMap globalClassFields loopBound (Set.union loopAlive outerFree) false body
                      parBoxed = boxUnbox renames valueEnums globalClassFields currentMod out.elemTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) parRaw
                      pExpr = out.elemWrap (if out.isInt32 then "(" <> parBoxed <> ") as i32" else parBoxed)
                      mkPar aSl bSl pat b = "std::option::Option::Some(" <> out.wrap ("purust_core::purust_par::par_zip_with_slice(&" <> aSl <> "[..__zw_n], &" <> bSl <> "[..__zw_n], " <> show plan.minChunk <> "usize, |" <> pat <> "| {\n" <> b <> "\n                })") <> ")"
                      intArms = if bothIntFriendly then
                        "                (purust_core::IntItemsRef::Ints32(__zw_ai), purust_core::IntItemsRef::Ints32(__zw_bi)) => " <> mkPar "__zw_ai" "__zw_bi" "&__zw_x32, &__zw_y32" ("                    let __zw_x: i64 = __zw_x32 as i64;\n                    let __zw_y: i64 = __zw_y32 as i64;\n" <> bindP0Int <> bindP1Int <> "                    " <> pExpr) <> ",\n"
                        <> "                (purust_core::IntItemsRef::Ints(__zw_ai), purust_core::IntItemsRef::Ints(__zw_bi)) => " <> mkPar "__zw_ai" "__zw_bi" "&__zw_x, &__zw_y" (bindP0Int <> bindP1Int <> "                    " <> pExpr) <> ",\n"
                        else ""
                      numArm = if bothNumFriendly then
                        "                (purust_core::IntItemsRef::Numbers(__zw_an), purust_core::IntItemsRef::Numbers(__zw_bn)) => " <> mkPar "__zw_an" "__zw_bn" "&__zw_x, &__zw_y" (bindP0Num <> bindP1Num <> "                    " <> pExpr) <> ",\n"
                        else ""
                      f32Arm = if bothF32Friendly then
                        "                (purust_core::IntItemsRef::Float32s(__zw_af), purust_core::IntItemsRef::Float32s(__zw_bf)) => " <> mkPar "__zw_af" "__zw_bf" "&__zw_x, &__zw_y" (bindP0F32 <> bindP1F32 <> "                    " <> pExpr) <> ",\n"
                        else ""
                      boxP0 = if p0 /= "_" then "                    let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t0 Any "__zw_xr.clone()" <> ";\n" else ""
                      boxP1 = if p1 /= "_" then "                    let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod t1 Any "__zw_yr.clone()" <> ";\n" else ""
                      boxArm = if baseCtx.threadedMode then
                        "                (purust_core::IntItemsRef::Boxed(__zw_av), purust_core::IntItemsRef::Boxed(__zw_bv)) => " <> mkPar "__zw_av" "__zw_bv" "__zw_xr, __zw_yr" (boxP0 <> boxP1 <> "                    " <> pExpr) <> ",\n"
                        else ""
                      cpuBody = "    let __par_res: std::option::Option<crate::UnknownType> = if __zw_n >= " <> show plan.minLen <> "usize {\n        match (purust_core::IntItemsRef::from(&__zw_a), purust_core::IntItemsRef::from(&__zw_b)) {\n" <> intArms <> numArm <> f32Arm <> boxArm <> "            _ => std::option::Option::None,\n        }\n    } else { std::option::Option::None };\n    if let std::option::Option::Some(__par_v) = __par_res { __par_v } else {\n" <> zwSeqBody <> "\n    }"
                      dispatched = case gpuZipMb of
                        Just g | unwrapType outZwTy == Int -> wrapGpu3TierZipWithI32 g "__zw_n" "__zw_a" "__zw_b" cpuBody
                        Just g | unwrapType outZwTy == Boolean -> wrapGpu3TierZipWithBool g "__zw_n" "__zw_a" "__zw_b" cpuBody
                        _ -> case gpuZipFltMb of
                          Just gf -> wrapGpu3TierZipWithFloat gf "__zw_n" "__zw_a" "__zw_b" cpuBody
                          Nothing -> cpuBody
                  in "{\n    let __zw_a = " <> xsCode <> ";\n    let __zw_b = " <> ysCode <> ";\n    let __zw_n = __zw_a.array_len().min(__zw_b.array_len());\n" <> dispatched <> "\n}"
                _ -> "{\n    let __zw_a = " <> xsCode <> ";\n    let __zw_b = " <> ysCode <> ";\n    let __zw_n = __zw_a.array_len().min(__zw_b.array_len());\n" <> zwSeqBody <> "\n}"
          in let gpuMinMb = case gpuZipMb of
                   Just g -> Just g.minLen
                   Nothing -> map _.minLen gpuZipFltMb
             in boxUnbox renames valueEnums globalClassFields currentMod appTy Any (explainZipWithSite valueEnums currentMod baseCtx bound [ p0, p1 ] t0 outZwTy body (map _.plan zwParMb) gpuMinMb code)
        Nothing -> "unimplemented!()"

    NubArray { ordKind, arr } ->
      let arrCode = boxToWithAlive Any bound alive arr
          hasherTy = "std::hash::BuildHasherDefault<purust_core::PurustFxHasher>"
          intNubCode =
            "{\n    let __nub_arr = " <> arrCode <> ";\n    match purust_core::IntItemsRef::from(&__nub_arr) {\n        purust_core::IntItemsRef::Bytes(__nub_bytes) => purust_core::purust_nub_u8_slice(__nub_bytes.as_slice()),\n        purust_core::IntItemsRef::Ints32(__nub_ints) => purust_core::purust_nub_i32_slice(__nub_ints.as_slice()),\n        purust_core::IntItemsRef::Ints(__nub_ints) => purust_core::purust_nub_i64_slice(__nub_ints.as_slice()),\n        _ => {\n            let mut __nub_seen: std::collections::HashSet<i64, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_arr.array_len(), Default::default());\n            let mut __nub_out: std::vec::Vec<i64> = std::vec::Vec::with_capacity(__nub_arr.array_len());\n            for __nub_el in __nub_arr.array_iter() { let __nub_x = __nub_el.unwrap_int(); if __nub_seen.insert(__nub_x) { __nub_out.push(__nub_x); } }\n            crate::mk_int_array(__nub_out)\n        }\n    }\n}"
          code = case ordKind of
            SortIntAsc -> intNubCode
            SortIntDesc -> intNubCode
            SortStrAsc ->
              "{\n    let __nub_arr = " <> arrCode <> ";\n    let __nub_vals = __nub_arr.unwrap_array();\n    let mut __nub_seen: std::collections::HashSet<&str, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_vals.len(), Default::default());\n    let mut __nub_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__nub_vals.len());\n    for __nub_el in __nub_vals.iter() { if __nub_seen.insert(__nub_el.unwrap_string_ref()) { __nub_out.push(__nub_el.clone()); } }\n    crate::mk_array(__nub_out)\n}"
            SortNumAsc ->
              "{\n    let __nub_arr = " <> arrCode <> ";\n    let __nub_vals = __nub_arr.unwrap_array();\n    let mut __nub_seen: std::collections::HashSet<u64, " <> hasherTy <> "> = std::collections::HashSet::with_capacity_and_hasher(__nub_vals.len(), Default::default());\n    let mut __nub_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__nub_vals.len());\n    for __nub_el in __nub_vals.iter() { let __n = __nub_el.unwrap_number(); let __k = if __n == 0.0 { 0.0_f64.to_bits() } else if __n.is_nan() { f64::NAN.to_bits() } else { __n.to_bits() }; if __nub_seen.insert(__k) { __nub_out.push(__nub_el.clone()); } }\n    crate::mk_array(__nub_out)\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code

    EqArray { elemKind, xs, ys } ->
      let xsCode = boxToWithAlive Any bound (Set.union alive (freeVariables ys)) xs
          ysCode = boxToWithAlive Any bound alive ys
          code = case elemKind of
            EqInt ->
              "{\n    let __eq_a = " <> xsCode <> ";\n    let __eq_b = " <> ysCode <> ";\n    match (purust_core::IntItemsRef::from(&__eq_a), purust_core::IntItemsRef::from(&__eq_b)) {\n        (purust_core::IntItemsRef::Bytes(__ea), purust_core::IntItemsRef::Bytes(__eb)) => purust_core::purust_slice_eq_u8(__ea.as_slice(), __eb.as_slice()),\n        (purust_core::IntItemsRef::Bytes(__ea), purust_core::IntItemsRef::Ints32(__eb)) => purust_core::purust_slice_eq_u8_i32(__ea.as_slice(), __eb.as_slice()),\n        (purust_core::IntItemsRef::Ints32(__ea), purust_core::IntItemsRef::Bytes(__eb)) => purust_core::purust_slice_eq_u8_i32(__eb.as_slice(), __ea.as_slice()),\n        (purust_core::IntItemsRef::Ints32(__ea), purust_core::IntItemsRef::Ints32(__eb)) => purust_core::purust_slice_eq_i32(__ea.as_slice(), __eb.as_slice()),\n        (purust_core::IntItemsRef::Ints(__ea), purust_core::IntItemsRef::Ints(__eb)) => purust_core::purust_slice_eq_i64(__ea.as_slice(), __eb.as_slice()),\n        _ => { let __ea = __eq_a.array_iter(); let __eb = __eq_b.array_iter(); __ea.len() == __eb.len() && __ea.zip(__eb).all(|(__x, __y)| __x.unwrap_int() == __y.unwrap_int()) }\n    }\n}"
            EqString ->
              "{\n    let __eq_a = (" <> xsCode <> ").unwrap_array();\n    let __eq_b = (" <> ysCode <> ").unwrap_array();\n    __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| __x.unwrap_string_ref() == __y.unwrap_string_ref())\n}"
            EqNumber ->
              "{\n    let __eq_a = (" <> xsCode <> ").unwrap_array();\n    let __eq_b = (" <> ysCode <> ").unwrap_array();\n    __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| __x.unwrap_number() == __y.unwrap_number())\n}"
            EqBool ->
              "{\n    let __eq_a = (" <> xsCode <> ").unwrap_array();\n    let __eq_b = (" <> ysCode <> ").unwrap_array();\n    __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| __x.unwrap_bool() == __y.unwrap_bool())\n}"
            EqChar ->
              "{\n    let __eq_a = (" <> xsCode <> ").unwrap_array();\n    let __eq_b = (" <> ysCode <> ").unwrap_array();\n    __eq_a.len() == __eq_b.len() && __eq_a.iter().zip(__eq_b.iter()).all(|(__x, __y)| __x.unwrap_char() == __y.unwrap_char())\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean code

    _ -> "unimplemented!()"
