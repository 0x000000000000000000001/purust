-- | Array traverse, foldM, and foldWithIndex emission.
module Purust.CodeGen.Array.TraverseEmit
  ( emitArrayTraverseOrFoldM
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ProperName(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayMonadKind(..), EmitExprFn, LoopContext, PayloadGuess(..), ReuseContext, SortOrdKind(..), UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFoldStep2, freeVariables, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (bodyTooLargeOrNestedForInt32, bodyUsesInt32Ops, extractStateValueBody, inferTypeExpr, isNativeInt32Expr, matchIntRefRead, shadowReuseVars, unsafeInt32Vars)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Ir.Analysis (argLoopContext, stripEffectLambda, mergePayload, evalEffectCode)
import Purust.CodeGen.Ir.Simplify (inlineRefModifyCall)
import Purust.CodeGen.Array.Analysis (executesInEffectBlock)
import Purust.CodeGen.Loop.Analysis (wrapClosedLoopCell)

emitArrayTraverseOrFoldM ::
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
emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  let
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
    maybeAdt = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    eitherAdt = ADT "Either" [ "Data", "Either", "Either" ] []
    argLoop = argLoopContext mbLoop
    baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
    boxTo targetTy curBound expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx argLoop aritiesMap globalClassFields curBound alive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
    boxToWithAlive = boxWith baseCtx
    boxWith ctx targetTy curBound curAlive expr =
      let raw = emitExpr renames valueEnums currentMod allZeroArity ctx argLoop aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in case spec of
    TraverseArray { kind, withIndex, fn: fExpr, arr } ->
      let
        arity = if withIndex then 2 else 1
        label = "'__purust_trav_" <> show reuseContext.labelDepth
        travCtx = baseCtx { labelDepth = reuseContext.labelDepth + 1 }
        arrCode = boxWith travCtx Any bound (Set.union alive (freeVariables fExpr)) arr
        inferTravPayload curB expr = case kind of
          ArrayMonadEffect ->
            let inferEff curB' e = case stripCodegenWrappers e of
                  NeutralExpr (EffectPure v) ->
                    PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB' v))
                  NeutralExpr (EffectBind mbId lvl v b) ->
                    let nm = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                        vTy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB' v) of
                          ADT _ _ [t] -> t
                          _ -> Any
                    in inferEff (Map.insert nm vTy curB') b
                  NeutralExpr (App fn args)
                    | Just fnNm <- directCallName currentMod fn
                    , fnNm == "Effect_Ref_modifyImpl" || fnNm == "Control_Monad_ST_Internal_modifyImpl"
                    , [ cb, _ ] <- NonEmptyArray.toArray args
                    , NeutralExpr (Abs ps cbBody) <- stripCodegenWrappers cb
                    , [ Tuple mbId lvl ] <- NonEmptyArray.toArray ps
                    , Just sv <- extractStateValueBody cbBody ->
                        let pName = case mbId of
                              Just (Ident n) -> sanitizeIdent n
                              Nothing -> "lvl_" <> show (unwrap lvl)
                            cbTy = inferTypeExpr currentMod aritiesMap globalClassFields curB' cb
                            pTy = fromMaybe Any (Array.head (extractAllArgTypes cbTy))
                            b0 = if pName == "_" then curB' else Map.insert pName pTy curB'
                            b1 = Array.foldl (\acc l -> Map.insert l.name (inferTypeExpr currentMod aritiesMap globalClassFields acc l.val) acc) b0 sv.lets
                        in PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields b1 sv.valueExpr))
                  _ -> PayloadOpaque
            in inferEff curB (stripEffectLambda expr)
          ArrayMonadMaybe -> case stripCodegenWrappers expr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB v))
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> PayloadEmpty
            NeutralExpr (Branch bs def) ->
              Array.foldl (\acc (Pair _ b) -> mergePayload acc (inferTravPayload curB b)) (inferTravPayload curB def) (NonEmptyArray.toArray bs)
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB v
              in inferTravPayload (Map.insert nm vTy curB) b
            NeutralExpr (Fail _) -> PayloadEmpty
            _ -> PayloadOpaque
          ArrayMonadEither -> case stripCodegenWrappers expr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              PayloadType (unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curB v))
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ _ ]) -> PayloadEmpty
            NeutralExpr (Branch bs def) ->
              Array.foldl (\acc (Pair _ b) -> mergePayload acc (inferTravPayload curB b)) (inferTravPayload curB def) (NonEmptyArray.toArray bs)
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curB v
              in inferTravPayload (Map.insert nm vTy curB) b
            NeutralExpr (Fail _) -> PayloadEmpty
            _ -> PayloadOpaque
        genEffVal stepReuse outElemTy curBound curAlive stepExpr =
          let realEff = stripEffectLambda stepExpr
              canDirectScalar = outElemTy == Int && executesInEffectBlock currentMod realEff && case stripCodegenWrappers realEff of
                NeutralExpr (EffectPure _) -> true
                NeutralExpr (App fn args) -> isJust (inlineRefModifyCall currentMod fn (NonEmptyArray.toArray args))
                _ -> false
          in if canDirectScalar then
               emitExpr renames valueEnums currentMod allZeroArity (stepReuse { targetUnboxedEffScalar = Just Int }) Nothing aritiesMap globalClassFields curBound curAlive true realEff
             else
               let effCode =
                     if executesInEffectBlock currentMod realEff then
                       emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields curBound curAlive true realEff
                     else
                       evalEffectCode (boxWith stepReuse Any curBound curAlive realEff)
               in if outElemTy == Int then "(" <> effCode <> ").unwrap_int()" else effCode
        unboxedMaybe = case kind, reuseContext.targetUnboxedRet of
          ArrayMonadMaybe, Just (UnboxedMaybe Any) -> true
          _, _ -> false
        unboxedEither = case kind, reuseContext.targetUnboxedRet of
          ArrayMonadEither, Just (UnboxedEither Any Any) -> true
          _, _ -> false
        breakNothing =
          if unboxedMaybe then "{ break " <> label <> " std::option::Option::None; }"
          else "{ break " <> label <> " " <> maybePrefix <> "Maybe::__purust_ctor_Nothing(); }"
        breakLeft errCode =
          if unboxedEither then "{ break " <> label <> " std::result::Result::Err(" <> errCode <> "); }"
          else "{ break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> errCode <> ")); }"
        pushStmtFirst isInt32 elemCode =
          let vCode = if isInt32 then "(" <> elemCode <> ") as i32" else elemCode
          in "{ __trav_out.reserve(__trav_len); __trav_out.push(" <> vCode <> "); }"
        pushStmtPlain isInt32 elemCode =
          let vCode = if isInt32 then "(" <> elemCode <> ") as i32" else elemCode
          in "{ __trav_out.push(" <> vCode <> "); }"
        pushStmtLazy isInt32 elemCode =
          let vCode = if isInt32 then "(" <> elemCode <> ") as i32" else elemCode
          in "{ if __trav_out.capacity() == 0 { __trav_out.reserve(__trav_arr.array_len()); } __trav_out.push(" <> vCode <> "); }"
        bodyCanFail e = case kind of
          ArrayMonadEffect -> false
          ArrayMonadMaybe -> case stripCodegenWrappers e of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ _ ]) -> false
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
            NeutralExpr (Branch bs def) ->
              Array.any (\(Pair _ b) -> bodyCanFail b) (NonEmptyArray.toArray bs) || bodyCanFail def
            NeutralExpr (Let _ _ _ b) -> bodyCanFail b
            NeutralExpr (Fail _) -> false
            _ -> true
          ArrayMonadEither -> case stripCodegenWrappers e of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ _ ]) -> false
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ _ ]) -> true
            NeutralExpr (Branch bs def) ->
              Array.any (\(Pair _ b) -> bodyCanFail b) (NonEmptyArray.toArray bs) || bodyCanFail def
            NeutralExpr (Let _ _ _ b) -> bodyCanFail b
            NeutralExpr (Fail _) -> false
            _ -> true
        genInfallibleVal stepReuse outElemTy curBound curAlive stepExpr = case kind of
          ArrayMonadEffect -> genEffVal stepReuse outElemTy curBound curAlive stepExpr
          ArrayMonadMaybe -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              boxWith stepReuse outElemTy curBound curAlive v
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxWith stepReuse Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genInfallibleVal stepReuse outElemTy curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genInfallibleVal stepReuse outElemTy curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genInfallibleVal (shadowReuseVars [ nm ] stepReuse) outElemTy (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ -> "unreachable!()"
          ArrayMonadEither -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              boxWith stepReuse outElemTy curBound curAlive v
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxWith stepReuse Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genInfallibleVal stepReuse outElemTy curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genInfallibleVal stepReuse outElemTy curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genInfallibleVal (shadowReuseVars [ nm ] stepReuse) outElemTy (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ -> "unreachable!()"
        genStep stepReuse outElemTy pushFn isInt32 curBound curAlive stepExpr = case kind of
          ArrayMonadEffect ->
            pushFn isInt32 (genEffVal stepReuse outElemTy curBound curAlive stepExpr)
          ArrayMonadMaybe -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              pushFn isInt32 (boxWith stepReuse outElemTy curBound curAlive v)
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              breakNothing
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxWith stepReuse Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep stepReuse outElemTy pushFn isInt32 curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep stepReuse outElemTy pushFn isInt32 curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (shadowReuseVars [ nm ] stepReuse) outElemTy pushFn isInt32 (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let mCode = boxWith stepReuse maybeAdt curBound curAlive stepExpr
                  justVal = if isInt32 then "__tv.unwrap_int()" else "__tv.clone()"
              in "{ let __tm: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __tm.as_ref() { " <> maybePrefix <> "Maybe::Just(__tv) => " <> pushFn isInt32 justVal <> ", " <> maybePrefix <> "Maybe::Nothing => " <> breakNothing <> " } }"
          ArrayMonadEither -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              pushFn isInt32 (boxWith stepReuse outElemTy curBound curAlive v)
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ e ]) ->
              breakLeft (boxWith stepReuse Any curBound curAlive e)
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxWith stepReuse Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep stepReuse outElemTy pushFn isInt32 curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep stepReuse outElemTy pushFn isInt32 curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity stepReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (shadowReuseVars [ nm ] stepReuse) outElemTy pushFn isInt32 (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let eCode = boxWith stepReuse eitherAdt curBound curAlive stepExpr
                  rightVal = if isInt32 then "__tv.unwrap_int()" else "__tv.clone()"
              in "{ let __te: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __te.as_ref() { " <> eitherPrefix <> "Either::Right(__tv) => " <> pushFn isInt32 rightVal <> ", " <> eitherPrefix <> "Either::Left(__tl) => " <> breakLeft "__tl.clone()" <> " } }"
        wrapResult outWrap bodyStmt = case kind of
          ArrayMonadMaybe ->
            if unboxedMaybe then
              label <> ": {\n" <> bodyStmt <> "\n    std::option::Option::Some(" <> outWrap <> ")\n}"
            else
              boxUnbox renames valueEnums globalClassFields currentMod appTy maybeAdt
                (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> outWrap <> "))\n}")
          ArrayMonadEither ->
            if unboxedEither then
              label <> ": {\n" <> bodyStmt <> "\n    std::result::Result::Ok(" <> outWrap <> ")\n}"
            else
              boxUnbox renames valueEnums globalClassFields currentMod appTy eitherAdt
                (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> outWrap <> "))\n}")
          ArrayMonadEffect ->
            "{\n" <> bodyStmt <> "\n    " <> outWrap <> "\n}"
      in case extractAbsParams arity fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              idxParam = if withIndex then fromMaybe "_" (Array.index params 0) else "_"
              elParam = fromMaybe "_" (Array.index params (if withIndex then 1 else 0))
              elTy0 = fromMaybe Any (Array.index argTys (if withIndex then 1 else 0))
              elTy = case unwrapType elTy0 of
                Any -> case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) of
                  Array elemT -> case unwrapType elemT of
                    Record (Row _ Nothing) -> elemT
                    _ -> elTy0
                  _ -> elTy0
                _ -> elTy0
              loopBound0 = if withIndex && idxParam /= "_" then Map.insert idxParam Int bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy loopBound0 else loopBound0
              outerFree = Set.delete elParam (Set.delete idxParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete idxParam (Set.union alive outerFree))
              outIsInt = case inferTravPayload loopBound body of
                PayloadType Int -> true
                _ -> false
              outElemTy = if outIsInt then Int else Any
              outDecl = if outIsInt then "std::vec::Vec<i32>" else "std::vec::Vec<crate::UnknownType>"
              outWrap = if outIsInt then "crate::mk_int32_array(__trav_out)" else "crate::mk_array(__trav_out)"
              bindIdx = if withIndex && idxParam /= "_" then "            let mut " <> idxParam <> ": i64 = __trav_i as i64;\n" else ""
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__trav_el" <> ";\n" else ""
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __trav_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__trav_el)" <> ";\n" else ""
              emitLoopWith ctx =
                let stepReuse = shadowReuseVars [ idxParam, elParam ] ctx
                in if not (bodyCanFail body) && (unwrapType elTy == Int || unwrapType elTy == Any) then
                  let effValRaw = genInfallibleVal stepReuse outElemTy loopBound loopAlive body
                      effVal = if outIsInt then "(" <> effValRaw <> ") as i32" else effValRaw
                      int32MapExpr =
                        if withIndex then
                          "__trav_ints.iter().enumerate().map(|(__trav_i, &__trav_el32)| {\n            let __trav_el: i64 = __trav_el32 as i64;\n" <> bindIdx <> bindElInt <> "            " <> effVal <> "\n        }).collect()"
                        else
                          "__trav_ints.iter().map(|&__trav_el32| {\n            let __trav_el: i64 = __trav_el32 as i64;\n" <> bindElInt <> "            " <> effVal <> "\n        }).collect()"
                      intMapExpr =
                        if withIndex then
                          "__trav_ints.iter().enumerate().map(|(__trav_i, &__trav_el)| {\n" <> bindIdx <> bindElInt <> "            " <> effVal <> "\n        }).collect()"
                        else
                          "__trav_ints.iter().map(|&__trav_el| {\n" <> bindElInt <> "            " <> effVal <> "\n        }).collect()"
                      boxedLoop =
                        if withIndex then
                          "        let mut __trav_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__trav_arr.array_len());\n        for (__trav_i, __trav_el) in __trav_arr.array_iter().enumerate() {\n" <> bindIdx <> bindElBoxed <> "            __trav_out.push(" <> effVal <> ");\n        }\n        __trav_out"
                        else
                          "        let mut __trav_out: " <> outDecl <> " = std::vec::Vec::with_capacity(__trav_arr.array_len());\n        for __trav_el in __trav_arr.array_iter() {\n" <> bindElBoxed <> "            __trav_out.push(" <> effVal <> ");\n        }\n        __trav_out"
                  in "    let __trav_out: " <> outDecl <> " = match &__trav_arr {\n        purust_core::Value::Int32Array(__trav_ints) => " <> int32MapExpr <> ",\n        purust_core::Value::IntArray(__trav_ints) => " <> intMapExpr <> ",\n        _ => {\n" <> boxedLoop <> "\n        }\n    };"
                else
                  let isLazy = case kind of
                        ArrayMonadMaybe -> bodyCanFail body
                        ArrayMonadEither -> bodyCanFail body
                        ArrayMonadEffect -> false
                      stepCodePlain = genStep stepReuse outElemTy pushStmtPlain outIsInt loopBound loopAlive body
                      stepCodeFirst = if isLazy then genStep stepReuse outElemTy pushStmtFirst outIsInt loopBound loopAlive body else stepCodePlain
                      initVec = if isLazy then "std::vec::Vec::new()" else "std::vec::Vec::with_capacity(__trav_arr.array_len())"
                      peelSliceLoop elemBind0 elemBindRest =
                        if isLazy then
                          if withIndex then
                            "        let __trav_len = __trav_ints.len();\n        if __trav_len > 0 {\n            {\n                let __trav_i: usize = 0;\n" <> elemBind0 <> bindIdx <> bindElInt <> "                " <> stepCodeFirst <> "\n            }\n            for (__trav_i0, &__trav_el_raw) in __trav_ints[1..].iter().enumerate() {\n                let __trav_i: usize = __trav_i0 + 1;\n" <> elemBindRest <> bindIdx <> bindElInt <> "                " <> stepCodePlain <> "\n            }\n        }"
                          else
                            "        let __trav_len = __trav_ints.len();\n        if __trav_len > 0 {\n            {\n" <> elemBind0 <> bindElInt <> "                " <> stepCodeFirst <> "\n            }\n            for &__trav_el_raw in __trav_ints[1..].iter() {\n" <> elemBindRest <> bindElInt <> "                " <> stepCodePlain <> "\n            }\n        }"
                        else
                          if withIndex then
                            "        for (__trav_i, &__trav_el_raw) in __trav_ints.iter().enumerate() {\n" <> elemBindRest <> bindIdx <> bindElInt <> "            " <> stepCodePlain <> "\n        }"
                          else
                            "        for &__trav_el_raw in __trav_ints.iter() {\n" <> elemBindRest <> bindElInt <> "            " <> stepCodePlain <> "\n        }"
                      int32Loop = peelSliceLoop "                let __trav_el: i64 = __trav_ints[0] as i64;\n" "                let __trav_el: i64 = __trav_el_raw as i64;\n"
                      intLoop = peelSliceLoop "                let __trav_el: i64 = __trav_ints[0];\n" "                let __trav_el: i64 = __trav_el_raw;\n"
                      boxedLoop =
                        if isLazy then
                          if withIndex then
                            "        let __trav_len = __trav_arr.array_len();\n        let mut __trav_it = __trav_arr.array_iter();\n        if let std::option::Option::Some(__trav_el) = __trav_it.next() {\n            {\n                let __trav_i: usize = 0;\n" <> bindIdx <> bindElBoxed <> "                " <> stepCodeFirst <> "\n            }\n            for (__trav_i0, __trav_el) in __trav_it.enumerate() {\n                let __trav_i: usize = __trav_i0 + 1;\n" <> bindIdx <> bindElBoxed <> "                " <> stepCodePlain <> "\n            }\n        }"
                          else
                            "        let __trav_len = __trav_arr.array_len();\n        let mut __trav_it = __trav_arr.array_iter();\n        if let std::option::Option::Some(__trav_el) = __trav_it.next() {\n            {\n" <> bindElBoxed <> "                " <> stepCodeFirst <> "\n            }\n            for __trav_el in __trav_it {\n" <> bindElBoxed <> "                " <> stepCodePlain <> "\n            }\n        }"
                        else
                          if withIndex then
                            "        for (__trav_i, __trav_el) in __trav_arr.array_iter().enumerate() {\n" <> bindIdx <> bindElBoxed <> "            " <> stepCodePlain <> "\n        }"
                          else
                            "        for __trav_el in __trav_arr.array_iter() {\n" <> bindElBoxed <> "            " <> stepCodePlain <> "\n        }"
                  in "    let mut __trav_out: " <> outDecl <> " = " <> initVec <> ";\n" <>
                     (if unwrapType elTy == Int || unwrapType elTy == Any then
                       "    match &__trav_arr {\n        purust_core::Value::Int32Array(__trav_ints) => {\n" <> int32Loop <> "\n        }\n        purust_core::Value::IntArray(__trav_ints) => {\n" <> intLoop <> "\n        }\n        _ => {\n" <> boxedLoop <> "\n        }\n    }"
                     else boxedLoop)
          in case kind of
            ArrayMonadEffect ->
              let loopParamSet = Set.fromFoldable (Array.filter (_ /= "_") [ idxParam, elParam ])
              in "{\n    let __trav_arr = " <> arrCode <> ";\n    " <>
                 wrapClosedLoopCell valueEnums currentMod (reuseContext { labelDepth = reuseContext.labelDepth + 1 }) aritiesMap globalClassFields loopBound loopParamSet (stripEffectLambda body)
                   (\effReuse _ -> "{\n" <> emitLoopWith effReuse <> "\n    " <> outWrap <> "\n}") <>
                 "\n}"
            _ -> wrapResult outWrap ("    let __trav_arr = " <> arrCode <> ";\n" <> emitLoopWith travCtx)
        Nothing ->
          let fnExpectedTy = if withIndex then Func [ Int, Any ] Any else Func [ Any ] Any
              fnCode = boxWith travCtx fnExpectedTy bound alive fExpr
              callExpr = if withIndex then "(__trav_fn)(__trav_i as i64, __trav_el)" else "(__trav_fn)(__trav_el)"
              isLazy = case kind of
                ArrayMonadMaybe -> true
                ArrayMonadEither -> true
                ArrayMonadEffect -> false
              initVec = if isLazy then "std::vec::Vec::new()" else "std::vec::Vec::with_capacity(__trav_arr.array_len())"
              stepStmt = case kind of
                ArrayMonadMaybe ->
                  "{ let __tm = (" <> callExpr <> ").unwrap_class_shared::<" <> maybePrefix <> "Maybe>(); match __tm.as_ref() { " <> maybePrefix <> "Maybe::Just(__tv) => " <> pushStmtLazy false "__tv.clone()" <> ", " <> maybePrefix <> "Maybe::Nothing => " <> breakNothing <> " } }"
                ArrayMonadEither ->
                  "{ let __te = (" <> callExpr <> ").unwrap_class_shared::<" <> eitherPrefix <> "Either>(); match __te.as_ref() { " <> eitherPrefix <> "Either::Right(__tv) => " <> pushStmtLazy false "__tv.clone()" <> ", " <> eitherPrefix <> "Either::Left(__tl) => " <> breakLeft "__tl.clone()" <> " } }"
                ArrayMonadEffect ->
                  "__trav_out.push(" <> evalEffectCode callExpr <> ");"
              loopStmt =
                "    let __trav_arr = " <> arrCode <> ";\n" <>
                "    let __trav_fn = " <> fnCode <> ";\n" <>
                "    let mut __trav_out: std::vec::Vec<crate::UnknownType> = " <> initVec <> ";\n" <>
                "    for (__trav_i, __trav_el) in __trav_arr.array_iter().enumerate() {\n        " <> stepStmt <> "\n    }"
          in wrapResult "crate::mk_array(__trav_out)" loopStmt

    FoldMArray { kind, fn: fExpr, init, arr } ->
      let
        label = "'__purust_foldm_" <> show reuseContext.labelDepth
        fmBaseCtx = baseCtx { labelDepth = reuseContext.labelDepth + 1 }
        fmCtx = reuseContext { labelDepth = reuseContext.labelDepth + 1 }
        fmBox = boxWith fmBaseCtx
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accTy = fromMaybe Any (Array.index fnArgTys 0)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        initCode = fmBox accTy bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
        arrCode = fmBox Any bound (Set.union alive (freeVariables fExpr)) arr
        genStep curReuse curBound curAlive stepExpr = case kind of
          ArrayMonadEffect ->
            let realEff = stripEffectLambda stepExpr
                unboxedEffInt curB e = case stripCodegenWrappers e of
                  NeutralExpr (EffectDefer inner) -> unboxedEffInt curB inner
                  NeutralExpr (EffectPure pureV) ->
                    let raw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curB curAlive false pureV
                    in Just (boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curB pureV) raw)
                  NeutralExpr (EffectBind mbId lvl v cont) ->
                    let bn = case mbId of
                          Just (Ident n) -> sanitizeIdent n
                          Nothing -> "lvl_" <> show (unwrap lvl)
                        rv = stripEffectLambda v
                    in case matchIntRefRead currentMod curReuse rv of
                      Just valVar ->
                        map (\rest -> "{ let mut " <> bn <> ": i64 = " <> valVar <> "; " <> rest <> " }") (unboxedEffInt (Map.insert bn Int curB) cont)
                      Nothing -> Nothing
                  _ -> Nothing
            in case if unwrapType accTy == Int then unboxedEffInt curBound realEff else Nothing of
              Just intCode -> "__fm_acc = " <> intCode <> ";"
              Nothing ->
                let effCode =
                      if executesInEffectBlock currentMod realEff then
                        emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive true realEff
                      else
                        evalEffectCode (fmBox Any curBound curAlive realEff)
                in "__fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any effCode <> ";"
          ArrayMonadMaybe -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              "__fm_acc = " <> fmBox accTy curBound curAlive v <> ";"
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              "break " <> label <> " " <> maybePrefix <> "Maybe::__purust_ctor_Nothing();"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = fmBox Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep curReuse curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep curReuse curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep curReuse (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let mCode = fmBox maybeAdt curBound curAlive stepExpr
              in "{ let __fm: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __fm.as_ref() { " <> maybePrefix <> "Maybe::Just(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " " <> maybePrefix <> "Maybe::__purust_ctor_Nothing(), } }"
          ArrayMonadEither -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              "__fm_acc = " <> fmBox accTy curBound curAlive v <> ";"
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ e ]) ->
              "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> fmBox Any curBound curAlive e <> "));"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = fmBox Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep curReuse curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep curReuse curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep curReuse (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let eCode = fmBox eitherAdt curBound curAlive stepExpr
              in "{ let __fe: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __fe.as_ref() { " <> eitherPrefix <> "Either::Right(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> eitherPrefix <> "Either::Left(__fl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__fl.clone())), } }"
        boxedAcc = boxUnbox renames valueEnums globalClassFields currentMod Any accTy "__fm_acc"
        wrapResult bodyStmt = case kind of
          ArrayMonadMaybe ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy maybeAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> boxedAcc <> "))\n}")
          ArrayMonadEither ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy eitherAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> boxedAcc <> "))\n}")
          ArrayMonadEffect ->
            "{\n" <> bodyStmt <> "\n    " <> boxedAcc <> "\n}"
      in case extractFoldStep2 fExpr of
        Just (Tuple params body) ->
          let accParam = fromMaybe "_" (Array.index params 0)
              elParam = fromMaybe "_" (Array.index params 1)
              elTy = fromMaybe Any (Array.index fnArgTys 1)
              loopBound0 = if accParam /= "_" then Map.insert accParam accTy bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy loopBound0 else loopBound0
              outerFree = Set.delete elParam (Set.delete accParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete accParam (Set.union alive outerFree))
              bindAcc = if accParam /= "_" then "            let mut " <> accParam <> ": " <> accTyStr <> " = __fm_acc;\n" else "            drop(__fm_acc);\n"
              bindElBoxed = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fm_el" <> ";\n" else ""
              bindElInt = if elParam /= "_" then if unwrapType elTy == Int then "            let mut " <> elParam <> ": i64 = __fm_el;\n" else "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "crate::mk_int(__fm_el)" <> ";\n" else ""
              emitFmLoop ctx _ =
                let stepCode = genStep ctx loopBound loopAlive body
                in if unwrapType elTy == Int || unwrapType elTy == Any then
                    "match purust_core::IntItemsRef::from(&__fm_arr) {\n        purust_core::IntItemsRef::Ints32(__fm_ints) => {\n            for &__fm_el32 in __fm_ints.iter() {\n                let __fm_el: i64 = __fm_el32 as i64;\n" <> bindAcc <> bindElInt <> "                " <> stepCode <> "\n            }\n        }\n        purust_core::IntItemsRef::Ints(__fm_ints) => {\n            for &__fm_el in __fm_ints.iter() {\n" <> bindAcc <> bindElInt <> "                " <> stepCode <> "\n            }\n        }\n        _ => {\n            for __fm_el in __fm_arr.array_iter() {\n" <> bindAcc <> bindElBoxed <> "                " <> stepCode <> "\n            }\n        }\n    }"
                  else
                    "for __fm_el in __fm_arr.array_iter() {\n" <> bindAcc <> bindElBoxed <> "        " <> stepCode <> "\n    }"
              fmParams = Set.fromFoldable (Array.filter (_ /= "_") [ accParam, elParam ])
              fmCore = case kind of
                ArrayMonadEffect ->
                  wrapClosedLoopCell valueEnums currentMod fmCtx aritiesMap globalClassFields loopBound fmParams (stripEffectLambda body) emitFmLoop
                _ -> emitFmLoop fmCtx false
              loopStmt =
                "    let mut __fm_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                "    let __fm_arr = " <> arrCode <> ";\n    " <> fmCore
          in wrapResult loopStmt
        Nothing ->
          let fnCode = fmBox (Func [ Any, Any ] Any) bound alive fExpr
              callExpr = "(__fm_fn)(" <> boxedAcc <> ", __fm_el)"
              stepStmt = case kind of
                ArrayMonadMaybe ->
                  "{ let __fm = (" <> callExpr <> ").unwrap_class_shared::<" <> maybePrefix <> "Maybe>(); match __fm.as_ref() { " <> maybePrefix <> "Maybe::Just(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " " <> maybePrefix <> "Maybe::__purust_ctor_Nothing(), } }"
                ArrayMonadEither ->
                  "{ let __fe = (" <> callExpr <> ").unwrap_class_shared::<" <> eitherPrefix <> "Either>(); match __fe.as_ref() { " <> eitherPrefix <> "Either::Right(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> eitherPrefix <> "Either::Left(__fl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__fl.clone())), } }"
                ArrayMonadEffect ->
                  "__fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any (evalEffectCode callExpr) <> ";"
              loopStmt =
                "    let mut __fm_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                "    let __fm_arr = " <> arrCode <> ";\n" <>
                "    let __fm_fn = " <> fnCode <> ";\n" <>
                "    for __fm_el in __fm_arr.array_iter() {\n        " <> stepStmt <> "\n    }"
          in wrapResult loopStmt

    FoldWithIndexArray { isRight, fn: fExpr, init, arr } ->
      let
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accIdx = if isRight then 2 else 1
        elIdx = if isRight then 1 else 2
        accTy = fromMaybe Any (Array.index fnArgTys accIdx)
        elTy = fromMaybe Any (Array.index fnArgTys elIdx)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        initCode = boxToWithAlive accTy bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
        arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
        extractedFwi = case extractAbsParams 3 fExpr of
          Just r -> Just r
          Nothing -> case directCallName currentMod fExpr of
            Just fnNm | not (Set.member fnNm allZeroArity), Just (Func fnArgs _) <- Map.lookup fnNm aritiesMap, Array.length fnArgs == 3 ->
              let mkLoc nm i = NeutralExpr (Local (Just (Ident nm)) (Level i))
              in Just (Tuple [ "__fwi_p0", "__fwi_p1", "__fwi_p2" ] (NeutralExpr (App fExpr (NonEmptyArray.cons' (mkLoc "__fwi_p0" (-970)) [ mkLoc "__fwi_p1" (-971), mkLoc "__fwi_p2" (-972) ]))))
            _ -> Nothing
      in case extractedFwi of
        Just (Tuple params body) ->
          let idxParam = fromMaybe "_" (Array.index params 0)
              accParam = fromMaybe "_" (Array.index params accIdx)
              elParam = fromMaybe "_" (Array.index params elIdx)
              b0 = if idxParam /= "_" then Map.insert idxParam Int bound else bound
              b1 = if accParam /= "_" then Map.insert accParam accTy b0 else b0
              loopBound = if elParam /= "_" then Map.insert elParam elTy b1 else b1
              outerFree = Set.delete elParam (Set.delete accParam (Set.delete idxParam (freeVariables body)))
              loopAlive = Set.delete elParam (Set.delete accParam (Set.delete idxParam (Set.union alive outerFree)))
              bindIdx = if idxParam /= "_" then "            let mut " <> idxParam <> ": i64 = __fl_i as i64;\n" else ""
              bindAcc = if accParam /= "_" then "            let mut " <> accParam <> ": " <> accTyStr <> " = __fl_acc;\n" else "            drop(__fl_acc);\n"
              onlyRecordPropFwi targetVar = goR
                where
                goR ex = case stripCodegenWrappers ex of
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
                  _ -> Array.all goR (exprChildren ex)
              borrowStrElFwi = not isRight && unwrapType elTy == String && elParam /= "_" && strVarIsBorrowSafe currentMod aritiesMap baseCtx.strBorrowFns Nothing elParam body
              borrowRecordElFwi = not isRight && not borrowStrElFwi && elParam /= "_" && codegenExprTypeWithValueEnums valueEnums currentMod true elTy == "crate::UnknownType" && onlyRecordPropFwi elParam body
              fwiStepReuse =
                if borrowStrElFwi then baseCtx { borrowedStrVars = Set.insert elParam baseCtx.borrowedStrVars, knownAsciiStrVars = Map.delete elParam baseCtx.knownAsciiStrVars }
                else if borrowRecordElFwi then baseCtx { borrowedRefValVars = Set.insert elParam baseCtx.borrowedRefValVars }
                else baseCtx
              stepBody = boxToWithAlive accTy loopBound loopAlive body
              stepBodyBorrowed =
                let raw = emitExpr renames valueEnums currentMod allZeroArity fwiStepReuse argLoop aritiesMap globalClassFields loopBound loopAlive false body
                in boxUnbox renames valueEnums globalClassFields currentMod accTy (inferTypeExpr currentMod aritiesMap globalClassFields loopBound body) raw
              boxedBindEl = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" else ""
              sliceBindEl = if elParam /= "_" then "            let " <> elParam <> " = __fl_el;\n" else ""
              strSliceBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": &str = (__fl_el).unwrap_string_ref();\n" else ""
              strOwnedBindEl = if elParam /= "_" then "            let __fl_s_owned = (__fl_el).into_string();\n            let mut " <> elParam <> ": &str = __fl_s_owned.as_str();\n" else ""
              intBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fl_el;\n" else ""
              numBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": f64 = __fl_el;\n" else ""
              matchSortStrAsc e = case stripCodegenWrappers e of
                NeutralExpr (App pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn (NonEmptyArray.toArray pArgs) of
                  Just (SortArray { isST: false, ordKind: Just SortStrAsc, arr: inner }) -> Just inner
                  _ -> Nothing
                NeutralExpr (UncurriedApp pFn pArgs) -> case arrayIntrinsicCall currentMod false pFn pArgs of
                  Just (SortArray { isST: false, ordKind: Just SortStrAsc, arr: inner }) -> Just inner
                  _ -> Nothing
                _ -> Nothing
              boxedIter =
                if isRight then
                  "        let __fl_len = __fl_arr.array_len();\n" <>
                  "        for __fl_i in (0..__fl_len).rev() {\n" <>
                  "            let __fl_el = __fl_arr.array_get(__fl_i);\n" <>
                  bindIdx <> bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else if borrowStrElFwi then
                  "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                  "            for (__fl_i, __fl_el) in __fl_slice.iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> strSliceBindEl <>
                  "                __fl_acc = " <> stepBodyBorrowed <> ";\n            }\n" <>
                  "        } else {\n" <>
                  "            for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> strOwnedBindEl <>
                  "                __fl_acc = " <> stepBodyBorrowed <> ";\n            }\n        }"
                else if borrowRecordElFwi then
                  "        if let std::option::Option::Some(__fl_slice) = __fl_arr.boxed_array_slice_now() {\n" <>
                  "            for (__fl_i, __fl_el) in __fl_slice.iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> sliceBindEl <>
                  "                __fl_acc = " <> stepBodyBorrowed <> ";\n            }\n" <>
                  "        } else {\n" <>
                  "            for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> boxedBindEl <>
                  "                __fl_acc = " <> stepBody <> ";\n            }\n        }"
                else
                  "        for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              intIter =
                if isRight then
                  "        for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate().rev() {\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              numIter =
                if isRight then
                  "        for (__fl_i, &__fl_el) in __fl_nums.iter().enumerate().rev() {\n" <>
                  bindIdx <> bindAcc <> numBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for (__fl_i, &__fl_el) in __fl_nums.iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> numBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              i32FoldVars =
                if unwrapType accTy == Int && unwrapType elTy == Int && accParam /= "_" && not (bodyTooLargeOrNestedForInt32 body) && bodyUsesInt32Ops currentMod body then
                  let shadowed = boundNames body
                      unsafe = unsafeInt32Vars currentMod "" body
                      safeVar v = v /= "_" && not (Set.member v shadowed) && not (Set.member v unsafe)
                  in if safeVar accParam then
                       let s0 = Set.singleton accParam
                           s1 = if safeVar idxParam then Set.insert idxParam s0 else s0
                       in if isNativeInt32Expr s1 body then s1 else Set.empty
                     else Set.empty
                else Set.empty
              useI32Fold = not (Set.isEmpty i32FoldVars)
              idxIsI32 = Set.member idxParam i32FoldVars
              i32LoopCtx = Just { name: "", params: [], view: Nothing, tco: false, impl: Nothing, captures: [], int32Vars: i32FoldVars }
              stepBodyI32 = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity reuseContext i32LoopCtx aritiesMap globalClassFields loopBound loopAlive body
              bindIdxI32 = if idxParam /= "_" then (if idxIsI32 then "            let mut " <> idxParam <> ": i32 = __fl_i as i32;\n" else bindIdx) else ""
              bindAccI32 = "            let mut " <> accParam <> ": i32 = __fl_acc_i32;\n"
              intIterI32 =
                if isRight then
                  "        if ((__fl_acc as i32) as i64) == __fl_acc && __fl_ints.len() <= (i32::MAX as usize) {\n" <>
                  "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                  "            for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate().rev() {\n" <>
                  bindIdxI32 <> bindAccI32 <> intBindEl <>
                  "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                  "            }\n" <>
                  "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                  "        } else {\n" <> intIter <> "\n        }"
                else
                  "        if ((__fl_acc as i32) as i64) == __fl_acc && __fl_ints.len() <= (i32::MAX as usize) {\n" <>
                  "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                  "            for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate() {\n" <>
                  bindIdxI32 <> bindAccI32 <> intBindEl <>
                  "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                  "            }\n" <>
                  "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                  "        } else {\n" <> intIter <> "\n        }"
              int32Iter =
                if isRight then
                  "        for (__fl_i, &__fl_el32) in __fl_ints.iter().enumerate().rev() {\n            let __fl_el: i64 = __fl_el32 as i64;\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for (__fl_i, &__fl_el32) in __fl_ints.iter().enumerate() {\n            let __fl_el: i64 = __fl_el32 as i64;\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              int32IterI32 =
                if isRight then
                  "        if ((__fl_acc as i32) as i64) == __fl_acc && __fl_ints.len() <= (i32::MAX as usize) {\n" <>
                  "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                  "            for (__fl_i, &__fl_el32) in __fl_ints.iter().enumerate().rev() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                  bindIdxI32 <> bindAccI32 <> intBindEl <>
                  "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                  "            }\n" <>
                  "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                  "        } else {\n" <> int32Iter <> "\n        }"
                else
                  "        if ((__fl_acc as i32) as i64) == __fl_acc && __fl_ints.len() <= (i32::MAX as usize) {\n" <>
                  "            let mut __fl_acc_i32: i32 = __fl_acc as i32;\n" <>
                  "            for (__fl_i, &__fl_el32) in __fl_ints.iter().enumerate() {\n                let __fl_el: i64 = __fl_el32 as i64;\n" <>
                  bindIdxI32 <> bindAccI32 <> intBindEl <>
                  "                __fl_acc_i32 = " <> stepBodyI32 <> ";\n" <>
                  "            }\n" <>
                  "            __fl_acc = __fl_acc_i32 as i64;\n" <>
                  "        } else {\n" <> int32Iter <> "\n        }"
              loopCode =
                if unwrapType elTy == Int then
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                  "        purust_core::IntItemsRef::Bytes(__fl_ints) => {\n" <> int32Iter <> "\n        }\n" <>
                  "        purust_core::IntItemsRef::Ints32(__fl_ints) => {\n" <> (if useI32Fold then int32IterI32 else int32Iter) <> "\n        }\n" <>
                  "        purust_core::IntItemsRef::Ints(__fl_ints) => {\n" <> (if useI32Fold then intIterI32 else intIter) <> "\n        }\n" <>
                  "        _ => {\n" <> boxedIter <> "\n        }\n    }\n    __fl_acc\n}"
                else if unwrapType elTy == Number then
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  "    match purust_core::IntItemsRef::from(&__fl_arr) {\n" <>
                  "        purust_core::IntItemsRef::Numbers(__fl_nums) => {\n" <> numIter <> "\n        }\n" <>
                  "        _ => {\n" <> boxedIter <> "\n        }\n    }\n    __fl_acc\n}"
                else case matchSortStrAsc arr of
                  Just innerArr | borrowStrElFwi ->
                    let innerArrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) innerArr
                    in "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __sa_arr = " <> innerArrCode <> ";\n    if let std::option::Option::Some(__sa_slice) = __sa_arr.boxed_array_slice_now() {\n        let mut __sa_refs: std::vec::Vec<&str> = __sa_slice.iter().map(|__v| __v.unwrap_string_ref()).collect();\n        __sa_refs.sort_unstable();\n        for (__fl_i, __fl_s) in __sa_refs.into_iter().enumerate() {\n" <> bindIdx <> bindAcc <> "            let mut " <> elParam <> ": &str = __fl_s;\n            __fl_acc = " <> stepBodyBorrowed <> ";\n        }\n    } else {\n        let mut __sa_out = __sa_arr.unwrap_array().as_ref().clone();\n        __sa_out.sort_by(|__sa_l, __sa_r| __sa_l.unwrap_string_ref().cmp(__sa_r.unwrap_string_ref()));\n        for (__fl_i, __fl_el) in __sa_out.iter().enumerate() {\n" <> bindIdx <> bindAcc <> strSliceBindEl <> "            __fl_acc = " <> stepBodyBorrowed <> ";\n        }\n    }\n    __fl_acc\n}"
                  _ ->
                    "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                    boxedIter <> "\n    __fl_acc\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode
        Nothing ->
          let fnCode = boxTo (Func [ Any, Any, Any ] Any) bound fExpr
              callCode =
                if isRight then "(__fl_fn)(crate::mk_int(__fl_i as i64), __fl_el, __fl_acc)"
                else "(__fl_fn)(crate::mk_int(__fl_i as i64), __fl_acc, __fl_el)"
              initAny = boxToWithAlive Any bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
              loopCode =
                if isRight then
                  "{\n    let mut __fl_acc: crate::UnknownType = " <> initAny <> ";\n    let __fl_arr = " <> arrCode <> ";\n    let __fl_fn = " <> fnCode <> ";\n    let __fl_len = __fl_arr.array_len();\n    for __fl_i in (0..__fl_len).rev() {\n        let __fl_el = __fl_arr.array_get(__fl_i);\n        __fl_acc = " <> callCode <> ";\n    }\n    __fl_acc\n}"
                else
                  "{\n    let mut __fl_acc: crate::UnknownType = " <> initAny <> ";\n    let __fl_arr = " <> arrCode <> ";\n    let __fl_fn = " <> fnCode <> ";\n    for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n        __fl_acc = " <> callCode <> ";\n    }\n    __fl_acc\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any loopCode
    _ -> "unimplemented!()"
