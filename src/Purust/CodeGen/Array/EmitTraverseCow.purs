-- | Pure-preflight copy-on-write in-place lowering for `TraverseArray { kind: ArrayMonadMaybe }`.
module Purust.CodeGen.Array.EmitTraverseCow
  ( tryEmitCowTraverseMaybe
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
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, onlyBorrowedRefValUses, pureExprMayThrowWith)
import Purust.CodeGen.Expr.Update (tryEmitInPlaceSlotUpdate)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, evalEffectCode, extractFusedPeekBranchGuarded)
import Purust.CodeGen.Ir.Core (alwaysDiverges, inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boundNames, boxUnbox, codegenExprTypeWithValueEnums, exprChildren, extractAbsParams, extractAllArgTypes, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayMonadKind(..), ExprCtx, LoopContext, UnboxedRetKind(..))

hasEffectSyntax :: NeutralExpr -> Boolean
hasEffectSyntax e = case stripCodegenWrappers e of
  NeutralExpr (EffectBind _ _ _ _) -> true
  NeutralExpr (EffectPure _) -> true
  NeutralExpr (EffectDefer _) -> true
  NeutralExpr (PrimEffect _) -> true
  NeutralExpr (UncurriedEffectAbs _ _) -> true
  NeutralExpr (UncurriedEffectApp _ _) -> true
  _ -> Array.any hasEffectSyntax (exprChildren e)

isMaybeNothingCtor :: String -> NeutralExpr -> Boolean
isMaybeNothingCtor currentMod e = case stripCodegenWrappers e of
  NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) fs) ->
    let m = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
    in m == "Data_Maybe" && sanitizeIdent cn == "Nothing" && Array.null fs
  _ -> false

extractMaybeJustCtor :: String -> NeutralExpr -> Maybe NeutralExpr
extractMaybeJustCtor currentMod e = case stripCodegenWrappers e of
  NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ v ]) ->
    let m = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
    in if m == "Data_Maybe" && sanitizeIdent cn == "Just" then Just v else Nothing
  _ -> Nothing

extractGuardedStep
  :: String
  -> NeutralExpr
  -> Maybe { failCond :: NeutralExpr, invertCond :: Boolean, updateExpr :: NeutralExpr }
extractGuardedStep currentMod stepBody = case stripCodegenWrappers stepBody of
  NeutralExpr (Branch bs def) -> case NonEmptyArray.toArray bs of
    [ Pair cond arm1 ] ->
      if isMaybeNothingCtor currentMod arm1 then
        map (\upd -> { failCond: cond, invertCond: false, updateExpr: upd }) (extractMaybeJustCtor currentMod def)
      else if isMaybeNothingCtor currentMod def then
        map (\upd -> { failCond: cond, invertCond: true, updateExpr: upd }) (extractMaybeJustCtor currentMod arm1)
      else Nothing
    _ -> Nothing
  _ -> Nothing

tryEmitCowTraverseMaybe
  :: ExprCtx
  -> String
  -> Map.Map String ExprType
  -> Maybe LoopContext
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe String
tryEmitCowTraverseMaybe { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } name newBound newMbLoop val body = do
  guard (not (isJust reuseContext.targetArrayPush))
  guard (isNothing reuseContext.inPlaceCompact)
  guard (isNothing reuseContext.activeArena)
  guard (Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap)
  spec <- case stripCodegenWrappers val of
    NeutralExpr (App fn args) -> arrayIntrinsicCall currentMod inEffectBlock fn (NonEmptyArray.toArray args)
    NeutralExpr (UncurriedApp fn args) -> arrayIntrinsicCall currentMod inEffectBlock fn args
    _ -> Nothing
  { fExpr, arrExpr } <- case spec of
    TraverseArray { kind: ArrayMonadMaybe, withIndex: false, fn, arr } -> Just { fExpr: fn, arrExpr: arr }
    _ -> Nothing
  arrNm <- localVarName arrExpr
  guard (arrNm /= name)
  guard (not (Set.member arrNm reuseContext.borrowedRefValVars))
  guard (not (Set.member arrNm reuseContext.borrowedAdtVars))
  guard (not (Set.member arrNm reuseContext.borrowedRcAdtVars))
  guard (not (Set.member arrNm reuseContext.borrowedStrVars))
  guard (not (Set.member arrNm reuseContext.stackStrVars))
  guard (not (Map.member arrNm reuseContext.unboxedVars))
  guard (not (Map.member arrNm reuseContext.unboxedRecStateVars))
  guard (not (Map.member arrNm reuseContext.snocVecParams))
  guard (not (Map.member arrNm reuseContext.snocStrParams))
  guard (not (Map.member arrNm reuseContext.stackListParams))
  guard (not (Map.member arrNm reuseContext.twoListQueues))
  guard (not (Map.member arrNm reuseContext.worklistTupleParams))
  guard (not (Map.member arrNm reuseContext.intSTArrVars))
  guard (not (Map.member arrNm reuseContext.intArraySliceVars))
  guard (not (Map.member arrNm reuseContext.numArraySliceVars))
  guard (not (Map.member arrNm reuseContext.boxedArraySliceVars))
  guard (not (Map.member arrNm reuseContext.adtArraySliceVars))
  guard (not (Map.member arrNm reuseContext.directRecPtrVars))
  guard (not (Map.member arrNm reuseContext.scalarizedRecExitVars))
  guard (not (Map.member arrNm reuseContext.borrowedTupleVars))
  guard (not (Map.member arrNm reuseContext.linearLoopMaps))
  guard (not (Map.member arrNm reuseContext.flatMapVars))
  guard (not (Map.member arrNm reuseContext.intRefVars))
  let arrTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arrExpr
  guard (codegenExprTypeWithValueEnums valueEnums currentMod false arrTy == "crate::UnknownType")
  let fieldVar = "__purust_ctrav_" <> name
  guard (not (Set.member fieldVar (boundNames body)))
  guard (not (Set.member fieldVar (freeVariables body)))
  guard (not (Set.member fieldVar alive))
  br <- extractFusedPeekBranchGuarded name fieldVar body
  guard (isNothing br.guard)
  let ajAlive = case reuseContext.altFailJoin of
        Just aj -> aj.fbAlive
        Nothing -> Set.empty
  guard (not (Set.member arrNm alive))
  guard (not (Set.member arrNm ajAlive))
  guard (not (Set.member arrNm (freeVariables fExpr)))
  guard (not (Set.member arrNm (freeVariables br.justArm)))
  Tuple params stepBody <- extractAbsParams 1 fExpr
  elParam <- Array.index params 0
  guard (elParam /= "_" && elParam /= arrNm && elParam /= fieldVar)
  step <- extractGuardedStep currentMod stepBody
  guard (not (hasEffectSyntax step.failCond))
  guard (not (hasEffectSyntax step.updateExpr))
  guard (not (pureExprMayThrowWith currentMod step.failCond))
  guard (onlyBorrowedRefValUses currentMod reuseContext.stWorkerSpecs elParam step.failCond)
  let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
      elTy0 = fromMaybe Any (Array.index argTys 0)
      elTy = case unwrapType elTy0 of
        Any -> case unwrapType arrTy of
          Array elemT -> case unwrapType elemT of
            Record (Row _ Nothing) -> elemT
            _ -> elTy0
          _ -> elTy0
        _ -> elTy0
  guard (codegenExprTypeWithValueEnums valueEnums currentMod false elTy == "crate::UnknownType")
  let loopBound = Map.insert elParam elTy bound
      outElemTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound step.updateExpr
  guard (unwrapType outElemTy /= Int && unwrapType outElemTy /= Number)
  let outerStepFree = Set.delete elParam (freeVariables stepBody)
      justFvs = freeVariables br.justArm
      nothingFvs = freeVariables br.nothingArm
      preflightAlive = Set.unions [ alive, ajAlive, justFvs, nothingFvs, outerStepFree ]
      preflightReuse0 = shadowReuseVars [ elParam ] boxCtx
      preflightReuse = preflightReuse0 { borrowedRefValVars = Set.insert elParam preflightReuse0.borrowedRefValVars }
      condRaw = emitExpr renames valueEnums currentMod allZeroArity preflightReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound preflightAlive false step.failCond
      condBool = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound step.failCond) condRaw
      failTest = if step.invertCond then "!(" <> condBool <> ")" else condBool
      preflightLoop = case step.invertCond, stripCodegenWrappers step.failCond of
        false, NeutralExpr (PrimOp (Op2 OpBooleanAnd guardExpr elemCond))
          | not (Set.member elParam (freeVariables guardExpr)) ->
              let gRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound preflightAlive false guardExpr
                  gBool = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields bound guardExpr) gRaw
                  eRaw = emitExpr renames valueEnums currentMod allZeroArity preflightReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound preflightAlive false elemCond
                  eBool = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields loopBound elemCond) eRaw
              in "        if " <> gBool <> " {\n" <>
                 "            for __cow_el in __cow_sl.iter() {\n" <>
                 "                let " <> elParam <> ": &crate::UnknownType = __cow_el;\n" <>
                 "                if " <> eBool <> " { __cow_ok = false; break; }\n" <>
                 "            }\n" <>
                 "        }\n"
        _, _ ->
          "        for __cow_el in __cow_sl.iter() {\n" <>
          "            let " <> elParam <> ": &crate::UnknownType = __cow_el;\n" <>
          "            if " <> failTest <> " { __cow_ok = false; break; }\n" <>
          "        }\n"
      updReuse = shadowReuseVars [ elParam ] boxCtx
      updAlive = Set.delete elParam (Set.unions [ alive, ajAlive, justFvs, Set.delete elParam (freeVariables step.updateExpr) ])
      updRaw = emitExpr renames valueEnums currentMod allZeroArity updReuse (argLoopContext mbLoop) aritiesMap globalClassFields loopBound updAlive false step.updateExpr
      updVal = boxUnbox renames valueEnums globalClassFields currentMod Any outElemTy updRaw
      slotCtx = { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext: updReuse, boxCtx: updReuse, mbLoop: argLoopContext mbLoop, aritiesMap, globalClassFields, bound: loopBound, alive: updAlive, inEffectBlock: false, expr: step.updateExpr }
      cowSlotBody = case tryEmitInPlaceSlotUpdate slotCtx "__cow_slot" elParam step.updateExpr updVal of
        Just slotCode -> "                        " <> slotCode <> "\n"
        Nothing ->
          "                        let mut " <> elParam <> " = std::mem::replace(__cow_slot, purust_core::Value::Unit);\n" <>
          "                        std::mem::forget(std::mem::replace(__cow_slot, " <> updVal <> "));\n"
      fallbackAlive = Set.unions [ alive, ajAlive, justFvs, nothingFvs ]
      fallbackCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedMaybe Any) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound fallbackAlive false val
      resArrTy = case unwrapType outElemTy of
        Record (Row _ Nothing) -> Array outElemTy
        _ -> case unwrapType arrTy of
          Array _ -> arrTy
          _ -> Any
      justBound = Map.insert fieldVar resArrTy bound
      justReuse = shadowReuseVars [ fieldVar ] reuseContext
      branchExprTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
      genArm armReuse armBound armExpr =
        if continuesLoop currentMod newMbLoop armExpr || alwaysDiverges armExpr || isJust armReuse.targetUnboxedRet || isJust armReuse.targetUnboxedEffScalar || isJust armReuse.altFailJoin then
          emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
        else if inEffectBlock then
          if executesInEffectBlockWith armReuse currentMod armExpr then
            emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive true armExpr
          else
            let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
            in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw)
        else
          let raw = emitExpr renames valueEnums currentMod allZeroArity armReuse newMbLoop aritiesMap globalClassFields armBound alive false armExpr
          in boxUnbox renames valueEnums globalClassFields currentMod branchExprTy (inferTypeExpr currentMod aritiesMap globalClassFields armBound armExpr) raw
      justCode = genArm justReuse justBound br.justArm
      -- Detect alpha-equivalent `Just u -> C[u]; Nothing -> C[arr]` joins so
      -- both arms share one continuation without duplicating loop tails.
      alphaEqExpr :: Map.Map String String -> Map.Map String String -> NeutralExpr -> NeutralExpr -> Boolean
      alphaEqExpr r12 r21 e1 e2 = case stripCodegenWrappers e1, stripCodegenWrappers e2 of
        NeutralExpr (Local m1 l1), NeutralExpr (Local m2 l2) ->
          let n1 = localIdentOf m1 l1
              n2 = localIdentOf m2 l2
          in fromMaybe n1 (Map.lookup n1 r12) == n2 && fromMaybe n2 (Map.lookup n2 r21) == n1
        NeutralExpr (Var q1), NeutralExpr (Var q2) -> q1 == q2
        NeutralExpr (Lit l1), NeutralExpr (Lit l2) -> case l1, l2 of
          LitInt a, LitInt b -> a == b
          LitNumber a, LitNumber b -> a == b
          LitString a, LitString b -> a == b
          LitChar a, LitChar b -> a == b
          LitBoolean a, LitBoolean b -> a == b
          LitArray xs, LitArray ys -> Array.length xs == Array.length ys && Array.all (\(Tuple a b) -> alphaEqExpr r12 r21 a b) (Array.zip xs ys)
          LitRecord xs, LitRecord ys -> Array.length xs == Array.length ys && Array.all (\(Tuple (Prop k1 v1) (Prop k2 v2)) -> k1 == k2 && alphaEqExpr r12 r21 v1 v2) (Array.zip xs ys)
          _, _ -> false
        NeutralExpr (PrimOp o1), NeutralExpr (PrimOp o2) -> case o1, o2 of
          Op1 op1 a1, Op1 op2 a2 -> op1 == op2 && alphaEqExpr r12 r21 a1 a2
          Op2 op1 a1 b1, Op2 op2 a2 b2 -> op1 == op2 && alphaEqExpr r12 r21 a1 a2 && alphaEqExpr r12 r21 b1 b2
          _, _ -> false
        NeutralExpr (Accessor b1 a1), NeutralExpr (Accessor b2 a2) -> a1 == a2 && alphaEqExpr r12 r21 b1 b2
        NeutralExpr (App f1 as1), NeutralExpr (App f2 as2) ->
          let xs = NonEmptyArray.toArray as1
              ys = NonEmptyArray.toArray as2
          in alphaEqExpr r12 r21 f1 f2 && Array.length xs == Array.length ys && Array.all (\(Tuple a b) -> alphaEqExpr r12 r21 a b) (Array.zip xs ys)
        NeutralExpr (UncurriedApp f1 xs), NeutralExpr (UncurriedApp f2 ys) ->
          alphaEqExpr r12 r21 f1 f2 && Array.length xs == Array.length ys && Array.all (\(Tuple a b) -> alphaEqExpr r12 r21 a b) (Array.zip xs ys)
        NeutralExpr (CtorSaturated q1 ct1 tn1 cn1 fs1), NeutralExpr (CtorSaturated q2 ct2 tn2 cn2 fs2) ->
          q1 == q2 && ct1 == ct2 && tn1 == tn2 && cn1 == cn2 && Array.length fs1 == Array.length fs2 && Array.all (\(Tuple (Tuple k1 v1) (Tuple k2 v2)) -> k1 == k2 && alphaEqExpr r12 r21 v1 v2) (Array.zip fs1 fs2)
        NeutralExpr (Update b1 ps1), NeutralExpr (Update b2 ps2) ->
          alphaEqExpr r12 r21 b1 b2 && Array.length ps1 == Array.length ps2 && Array.all (\(Tuple (Prop k1 v1) (Prop k2 v2)) -> k1 == k2 && alphaEqExpr r12 r21 v1 v2) (Array.zip ps1 ps2)
        NeutralExpr (Branch bs1 d1), NeutralExpr (Branch bs2 d2) ->
          let xs = NonEmptyArray.toArray bs1
              ys = NonEmptyArray.toArray bs2
          in Array.length xs == Array.length ys && Array.all (\(Tuple (Pair c1 a1) (Pair c2 a2)) -> alphaEqExpr r12 r21 c1 c2 && alphaEqExpr r12 r21 a1 a2) (Array.zip xs ys) && alphaEqExpr r12 r21 d1 d2
        NeutralExpr (Let m1 l1 v1 b1), NeutralExpr (Let m2 l2 v2 b2) ->
          let n1 = localIdentOf m1 l1
              n2 = localIdentOf m2 l2
          in alphaEqExpr r12 r21 v1 v2 && alphaEqExpr (Map.insert n1 n2 r12) (Map.insert n2 n1 r21) b1 b2
        NeutralExpr (Abs ps1 b1), NeutralExpr (Abs ps2 b2) ->
          let xs = NonEmptyArray.toArray ps1
              ys = NonEmptyArray.toArray ps2
          in Array.length xs == Array.length ys &&
             let Tuple r12' r21' = Array.foldl (\(Tuple m12 m21) (Tuple (Tuple id1 l1) (Tuple id2 l2)) ->
                   let n1 = localIdentOf id1 l1
                       n2 = localIdentOf id2 l2
                   in Tuple (Map.insert n1 n2 m12) (Map.insert n2 n1 m21)) (Tuple r12 r21) (Array.zip xs ys)
             in alphaEqExpr r12' r21' b1 b2
        NeutralExpr (UncurriedAbs xs b1), NeutralExpr (UncurriedAbs ys b2) ->
          Array.length xs == Array.length ys &&
          let Tuple r12' r21' = Array.foldl (\(Tuple m12 m21) (Tuple (Tuple id1 l1) (Tuple id2 l2)) ->
                let n1 = localIdentOf id1 l1
                    n2 = localIdentOf id2 l2
                in Tuple (Map.insert n1 n2 m12) (Map.insert n2 n1 m21)) (Tuple r12 r21) (Array.zip xs ys)
          in alphaEqExpr r12' r21' b1 b2
        NeutralExpr (Fail s1), NeutralExpr (Fail s2) -> s1 == s2
        NeutralExpr PrimUndefined, NeutralExpr PrimUndefined -> true
        _, _ -> false
      armsShareCont =
        alphaEqExpr (Map.singleton fieldVar arrNm) (Map.singleton arrNm fieldVar) br.justArm br.nothingArm
        || case stripCodegenWrappers br.justArm of
             NeutralExpr (Let m1 l1 v1 cont1)
               | localVarName v1 == Just fieldVar
               , bNm <- localIdentOf m1 l1
               , not (Set.member fieldVar (freeVariables cont1)) ->
                   alphaEqExpr (Map.singleton bNm arrNm) (Map.singleton arrNm bNm) cont1 br.nothingArm
             _ -> false
      tailCode =
        if armsShareCont then
          "    let mut " <> fieldVar <> " = match __cow_trav_res { std::option::Option::Some(__cow_v) => __cow_v, std::option::Option::None => " <> arrNm <> " };\n" <>
          "    " <> justCode <> "\n"
        else
          let nothingCode = genArm reuseContext bound br.nothingArm
          in "    if let std::option::Option::Some(mut " <> fieldVar <> ") = __cow_trav_res {\n" <>
             "        " <> justCode <> "\n" <>
             "    } else {\n" <>
             "        " <> nothingCode <> "\n" <>
             "    }\n"
  pure $
    "{\n" <>
    "    let __cow_trav_res: std::option::Option<crate::UnknownType> = if let std::option::Option::Some(__cow_sl) = (&" <> arrNm <> ").boxed_array_slice_now() {\n" <>
    "        let mut __cow_ok = true;\n" <>
    preflightLoop <>
    "        if __cow_ok {\n" <>
    "            let mut __cow_owned = std::mem::replace(&mut " <> arrNm <> ", purust_core::Value::Unit);\n" <>
    "            match &mut __cow_owned {\n" <>
    "                purust_core::Value::EmptyArray => std::option::Option::Some(purust_core::Value::EmptyArray),\n" <>
    "                purust_core::Value::Array(__cow_rc) => if let std::option::Option::Some(__cow_vec) = perceus_ptr::PerceusPtr::get_mut(__cow_rc) {\n" <>
    "                    for __cow_slot in __cow_vec.iter_mut() {\n" <>
    cowSlotBody <>
    "                    }\n" <>
    "                    std::option::Option::Some(__cow_owned)\n" <>
    "                } else {\n" <>
    "                    purust_core::cold_call(|| {\n" <>
    "                        let mut __cow_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__cow_rc.len());\n" <>
    "                        for __cow_ref in __cow_rc.iter() {\n" <>
    "                            let mut " <> elParam <> " = __cow_ref.clone();\n" <>
    "                            __cow_out.push(" <> updVal <> ");\n" <>
    "                        }\n" <>
    "                        std::option::Option::Some(crate::mk_array(__cow_out))\n" <>
    "                    })\n" <>
    "                },\n" <>
    "                _ => unreachable!(),\n" <>
    "            }\n" <>
    "        } else {\n" <>
    "            std::option::Option::None\n" <>
    "        }\n" <>
    "    } else {\n" <>
    "        purust_core::cold_call(|| { " <> fallbackCode <> " })\n" <>
    "    };\n" <>
    tailCode <>
    "}"
