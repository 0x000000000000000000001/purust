-- | Local LetRec worker type refinement, ADT borrow analysis, cyclic view loops, and strided i32 loops.
module Purust.CodeGen.Expr.LetRecRefine
  ( collectSelfCalls
  , isVarCapturedByClosure
  , selectBorrowedCaps
  , refineLetRecSignature
  , findWorkerAdtBorrowParam
  , renderCyclicViewLoop
  , tryEmitStridedI32Loop
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Int.Bits ((.&.))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Array.Analysis (analyzeCyclicViewLoop)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Ir.Core (hasTailSelfCall, inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAllArgTypes, freeVariables, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ExprCtx, LoopContext, ReuseContext, UnboxedRetKind)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.MapCowHelpers (isStandardMapReprIn)

-- | Select captured outer variables that a local worker can safely take by
-- | shared reference (`&crate::UnknownType`, `&std::rc::Rc<T>`, or
-- | `&purust_core::FuncN<...>`) instead of cloning on every entry and recursive call.
selectBorrowedCaps
  :: ValueEnums
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array String
  -> Array NeutralExpr
  -> { refCaps :: Set.Set String, rcCaps :: Set.Set String, funcCaps :: Set.Set String }
selectBorrowedCaps valueEnums currentMod reuseContext bound excluded capturedArr _bodies =
  let
    blocked = Set.unions
      [ excluded
      , reuseContext.borrowedStrVars
      , reuseContext.stackStrVars
      , reuseContext.borrowedAdtVars
      , Map.keys reuseContext.flatMapVars
      , Map.keys reuseContext.linearLoopMaps
      , Map.keys reuseContext.stackListParams
      , Map.keys reuseContext.twoListQueues
      , Map.keys reuseContext.intRefVars
      , Map.keys reuseContext.valRefVars
      , Map.keys reuseContext.intSTArrVars
      , Map.keys reuseContext.intArraySliceVars
      , Map.keys reuseContext.boxedArraySliceVars
      , Map.keys reuseContext.numArraySliceVars
      , Map.keys reuseContext.f32ArraySliceVars
      , Map.keys reuseContext.flatRecSliceVars
      , Map.keys reuseContext.adtArraySliceVars
      , reuseContext.sliceOnlyIntVars
      , Map.keys reuseContext.scalarizedRecExitVars
      , Map.keys reuseContext.unboxedVars
      , Map.keys reuseContext.unboxedRecStateVars
      , Map.keys reuseContext.directRecPtrVars
      , Map.keys reuseContext.hoParamVars
      , Map.keys reuseContext.snocVecParams
      , Map.keys reuseContext.snocStrParams
      , reuseContext.stackStrAccParams
      , Map.keys reuseContext.worklistTupleParams
      , Map.keys reuseContext.deferredDirectEffVars
      , Map.keys reuseContext.borrowedTupleVars
      ]
    canBorrow c = not (Set.member c blocked)
    reprOf c = codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
    refCaps = Set.fromFoldable (Array.filter (\c -> canBorrow c && reprOf c == "crate::UnknownType") capturedArr)
    rcCaps = Set.fromFoldable (Array.filter (\c ->
      let r = reprOf c
      in canBorrow c
        && String.indexOf (Pattern "std::rc::Rc<") r == Just 0
        && SCU.takeRight 1 r == ">"
    ) capturedArr)
    funcCaps = Set.fromFoldable (Array.filter (\c ->
      let r = reprOf c
      in canBorrow c
        && String.indexOf (Pattern "purust_core::Func") r == Just 0
        && SCU.takeRight 1 r == ">"
    ) capturedArr)
  in { refCaps, rcCaps, funcCaps }

collectSelfCalls :: String -> Int -> NeutralExpr -> Array (Array NeutralExpr)
collectSelfCalls nSan arity e = case stripCodegenWrappers e of
  NeutralExpr (App fn callArgs)
    | localVarName fn == Just nSan && NonEmptyArray.length callArgs == arity ->
        let arr = NonEmptyArray.toArray callArgs
        in Array.cons arr (Array.concatMap (collectSelfCalls nSan arity) arr)
  NeutralExpr (UncurriedApp fn callArgs)
    | localVarName fn == Just nSan && Array.length callArgs == arity ->
        Array.cons callArgs (Array.concatMap (collectSelfCalls nSan arity) callArgs)
  _ -> Array.concatMap (collectSelfCalls nSan arity) (exprChildren e)

-- | True when `target` occurs free inside a nested closure or `LetRec`
-- | (where referencing a lazy self-factory helper from the enclosing function
-- | would require capturing all outer variables).
isVarCapturedByClosure :: String -> NeutralExpr -> Boolean
isVarCapturedByClosure target = go
  where
  go e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Abs _ _ -> Set.member target (freeVariables e)
    UncurriedAbs _ _ -> Set.member target (freeVariables e)
    UncurriedEffectAbs _ _ -> Set.member target (freeVariables e)
    EffectDefer _ -> Set.member target (freeVariables e)
    EffectBind _ _ _ _ -> Set.member target (freeVariables e)
    EffectPure _ -> Set.member target (freeVariables e)
    PrimEffect _ -> Set.member target (freeVariables e)
    UncurriedEffectApp _ _ -> Set.member target (freeVariables e)
    LetRec _ _ _ -> Set.member target (freeVariables e)
    Let mbId lvl v b ->
      go v || (localIdentOf mbId lvl /= target && go b)
    _ -> Array.any go (exprChildren e)

-- | Refine erased `Any` parameters and return types of private non-escaping
-- | recursive workers when all entry calls and recursive self-calls agree on a concrete type.
refineLetRecSignature
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> Int
  -> Array String
  -> Array ExprType
  -> ExprType
  -> Array (Array NeutralExpr)
  -> NeutralExpr
  -> Tuple (Array ExprType) ExprType
refineLetRecSignature valueEnums currentMod aritiesMap globalClassFields bound nSan arity dedupedParams allArgTypes retType entryCalls innerExpr =
  if Array.null entryCalls then Tuple allArgTypes retType
  else
    let
      isRefinableConcrete ty =
        let r = codegenExprTypeWithValueEnums valueEnums currentMod false ty
        in r /= "crate::UnknownType" && r /= "purust_core::Value" && case unwrapType ty of
          Int -> true
          Number -> true
          Boolean -> true
          Char -> true
          String -> true
          ADT _ _ _ -> true
          _ -> false
      selfCalls = collectSelfCalls nSan arity innerExpr
      collectReturnLeaves e = case stripCodegenWrappers e of
        NeutralExpr (Branch branches def) ->
          Array.concatMap (\(Pair _ b) -> collectReturnLeaves b) (NonEmptyArray.toArray branches) <> collectReturnLeaves def
        NeutralExpr (Let _ _ _ b) -> collectReturnLeaves b
        NeutralExpr (App fn callArgs) | localVarName fn == Just nSan && NonEmptyArray.length callArgs == arity -> []
        NeutralExpr (UncurriedApp fn callArgs) | localVarName fn == Just nSan && Array.length callArgs == arity -> []
        NeutralExpr (Fail _) -> []
        other -> [ other ]
      stripAnyTyped (NeutralExpr (Typed ty inner))
        | codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType" = stripAnyTyped inner
      stripAnyTyped (NeutralExpr (Syn.TypeApp inner _)) = stripAnyTyped inner
      stripAnyTyped other = other
      initCandidates = Array.mapWithIndex (\i pTy ->
        if codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType" then
          let entryTys = Array.mapMaybe (\callArgs ->
                map (\eArg -> inferTypeExpr currentMod aritiesMap globalClassFields bound (stripAnyTyped eArg)) (Array.index callArgs i)
              ) entryCalls
          in case Array.head entryTys of
            Just firstTy | Array.length entryTys == Array.length entryCalls && isRefinableConcrete firstTy ->
              let firstRepr = codegenExprTypeWithValueEnums valueEnums currentMod false firstTy
              in if Array.all (\t -> codegenExprTypeWithValueEnums valueEnums currentMod false t == firstRepr) entryTys then firstTy else pTy
            _ -> pTy
        else pTy
      ) allArgTypes
      inferRetFor cands =
        if codegenExprTypeWithValueEnums valueEnums currentMod true retType == "crate::UnknownType" then
          let rBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound (Array.zip dedupedParams cands)
              leafTys = map (\lf -> inferTypeExpr currentMod aritiesMap globalClassFields rBound (stripAnyTyped lf)) (collectReturnLeaves innerExpr)
          in case Array.head leafTys of
            Just firstTy | isRefinableConcrete firstTy ->
              let firstRepr = codegenExprTypeWithValueEnums valueEnums currentMod true firstTy
              in if Array.all (\t -> codegenExprTypeWithValueEnums valueEnums currentMod true t == firstRepr) leafTys then firstTy else retType
            _ -> retType
        else retType
      stabilize cands =
        let tRet = inferRetFor cands
            tBound0 = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound (Array.zip dedupedParams cands)
            tBound = Map.insert nSan (Func cands tRet) tBound0
        in Array.mapWithIndex (\i cand ->
          let orig = fromMaybe Any (Array.index allArgTypes i)
              pSan = sanitizeIdent (fromMaybe "" (Array.index dedupedParams i))
              candRepr = codegenExprTypeWithValueEnums valueEnums currentMod false cand
          in if codegenExprTypeWithValueEnums valueEnums currentMod false orig /= "crate::UnknownType" then orig
             else if candRepr == "crate::UnknownType" then orig
             else
               let okCall callArgs = case Array.index callArgs i of
                     Just rArg ->
                       localVarName rArg == Just pSan
                         || codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields tBound (stripAnyTyped rArg)) == candRepr
                     Nothing -> false
               in if Array.all okCall selfCalls then cand else orig
        ) cands
      finalArgs = stabilize (stabilize initCandidates)
    in Tuple finalArgs (inferRetFor finalArgs)

findWorkerAdtBorrowParam
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> String
  -> Int
  -> Array (Tuple String ExprType)
  -> ExprType
  -> NeutralExpr
  -> Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String }
findWorkerAdtBorrowParam valueEnums currentMod aritiesMap nSan arity paramPairs refinedRetType innerExpr =
  let
    isScalarRet ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      String -> true
      _ -> false
    retReprCheck = codegenExprTypeWithValueEnums valueEnums currentMod true refinedRetType
    isBorrowedChildOfP targetRepr pName a =
      if localVarName a == Just pName then true
      else case stripCodegenWrappers a of
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident bCn) _ fIdx))
          | localVarName base == Just pName ->
              let bMod = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  declaredFieldTy = case Map.lookup (bMod <> "_" <> sanitizeIdent bCn) aritiesMap of
                    Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                    Nothing -> Any
                  fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false declaredFieldTy
              in fRepr == targetRepr || fRepr == "crate::UnknownType" || fRepr == "purust_core::Value"
        _ -> false
    onlyBorrowedLocalAdt pName pIdx targetRepr = goB
      where
      goB e@(NeutralExpr syn') = case syn' of
        Typed _ inner -> goB inner
        Syn.TypeApp inner _ -> goB inner
        PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
        Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
        App fn as | localVarName fn == Just nSan && NonEmptyArray.length as == arity ->
          Array.all (\(Tuple idx a) -> if idx == pIdx then isBorrowedChildOfP targetRepr pName a else goB a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
        UncurriedApp fn as | localVarName fn == Just nSan && Array.length as == arity ->
          Array.all (\(Tuple idx a) -> if idx == pIdx then isBorrowedChildOfP targetRepr pName a else goB a) (Array.mapWithIndex Tuple as)
        Local mbId lvl' -> localIdentOf mbId lvl' /= pName && localIdentOf mbId lvl' /= nSan
        Let mbId lvl' v b -> goB v && (localIdentOf mbId lvl' == pName || localIdentOf mbId lvl' == nSan || goB b)
        Abs _ _ -> not (exprMentionsVar pName e) && not (exprMentionsVar nSan e)
        UncurriedAbs _ _ -> not (exprMentionsVar pName e) && not (exprMentionsVar nSan e)
        UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e) && not (exprMentionsVar nSan e)
        LetRec _ _ _ -> not (exprMentionsVar pName e) && not (exprMentionsVar nSan e)
        _ -> Array.all goB (exprChildren e)
    constructsRepr targetRepr = goC
      where
      goC e@(NeutralExpr syn') = case syn' of
        CtorSaturated (Qualified mbM _) _ (ProperName tNm) _ _ ->
          let m = case mbM of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              r = "std::rc::Rc<" <> (if m == currentMod then "crate::" else "Purs_" <> m <> "::") <> sanitizeIdent tNm <> ">"
          in r == targetRepr || Array.any goC (exprChildren e)
        _ -> Array.any goC (exprChildren e)
  in Array.findMap (\(Tuple i (Tuple p ty)) ->
    let pSan = sanitizeIdent p
        repr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
    in if pSan /= "_"
          && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
          && SCU.takeRight 1 repr == ">"
          && not (isStandardMapReprIn aritiesMap currentMod repr)
          && (isScalarRet refinedRetType || (retReprCheck /= repr && not (constructsRepr repr innerExpr)))
          && onlyBorrowedLocalAdt pSan i repr innerExpr
       then Just { paramIdx: i, adtRepr: repr, innerAdt: SCU.dropRight 1 (SCU.drop 12 repr) }
       else Nothing
  ) (Array.mapWithIndex Tuple paramPairs)

renderCyclicViewLoop
  :: ExprCtx
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> Array (Tuple String ExprType)
  -> Array (Tuple String ExprType)
  -> ExprType
  -> Maybe UnboxedRetKind
  -> Array String
  -> Set.Set String
  -> Maybe { source :: String, emitIntView :: Boolean }
  -> NeutralExpr
  -> Maybe LoopContext
  -> String
  -> String
renderCyclicViewLoop { emitExpr, renames, valueEnums, currentMod, allZeroArity, aritiesMap, globalClassFields } workerReuseWithAscii innerBound loopBodyAlive nSan paramPairs capPairs refinedRetType localUnboxedRet i32Names i32Set viewCandidate innerExpr lCtx fallbackI32 =
  case viewCandidate, lCtx of
    Just vc, Just l | not (Array.null i32Names) ->
      case l.view, analyzeCyclicViewLoop currentMod nSan paramPairs capPairs i32Set vc.source innerExpr of
        Just vw, Just cyc ->
          let cycView = vw { elemVar = Just { idxVar: cyc.idxVar, elVar: "__cyc_el" } }
              cycLoopCtx = Just (l { view = Just cycView, tco = false, int32Vars = i32Set })
              Tuple letDecls cycBound = Array.foldl (\(Tuple code curB) lt ->
                let lTy = inferTypeExpr currentMod aritiesMap globalClassFields curB lt.val
                    lAlive = Set.union loopBodyAlive (Set.fromFoldable (map _.paramName cyc.accUpdates))
                    lRaw = emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii cycLoopCtx aritiesMap globalClassFields curB lAlive false lt.val
                in Tuple (code <> "                    let mut " <> lt.name <> " = " <> lRaw <> ";\n") (Map.insert lt.name lTy curB)
              ) (Tuple "" innerBound) cyc.keptLets
              accTmps = Array.mapWithIndex (\i u ->
                let tmpNm = "__cyc_tmp_" <> show i
                    subVars = Array.foldl (\s u2 -> Set.union s (freeVariables u2.argExpr)) loopBodyAlive (Array.drop (i + 1) cyc.accUpdates)
                in if Set.member u.paramName i32Set then
                     "                    let " <> tmpNm <> ": i32 = " <> emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii cycLoopCtx aritiesMap globalClassFields cycBound subVars u.argExpr <> ";\n"
                   else
                     let raw = emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii cycLoopCtx aritiesMap globalClassFields cycBound subVars false u.argExpr
                         aTy = inferTypeExpr currentMod aritiesMap globalClassFields cycBound u.argExpr
                     in "                    let " <> tmpNm <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod u.paramTy aTy raw <> ";\n"
              ) cyc.accUpdates
              accAssigns = Array.mapWithIndex (\i u -> "                    " <> u.paramName <> " = __cyc_tmp_" <> show i <> ";\n") cyc.accUpdates
              exitRaw = emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii (Just (l { tco = false, int32Vars = i32Set })) aritiesMap globalClassFields innerBound loopBodyAlive false cyc.exitExpr
              exitTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound cyc.exitExpr
              exitFinal = if isJust localUnboxedRet then exitRaw else boxUnbox renames valueEnums globalClassFields currentMod refinedRetType exitTy exitRaw
          in "if " <> cyc.remVar <> " >= 0_i32 && " <> cyc.idxVar <> " >= 0_i32 && " <> cyc.boundVar <> " > 0_i32 && " <> cyc.idxVar <> " < " <> cyc.boundVar <> " && (" <> cyc.boundVar <> " as usize) <= " <> vw.arg <> ".len() {\n" <>
             "                while " <> cyc.remVar <> " > 0_i32 {\n" <>
             "                    let __cyc_chunk: i32 = " <> cyc.remVar <> ".min(" <> cyc.boundVar <> " - " <> cyc.idxVar <> ");\n" <>
             "                    let __cyc_start: usize = " <> cyc.idxVar <> " as usize;\n" <>
             "                    let __cyc_end: usize = (" <> cyc.idxVar <> " + __cyc_chunk) as usize;\n" <>
             "                    for __cyc_el in &" <> vw.arg <> "[__cyc_start..__cyc_end] {\n" <>
             letDecls <> String.joinWith "" accTmps <> String.joinWith "" accAssigns <>
             "                    }\n" <>
             "                    " <> cyc.remVar <> " -= __cyc_chunk;\n" <>
             "                    " <> cyc.idxVar <> " += __cyc_chunk;\n" <>
             "                    if " <> cyc.idxVar <> " == " <> cyc.boundVar <> " { " <> cyc.idxVar <> " = 0_i32; }\n" <>
             "                }\n" <>
             "                " <> exitFinal <> "\n" <>
             "            } else {\n" <>
             "                " <> fallbackI32 <> "\n" <>
             "            }"
        _, _ -> fallbackI32
    _, _ -> fallbackI32

tryEmitStridedI32Loop
  :: ExprCtx
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> String
  -> Array String
  -> ExprType
  -> Set.Set String
  -> String
  -> NeutralExpr
  -> Maybe LoopContext
  -> String
  -> Maybe String
tryEmitStridedI32Loop { emitExpr, renames, valueEnums, currentMod, allZeroArity, aritiesMap, globalClassFields } workerReuseWithAscii innerBound loopBodyAlive nSan dedupedParams refinedRetType i32Set asciiDecls innerExpr lCtx b32Raw =
  case dedupedParams, lCtx of
    [ p0Raw, p1Raw ], Just lc ->
      let
        p0 = sanitizeIdent p0Raw
        p1 = sanitizeIdent p1Raw
        i32Ctx = Just (lc { int32Vars = i32Set })
        matchGuard idxNm predExpr =
          let isIdx e = localVarName e == Just idxNm
              matchBitEq lhs rhs = case stripCodegenWrappers lhs, stripCodegenWrappers rhs of
                NeutralExpr (PrimOp (Op2 OpIntBitAnd a b)), NeutralExpr (Lit (LitInt r)) ->
                  case isIdx a, stripCodegenWrappers b, isIdx b, stripCodegenWrappers a of
                    true, NeutralExpr (Lit (LitInt mask)), _, _ | mask >= 1 && (mask .&. (mask + 1)) == 0 && r >= 0 && r <= mask -> Just { stride: mask + 1, rem: r, isPow2: true }
                    _, _, true, NeutralExpr (Lit (LitInt mask)) | mask >= 1 && (mask .&. (mask + 1)) == 0 && r >= 0 && r <= mask -> Just { stride: mask + 1, rem: r, isPow2: true }
                    _, _, _, _ -> Nothing
                NeutralExpr (PrimOp (Op2 (OpIntNum OpMod) a b)), NeutralExpr (Lit (LitInt r))
                  | isIdx a, NeutralExpr (Lit (LitInt m)) <- stripCodegenWrappers b, m >= 2 && m <= 256 && r >= 0 && r < m ->
                      Just { stride: m, rem: r, isPow2: (m .&. (m - 1)) == 0 }
                NeutralExpr (App mFn mArgs), NeutralExpr (Lit (LitInt r))
                  | directCallName currentMod mFn == Just "Data_EuclideanRing_intMod", [ a, b ] <- NonEmptyArray.toArray mArgs
                  , isIdx a, NeutralExpr (Lit (LitInt m)) <- stripCodegenWrappers b, m >= 2 && m <= 256 && r >= 0 && r < m ->
                      Just { stride: m, rem: r, isPow2: (m .&. (m - 1)) == 0 }
                _, _ -> Nothing
              go e = case stripCodegenWrappers e of
                NeutralExpr (PrimOp (Op2 (OpIntOrd OpEq) a b)) ->
                  case matchBitEq a b of
                    Just x -> Just x
                    Nothing -> matchBitEq b a
                NeutralExpr (PrimOp (Op2 (OpIntOrd OpNotEq) a b)) -> case matchBitEq a b of
                  Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                  _ -> case matchBitEq b a of
                    Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                    _ -> Nothing
                NeutralExpr (PrimOp (Op1 OpBooleanNot inner)) -> case go inner of
                  Just x | x.stride == 2 -> Just { stride: 2, rem: 1 - x.rem, isPow2: true }
                  _ -> Nothing
                _ -> Nothing
          in go predExpr
        isBoundExpr e = case stripCodegenWrappers e of
          NeutralExpr (Lit (LitInt k)) | k > -2147483000 && k < 2147483000 -> Just (show k <> "_i32")
          _ -> case localVarName e of
            Just v | v /= p0 && v /= p1 && Set.member v i32Set -> Just v
            _ -> Nothing
        matchStep idxNm stepDir e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 (OpIntNum OpSubtract) a b)) | not stepDir, localVarName a == Just idxNm, NeutralExpr (Lit (LitInt 1)) <- stripCodegenWrappers b -> true
          NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) | stepDir, localVarName a == Just idxNm, NeutralExpr (Lit (LitInt 1)) <- stripCodegenWrappers b -> true
          NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) | stepDir, localVarName b == Just idxNm, NeutralExpr (Lit (LitInt 1)) <- stripCodegenWrappers a -> true
          _ -> false
        matchExit cond = case stripCodegenWrappers cond of
          NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b)) | localVarName a == Just p0 -> map (\bCode -> { isUp: false, incl: true, bCode }) (isBoundExpr b)
          NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b)) | localVarName a == Just p0 -> map (\bCode -> { isUp: false, incl: false, bCode }) (isBoundExpr b)
          NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b)) | localVarName a == Just p0 -> map (\bCode -> { isUp: true, incl: true, bCode }) (isBoundExpr b)
          NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b)) | localVarName a == Just p0 -> map (\bCode -> { isUp: true, incl: false, bCode }) (isBoundExpr b)
          _ -> Nothing
      in if not (Set.member p0 i32Set && Set.member p1 i32Set) then Nothing
         else case stripCodegenWrappers innerExpr of
           NeutralExpr (Branch bs contArm) | [ Pair exitCond exitVal ] <- NonEmptyArray.toArray bs ->
             case matchExit exitCond, stripCodegenWrappers contArm of
               Just ex, NeutralExpr (App callFn callArgs)
                 | localVarName callFn == Just nSan, [ nextIdxE, nextAccE ] <- NonEmptyArray.toArray callArgs
                 , matchStep p0 ex.isUp nextIdxE, not (hasTailSelfCall currentMod (Just lc) exitVal) ->
                     case stripCodegenWrappers nextAccE of
                       NeutralExpr (Branch accBs accElse)
                         | [ Pair predCond stepExpr ] <- NonEmptyArray.toArray accBs
                         , localVarName accElse == Just p1, Just st <- matchGuard p0 predCond
                         , not (hasTailSelfCall currentMod (Just lc) stepExpr) ->
                             let sLit = show st.stride <> "_i32"
                                 rLit = show st.rem <> "_i32"
                                 mLit = show (st.stride - 1) <> "_i32"
                                 stepCode = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii i32Ctx aritiesMap globalClassFields innerBound loopBodyAlive stepExpr
                                 exitRaw = emitExpr renames valueEnums currentMod allZeroArity workerReuseWithAscii i32Ctx aritiesMap globalClassFields innerBound loopBodyAlive false exitVal
                                 exitCode = boxUnbox renames valueEnums globalClassFields currentMod refinedRetType (inferTypeExpr currentMod aritiesMap globalClassFields innerBound exitVal) exitRaw
                                 cmpOp = if ex.isUp then (if ex.incl then "<=" else "<") else (if ex.incl then ">=" else ">")
                                 guardBounds = if ex.isUp then p0 <> " < (i32::MAX - " <> sLit <> ") && (" <> ex.bCode <> ") < (i32::MAX - " <> sLit <> ")" else p0 <> " > (i32::MIN + " <> sLit <> ") && (" <> ex.bCode <> ") > (i32::MIN + " <> sLit <> ")"
                                 adjExpr =
                                   if ex.isUp then (if st.isPow2 then "(" <> rLit <> ".wrapping_sub(" <> p0 <> ")) & " <> mLit else "(" <> rLit <> " - (" <> p0 <> ").rem_euclid(" <> sLit <> ")).rem_euclid(" <> sLit <> ")")
                                   else (if st.isPow2 then "((" <> p0 <> ").wrapping_sub(" <> rLit <> ")) & " <> mLit else "((" <> p0 <> ").rem_euclid(" <> sLit <> ") - " <> rLit <> ").rem_euclid(" <> sLit <> ")")
                                 initShift = if ex.isUp then p0 <> " = " <> p0 <> " + (" <> adjExpr <> ");" else p0 <> " = " <> p0 <> " - (" <> adjExpr <> ");"
                                 stepShift = if ex.isUp then p0 <> " += " <> sLit <> ";" else p0 <> " -= " <> sLit <> ";"
                             in Just (asciiDecls <> "if " <> guardBounds <> " {\n            if " <> p0 <> " " <> cmpOp <> " (" <> ex.bCode <> ") {\n                " <> initShift <> "\n                while " <> p0 <> " " <> cmpOp <> " (" <> ex.bCode <> ") {\n                    " <> p1 <> " = " <> stepCode <> ";\n                    " <> stepShift <> "\n                }\n            }\n            " <> exitCode <> "\n        } else {\n            " <> b32Raw <> "\n        }")
                       _ -> Nothing
               _, _ -> Nothing
           _ -> Nothing
    _, _ -> Nothing
