-- | Specialized Lazy (`defer`/`force`) and inline/deferred ST/Effect loop application emitters.
module Purust.CodeGen.Expr.AppSpecial
  ( emitLazyAppOpt
  , emitInlineLoopApp
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level(..))
import Purust.CodeGen.Effect.Emit (emitInlineEffectLoop)
import Purust.CodeGen.Expr.LocalLitEmit (emitEffectClosure)
import Purust.CodeGen.Ir.Core (inferTypeExpr, shadowReuseVars)
import Purust.CodeGen.Ir.Simplify (expandLocalFnCaptures, rewriteLazyDictApp, rewriteLazyForceApp)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractDirectAbsParams, freeVariables, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (ExprCtx, InlineEffectLoop(..))

emitLazyAppOpt :: ExprCtx -> ExprType -> NeutralExpr -> Array NeutralExpr -> Maybe String
emitLazyAppOpt { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } appTy fn argsArr =
  if reuseContext.devMode || inEffectBlock then Nothing
  else case orElse (rewriteLazyForceApp currentMod aritiesMap globalClassFields bound expr) (\_ -> rewriteLazyDictApp currentMod aritiesMap globalClassFields bound expr) of
    Just rewritten ->
      let rewrittenCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock rewritten
          rewrittenTy = inferTypeExpr currentMod aritiesMap globalClassFields bound rewritten
      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy rewrittenTy rewrittenCode)
    Nothing -> case directCallName currentMod fn, argsArr of
      Just "Data_Lazy_defer", [ fnArg ]
        | Just (Tuple [ p0 ] body) <- extractDirectAbsParams 1 fnArg ->
            let prefix = if currentMod == "Data_Lazy" then "crate::" else "Purs_Data_Lazy::"
                bodyFvs = freeVariables body
                capturedVars = expandLocalFnCaptures reuseContext.localDirectFns (Set.delete p0 bodyFvs)
                newBound = if p0 == "_" then bound else Map.insert (sanitizeIdent p0) Unit bound
                absReuse = (shadowReuseVars [ p0 ] reuseContext)
                  { hoistedCtorFields = Map.empty, intArraySliceVars = Map.empty, int32SliceVars = Set.empty, byteSliceVars = Set.empty, polyIntSliceVars = Set.empty, asciiStrByteSliceVars = Map.empty, numArraySliceVars = Map.empty, f32ArraySliceVars = Map.empty, boxedArraySliceVars = Map.empty, borrowedFrozenSTArrs = Map.empty, flatRecSliceVars = Map.empty, sliceOnlyIntVars = Set.empty, adtArraySliceVars = Map.empty, countedLoopBounds = Nothing, sliceBce = Nothing, provenIntCtorVars = Map.empty, altFailJoin = Nothing, activeArena = Nothing
                  , localArenaRecLoops = Map.empty, localInt32Vars = Set.empty, smallMulIntVars = Set.empty, smallMulMaybeIntVars = Set.empty, activeScopedEnv = Nothing, linearLoopMaps = Map.empty, borrowedRefValVars = Set.empty, borrowedRcAdtVars = Set.empty, borrowedFuncVars = Set.empty, borrowedPursStrVars = Set.empty, borrowedStrVars = Set.empty, lazySelfVars = Map.empty }
                bodyRaw = emitExpr renames valueEnums currentMod allZeroArity absReuse Nothing aritiesMap globalClassFields newBound capturedVars false body
                bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
                boxedBody = boxUnbox renames valueEnums globalClassFields currentMod Any bodyTy bodyRaw
                pBind = if p0 /= "_" && Set.member p0 bodyFvs then "let mut " <> sanitizeIdent p0 <> ": () = (); " else ""
                mustCloneLazy = Set.unions [ alive, Map.keys reuseContext.intArraySliceVars, Map.keys reuseContext.asciiStrByteSliceVars, Map.keys reuseContext.numArraySliceVars, Map.keys reuseContext.f32ArraySliceVars, Map.keys reuseContext.boxedArraySliceVars, Map.keys reuseContext.linearLoopMaps, reuseContext.borrowedRefValVars, reuseContext.borrowedRcAdtVars, reuseContext.borrowedFuncVars, reuseContext.borrowedPursStrVars, reuseContext.borrowedStrVars ]
                toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection capturedVars mustCloneLazy))
                outsideClones = String.joinWith "" (map (\v ->
                  let sv = sanitizeIdent v
                      rhs = if Set.member v reuseContext.borrowedRefValVars || Set.member v reuseContext.borrowedFuncVars || Set.member v reuseContext.borrowedPursStrVars then "(*" <> sv <> ").clone()"
                            else if Set.member v reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> sv <> ")"
                            else if Set.member v reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> sv <> ")"
                            else sv <> ".clone()"
                  in "let mut " <> sv <> " = " <> rhs <> "; ") toCloneOutside)
                callCode = prefix <> "Data_Lazy_defer_fn(move || -> crate::UnknownType { " <> pBind <> boxedBody <> " })"
                rawDefer = if Array.null toCloneOutside then callCode else "{ " <> outsideClones <> callCode <> " }"
                lazyAdt = ADT "Lazy" [ "Data", "Lazy", "Lazy" ] []
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy lazyAdt rawDefer)
      Just "Data_Array_length", [ a0 ]
        | Just aNm <- localVarName a0
        , Just sv <- Array.head (Array.catMaybes [ Map.lookup aNm reuseContext.intArraySliceVars, Map.lookup aNm reuseContext.f32ArraySliceVars, Map.lookup aNm reuseContext.boxedArraySliceVars, map _.vecVar (Map.lookup aNm reuseContext.borrowedFrozenSTArrs), map _.sliceVar (Map.lookup aNm reuseContext.flatRecSliceVars), Map.lookup aNm reuseContext.numArraySliceVars ]) ->
            Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> sv <> ".len() as i64)"))
      Just "Data_Lazy_force", [ lArg ]
        | Just lNm <- localVarName lArg, Just lTy <- Map.lookup lNm bound
        , lazyTyStr <- (if currentMod == "Data_Lazy" then "std::rc::Rc<crate::Lazy>" else "std::rc::Rc<Purs_Data_Lazy::Lazy>")
        , codegenExprTypeWithValueEnums valueEnums currentMod false lTy == lazyTyStr ->
            let prefix = if currentMod == "Data_Lazy" then "crate::" else "Purs_Data_Lazy::"
                forceCall = if not (Set.member lNm alive) && not (Set.member lNm reuseContext.borrowedAdtVars) && not (Set.member lNm reuseContext.borrowedRcAdtVars) then prefix <> "Data_Lazy_force(" <> lNm <> ")" else prefix <> "Data_Lazy_force_ref(" <> lNm <> ".as_ref())"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any forceCall)
      Just "Data_Lazy_force", [ lArg ]
        | NeutralExpr (Accessor base (GetProp prop)) <- stripCodegenWrappers lArg, Just baseNm <- localVarName base ->
            let prefix = if currentMod == "Data_Lazy" then "crate::" else "Purs_Data_Lazy::"
                forceCall = prefix <> "Data_Lazy_force_ref((&*(" <> baseNm <> ").__purust_borrow_" <> recordFieldIdent renames prop <> "()).unwrap_class::<" <> prefix <> "Lazy>())"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any forceCall)
      _, _ -> Nothing
  where
  orElse Nothing f = f unit
  orElse j _ = j

emitInlineLoopApp :: ExprCtx -> NeutralExpr -> NonEmptyArray.NonEmptyArray NeutralExpr -> InlineEffectLoop -> String
emitInlineLoopApp exprCtx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } fn args loopSpec =
  if inEffectBlock then
    emitInlineEffectLoop emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive loopSpec
  else
    let isSimpleArg e = case stripCodegenWrappers e of
          NeutralExpr (Local _ _) -> true
          NeutralExpr (Lit (LitInt _)) -> true
          NeutralExpr (Lit (LitNumber _)) -> true
          NeutralExpr (Lit (LitBoolean _)) -> true
          NeutralExpr (Lit (LitChar _)) -> true
          _ -> false
        wrapArg tag e cont =
          if isSimpleArg e then cont e
          else
            let nm = "__purust_el_" <> tag
            in NeutralExpr (Let (Just (Ident nm)) (Level (-979)) e (cont (NeutralExpr (Local (Just (Ident nm)) (Level (-979))))))
        needPreEval = case loopSpec of
          InlineForLoop _ lo hi _ -> not (isSimpleArg lo) || not (isSimpleArg hi)
          InlineForeachLoop _ arr _ -> not (isSimpleArg arr)
          _ -> false
    in if needPreEval then
         let wrapped = case loopSpec of
               InlineForLoop _ lo hi cb ->
                 wrapArg "lo" lo \lo' -> wrapArg "hi" hi \hi' ->
                   NeutralExpr (App fn (NonEmptyArray.cons' lo' [ hi', cb ]))
               InlineForeachLoop _ arr cb ->
                 wrapArg "arr" arr \arr' ->
                   NeutralExpr (App fn (NonEmptyArray.cons' arr' [ cb ]))
               _ -> NeutralExpr (App fn args)
         in emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive false wrapped
       else
         emitEffectClosure (exprCtx { reuseContext = boxCtx, expr = NeutralExpr (App fn args) })
