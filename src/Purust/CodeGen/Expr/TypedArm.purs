-- | Typed expression arm emission (abstractions, dictionary literals, and borrowed scalar reads).
module Purust.CodeGen.Expr.TypedArm
  ( emitTypedArm
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Prop(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Expr.AbsEmit (genAbs, genEffectAbs, tryEmitAdaptedAbs)
import Purust.CodeGen.Expr.Helpers (mkExprHelpers)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, copyScalarType)
import Purust.CodeGen.Ir.Core (alwaysDiverges, annotateScopedResult, boxedTyForUnboxed, inferTypeExpr)
import Purust.CodeGen.ReuseContextOps (firstLazy)
import Purust.CodeGen.TypeRepr (boxUnbox, boxUnboxedRet, codegenExprTypeWithValueEnums, directCallName, extractCheapAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, localIdentOf, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unboxedVarRustIdent, unwrapType)
import Purust.CodeGen.Types (ExprCtx, UnboxedRetKind(..))

emitTypedArm :: ExprCtx -> ExprType -> NeutralExpr -> String
emitTypedArm ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } ty innerRaw =
  let
    inner = stripCodegenWrappers innerRaw
    isTailEffScalarInner = case inner of
      NeutralExpr (EffectPure _) -> true
      NeutralExpr (EffectBind _ _ _ _) -> true
      NeutralExpr (EffectDefer _) -> true
      NeutralExpr (PrimEffect _) -> true
      NeutralExpr (Branch _ _) -> true
      NeutralExpr (Let _ _ _ _) -> true
      NeutralExpr (LetRec _ _ _) -> true
      NeutralExpr (App _ _) -> true
      NeutralExpr (UncurriedApp _ _) -> true
      NeutralExpr (UncurriedEffectApp _ _) -> true
      NeutralExpr (Fail _) -> true
      _ -> false
    passThrough =
      isJust reuseContext.targetUnboxedRet
        || (inEffectBlock && isJust reuseContext.targetUnboxedEffScalar && isTailEffScalarInner)
        || isJust reuseContext.targetArrayPush
  in
    if passThrough then
      emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
    else
      -- An erased annotation can still surround a real abstraction. Keep its
      -- inferred function shape instead of extracting zero parameters from Any.
      let effectiveTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      in if continuesLoop currentMod mbLoop inner || alwaysDiverges inner then
        emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
      else case inner of
        NeutralExpr PrimUndefined | unwrapType ty == Unit -> "()"
        NeutralExpr (Let _ _ _ _) | unwrapType ty /= Any ->
          emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock (annotateScopedResult ty inner)
        NeutralExpr (LetRec _ _ _) | unwrapType ty /= Any ->
          emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock (annotateScopedResult ty inner)
        NeutralExpr (Abs params body) ->
          emitTypedAbs ctx effectiveTy innerRaw params body
        NeutralExpr (UncurriedAbs params body) ->
          emitTypedUncurriedAbs ctx effectiveTy false params body
        NeutralExpr (UncurriedEffectAbs params body) ->
          emitTypedUncurriedAbs ctx effectiveTy true params body
        NeutralExpr (Lit (CoreFn.LitRecord props)) ->
          emitTypedRecordLit ctx ty inner props
        _ ->
          emitTypedGeneral ctx ty inner

emitTypedAbs
  :: ExprCtx
  -> ExprType
  -> NeutralExpr
  -> NonEmptyArray.NonEmptyArray (Tuple (Maybe CoreFn.Ident) Syn.Level)
  -> NeutralExpr
  -> String
emitTypedAbs { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } effectiveTy innerRaw params body =
  let
    argTys = extractAllArgTypes effectiveTy
    n = Array.length argTys
    Tuple paramsArr innerBody = case extractCheapAbsParams n innerRaw of
      Just (Tuple p b) -> Tuple p b
      Nothing ->
        -- Two shapes have fewer binders than the type has arguments:
        -- a curried lambda whose body computes a function (binders own
        -- the leading arguments) and a data lambda whose implicit
        -- leading class dictionaries were dropped (binders own the
        -- trailing value types, the pattern must match the value).
        -- Only the latter shifts: its body patterns on the binder and
        -- is not itself a function.
        let
          p1 = map (\(Tuple mbId lvl) -> localIdentOf mbId lvl) (NonEmptyArray.toArray params)
          bodyIsBranch = case stripCodegenWrappers body of
            NeutralExpr (Branch _ _) -> true
            _ -> false
          tentativeBound = Array.foldl (\b (Tuple i name) -> if name == "_" then b else Map.insert name (fromMaybe Any (Array.index argTys i)) b) bound (Array.mapWithIndex Tuple p1)
          tentativeBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields tentativeBound body
          bodyReturnsFunction = case unwrapType tentativeBodyTy of
            Func _ _ -> true
            _ -> false
          isClassDictTy candidateTy = case unwrapType candidateTy of
            CoreFn.ADT _ fqn _ ->
              let
                dictMod = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                dictName = sanitizeIdent (fromMaybe "" (Array.last fqn))
              in Map.member (dictMod <> "_" <> dictName) globalClassFields
            _ -> false
          leadingDicts = Array.length (Array.takeWhile isClassDictTy argTys)
          implicitParams =
            if bodyIsBranch && not bodyReturnsFunction && leadingDicts > 0 && not (Array.null p1) && Array.length p1 == Array.length argTys - leadingDicts
              then Array.replicate leadingDicts "_"
              else []
        in Tuple (implicitParams <> p1) body
    actualTy = buildAbsActualTy effectiveTy paramsArr
  in boxUnbox renames valueEnums globalClassFields currentMod effectiveTy actualTy
    (genAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy innerBody)

emitTypedUncurriedAbs
  :: ExprCtx
  -> ExprType
  -> Boolean
  -> Array (Tuple (Maybe CoreFn.Ident) Syn.Level)
  -> NeutralExpr
  -> String
emitTypedUncurriedAbs { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive } effectiveTy isEffect params body =
  let
    paramsArr = map (\(Tuple mbId lvl) -> localIdentOf mbId lvl) params
    actualTy = buildAbsActualTy effectiveTy paramsArr
    emitted =
      if isEffect then
        genEffectAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy body
      else
        genAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy body
  in boxUnbox renames valueEnums globalClassFields currentMod effectiveTy actualTy emitted

buildAbsActualTy :: ExprType -> Array String -> ExprType
buildAbsActualTy effectiveTy paramsArr =
  let
    argTys = extractAllArgTypes effectiveTy
    retTy = extractFinalRetType effectiveTy
    filledArgTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index argTys i)) paramsArr
    remainingArgTys = Array.drop (Array.length paramsArr) argTys
    finalRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys retTy else retTy
  in Func filledArgTys finalRetTy

emitTypedRecordLit :: ExprCtx -> ExprType -> NeutralExpr -> Array (Prop NeutralExpr) -> String
emitTypedRecordLit { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } ty inner props =
  case unwrapType ty of
    Unit | Array.null props -> "()"
    ADT _ [ "Foreign", "Foreign" ] _ ->
      -- A record literal coerced to `Foreign` (`unsafeToForeign`, `Yoga.JSON`,
      -- etc.) can have its own-property order observed by JS-compatible FFI
      -- (`JSON.stringify`, `Object.keys`). Emit an ordered `DynamicRecord` in
      -- `props` order rather than collapsing into a shared fixed-order struct.
      let
        propsArr = Array.fromFoldable props
      in
        if Array.null propsArr then
          "purust_core::Value::DynamicRecord(perceus_ptr::PerceusPtr::new(purust_core::RecordFields::new()))"
        else
          let
            inserts = Array.mapWithIndex (\i (Prop p val) ->
              let
                subsequentProps = Array.drop (i + 1) propsArr
                aliveForProp = Set.union alive (Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty subsequentProps)
                valCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForProp false val
                valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                boxed = boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
              in
                "__fields.insert_static(" <> show p <> ", " <> boxed <> ");"
            ) propsArr
          in
            "{ let mut __fields = purust_core::RecordFields::with_capacity(" <> show (Array.length propsArr) <> "); " <> String.joinWith " " inserts <> " purust_core::Value::DynamicRecord(perceus_ptr::PerceusPtr::new(__fields)) }"
    ADT _ fqnParts _
      | Array.length fqnParts >= 2
      , codegenExprTypeWithValueEnums valueEnums currentMod false ty /= "crate::UnknownType" ->
          let
            className = sanitizeIdent (fromMaybe "Unknown" (Array.last fqnParts))
            modName = String.joinWith "_" (Array.dropEnd 1 fqnParts)
            structName = if modName == currentMod then "crate::" <> className else "Purs_" <> modName <> "::" <> className
            propsArr = Array.fromFoldable props
          in if modName == "Foreign_Object" && className == "Object" then
            -- `Foreign.Object` is a native map rather than a record shape, so
            -- a record literal coerced into it (`fromHomogeneous`) is built
            -- field by field.
            let entriesCode = Array.mapWithIndex (\i (Prop p val) ->
                  let subsequentProps = Array.drop (i + 1) propsArr
                      aliveForProp = Set.union alive (Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty subsequentProps)
                      valCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForProp false val
                      valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                      boxed = boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
                  in "(String::from(" <> show p <> "), " <> boxed <> ")"
                ) propsArr
            in "std::rc::Rc::new(purust_core::SharedRecord::from_entries(vec![" <> String.joinWith ", " entriesCode <> "]))"
          else
            let
              lookupClassField k valTy = case unwrapType ty of
                ADT _ fqn _ ->
                  let modStr = String.joinWith "_" (Array.dropEnd 1 fqn)
                      nameStr = fromMaybe "" (Array.last fqn)
                  in case Map.lookup (modStr <> "_" <> nameStr) globalClassFields >>= Array.find (\(Tuple fn _) -> fn == k) of
                    Just (Tuple _ t) -> t
                    Nothing -> valTy
                _ -> valTy
              propsCode = Array.mapWithIndex (\i (Prop p val) ->
                let subsequentProps = Array.drop (i + 1) propsArr
                    aliveForProp = Set.union alive (Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty subsequentProps)
                    valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                    expectedTy = lookupClassField p valTy
                    fieldExpr = case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound aliveForProp expectedTy val of
                      Just adapted -> adapted
                      Nothing ->
                        let valCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForProp false val
                        in boxUnbox renames valueEnums globalClassFields currentMod expectedTy valTy valCode
                in recordFieldIdent renames p <> ": " <> fieldExpr
              ) propsArr
            in "std::rc::Rc::new(" <> structName <> " { " <> String.joinWith ", " propsCode <> " })"
    _ ->
      let innerCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
          innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inner
      in boxUnbox renames valueEnums globalClassFields currentMod ty innerTy innerCode

emitTypedGeneral :: ExprCtx -> ExprType -> NeutralExpr -> String
emitTypedGeneral ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } ty inner =
  let
    { borrowedRecordScalar, borrowedLocalScalar, borrowedCtorScalar } = mkExprHelpers ctx
    innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inner
    fixedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (Typed ty inner))
    tryUrecPropDirect _ = case stripCodegenWrappers inner of
      NeutralExpr (Accessor base (GetProp k))
        | Just nm <- localVarName base
        , Just rs <- Map.lookup nm reuseContext.unboxedRecStateVars
        , Just f <- Array.find (\x -> x.prop == k) rs.fields ->
            let valExpr =
                  if copyScalarType valueEnums currentMod f.ty || Set.member f.prop rs.movableFields then f.varName
                  else f.varName <> ".clone()"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod fixedTy f.ty valExpr)
      _ -> Nothing
    tryDirectUnboxedTupleProj _ = case stripCodegenWrappers inner of
      NeutralExpr (Accessor tupBase (GetCtorField (CoreFn.Qualified mbM _) _ _ (CoreFn.Ident cNm) _ fIdx))
        | (case mbM of
             Just (CoreFn.ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
             Nothing -> currentMod) == "Data_Tuple"
        , sanitizeIdent cNm == "Tuple"
        , fIdx == 0 || fIdx == 1
        , NeutralExpr (App uFn uArgs) <- stripCodegenWrappers tupBase
        , Just fnNm <- directCallName currentMod uFn
        , Just fnUk@(UnboxedTuple t0 t1) <- Map.lookup fnNm reuseContext.unboxedRetFns
        , Just fnTy <- Map.lookup fnNm aritiesMap
        , NonEmptyArray.length uArgs == Array.length (extractAllArgTypes fnTy) ->
            let fTy = if fIdx == 0 then t0 else t1
                rawProj = "(" <> emitExpr renames valueEnums currentMod allZeroArity (reuseContext { targetUnboxedRet = Just fnUk }) (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false tupBase <> ")." <> show fIdx
            in Just (boxUnbox renames valueEnums globalClassFields currentMod fixedTy fTy rawProj)
      _ -> Nothing
    tryUnboxedLocal _ = case stripCodegenWrappers inner of
      NeutralExpr (Syn.Local _ _)
        | Just nm <- localVarName inner
        , Just vk <- Map.lookup nm reuseContext.unboxedVars ->
            let vIdent = unboxedVarRustIdent nm vk
                raw = if Set.member nm alive then vIdent <> ".clone()" else vIdent
                boxed = boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod vk raw
            in Just (boxUnbox renames valueEnums globalClassFields currentMod fixedTy (boxedTyForUnboxed vk) boxed)
      _ -> Nothing
    fastPath = firstLazy
      [ tryDirectUnboxedTupleProj
      , tryUrecPropDirect
      , tryUnboxedLocal
      , \_ -> borrowedRecordScalar fixedTy expr
      , \_ -> borrowedCtorScalar alive fixedTy inner
      , \_ -> borrowedLocalScalar alive fixedTy inner
      ]
  in case fastPath of
    Just code -> code
    Nothing ->
      let innerCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
      in boxUnbox renames valueEnums globalClassFields currentMod fixedTy innerTy innerCode
