-- | Array intrinsic dispatcher delegating to basic, mapMaybe, unfold, traverse, fold, sort, and ParAff emitters.
module Purust.CodeGen.Array.Emit
  ( emitArrayIntrinsic
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..))
import Purust.CodeGen.Array.AutoPar (ParOpKind(..), analyzeParBody)
import Purust.CodeGen.Array.EmitBasic (emitArrayBasic)
import Purust.CodeGen.Array.EmitFold (emitFoldArray)
import Purust.CodeGen.Array.EmitMapMaybe (emitArrayMapMaybe)
import Purust.CodeGen.Array.EmitSort (emitArraySort)
import Purust.CodeGen.Array.EmitUnfold (emitArrayUnfold)
import Purust.CodeGen.Array.TraverseEmit (emitArrayTraverseOrFoldM)
import Purust.CodeGen.Ir.Core (enterClosureScope, inferTypeExpr)
import Purust.CodeGen.TypeRepr (boxUnbox, extractDirectAbsParams, freeVariables)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LoopContext, ReuseContext)
import Purust.DataLayout (ValueEnums)

emitArrayIntrinsic ::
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
emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec =
  case spec of
    SnocArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    EnumFromToIntArray _ _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    UnzipArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    MapArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FilterArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    AnyAllArray _ -> emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    MapMaybeArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    ArrayBindArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    PartitionArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SpanArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    ZipWithArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    NubArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    EqArray _ -> emitArrayMapMaybe emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FromFoldableIdentityArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FromFoldableMapValuesArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    UnfoldrArray _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldWithIndexArrayPartial _ -> emitArrayUnfold emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    TraverseArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldMArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldWithIndexArray _ -> emitArrayTraverseOrFoldM emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    FoldArray foldSpec -> emitFoldArray emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy foldSpec
    FoldMapStringArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    JoinWithMapArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SortArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    SortWithArray _ -> emitArraySort emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy spec
    ParAffPureMap { withIndex, fn, arr, rawTrav } ->
      let
        affPrefix = if currentMod == "Effect_Aff" then "crate::" else "Purs_Effect_Aff::"
        baseCtx = reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing }
        fallback =
          let raw = emitExpr renames valueEnums currentMod allZeroArity baseCtx mbLoop aritiesMap globalClassFields bound alive false rawTrav
              boxed = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound rawTrav) raw
          in affPrefix <> "Effect_Aff__sequential(" <> boxed <> ")"
        arity = if withIndex then 2 else 1
        planMb =
          if reuseContext.threadedMode && reuseContext.autoPar && isNothing reuseContext.activeArena && isNothing reuseContext.activeScopedEnv then
            extractDirectAbsParams arity fn >>= \(Tuple params body) ->
              analyzeParBody valueEnums currentMod baseCtx bound params ParMap body <#> \plan -> { params, plan }
          else Nothing
      in case planMb of
        Nothing -> fallback
        Just { params, plan } ->
          let
            arrRaw = emitExpr renames valueEnums currentMod allZeroArity baseCtx mbLoop aritiesMap globalClassFields bound (Set.union alive (freeVariables fn)) false arr
            arrTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arr
            arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any arrTy arrRaw
            paramSet = Set.fromFoldable (Array.filter (_ /= "_") params)
            capVars = Array.filter (\v -> Map.member v bound) (Array.sort (Array.fromFoldable (Set.difference (freeVariables fn) paramSet)))
            capSaves = foldMap (\v -> "    let __paff_cap_" <> v <> " = " <> v <> ".clone();\n") capVars
            capInline = foldMap (\v -> "        let mut " <> v <> " = __paff_cap_" <> v <> ";\n") capVars
            capAsync = foldMap (\v -> "        let mut " <> v <> " = __paff_cap_" <> v <> ".clone();\n") capVars
            arrRunExpr = NeutralExpr (Typed arrTy (NeutralExpr (Local (Just (Ident "paff_arr_run")) (Level (-95)))))
            innerCtx = enterClosureScope params baseCtx
            innerBound = Map.insert "paff_arr_run" arrTy bound
            innerAlive = Set.fromFoldable capVars
            mapCode = emitArrayBasic emitExpr renames valueEnums currentMod allZeroArity innerCtx Nothing aritiesMap globalClassFields innerBound innerAlive (Array Any) (MapArray { withIndex, fn, arr: arrRunExpr })
          in
            "{\n"
              <> "    let __paff_arr = " <> arrCode <> ";\n"
              <> capSaves
              <> "    if __paff_arr.array_len() < " <> show plan.minLen <> "usize {\n"
              <> "        let paff_arr_run = __paff_arr;\n"
              <> capInline
              <> "        " <> affPrefix <> "Effect_Aff__pure(" <> mapCode <> ")\n"
              <> "    } else {\n"
              <> "        " <> affPrefix <> "purust_aff_from_blocking(purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {\n"
              <> "            let paff_arr_run = __paff_arr.clone();\n"
              <> capAsync
              <> "            " <> mapCode <> "\n"
              <> "        }))))\n"
              <> "    }\n"
              <> "}"
