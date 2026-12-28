-- | Emits Effect/ST tailRecM step bodies and detects monotonic +1 integer range loops.
module Purust.CodeGen.Effect.EmitTailRecStep
  ( TailRecRangeTarget
  , TailRecStepCfg
  , MonotonicRangeSpec
  , stripTailRecDefer
  , stripTailRecBindDefer
  , emitTailRecStepBody
  , detectMonotonicRangeSpec
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ProperName(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Purust.CodeGen.Effect.RefBorrowEmit (emitSTArrayPeekCall, stArrayElemType, stArrayPeekTypedSuffix)
import Purust.CodeGen.Types (EmitExprFn, FusedOptCall(..), ReuseContext, STArrElemKind(..), STWorkerRetKind(..), ScalarFieldInfo, UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, freeVariables, isEffectNode, localVarName, sanitizeIdent, stArrElemType, stArrGetOpt, stArrGetOptTyped, stripCodegenWrappers, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Ir.Core (extractPeekImplCall, extractTryImplCall, inferTypeExpr, matchIntRefRead, shadowReuseVars, unwrapEffectResultTy)
import Purust.CodeGen.Ir.Analysis (evalEffectCode, extractFusedPeekBranch, extractFusedPeekLet, extractFusedTryBranch, matchFusedOptCall, stripEffectLambda, varUsesTagOrField)
import Purust.CodeGen.Ir.Simplify (detectBoxedAdtSwitch)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith, inferEffectScalarLeafTyWith, inlineEffectLetWith, matchActiveSTWorkerCall, maySetFastExn, maySetFastExnWith, mayThrowInTryWith)
import Purust.CodeGen.Loop.Analysis (detectUnboxedLetKind, onlyBorrowedRefPropUses)
import Purust.CodeGen.Expr.PrimEmit (emitFusedOptExpr)
import Purust.Opt.STArrayOpt (extractForwardedUnboxedMaybe, extractUnboxedMaybeElemKind, isUnboxedMaybeEffExpr, varForwardedToTagOrField)
import Purust.CodeGen.Effect.EmitLoops (emitScalarLoopAssign)
import Purust.CodeGen.Effect.EmitSTOps (emitDiscardedIntCellEffect)
import Purust.CodeGen.ReuseContextOps (intSliceGetOptExpr)

type TailRecRangeTarget =
  { rangeLabel :: String
  , doneVar :: String
  , inBoundsPeek :: Maybe { arrVar :: String, idxExpr :: String }
  }

type TailRecStepCfg r =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , currentMod :: String
  , allZeroArity :: Set.Set String
  , aritiesMap :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , stepPrefix :: String
  , trParamName :: String
  , paramTy :: ExprType
  , label :: String
  , scalarPlan :: Maybe { fieldMap :: Map.Map String ScalarFieldInfo | r }
  }

type MonotonicRangeSpec =
  { boundExpr :: NeutralExpr
  , inclusive :: Boolean
  , exitArm :: NeutralExpr
  , contArm :: NeutralExpr
  , uncondPushArrs :: Array String
  }

stripTailRecDefer :: NeutralExpr -> NeutralExpr
stripTailRecDefer e@(NeutralExpr syntax) = case syntax of
  EffectDefer inner -> stripTailRecDefer inner
  Typed _ inner -> stripTailRecDefer inner
  Syn.TypeApp inner _ -> stripTailRecDefer inner
  _ -> e

stripTailRecBindDefer :: NeutralExpr -> NeutralExpr
stripTailRecBindDefer e@(NeutralExpr effectSyntax) = case effectSyntax of
  EffectDefer inner -> stripTailRecBindDefer inner
  Abs _ inner -> stripTailRecBindDefer inner
  UncurriedEffectAbs _ inner -> stripTailRecBindDefer inner
  Let ident l v innerBody -> NeutralExpr (Let ident l v (stripTailRecBindDefer innerBody))
  LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripTailRecBindDefer innerBody))
  Typed ty inner -> NeutralExpr (Typed ty (stripTailRecBindDefer inner))
  _ -> e

emitTailRecStepBody
  :: forall r
   . TailRecStepCfg r
  -> Maybe TailRecRangeTarget
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> String
emitTailRecStepBody cfg = genStepBody
  where
  emitExpr = cfg.emitExpr
  renames = cfg.renames
  valueEnums = cfg.valueEnums
  currentMod = cfg.currentMod
  allZeroArity = cfg.allZeroArity
  aritiesMap = cfg.aritiesMap
  globalClassFields = cfg.globalClassFields
  stepPrefix = cfg.stepPrefix
  trParamName = cfg.trParamName
  paramTy = cfg.paramTy
  label = cfg.label
  scalarPlan = cfg.scalarPlan

  matchStepExpr :: String -> String
  matchStepExpr stepBoxed =
    "{\n            let __tr_val = " <> stepBoxed <> ";\n" <>
    "            if purust_core::fast_exn::has_pending() { break " <> label <> " purust_core::Value::Unit; }\n" <>
    "            let __tr_step = __tr_val.unwrap_class_shared::<" <> stepPrefix <> "Step>();\n" <>
    "            match __tr_step.as_ref() {\n" <>
    "                " <> stepPrefix <> "Step::Loop(__tr_next) => { " <> trParamName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod paramTy Any "__tr_next.clone()" <> "; continue " <> label <> "; }\n" <>
    "                " <> stepPrefix <> "Step::Done(__tr_done) => break " <> label <> " __tr_done.clone(),\n" <>
    "            }\n        }"

  genStepBody :: Maybe { rangeLabel :: String, doneVar :: String, inBoundsPeek :: Maybe { arrVar :: String, idxExpr :: String } } -> ReuseContext -> Map.Map String ExprType -> Set.Set String -> NeutralExpr -> String
  genStepBody mbRange curReuse curBound curAlive stepExpr = case stripTailRecDefer stepExpr of
    NeutralExpr (EffectPure stepVal) -> case stripCodegenWrappers stepVal of
      NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
        case mbRange of
          Just r -> "continue " <> r.rangeLabel <> ";"
          Nothing -> case scalarPlan of
            Just sp -> emitScalarLoopAssign emitExpr renames valueEnums currentMod allZeroArity curReuse aritiesMap globalClassFields curBound curAlive sp.fieldMap label nextExpr
            Nothing ->
              let nextRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false nextExpr
                  nextTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound nextExpr
                  nextCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy nextTy nextRaw
              in "{ " <> trParamName <> " = " <> nextCode <> "; continue " <> label <> "; }"
      NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
        let doneRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
            doneTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr
            doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any doneTy doneRaw
        in case mbRange of
          Just r -> "{ " <> r.doneVar <> " = std::option::Option::Some(" <> doneCode <> "); break " <> r.rangeLabel <> "; }"
          Nothing -> "break " <> label <> " " <> doneCode <> ";"
      _ ->
        let svRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false stepVal
            svTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal
            svBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any svTy svRaw
        in matchStepExpr svBoxed
    NeutralExpr (EffectBind mbId lvl val cont) ->
      let bName = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
          realVal = stripTailRecBindDefer val
          fusedTry = do
            actionRaw <- extractTryImplCall currentMod realVal
            let rightVar = "__purust_try_r_" <> bName
                leftVar = "__purust_try_l_" <> bName
            branches <- extractFusedTryBranch bName rightVar leftVar cont
            pure { action: stripEffectLambda actionRaw, rightVar, leftVar, branches }
          fusedPeek = do
            peekCall <- extractPeekImplCall currentMod realVal
            let fieldVar = "__purust_peek_" <> bName
            branches <- extractFusedPeekBranch bName fieldVar cont
            pure { peekCall, fieldVar, branches }
          fusedPeekLet = do
            peekCall <- extractPeekImplCall currentMod realVal
            let fieldVar = "__purust_peek_" <> bName
            pl <- extractFusedPeekLet bName fieldVar cont
            guard (pl.letName /= trParamName && not (isEffectNode pl.justVal) && not (isEffectNode pl.nothingVal))
            pure { peekCall, fieldVar, pl }
      in case fusedTry, fusedPeek, fusedPeekLet of
        Just { action, rightVar, leftVar, branches }, _, _ ->
          let
            exnPrefix = if currentMod == "Effect_Exception" then "crate::" else "Purs_Effect_Exception::"
            rightVars = freeVariables branches.rightArm
            leftVars = freeVariables branches.leftArm
            rReuse = shadowReuseVars [ rightVar ] curReuse
            lReuse = shadowReuseVars [ leftVar ] curReuse
          in if not (mayThrowInTryWith curReuse currentMod action) then
            let
              aliveForAct = Set.union curAlive rightVars
              mbActScalar =
                if Set.member rightVar rightVars then
                  inferEffectScalarLeafTyWith valueEnums currentMod curReuse aritiesMap globalClassFields curBound action
                else Nothing
            in case mbActScalar of
              Just sTy ->
                let actCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedEffScalar = Just sTy, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForAct true action
                    sTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sTy
                in "{\n    let mut " <> rightVar <> ": " <> sTyStr <> " = " <> actCode <> ";\n    " <> genStepBody mbRange rReuse (Map.insert rightVar sTy curBound) curAlive branches.rightArm <> "\n}"
              Nothing ->
                let actExecInline = executesInEffectBlockWith curReuse currentMod action
                    rawAct =
                      if actExecInline then
                        emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForAct true action
                      else
                        boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound action)
                          (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForAct false action)
                    actCode = if actExecInline then rawAct else evalEffectCode rawAct
                    bindAct = if Set.member rightVar rightVars then "    let mut " <> rightVar <> ": crate::UnknownType = " <> actCode <> ";\n" else "    (" <> actCode <> ").drop_fast();\n"
                in "{\n" <> bindAct <> "    " <> genStepBody mbRange rReuse (Map.insert rightVar Any curBound) curAlive branches.rightArm <> "\n}"
          else
            let
              aliveForAct = Set.union curAlive (Set.union rightVars leftVars)
              actExecInline = executesInEffectBlockWith curReuse currentMod action
              rawAct =
                if actExecInline then
                  emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForAct true action
                else
                  boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound action)
                    (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForAct false action)
              actCode = if actExecInline then rawAct else evalEffectCode rawAct
              rPat = if Set.member rightVar rightVars then "mut " <> rightVar else "_"
              lPat = if Set.member leftVar leftVars then "mut " <> leftVar else "_"
            in "match " <> exnPrefix <> "purust_exception_try_fast(|| { " <> actCode <> " }) {\n    std::result::Result::Ok(" <> rPat <> ") => {\n        " <> genStepBody mbRange rReuse (Map.insert rightVar Any curBound) curAlive branches.rightArm <> "\n    }\n    std::result::Result::Err(" <> lPat <> ") => {\n        " <> genStepBody mbRange lReuse (Map.insert leftVar Any curBound) curAlive branches.leftArm <> "\n    }\n}"
        Nothing, Just { peekCall, fieldVar, branches }, _ ->
          let
            arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
            branchVars = Set.union (freeVariables branches.justArm) (freeVariables branches.nothingArm)
            aliveForIdx = Set.union curAlive (Set.union (freeVariables peekCall.arr) branchVars)
            idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForIdx false peekCall.idx
            idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.idx) idxRaw
            mkFallbackArrRef _ =
              let arrRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive branchVars) false peekCall.arr
              in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.arr) arrRaw <> ")"
            mbTypedPeek = stArrayElemType currentMod aritiesMap globalClassFields curBound peekCall.arr >>= stArrayPeekTypedSuffix
            justBound = Map.insert fieldVar (maybe Any _.elemTy mbTypedPeek) curBound
          in case localVarName peekCall.arr >>= \nm -> map (Tuple nm) (Map.lookup nm curReuse.intSTArrVars) of
            Just (Tuple arrNm stInfo) ->
              case mbRange >>= _.inBoundsPeek of
                Just ib | ib.arrVar == arrNm && (stInfo.elemKind == STArrInt || stInfo.elemKind == STArrByte) && localVarName peekCall.idx == Just trParamName ->
                  "{\n        let mut " <> fieldVar <> ": i64 = " <> stInfo.vecVar <> "[" <> ib.idxExpr <> "] as i64;\n        " <>
                  genStepBody mbRange curReuse (Map.insert fieldVar Int curBound) curAlive branches.justArm <> "\n    }"
                _ ->
                  "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> stArrGetOpt stInfo idxCode <> " {\n        " <>
                  genStepBody mbRange curReuse (Map.insert fieldVar (stArrElemType stInfo.elemKind) curBound) curAlive branches.justArm <> "\n    } else {\n        " <>
                  genStepBody mbRange curReuse curBound curAlive branches.nothingArm <> "\n    }"
            Nothing ->
              let peekCallCode = emitSTArrayPeekCall renames valueEnums currentMod curReuse aritiesMap globalClassFields curBound (map _.suffix mbTypedPeek) arrPrefix idxCode peekCall.arr mkFallbackArrRef
              in "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> peekCallCode <> " {\n        " <>
                 genStepBody mbRange curReuse justBound curAlive branches.justArm <> "\n    } else {\n        " <>
                 genStepBody mbRange curReuse curBound curAlive branches.nothingArm <> "\n    }"
        Nothing, Nothing, Just { peekCall, fieldVar, pl } ->
          let
            arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
            restVars = freeVariables pl.rest
            branchVars = Set.union (freeVariables pl.justVal) (Set.union (freeVariables pl.nothingVal) restVars)
            aliveForIdx = Set.union curAlive (Set.union (freeVariables peekCall.arr) branchVars)
            idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForIdx false peekCall.idx
            idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.idx) idxRaw
            mkFallbackArrRef _ =
              let arrRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound (Set.union curAlive branchVars) false peekCall.arr
              in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.arr) arrRaw <> ")"
            mbStInfo = localVarName peekCall.arr >>= \nm -> Map.lookup nm curReuse.intSTArrVars
            nTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound pl.nothingVal
            mbTypedPeek = case mbStInfo of
              Just _ -> Nothing
              Nothing -> case stArrayElemType currentMod aritiesMap globalClassFields curBound peekCall.arr >>= stArrayPeekTypedSuffix of
                Just tp -> Just tp
                Nothing -> if localVarName pl.justVal == Just fieldVar then stArrayPeekTypedSuffix nTy else Nothing
            fieldTy = case mbStInfo, mbTypedPeek of
              Just stInfo, _ -> stArrElemType stInfo.elemKind
              Nothing, Just tp -> tp.elemTy
              Nothing, Nothing -> Any
            justBound = Map.insert fieldVar fieldTy curBound
            jTy = inferTypeExpr currentMod aritiesMap globalClassFields justBound pl.justVal
            isSimpleValTy t = case unwrapType t of
              Int -> true
              Number -> true
              Boolean -> true
              Char -> true
              String -> true
              _ -> isJust (closedRecordStruct curReuse.typedRecordLayouts renames curReuse.knownRecordShapes t)
            letTy =
              if unwrapType jTy == Any && isSimpleValTy nTy then nTy
              else if unwrapType nTy == Any && isSimpleValTy jTy then jTy
              else if codegenExprTypeWithValueEnums valueEnums currentMod true jTy == codegenExprTypeWithValueEnums valueEnums currentMod true nTy then jTy
              else Any
            letTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true letTy
            armAlive = Set.union curAlive restVars
            justRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields justBound armAlive false pl.justVal
            justCode = boxUnbox renames valueEnums globalClassFields currentMod letTy jTy justRaw
            nothingRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound armAlive false pl.nothingVal
            nothingCode = boxUnbox renames valueEnums globalClassFields currentMod letTy nTy nothingRaw
            mbPeekRecStruct =
              if localVarName pl.justVal == Just fieldVar then map _.structName (closedRecordStruct curReuse.typedRecordLayouts renames curReuse.knownRecordShapes letTy)
              else Nothing
            peekOptExpr = case mbStInfo of
              Just stInfo -> stArrGetOptTyped mbPeekRecStruct stInfo idxCode
              Nothing -> emitSTArrayPeekCall renames valueEnums currentMod curReuse aritiesMap globalClassFields curBound (map _.suffix mbTypedPeek) arrPrefix idxCode peekCall.arr mkFallbackArrRef
            nextReuse = shadowReuseVars [ pl.letName ] curReuse
            nextBound = Map.insert pl.letName letTy curBound
            deadCode = if Set.member pl.letName restVars then "" else "    drop(" <> pl.letName <> ");\n"
          in "{\n    let mut " <> pl.letName <> ": " <> letTyStr <> " = if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> peekOptExpr <> " {\n        " <> justCode <> "\n    } else {\n        " <> nothingCode <> "\n    };\n" <> deadCode <> "    " <> genStepBody mbRange nextReuse nextBound curAlive pl.rest <> "\n}"
        Nothing, Nothing, Nothing ->
          let
            valExecutesInline = executesInEffectBlockWith curReuse currentMod realVal
            aliveForVal = Set.union curAlive (freeVariables cont)
            contVars = freeVariables cont
            mbIntReadVar = matchIntRefRead currentMod curReuse realVal
            valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
            boundTy = case mbIntReadVar of
              Just _ -> Int
              Nothing -> unwrapEffectResultTy valTy
            mbUnboxedMaybeEff =
              if Set.member bName contVars
                && isNothing mbIntReadVar
                && (varUsesTagOrField bName cont || varForwardedToTagOrField varUsesTagOrField bName cont)
                && not (maySetFastExnWith curReuse currentMod realVal)
                && Map.member "Data_Maybe_Just" aritiesMap
                && Map.member "Data_Maybe_Nothing" aritiesMap
              then case extractForwardedUnboxedMaybe curReuse.unboxedVars realVal of
                Just uk -> Just uk
                Nothing | isUnboxedMaybeEffExpr currentMod realVal ->
                  case extractUnboxedMaybeElemKind currentMod curReuse.intSTArrVars realVal of
                    Just ek -> Just (UnboxedMaybe (stArrElemType ek))
                    Nothing -> Just (UnboxedMaybe Any)
                Nothing -> Nothing
              else Nothing
            mbUnboxedSTRecEff =
              if Set.member bName contVars
                && isNothing mbIntReadVar
                && isNothing mbUnboxedMaybeEff
                && not (maySetFastExnWith curReuse currentMod realVal)
              then case matchActiveSTWorkerCall currentMod curReuse realVal of
                Just (STRetRecord fs) -> Just (UnboxedRecord fs)
                _ -> Nothing
              else Nothing
            mbUnboxedScalarEff =
              if Set.member bName contVars
                && isNothing mbIntReadVar
                && isNothing mbUnboxedMaybeEff
                && isNothing mbUnboxedSTRecEff
                && not (maySetFastExnWith curReuse currentMod realVal)
              then case inferEffectScalarLeafTyWith valueEnums currentMod curReuse aritiesMap globalClassFields curBound realVal of
                Just sTy | unwrapType boundTy == Any || unwrapType boundTy == sTy -> Just sTy
                _ -> Nothing
              else Nothing
            nextBound = Map.insert bName (fromMaybe boundTy mbUnboxedScalarEff) curBound
            exnBreak = case mbRange of
              Just r -> "{ " <> r.doneVar <> " = std::option::Option::Some(purust_core::Value::Unit); break " <> r.rangeLabel <> "; }"
              Nothing -> "break " <> label <> " purust_core::Value::Unit;"
            bindStmt =
              if maySetFastExnWith curReuse currentMod realVal then
                let rawValCode =
                      if valExecutesInline then
                        emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                      else
                        boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound realVal)
                          (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal)
                    valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
                in if Set.member bName contVars
                     then "    let __purust_eff_val = " <> valCode <> ";\n    if purust_core::fast_exn::has_pending() { " <> exnBreak <> " }\n    let mut " <> bName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any "__purust_eff_val" <> ";\n"
                     else "    (" <> valCode <> ").drop_fast();\n    if purust_core::fast_exn::has_pending() { " <> exnBreak <> " }\n"
              else
                if Set.member bName contVars then
                  case mbIntReadVar, mbUnboxedMaybeEff, mbUnboxedSTRecEff, mbUnboxedScalarEff of
                    Just rv, _, _, _ -> "    let mut " <> bName <> ": i64 = " <> rv <> ";\n"
                    Nothing, Just uk, _, _ ->
                      let uValCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedRet = Just uk, targetUnboxedEffScalar = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                      in "    let mut " <> bName <> ": " <> unboxedRetRustType valueEnums currentMod uk <> " = " <> uValCode <> ";\n"
                    Nothing, Nothing, Just uk, _ ->
                      let uValCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedRet = Just uk, targetUnboxedEffScalar = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                      in "    let mut " <> bName <> ": " <> unboxedRetRustType valueEnums currentMod uk <> " = " <> uValCode <> ";\n"
                    Nothing, Nothing, Nothing, Just sTy ->
                      let sValCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedEffScalar = Just sTy, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                          sTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true sTy
                      in "    let mut " <> bName <> ": " <> sTyStr <> " = " <> sValCode <> ";\n"
                    Nothing, Nothing, Nothing, Nothing ->
                      let rawValCode =
                            if valExecutesInline then
                              emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                            else
                              boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound realVal)
                                (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal)
                          valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
                      in "    let mut " <> bName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any valCode <> ";\n"
                else
                  case emitDiscardedIntCellEffect emitExpr renames valueEnums currentMod allZeroArity curReuse aritiesMap globalClassFields curBound aliveForVal realVal of
                    Just stmt -> "    " <> stmt <> ";\n"
                    Nothing ->
                      case inferEffectScalarLeafTyWith valueEnums currentMod curReuse aritiesMap globalClassFields curBound realVal of
                        Just sTy ->
                          let sValCode = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedEffScalar = Just sTy, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                          in "    let _ = " <> sValCode <> ";\n"
                        Nothing ->
                          let rawValCode =
                                if valExecutesInline then
                                  emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                                else
                                  boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound realVal)
                                    (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal true realVal)
                              valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
                          in "    (" <> valCode <> ").drop_fast();\n"
            baseNextReuse = shadowReuseVars [ bName ] curReuse
            nextReuse = case mbUnboxedMaybeEff of
              Just uk -> baseNextReuse { unboxedVars = Map.insert bName uk baseNextReuse.unboxedVars }
              Nothing -> case mbUnboxedSTRecEff of
                Just uk -> baseNextReuse { unboxedVars = Map.insert bName uk baseNextReuse.unboxedVars }
                Nothing -> baseNextReuse
          in "{\n" <> bindStmt <> "    " <> genStepBody mbRange nextReuse nextBound curAlive cont <> "\n}"
    NeutralExpr (Branch branches def) ->
      let branchesArr = NonEmptyArray.toArray branches
          mbAdtSwitch = detectBoxedAdtSwitch valueEnums currentMod curReuse aritiesMap globalClassFields curBound branchesArr def
          effReuse = case mbAdtSwitch of
            Just sw -> sw.nextReuse
            Nothing -> curReuse
          branchStrs = Array.mapWithIndex (\i (Pair cond armBody) ->
            let rest = Array.drop (i + 1) branchesArr
                varsRest = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) rest
                aliveCond = Set.union curAlive (Set.union (freeVariables armBody) varsRest)
                condRaw = emitExpr renames valueEnums currentMod allZeroArity effReuse Nothing aritiesMap globalClassFields curBound aliveCond false cond
                condTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
            in "if " <> condCode <> " {\n        " <> genStepBody mbRange effReuse curBound curAlive armBody <> "\n    }"
          ) branchesArr
          chainCode = String.joinWith " else " branchStrs <> " else {\n        " <> genStepBody mbRange effReuse curBound curAlive def <> "\n    }"
      in case mbAdtSwitch of
        Just sw -> "{\n    " <> sw.bindStmt <> chainCode <> "\n}"
        Nothing -> chainCode
    NeutralExpr (Let mbId lvl val body)
      | fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId) /= trParamName ->
          let bName = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in case stripTailRecDefer body of
            NeutralExpr (EffectPure inner)
              | localVarName inner == Just bName && not (Set.member bName (freeVariables val)) ->
                  genStepBody mbRange curReuse curBound curAlive (NeutralExpr (EffectPure val))
            _ -> case inlineEffectLetWith curReuse currentMod bName val body of
              Just inlinedEff -> genStepBody mbRange curReuse curBound curAlive inlinedEff
              Nothing ->
                let bodyVars = freeVariables body
                    aliveForVal = Set.union curAlive bodyVars
                    valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                    nextBound = Map.insert bName valTy curBound
                    deadCode = if Set.member bName bodyVars then "" else "    drop(" <> bName <> ");\n"
                    baseNextReuse = shadowReuseVars [ bName ] curReuse
                    mbUnboxedVal = if varUsesTagOrField bName body
                      then detectUnboxedLetKind valueEnums currentMod curReuse aritiesMap globalClassFields curBound val
                      else Nothing
                    mbBorrowedRefJust =
                      if Set.member bName bodyVars
                         && codegenExprTypeWithValueEnums valueEnums currentMod false valTy == "crate::UnknownType"
                         && onlyBorrowedRefPropUses bName body then
                        case stripCodegenWrappers val of
                          NeutralExpr (Accessor optBase (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0))
                            | Just optNm <- localVarName optBase
                            , Map.lookup optNm curReuse.unboxedVars == Just UnboxedMaybeRef ->
                                Just optNm
                          _ -> Nothing
                      else Nothing
                in case mbUnboxedVal, mbBorrowedRefJust of
                  Just uk, _ ->
                    let Tuple optPre optValCode = case uk, matchFusedOptCall currentMod val of
                          UnboxedMaybe Int, Just (OptArrayIndex arrExpr idxExpr)
                            | Just arrNm <- localVarName arrExpr
                            , Just sv <- Map.lookup arrNm curReuse.intArraySliceVars ->
                                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false idxExpr
                                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                                in Tuple "" ("{ let __ia_i: i64 = " <> idxCode <> "; if __ia_i >= 0 { " <> intSliceGetOptExpr curReuse arrNm sv "__ia_i as usize" <> " } else { std::option::Option::None } }")
                          UnboxedMaybe Number, Just (OptArrayIndex arrExpr idxExpr)
                            | Just arrNm <- localVarName arrExpr
                            , Just sv <- Map.lookup arrNm curReuse.numArraySliceVars ->
                                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false idxExpr
                                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                                in Tuple "" ("{ let __na_i: i64 = " <> idxCode <> "; if __na_i >= 0 { " <> sv <> ".get(__na_i as usize).copied() } else { std::option::Option::None } }")
                          UnboxedMaybeRef, Just (OptArrayIndex arrExpr idxExpr)
                            | Just arrNm <- localVarName arrExpr
                            , Just sv <- Map.lookup arrNm curReuse.boxedArraySliceVars ->
                                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false idxExpr
                                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                                in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> sv <> ".get(__ba_i as usize) } else { std::option::Option::None } }")
                          UnboxedMaybeAdtRef _, Just (OptArrayIndex arrExpr idxExpr)
                            | Just arrNm <- localVarName arrExpr
                            , Just ai <- Map.lookup arrNm curReuse.adtArraySliceVars ->
                                let idxRaw = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false idxExpr
                                    idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound idxExpr) idxRaw
                                    getExpr = if ai.isScalarAdt then ai.sliceVar <> ".get(__ba_i as usize)" else ai.sliceVar <> ".get(__ba_i as usize).copied()"
                                in Tuple "" ("{ let __ba_i: i64 = " <> idxCode <> "; if __ba_i >= 0 { " <> getExpr <> " } else { std::option::Option::None } }")
                          UnboxedMaybe _, Just optCall ->
                            emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal optCall
                          _, _ ->
                            Tuple "" (emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetUnboxedRet = Just uk }) Nothing aritiesMap globalClassFields curBound aliveForVal false val)
                    in "{\n    " <> optPre <> "let mut " <> bName <> ": " <> unboxedRetRustType valueEnums currentMod uk <> " = " <> optValCode <> ";\n" <> deadCode <> "    " <> genStepBody mbRange (baseNextReuse { unboxedVars = Map.insert bName uk baseNextReuse.unboxedVars }) nextBound curAlive body <> "\n}"
                  Nothing, Just optNm ->
                    "{\n    let " <> bName <> ": &crate::UnknownType = match " <> optNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() };\n    " <> genStepBody mbRange (baseNextReuse { borrowedRefValVars = Set.insert bName baseNextReuse.borrowedRefValVars }) nextBound curAlive body <> "\n}"
                  Nothing, Nothing ->
                    let valCode = emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound aliveForVal false val
                    in "{\n    let mut " <> bName <> " = " <> valCode <> ";\n" <> deadCode <> "    " <> genStepBody mbRange baseNextReuse nextBound curAlive body <> "\n}"
    NeutralExpr (Fail _) -> "unimplemented!()"
    other ->
      let ran =
            if executesInEffectBlockWith curReuse currentMod other then
              emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive true other
            else
              evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound other)
                (emitExpr renames valueEnums currentMod allZeroArity curReuse Nothing aritiesMap globalClassFields curBound curAlive false other))
      in matchStepExpr ran

detectMonotonicRangeSpec
  :: String
  -> String
  -> ExprType
  -> Boolean
  -> NeutralExpr
  -> Maybe MonotonicRangeSpec
detectMonotonicRangeSpec currentMod trParamName paramTy hasScalarPlan effectiveBody =
  let
    isParamPlusOne e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 (OpIntNum OpAdd) a b)) ->
        (localVarName a == Just trParamName && isLitIntOne b)
          || (localVarName b == Just trParamName && isLitIntOne a)
      _ -> false
    isLitIntOne e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt 1)) -> true
      _ -> false
    isPureBound e =
      not (Set.member trParamName (freeVariables e))
        && not (isEffectNode e)
        && case stripCodegenWrappers e of
          NeutralExpr (Local _ _) -> true
          NeutralExpr (Lit (LitInt _)) -> true
          NeutralExpr (Accessor a (GetProp _)) -> isJust (localVarName a)
          _ -> false
    allDoneOnly e = case stripTailRecDefer e of
      NeutralExpr (EffectPure sv) -> case stripCodegenWrappers sv of
        NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ _ ]) -> true
        _ -> false
      NeutralExpr (EffectBind mbId lvl _ cont) ->
        let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
        in bn /= trParamName && allDoneOnly cont
      NeutralExpr (Branch bs d) ->
        Array.all (\(Pair _ b) -> allDoneOnly b) (NonEmptyArray.toArray bs) && allDoneOnly d
      NeutralExpr (Let mbId lvl _ b) ->
        let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
        in bn /= trParamName && allDoneOnly b
      NeutralExpr (Fail _) -> true
      _ -> false
    allStepPlusOneOrDone e = case stripTailRecDefer e of
      NeutralExpr (EffectPure sv) -> case stripCodegenWrappers sv of
        NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nx ]) -> isParamPlusOne nx
        NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ _ ]) -> true
        _ -> false
      NeutralExpr (EffectBind mbId lvl _ cont) ->
        let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
        in bn /= trParamName && allStepPlusOneOrDone cont
      NeutralExpr (Branch bs d) ->
        Array.all (\(Pair _ b) -> allStepPlusOneOrDone b) (NonEmptyArray.toArray bs) && allStepPlusOneOrDone d
      NeutralExpr (Let mbId lvl _ b) ->
        let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
        in bn /= trParamName && allStepPlusOneOrDone b
      NeutralExpr (Fail _) -> true
      _ -> false
    collectUncondPushes e = case stripTailRecDefer e of
      NeutralExpr (EffectPure sv) -> case stripCodegenWrappers sv of
        NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nx ]) | isParamPlusOne nx -> Just []
        _ -> Nothing
      NeutralExpr (EffectBind mbId lvl val cont) ->
        let bn = fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId)
            rv = stripTailRecBindDefer val
            pushedArr =
              if Set.member bn (freeVariables cont) || maySetFastExn currentMod rv then []
              else case stripCodegenWrappers rv of
                NeutralExpr (App fn args)
                  | directCallName currentMod fn == Just "Data_Array_ST_push"
                  , [ _, arrE ] <- NonEmptyArray.toArray args
                  , Just nm <- localVarName arrE -> [ nm ]
                NeutralExpr (UncurriedEffectApp fn [ _, arrE ])
                  | directCallName currentMod fn == Just "Data_Array_ST_pushImpl"
                  , Just nm <- localVarName arrE -> [ nm ]
                _ -> []
        in map (\rest -> pushedArr <> rest) (collectUncondPushes cont)
      _ -> Nothing
  in if unwrapType paramTy /= Int || hasScalarPlan then Nothing
     else case stripTailRecDefer effectiveBody of
       NeutralExpr (Branch bs def) | [ Pair cond thenArm ] <- NonEmptyArray.toArray bs ->
         let matched = case stripCodegenWrappers cond of
               NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b))
                 | localVarName a == Just trParamName && isPureBound b -> Just { boundExpr: b, inclusive: true, exitArm: thenArm, contArm: def }
                 | localVarName b == Just trParamName && isPureBound a -> Just { boundExpr: a, inclusive: false, exitArm: def, contArm: thenArm }
               NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b))
                 | localVarName a == Just trParamName && isPureBound b -> Just { boundExpr: b, inclusive: false, exitArm: thenArm, contArm: def }
                 | localVarName b == Just trParamName && isPureBound a -> Just { boundExpr: a, inclusive: true, exitArm: def, contArm: thenArm }
               NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b))
                 | localVarName a == Just trParamName && isPureBound b -> Just { boundExpr: b, inclusive: false, exitArm: def, contArm: thenArm }
                 | localVarName b == Just trParamName && isPureBound a -> Just { boundExpr: a, inclusive: true, exitArm: thenArm, contArm: def }
               NeutralExpr (PrimOp (Op2 (OpIntOrd OpLte) a b))
                 | localVarName a == Just trParamName && isPureBound b -> Just { boundExpr: b, inclusive: true, exitArm: def, contArm: thenArm }
                 | localVarName b == Just trParamName && isPureBound a -> Just { boundExpr: a, inclusive: false, exitArm: thenArm, contArm: def }
               _ -> Nothing
         in case matched of
           Just m | allDoneOnly m.exitArm && allStepPlusOneOrDone m.contArm ->
             Just { boundExpr: m.boundExpr, inclusive: m.inclusive, exitArm: m.exitArm, contArm: m.contArm, uncondPushArrs: fromMaybe [] (collectUncondPushes m.contArm) }
           _ -> Nothing
       _ -> Nothing
