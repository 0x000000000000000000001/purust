-- | Zero-clone borrowed `&Adt` and `&Value` let-binding lowering for aliases,
-- | borrowed-ADT constructor fields, and `Array.unsafeIndex` ADT element reads.
module Purust.CodeGen.Expr.LetBorrow
  ( tryEmitBorrowedRefOrAdtLet
  , matchArrayIndexRead
  , isBorrowableRecFieldLet
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (RecordRefFieldKind(..), lookupRecordFieldKind, lookupRecordRefFieldKind)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, continuesLoop, evalEffectCode, matchFusedOptCall, stripEffectLambda)
import Purust.CodeGen.Ir.Core (alwaysDiverges, inferTypeExpr)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.Loop.Analysis (onlyBorrowedRefPropUsesInEff)
import Purust.CodeGen.Loop.SliceBceAnalysis (emitBceUsizeIndex)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (boxUnbox, closedRecordStruct, codegenExprTypeWithValueEnums, directCallName, exprBindsName, exprChildren, extractAllArgTypes, freeVariables, isEffectNode, localIdentOf, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ExprCtx, FusedOptCall(..), InlineEffectLoop(..), LoopContext, ReuseContext, STArrElemKind(..), STWorkerSpec, UnboxedRetKind(..))
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)
import Purust.Opt.STStringBuilderCross (checkOtherStArgs)

matchArrayIndexRead :: String -> NeutralExpr -> Maybe { arrE :: NeutralExpr, idxE :: NeutralExpr }
matchArrayIndexRead currentMod e = case stripCodegenWrappers e of
  NeutralExpr (PrimOp (Op2 OpArrayIndex arrE idxE)) -> Just { arrE, idxE }
  NeutralExpr (App fn args)
    | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl"
    , [ arrE, idxE ] <- NonEmptyArray.toArray args -> Just { arrE, idxE }
  NeutralExpr (UncurriedApp fn [ arrE, idxE ])
    | directCallName currentMod fn == Just "Data_Array_unsafeIndexImpl" -> Just { arrE, idxE }
  NeutralExpr (Accessor arrE (GetIndex idx)) | idx >= 0 ->
    Just { arrE, idxE: NeutralExpr (Lit (LitInt idx)) }
  _ -> Nothing

isActiveSbWorkerCall :: ReuseContext -> String -> Array NeutralExpr -> Boolean
isActiveSbWorkerCall reuseContext cn argsArr =
  not (Map.isEmpty reuseContext.strBuilderVars) && case Map.lookup cn reuseContext.strBuilderWorkers of
    Just wSpec | wSpec.arity == Array.length argsArr ->
      case Array.index argsArr wSpec.sbParamIdx >>= localVarName >>= flip Map.lookup reuseContext.strBuilderVars of
        Just sb ->
          sb.sep == ""
            && checkOtherStArgs (map (\info -> { elemKind: info.elemKind, readOnly: info.readOnly }) reuseContext.intSTArrVars) wSpec.sbParamIdx wSpec.otherStParams argsArr
        Nothing -> false
    _ -> false

isActiveSTWorkerCall :: ReuseContext -> STWorkerSpec -> Array NeutralExpr -> Boolean
isActiveSTWorkerCall reuseContext stSpec argsArr =
  Array.length argsArr == stSpec.arity && not (Map.isEmpty reuseContext.intSTArrVars) &&
    case traverse (\sp -> do
          arg <- Array.index argsArr sp.paramIdx
          aNm <- localVarName arg
          stInfo <- Map.lookup aNm reuseContext.intSTArrVars
          let kindOk = stInfo.elemKind == sp.elemKind || (stSpec.hasByteWorker && sp.elemKind == STArrInt && stInfo.elemKind == STArrByte)
          if kindOk && (not stInfo.readOnly || sp.readOnly)
            then Just { paramIdx: sp.paramIdx, nm: aNm, ro: sp.readOnly, isByte: stInfo.elemKind == STArrByte && sp.elemKind == STArrInt }
            else Nothing
        ) stSpec.stParams of
      Nothing -> false
      Just stArgs ->
        let useByteWorker = Array.any _.isByte stArgs
            intArgsMatch = not useByteWorker || Array.all (\r -> r.isByte || maybe true (\sp -> sp.elemKind /= STArrInt) (Array.find (\sp -> sp.paramIdx == r.paramIdx) stSpec.stParams)) stArgs
        in intArgsMatch && Array.all (\i -> case Array.index stArgs i of
             Nothing -> true
             Just a -> Array.all (\b -> a.nm /= b.nm || (a.ro && b.ro)) (Array.drop (i + 1) stArgs)
           ) (Array.range 0 (Array.length stArgs - 1))

onlyBorrowedAdtUse :: String -> ReuseContext -> Map.Map String ExprType -> Maybe LoopContext -> Boolean -> String -> String -> NeutralExpr -> Boolean
onlyBorrowedAdtUse currentMod reuseContext aritiesMap newMbLoop inEffectBlock fRepr name =
  go inEffectBlock (not inEffectBlock && isJust reuseContext.targetStrOut)
  where
  selfTcoLoop fnExpr argsArr = case newMbLoop of
    Just lp | lp.tco && Array.length argsArr == Array.length lp.params && (localVarName fnExpr == Just lp.name || directCallName currentMod fnExpr == Just lp.name) -> Just lp
    _ -> Nothing
  isCrossModFn fnExpr = case stripCodegenWrappers fnExpr of
    NeutralExpr (Var (Qualified (Just (ModuleName mn)) _)) -> String.replaceAll (Pattern ".") (Replacement "_") mn /= currentMod
    _ -> false
  argAcceptedByCall inEff inStrOut fnExpr argsArr idx =
    let arity = Array.length argsArr
    in case selfTcoLoop fnExpr argsArr of
      Just lp ->
        maybe false (\p -> Set.member (sanitizeIdent p) reuseContext.borrowedAdtVars) (Array.index lp.params idx)
      Nothing ->
        let mbIdx = (case localVarName fnExpr of
              Just ln -> Just ln
              Nothing -> directCallName currentMod fnExpr) >>= \cn ->
              let effMatch =
                    if not inEff then Nothing
                    else if isActiveSbWorkerCall reuseContext cn argsArr then
                      Map.lookup cn reuseContext.strBuilderWorkers >>= \sp ->
                        sp.borrowedAdtParam >>= \ab -> if ab.adtRepr == fRepr then Just ab.paramIdx else Nothing
                    else case Map.lookup cn reuseContext.stWorkerSpecs of
                      Just sp | isActiveSTWorkerCall reuseContext sp argsArr && (Map.member cn reuseContext.directEffFns || Map.member cn reuseContext.localDirectFns) ->
                        sp.borrowedAdtParam >>= \ab -> if ab.adtRepr == fRepr then Just ab.paramIdx else Nothing
                      _ -> Nothing
              in case effMatch of
                Just i -> Just i
                Nothing -> case Map.lookup cn reuseContext.localAdtBorrowLoops of
                  Just ab | ab.adtRepr == fRepr -> Just ab.paramIdx
                  _ -> case Map.lookup cn reuseContext.adtBorrowFns of
                    Just ab
                      | not ab.rcBorrow
                      , ab.adtRepr == fRepr
                      , not (isCrossModFn fnExpr)
                      , not (Map.member cn reuseContext.strBorrowFns)
                      , maybe false (\fnTy -> Array.length (extractAllArgTypes fnTy) == arity) (Map.lookup cn aritiesMap) ->
                        Just ab.paramIdx
                    _ ->
                      if inStrOut && isNothing reuseContext.activeArena then
                        case Map.lookup cn reuseContext.stringIntoFns of
                          Just sp | sp.arity == arity, Just ab <- sp.adtBorrow, ab.adtRepr == fRepr -> Just ab.paramIdx
                          _ -> Nothing
                      else Nothing
        in mbIdx == Just idx
  checkInlineLoop inEff fnE argsArr =
    if not inEff then Nothing
    else case inlineEffectLoopCall currentMod fnE argsArr of
      Just (InlineForLoop false lo hi lpBody) -> Just $
        go false false lo && go false false hi && case stripCodegenWrappers lpBody of
          NeutralExpr (Abs ps inner) ->
            let pNms = map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps)
            in Array.elem name pNms || go true false (stripEffectLambda inner)
          _ -> not (Set.member name (freeVariables lpBody))
      Just (InlineWhileLoop false cond lpBody) -> Just (go true false (stripEffectLambda cond) && go true false (stripEffectLambda lpBody))
      Just (InlineUntilLoop false cond) -> Just (go true false (stripEffectLambda cond))
      Just (InlineForeachLoop false arr lpBody) -> Just $
        go false false arr && case stripCodegenWrappers lpBody of
          NeutralExpr (Abs ps inner) ->
            let pNms = map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps)
            in Array.elem name pNms || go true false (stripEffectLambda inner)
          _ -> not (Set.member name (freeVariables lpBody))
      _ -> Nothing
  go inEff inStrOut e@(NeutralExpr syn') =
    if not (Set.member name (freeVariables e)) then true
    else if not inEff && isEffectNode e then false
    else
      let effSub x = inEff && (not (isEffectNode x) || executesInEffectBlockWith reuseContext currentMod x)
      in case syn' of
      Typed _ inner -> go inEff inStrOut inner
      Syn.TypeApp inner _ -> go inEff inStrOut inner
      EffectDefer inner -> inEff && executesInEffectBlockWith reuseContext currentMod e && go true false inner
      UncurriedEffectAbs [] inner -> inEff && executesInEffectBlockWith reuseContext currentMod e && go true false inner
      EffectPure inner -> go false false inner
      PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just name -> true
      Accessor b' (GetCtorField _ _ _ _ _ _) | localVarName b' == Just name -> true
      App fnE as ->
        let aArr = NonEmptyArray.toArray as
        in case checkInlineLoop inEff fnE aArr of
          Just ok -> ok
          Nothing ->
            not (Set.member name (freeVariables fnE))
              && Array.all (\(Tuple idx a) -> (argAcceptedByCall inEff inStrOut fnE aArr idx && localVarName a == Just name) || go false false a) (Array.mapWithIndex Tuple aArr)
      UncurriedApp fnE as ->
        not (Set.member name (freeVariables fnE))
          && Array.all (\(Tuple idx a) -> (argAcceptedByCall inEff inStrOut fnE as idx && localVarName a == Just name) || go false false a) (Array.mapWithIndex Tuple as)
      Branch pairs def ->
        Array.all (\(Pair c a) -> go false false c && go (effSub a) (inStrOut && not (effSub a)) a) (NonEmptyArray.toArray pairs) && go (effSub def) (inStrOut && not (effSub def)) def
      Local _ _ -> localVarName e /= Just name
      Let lId lLvl lVal lBody -> go false false lVal && (localIdentOf lId lLvl == name || go (effSub lBody) (inStrOut && not (effSub lBody)) lBody)
      EffectBind lId lLvl lVal lBody -> inEff && go (effSub lVal) false lVal && (localIdentOf lId lLvl == name || go (effSub lBody) false lBody)
      Abs _ _ -> false
      UncurriedAbs _ _ -> false
      UncurriedEffectAbs _ _ -> false
      LetRec _ _ _ -> false
      _ -> Array.all (go false false) (exprChildren e)

isBorrowableAdtRepr :: String -> Boolean
isBorrowableAdtRepr r =
  r /= "std::rc::Rc<Vec<u8>>"
    && String.indexOf (Pattern "std::rc::Rc<") r == Just 0
    && SCU.takeRight 1 r == ">"

onlyBorrowedRefValUseInEff :: String -> ReuseContext -> Maybe LoopContext -> Boolean -> String -> NeutralExpr -> Boolean
onlyBorrowedRefValUseInEff currentMod reuseContext newMbLoop inEffectBlock name =
  go inEffectBlock (not inEffectBlock && isJust reuseContext.targetStrOut)
  where
  calleeNameOf fnE = case localVarName fnE of
    Just ln -> Just ln
    Nothing -> directCallName currentMod fnE
  isSelfTco fnE argsArr = case newMbLoop of
    Just lp -> lp.tco && Array.length argsArr == Array.length lp.params && (localVarName fnE == Just lp.name || directCallName currentMod fnE == Just lp.name)
    Nothing -> false
  argAcceptedByCall inEff inStrOut fnE argsArr idx =
    let arity = Array.length argsArr
    in case localVarName fnE >>= flip Map.lookup reuseContext.localDirectFns of
      Just lf | Array.length lf.paramTypes == arity ->
        let notSelfTco = maybe true (\lp -> lp.name /= fromMaybe "" (localVarName fnE)) newMbLoop
        in Set.member idx lf.borrowedRefParams || (notSelfTco && Map.member idx lf.borrowedRcParams)
      _ -> case calleeNameOf fnE of
        Just cn ->
          let effOk =
                if not inEff || isSelfTco fnE argsArr then false
                else if isActiveSbWorkerCall reuseContext cn argsArr then
                  case Map.lookup cn reuseContext.strBuilderWorkers of
                    Just sp | sp.arity == arity -> Set.member idx sp.borrowedRefParams || map _.paramIdx sp.borrowedAdtParam == Just idx
                    _ -> false
                else case Map.lookup cn reuseContext.stWorkerSpecs of
                  Just sp | isActiveSTWorkerCall reuseContext sp argsArr && (Map.member cn reuseContext.directEffFns || Map.member cn reuseContext.localDirectFns) ->
                    Set.member idx sp.borrowedRefParams || map _.paramIdx sp.borrowedAdtParam == Just idx
                  _ -> case Map.lookup cn reuseContext.directEffFns of
                    Just ef | Array.length ef.argTypes == arity ->
                      let hasActiveIref = case ef.intRefParam of
                            Just irp -> isJust (Array.index argsArr irp.paramIdx >>= localVarName >>= flip Map.lookup reuseContext.intRefVars)
                            Nothing -> false
                      in not hasActiveIref && Set.member idx ef.borrowedRefParams
                    _ -> false
          in effOk
          || (case Map.lookup cn reuseContext.valBorrowFns of
            Just vIdxs -> Set.member idx vIdxs
            Nothing -> false)
          || (case Map.lookup cn reuseContext.ffiPborrowFns of
            Just pIdxs -> Set.member idx pIdxs
            Nothing -> false)
          || (case Map.lookup cn reuseContext.adtBorrowFns of
            Just ab -> not ab.rcBorrow && ab.paramIdx == idx
            Nothing -> false)
          || (inStrOut && isNothing reuseContext.activeArena && case Map.lookup cn reuseContext.stringIntoFns of
            Just sp | sp.arity == arity ->
              map _.paramIdx sp.adtBorrow == Just idx || maybe false (Set.member idx) sp.strBorrow
            _ -> false)
        Nothing -> false
  checkCall inEff inStrOut fnE argsArr =
    case (if inEff then inlineEffectLoopCall currentMod fnE argsArr else Nothing) of
      Just (InlineForLoop false lo hi lpBody) ->
        go false false lo && go false false hi && case stripCodegenWrappers lpBody of
          NeutralExpr (Abs ps inner) ->
            let pNms = map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps)
            in Array.elem name pNms || go true false (stripEffectLambda inner)
          _ -> not (Set.member name (freeVariables lpBody))
      Just (InlineWhileLoop false cond lpBody) ->
        go true false (stripEffectLambda cond) && go true false (stripEffectLambda lpBody)
      Just (InlineUntilLoop false cond) ->
        go true false (stripEffectLambda cond)
      Just (InlineForeachLoop false arr lpBody) ->
        go false false arr && case stripCodegenWrappers lpBody of
          NeutralExpr (Abs ps inner) ->
            let pNms = map (\(Tuple m l) -> localIdentOf m l) (NonEmptyArray.toArray ps)
            in Array.elem name pNms || go true false (stripEffectLambda inner)
          _ -> not (Set.member name (freeVariables lpBody))
      _ -> case directCallName currentMod fnE, argsArr of
        Just "Data_Array_length", [ a0 ] | localVarName a0 == Just name -> true
        Just "Data_Array_index", [ a0, idxE ] | localVarName a0 == Just name -> go false false idxE
        Just "Data_Array_indexImpl", [ jE, nE, a0, idxE ] | localVarName a0 == Just name -> go false false jE && go false false nE && go false false idxE
        Just "Data_Array_slice", [ sE, eE, a0 ] | localVarName a0 == Just name -> go false false sE && go false false eE
        Just "Data_Array_unsafeIndexImpl", [ a0, idxE ] | localVarName a0 == Just name -> go false false idxE
        Just "Control_Monad_ST_Internal_read", [ rE ] | inEff && localVarName rE == Just name -> true
        Just "Effect_Ref_read", [ rE ] | inEff && localVarName rE == Just name -> true
        Just "Control_Monad_ST_Internal_write", [ vE, rE ] | inEff && localVarName rE == Just name -> go false false vE
        Just "Effect_Ref_write", [ vE, rE ] | inEff && localVarName rE == Just name -> go false false vE
        Just "Data_Array_ST_length", [ a0 ] | inEff && localVarName a0 == Just name -> true
        Just "Data_Array_ST_lengthImpl", [ a0 ] | inEff && localVarName a0 == Just name -> true
        Just "Data_Array_ST_push", [ vE, a0 ] | inEff && localVarName a0 == Just name -> go false false vE
        Just "Data_Array_ST_pushImpl", [ vE, a0 ] | inEff && localVarName a0 == Just name -> go false false vE
        Just "Data_Array_ST_poke", [ iE, vE, a0 ] | inEff && localVarName a0 == Just name -> go false false iE && go false false vE
        Just "Data_Array_ST_pokeImpl", [ iE, vE, a0 ] | inEff && localVarName a0 == Just name -> go false false iE && go false false vE
        Just "Data_Array_ST_Partial_peek", [ iE, a0 ] | inEff && localVarName a0 == Just name -> go false false iE
        Just "Data_Array_ST_Partial_peek", [ dE, iE, a0 ] | inEff && localVarName a0 == Just name -> go false false dE && go false false iE
        Just "Data_Array_ST_Partial_peekImpl", [ iE, a0 ] | inEff && localVarName a0 == Just name -> go false false iE
        Just "Data_Array_ST_Partial_poke", [ iE, vE, a0 ] | inEff && localVarName a0 == Just name -> go false false iE && go false false vE
        Just "Data_Array_ST_Partial_poke", [ dE, iE, vE, a0 ] | inEff && localVarName a0 == Just name -> go false false dE && go false false iE && go false false vE
        Just "Data_Array_ST_Partial_pokeImpl", [ iE, vE, a0 ] | inEff && localVarName a0 == Just name -> go false false iE && go false false vE
        Just "Data_Array_ST_peekImpl", [ jE, nE, iE, a0 ] | inEff && localVarName a0 == Just name -> go false false jE && go false false nE && go false false iE
        _, _ ->
          not (Set.member name (freeVariables fnE))
            && Array.all (\(Tuple idx a) ->
                 (localVarName a == Just name && argAcceptedByCall inEff inStrOut fnE argsArr idx) || go false false a
               ) (Array.mapWithIndex Tuple argsArr)
  go inEff inStrOut e@(NeutralExpr syn') =
    if not (Set.member name (freeVariables e)) then true
    else if not inEff && isEffectNode e then false
    else
      let effSub x = inEff && (not (isEffectNode x) || executesInEffectBlockWith reuseContext currentMod x)
      in case matchFusedOptCall currentMod e of
      Just (OptArrayIndex arrE idxE) | localVarName arrE == Just name -> go false false idxE
      _ -> case syn' of
        Typed _ inner -> go inEff inStrOut inner
        Syn.TypeApp inner _ -> go inEff inStrOut inner
        EffectDefer inner -> inEff && executesInEffectBlockWith reuseContext currentMod e && go true false inner
        UncurriedEffectAbs [] inner -> inEff && executesInEffectBlockWith reuseContext currentMod e && go true false inner
        EffectPure inner -> go false false inner
        PrimEffect (EffectRefRead rE) | localVarName rE == Just name -> true
        PrimEffect (EffectRefWrite rE vE) | localVarName rE == Just name -> go false false vE
        Accessor base (GetProp _) | localVarName base == Just name -> true
        Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just name -> true
        Accessor base (GetIndex idx) | idx >= 0 && localVarName base == Just name -> true
        PrimOp (Op1 OpArrayLength a) | localVarName a == Just name -> true
        PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just name -> true
        PrimOp (Op2 OpArrayIndex arrE idxE) | localVarName arrE == Just name -> go false false idxE
        App fnE as -> checkCall inEff inStrOut fnE (NonEmptyArray.toArray as)
        UncurriedApp fnE as -> checkCall false inStrOut fnE as
        UncurriedEffectApp fnE as -> checkCall inEff false fnE as
        Branch pairs def ->
          Array.all (\(Pair c a) -> go false false c && go (effSub a) (inStrOut && not (effSub a)) a) (NonEmptyArray.toArray pairs) && go (effSub def) (inStrOut && not (effSub def)) def
        Local _ _ -> localVarName e /= Just name
        Update b' _ | localVarName b' == Just name -> false
        Let lId lLvl lVal lBody -> go false false lVal && (localIdentOf lId lLvl == name || go (effSub lBody) (inStrOut && not (effSub lBody)) lBody)
        EffectBind lId lLvl lVal lBody -> inEff && go (effSub lVal) false lVal && (localIdentOf lId lLvl == name || go (effSub lBody) false lBody)
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        LetRec _ _ _ -> false
        _ -> Array.all (go false false) (exprChildren e)

propagateSliceAlias :: ReuseContext -> String -> String -> ReuseContext -> ReuseContext
propagateSliceAlias srcCtx srcNm dstNm dstCtx =
  let c1 = case Map.lookup srcNm srcCtx.intArraySliceVars of
        Just sv -> dstCtx
          { intArraySliceVars = Map.insert dstNm sv dstCtx.intArraySliceVars
          , byteSliceVars = if Set.member srcNm srcCtx.byteSliceVars then Set.insert dstNm dstCtx.byteSliceVars else Set.delete dstNm dstCtx.byteSliceVars
          , int32SliceVars = if Set.member srcNm srcCtx.int32SliceVars then Set.insert dstNm dstCtx.int32SliceVars else Set.delete dstNm dstCtx.int32SliceVars
          , polyIntSliceVars = if Set.member srcNm srcCtx.polyIntSliceVars then Set.insert dstNm dstCtx.polyIntSliceVars else Set.delete dstNm dstCtx.polyIntSliceVars
          }
        Nothing -> dstCtx
      c2 = case Map.lookup srcNm srcCtx.numArraySliceVars of
        Just sv -> c1 { numArraySliceVars = Map.insert dstNm sv c1.numArraySliceVars }
        Nothing -> c1
      c3 = case Map.lookup srcNm srcCtx.f32ArraySliceVars of
        Just sv -> c2 { f32ArraySliceVars = Map.insert dstNm sv c2.f32ArraySliceVars }
        Nothing -> c2
      c4 = case Map.lookup srcNm srcCtx.boxedArraySliceVars of
        Just sv -> c3 { boxedArraySliceVars = Map.insert dstNm sv c3.boxedArraySliceVars }
        Nothing -> c3
  in c4

tryEmitBorrowedRefOrAdtLet
  :: ExprCtx -> ReuseContext -> String -> Map.Map String ExprType -> Maybe LoopContext -> Boolean -> NeutralExpr -> NeutralExpr -> Maybe String
tryEmitBorrowedRefOrAdtLet { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } bodyReuse name newBound newMbLoop usedInBody val body =
  let bodyExecInline = inEffectBlock && (executesInEffectBlockWith bodyReuse currentMod body || continuesLoop currentMod newMbLoop body || alwaysDiverges body)
      emitBody r bodyAlive =
        if inEffectBlock && not (executesInEffectBlockWith r currentMod body) && not (continuesLoop currentMod newMbLoop body) && not (alwaysDiverges body) then
          let raw = emitExpr renames valueEnums currentMod allZeroArity r newMbLoop aritiesMap globalClassFields newBound bodyAlive false body
          in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields newBound body) raw)
        else
          emitExpr renames valueEnums currentMod allZeroArity r newMbLoop aritiesMap globalClassFields newBound bodyAlive inEffectBlock body
  in case localVarName val of
    Just srcNm | Set.member srcNm reuseContext.borrowedRefValVars && usedInBody ->
      let valTy = fromMaybe (inferTypeExpr currentMod aritiesMap globalClassFields bound val) (Map.lookup name newBound)
          valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false valTy
      in if (valRepr == "crate::UnknownType" || valRepr == "purust_core::Value")
            && (onlyBorrowedRefPropUsesInEff bodyExecInline name body || onlyBorrowedRefValUseInEff currentMod bodyReuse newMbLoop bodyExecInline name body) then
           let aliasReuse = propagateSliceAlias reuseContext srcNm name (bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars })
           in Just ("{\n    let " <> name <> " = " <> srcNm <> ";\n    " <> emitBody aliasReuse alive <> "\n}")
         else if isBorrowableAdtRepr valRepr && onlyBorrowedAdtUse currentMod bodyReuse aritiesMap newMbLoop bodyExecInline valRepr name body then
           let innerAdt = SCU.dropRight 1 (SCU.drop 12 valRepr)
               baReuse = bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }
           in Just ("{\n    let " <> name <> ": &" <> innerAdt <> " = (" <> srcNm <> ").unwrap_class::<" <> innerAdt <> ">();\n    " <> emitBody baReuse alive <> "\n}")
         else Nothing
    Just srcNm | Set.member srcNm reuseContext.borrowedAdtVars && usedInBody ->
      let srcTy = fromMaybe Any (Map.lookup srcNm bound)
          valTy = fromMaybe (inferTypeExpr currentMod aritiesMap globalClassFields bound val) (Map.lookup name newBound)
          srcRepr = codegenExprTypeWithValueEnums valueEnums currentMod false srcTy
          valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false valTy
      in if srcRepr == valRepr && isBorrowableAdtRepr valRepr then
           Just ("{\n    let " <> name <> " = " <> srcNm <> ";\n    " <> emitBody (bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }) alive <> "\n}")
         else Nothing
    _ ->
      let borrowedAdtBaseRef base bEnum = case stripCodegenWrappers base of
            NeutralExpr (Local _ _) ->
              case localVarName base of
                Just bNm | bNm /= name && not (exprBindsName bNm body) && not (Map.member bNm reuseContext.unboxedVars) ->
                  if Set.member bNm reuseContext.borrowedAdtVars then Just bNm
                  else if Set.member bNm reuseContext.borrowedRcAdtVars then Just ("(" <> bNm <> ").as_ref()")
                  else Nothing
                _ -> Nothing
            NeutralExpr (Accessor rBase (GetProp k)) ->
              case localVarName rBase of
                Just rNm | rNm /= name && not (exprBindsName rNm body)
                         , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
                         , Set.member k dr.fieldSet
                         , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
                  case lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k of
                    Just FieldPerceus -> Just (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_ref::<" <> bEnum <> ">().unwrap()")
                    Nothing -> Just (dr.ptrVar <> "." <> recordFieldIdent renames k <> ".as_ref().unwrap().unwrap_class::<" <> bEnum <> ">()")
                    _ -> Nothing
                _ -> Nothing
            _ -> Nothing
      in case stripCodegenWrappers val of
      NeutralExpr (Accessor mbBase (GetCtorField (Qualified mbMod _) _ (ProperName "Maybe") (Ident "Just") _ 0))
        | usedInBody && name /= "_"
        , (mbMod == Just (ModuleName "Data.Maybe") || (isNothing mbMod && currentMod == "Data_Maybe"))
        , Just mbNm <- localVarName mbBase
        , mbNm /= name && not (exprBindsName mbNm body)
        , Map.lookup mbNm reuseContext.unboxedVars == Just UnboxedMaybeRef ->
            let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false valTy
            in if isBorrowableAdtRepr valRepr && onlyBorrowedAdtUse currentMod bodyReuse aritiesMap newMbLoop bodyExecInline valRepr name body then
                 let innerAdt = SCU.dropRight 1 (SCU.drop 12 valRepr)
                     baReuse = bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }
                 in Just ("{\n    let " <> name <> ": &" <> innerAdt <> " = match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf.unwrap_class::<" <> innerAdt <> ">(), _ => unreachable!() };\n    " <> emitBody baReuse alive <> "\n}")
               else if (valRepr == "crate::UnknownType" || valRepr == "purust_core::Value") && onlyBorrowedRefValUseInEff currentMod bodyReuse newMbLoop bodyExecInline name body then
                 let brReuse = bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }
                 in Just ("{\n    let " <> name <> ": &crate::UnknownType = match " <> mbNm <> " { std::option::Option::Some(__uf) => __uf, _ => unreachable!() };\n    " <> emitBody brReuse alive <> "\n}")
               else Nothing
      NeutralExpr (Accessor rBase (GetProp k))
        | usedInBody && name /= "_"
        , Just rNm <- localVarName rBase
        , rNm /= name && not (exprBindsName rNm body)
        , Just dr <- Map.lookup rNm reuseContext.directRecPtrVars
        , Set.member k dr.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts dr.structName k) ->
            let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false valTy
                fIdent = recordFieldIdent renames k
                mbRefK = lookupRecordRefFieldKind reuseContext.typedRecordLayouts dr.structName k
            in if isBorrowableAdtRepr valRepr && onlyBorrowedAdtUse currentMod bodyReuse aritiesMap newMbLoop bodyExecInline valRepr name body then
                 let innerAdt = SCU.dropRight 1 (SCU.drop 12 valRepr)
                     baReuse = bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }
                 in case mbRefK of
                   Just FieldPerceus ->
                     Just ("{\n    let " <> name <> ": &" <> innerAdt <> " = " <> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().downcast_ref::<" <> innerAdt <> ">().unwrap();\n    " <> emitBody baReuse alive <> "\n}")
                   Nothing ->
                     Just ("{\n    let " <> name <> ": &" <> innerAdt <> " = " <> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap().unwrap_class::<" <> innerAdt <> ">();\n    " <> emitBody baReuse alive <> "\n}")
                   _ -> Nothing
               else if (valRepr == "crate::UnknownType" || valRepr == "purust_core::Value") && isNothing mbRefK && onlyBorrowedRefValUseInEff currentMod bodyReuse newMbLoop bodyExecInline name body then
                 let brReuse = bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }
                 in Just ("{\n    let " <> name <> ": &crate::UnknownType = " <> dr.ptrVar <> "." <> fIdent <> ".as_ref().unwrap();\n    " <> emitBody brReuse alive <> "\n}")
               else Nothing
      NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName bTy) (Ident bCn) _ fIdx))
        | usedInBody && name /= "_" ->
            let bMod = maybe currentMod (\(ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn) mbMod
                bCtor = sanitizeIdent bCn
                bEnum = if bMod == currentMod then "crate::" <> sanitizeIdent bTy else "Purs_" <> bMod <> "::" <> sanitizeIdent bTy
                fTy = case Map.lookup (bMod <> "_" <> bCtor) aritiesMap of
                  Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                  Nothing -> Any
                fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                matchPats = String.joinWith ", " (map (\idx -> if idx == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
            in case borrowedAdtBaseRef base bEnum of
              Nothing -> Nothing
              Just bRef ->
                if (bMod == "Data_Map_Internal" && sanitizeIdent bTy == "Map") || lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields bMod bTy bCn fIdx /= EnumFieldDefault then Nothing
                else if isBorrowableAdtRepr fRepr && onlyBorrowedAdtUse currentMod bodyReuse aritiesMap newMbLoop bodyExecInline fRepr name body then
                  let innerAdt = SCU.dropRight 1 (SCU.drop 12 fRepr)
                      baReuse = bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }
                  in Just ("{\n    let mut " <> name <> ": &" <> innerAdt <> " = { match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf.as_ref(), _ => unreachable!() } };\n    " <> emitBody baReuse alive <> "\n}")
                else if (fRepr == "crate::UnknownType" || fRepr == "purust_core::Value") && onlyBorrowedRefValUseInEff currentMod bodyReuse newMbLoop bodyExecInline name body then
                  let bvReuse = bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }
                  in Just ("{\n    let " <> name <> ": &crate::UnknownType = { match " <> bRef <> " { " <> bEnum <> "::" <> bCtor <> "(" <> matchPats <> ") => __bf, _ => unreachable!() } };\n    " <> emitBody bvReuse alive <> "\n}")
                else Nothing
      NeutralExpr (Accessor base (GetProp k))
        | usedInBody && name /= "_"
        , recTy <- inferTypeExpr currentMod aritiesMap globalClassFields bound base
        , codegenExprTypeWithValueEnums valueEnums currentMod false recTy == "crate::UnknownType"
        , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy
        , Set.member k rec.fieldSet
        , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
            let rkMb = lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k
                valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound val)
                recFieldAdtRepr = case unwrapType recTy of
                  Record (Row fields Nothing) ->
                    Array.find (\(Tuple fn _) -> fn == k) fields <#> \(Tuple _ ft) ->
                      codegenExprTypeWithValueEnums valueEnums currentMod false ft
                  _ -> Nothing
                notMapOrArenaFor innerAdt =
                  not (String.contains (Pattern "Data_Map_Internal::Map") innerAdt)
                    && not (currentMod == "Data_Map_Internal" && innerAdt == "crate::Map")
                    && (case reuseContext.activeArena of
                          Just ar -> innerAdt /= "crate::" <> ar.adt.rustEnumName
                          Nothing -> true)
                emitPerceusAdtLet setupRec recRef bodyAlive = case rkMb, recFieldAdtRepr of
                  Just FieldPerceus, Just fRepr
                    | isBorrowableAdtRepr fRepr
                    , innerAdt <- SCU.dropRight 1 (SCU.drop 12 fRepr)
                    , notMapOrArenaFor innerAdt
                    , onlyBorrowedAdtUse currentMod bodyReuse aritiesMap newMbLoop bodyExecInline fRepr name body ->
                        let ownAdtVar = "__br_f_" <> name
                            baReuse = bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }
                        in Just ("{\n" <> setupRec <>
                            "    let " <> ownAdtVar <> ": std::rc::Rc<" <> innerAdt <> ">;\n" <>
                            "    let mut " <> name <> ": &" <> innerAdt <> " = if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(" <> recRef <> ") { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap().downcast_perceus_ref::<" <> innerAdt <> ">().unwrap().as_ref() } else { " <> ownAdtVar <> " = purust_core::cold_call(|| (" <> recRef <> ").__purust_dyn_get_slow(" <> show k <> ").into_class_shared::<" <> innerAdt <> ">()); " <> ownAdtVar <> ".as_ref() };\n" <>
                            "    " <> emitBody baReuse bodyAlive <> "\n}")
                  _, _ -> Nothing
            in case localVarName base of
              Just bNm
                | bNm /= name
                , isDirectValueLocal reuseContext bNm
                , not (maybe false (\l -> Array.elem bNm l.params) newMbLoop)
                , not (exprBindsName bNm body) ->
                    let refE = borrowValueLocalExpr reuseContext bNm
                        bodyAlive = if Set.member bNm reuseContext.borrowedRefValVars then alive else Set.insert bNm alive
                    in case emitPerceusAdtLet "" refE bodyAlive of
                      Just r -> Just r
                      Nothing | isNothing rkMb && (valRepr == "crate::UnknownType" || valRepr == "purust_core::Value") && onlyBorrowedRefValUseInEff currentMod bodyReuse newMbLoop bodyExecInline name body ->
                        let ownVar = "__br_own_" <> name
                            bvReuse = bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }
                        in Just ("{\n    let " <> ownVar <> ": crate::UnknownType;\n    let " <> name <> ": &crate::UnknownType = if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(" <> refE <> ") { __rr." <> recordFieldIdent renames k <> ".as_ref().unwrap() } else { " <> ownVar <> " = purust_core::cold_call(|| (" <> refE <> ").__purust_dyn_get_slow(" <> show k <> ")); &" <> ownVar <> " };\n    " <> emitBody bvReuse bodyAlive <> "\n}")
                      Nothing -> Nothing
              _ -> case matchArrayIndexRead currentMod base of
                Just { arrE, idxE }
                  | Just arrNm <- localVarName arrE
                  , arrNm /= name
                  , isDirectValueLocal reuseContext arrNm
                  , not (maybe false (\l -> Array.elem arrNm l.params) newMbLoop)
                  , not (exprBindsName arrNm body)
                  , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arrE) == "crate::UnknownType" ->
                      let idxAlive = Set.union alive (Set.insert arrNm (Set.delete name (freeVariables body)))
                          idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound idxAlive false idxE
                          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
                          arrRef = borrowValueLocalExpr reuseContext arrNm
                          idxVar = "__br_i_" <> name
                          ownArrVar = "__br_aown_" <> name
                          elVar = "__br_ael_" <> name
                          setup = case Map.lookup arrNm reuseContext.boxedArraySliceVars of
                            Just slVar -> "    let " <> elVar <> ": &crate::UnknownType = &" <> slVar <> "[(" <> idxCode <> ") as usize];\n"
                            Nothing -> "    let " <> idxVar <> ": usize = (" <> idxCode <> ") as usize;\n    let " <> ownArrVar <> ": crate::UnknownType;\n    let " <> elVar <> ": &crate::UnknownType = if let std::option::Option::Some(__el) = (" <> arrRef <> ").array_get_ref(" <> idxVar <> ") { __el } else { " <> ownArrVar <> " = purust_core::cold_call(|| (" <> arrRef <> ").array_get(" <> idxVar <> ")); &" <> ownArrVar <> " };\n"
                          bodyAlive = if Set.member arrNm reuseContext.borrowedRefValVars then alive else Set.insert arrNm alive
                      in emitPerceusAdtLet setup elVar bodyAlive
                _ -> Nothing
      _ -> case matchArrayIndexRead currentMod val of
        Just { arrE, idxE }
          | usedInBody && name /= "_"
          , Just arrNm <- localVarName arrE
          , arrNm /= name
          , isDirectValueLocal reuseContext arrNm
          , not (maybe false (\l -> Array.elem arrNm l.params) newMbLoop)
          , not (exprBindsName arrNm body)
          , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arrE) == "crate::UnknownType" ->
              let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                  valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false valTy
                  isRcAdt = isBorrowableAdtRepr valRepr
                  innerAdt = SCU.dropRight 1 (SCU.drop 12 valRepr)
                  notMapOrArena =
                    not (String.contains (Pattern "Data_Map_Internal::Map") innerAdt)
                      && not (currentMod == "Data_Map_Internal" && innerAdt == "crate::Map")
                      && (case reuseContext.activeArena of
                            Just ar -> innerAdt /= "crate::" <> ar.adt.rustEnumName
                            Nothing -> true)
              in if isRcAdt && notMapOrArena && onlyBorrowedAdtUse currentMod bodyReuse aritiesMap newMbLoop bodyExecInline valRepr name body then
                   let idxAlive = Set.union alive (Set.insert arrNm (Set.delete name (freeVariables body)))
                       idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound idxAlive false idxE
                       idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
                       baReuse = bodyReuse { borrowedAdtVars = Set.insert name bodyReuse.borrowedAdtVars }
                       bodyCode = emitBody baReuse (Set.insert arrNm alive)
                   in case Map.lookup arrNm reuseContext.boxedArraySliceVars of
                     Just slVar ->
                       let mbBce = reuseContext.sliceBce >>= \bce -> emitBceUsizeIndex (activeInt32Vars reuseContext mbLoop) bce arrNm idxE
                           readExpr = case mbBce of
                             Just "__BCE_STATIC__" -> "(unsafe { " <> slVar <> ".get_unchecked((" <> idxCode <> ") as usize) }).unwrap_class_ref::<" <> innerAdt <> ">()"
                             Just uIdx -> "(unsafe { " <> slVar <> ".get_unchecked(" <> uIdx <> ") }).unwrap_class_ref::<" <> innerAdt <> ">()"
                             Nothing -> "(&" <> slVar <> "[(" <> idxCode <> ") as usize]).unwrap_class_ref::<" <> innerAdt <> ">()"
                       in Just ("{\n    let mut " <> name <> ": &" <> innerAdt <> " = " <> readExpr <> ";\n    " <> bodyCode <> "\n}")
                     Nothing ->
                       let arrRef = borrowValueLocalExpr reuseContext arrNm
                           idxVar = "__br_i_" <> name
                           ownVar = "__br_own_" <> name
                       in Just ("{\n    let " <> idxVar <> ": usize = (" <> idxCode <> ") as usize;\n    let " <> ownVar <> ": crate::UnknownType;\n    let mut " <> name <> ": &" <> innerAdt <> " = if let std::option::Option::Some(__el) = (" <> arrRef <> ").array_get_ref(" <> idxVar <> ") { __el.unwrap_class_ref::<" <> innerAdt <> ">() } else { " <> ownVar <> " = purust_core::cold_call(|| (" <> arrRef <> ").array_get(" <> idxVar <> ")); " <> ownVar <> ".unwrap_class_ref::<" <> innerAdt <> ">() };\n    " <> bodyCode <> "\n}")
                 else if (valRepr == "crate::UnknownType" || valRepr == "purust_core::Value") && onlyBorrowedRefValUseInEff currentMod bodyReuse newMbLoop bodyExecInline name body then
                   let idxAlive = Set.union alive (Set.insert arrNm (Set.delete name (freeVariables body)))
                       idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound idxAlive false idxE
                       idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound idxE) idxRaw
                       bvReuse = bodyReuse { borrowedRefValVars = Set.insert name bodyReuse.borrowedRefValVars }
                       bodyAlive = if Set.member arrNm reuseContext.borrowedRefValVars then alive else Set.insert arrNm alive
                       bodyCode = emitBody bvReuse bodyAlive
                   in case Map.lookup arrNm reuseContext.boxedArraySliceVars of
                     Just slVar ->
                       Just ("{\n    let " <> name <> ": &crate::UnknownType = &" <> slVar <> "[(" <> idxCode <> ") as usize];\n    " <> bodyCode <> "\n}")
                     Nothing ->
                       let arrRef = borrowValueLocalExpr reuseContext arrNm
                           idxVar = "__br_i_" <> name
                           ownVar = "__br_own_" <> name
                       in Just ("{\n    let " <> idxVar <> ": usize = (" <> idxCode <> ") as usize;\n    let " <> ownVar <> ": crate::UnknownType;\n    let " <> name <> ": &crate::UnknownType = if let std::option::Option::Some(__el) = (" <> arrRef <> ").array_get_ref(" <> idxVar <> ") { __el } else { " <> ownVar <> " = purust_core::cold_call(|| (" <> arrRef <> ").array_get(" <> idxVar <> ")); &" <> ownVar <> " };\n    " <> bodyCode <> "\n}")
                 else Nothing
        _ -> Nothing

-- | Check whether a `let` binding projects a boxed field from a closed-record
-- | local or array element and is eligible for zero-clone borrowing (used by
-- | `LetFlatChain` to avoid swallowing it into an owning flat chain).
isBorrowableRecFieldLet :: ExprCtx -> Map.Map String ExprType -> String -> NeutralExpr -> NeutralExpr -> Boolean
isBorrowableRecFieldLet { renames, valueEnums, currentMod, reuseContext, mbLoop, aritiesMap, globalClassFields, inEffectBlock } curBound name val body =
  let bodyExec = inEffectBlock && (executesInEffectBlockWith reuseContext currentMod body || continuesLoop currentMod mbLoop body || alwaysDiverges body)
      used = name /= "_" && Set.member name (freeVariables body)
      okBase nm = nm /= name && isDirectValueLocal reuseContext nm && not (maybe false (\l -> Array.elem nm l.params) mbLoop) && not (exprBindsName nm body)
  in if not used then false
     else case stripCodegenWrappers val of
       NeutralExpr (Accessor base (GetProp k))
         | recTy <- inferTypeExpr currentMod aritiesMap globalClassFields curBound base
         , codegenExprTypeWithValueEnums valueEnums currentMod false recTy == "crate::UnknownType"
         , Just rec <- closedRecordStruct reuseContext.typedRecordLayouts renames reuseContext.knownRecordShapes recTy
         , Set.member k rec.fieldSet
         , isNothing (lookupRecordFieldKind reuseContext.typedRecordLayouts rec.structName k) ->
             let rkMb = lookupRecordRefFieldKind reuseContext.typedRecordLayouts rec.structName k
                 valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields curBound val)
                 perceusOk = case rkMb, unwrapType recTy of
                   Just FieldPerceus, Record (Row fields Nothing) ->
                     case Array.find (\(Tuple fn _) -> fn == k) fields of
                       Just (Tuple _ ft) ->
                         let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false ft
                         in isBorrowableAdtRepr fRepr && onlyBorrowedAdtUse currentMod reuseContext aritiesMap mbLoop bodyExec fRepr name body
                       Nothing -> false
                   _, _ -> false
                 refValOk = isNothing rkMb && (valRepr == "crate::UnknownType" || valRepr == "purust_core::Value") && onlyBorrowedRefValUseInEff currentMod reuseContext mbLoop bodyExec name body
             in case localVarName base of
               Just bNm -> okBase bNm && (perceusOk || refValOk)
               Nothing -> case matchArrayIndexRead currentMod base of
                 Just { arrE } -> case localVarName arrE of
                   Just arrNm -> okBase arrNm && perceusOk
                   Nothing -> false
                 Nothing -> false
       _ -> case matchArrayIndexRead currentMod val of
         Just { arrE }
           | Just arrNm <- localVarName arrE
           , okBase arrNm
           , codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields curBound arrE) == "crate::UnknownType" ->
               let valRepr = codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields curBound val)
               in (valRepr == "crate::UnknownType" || valRepr == "purust_core::Value") && onlyBorrowedRefValUseInEff currentMod reuseContext mbLoop bodyExec name body
         _ -> false
