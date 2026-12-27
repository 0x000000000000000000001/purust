-- | General `&Value` (`borrowedRefParams`) inference for `DirectEffFnInfo` (`__eff_rb`)
-- | and `STWorkerSpec` (`__st`), eliminating `Value::clone`/`drop` traffic on read-only
-- | record, array, `STRef`/`Ref`, and `STArray` handle parameters across effect calls.
module Purust.CodeGen.Loop.EffBorrow
  ( isBorrowedRefParamInEffBody
  , computeEffBorrowedRefParams
  , refineSTWorkersBorrowedRefParams
  , inferPureValBorrowParams
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType, Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendEffect(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall, stripEffectLambda)
import Purust.CodeGen.Ir.Simplify (inlineEffectLoopCall)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (DirectEffFnInfo, FusedOptCall(..), InlineEffectLoop(..), STWorkerSpec)
import Purust.DataLayout (ValueEnums)

-- | Check whether parameter `pSan` (at index `selfParamIdx` of `selfName`/`selfArity`)
-- | is only ever borrowed in `rootBody` (never stored, returned, mutated in-place,
-- | captured by an escaping closure, or varied across recursive self-calls).
isBorrowedRefParamInEffBody
  :: { currentMod :: String
     , selfName :: String
     , selfArity :: Int
     , selfParamIdx :: Int
     , pSan :: String
     , directEffBorrows :: Map String { arity :: Int, borrowedRefParams :: Set Int }
     , stWorkerSpecs :: Map String STWorkerSpec
     , valBorrowFns :: Map String (Set Int)
     }
  -> NeutralExpr
  -> Boolean
isBorrowedRefParamInEffBody env rootBody =
  selfCallsPreserveParam false false rootBody && go false true rootBody
  where
  okPure = true
  okBorrow = true
  failRes = false
  mergeRes a b = a && b
  mergeAll = Array.all identity
  -- Verify every recursive reference to `selfName` (whether `Local` or top-level
  -- same-module `Var`, including inside branches/loops where `pSan` is absent from
  -- `freeVariables`) is a full-arity self-call passing the unshadowed `pSan`
  -- unchanged at `selfParamIdx`. Prevents borrowed `&Value` params from being
  -- reassigned by TCO or varied across recursive calls.
  selfCallsPreserveParam selfShadowed pShadowed e@(NeutralExpr syn') =
    if selfShadowed then true
    else case syn' of
      Typed _ inner -> selfCallsPreserveParam selfShadowed pShadowed inner
      Syn.TypeApp inner _ -> selfCallsPreserveParam selfShadowed pShadowed inner
      App fn args -> checkSelfCall selfShadowed pShadowed fn (NonEmptyArray.toArray args)
      UncurriedApp fn args -> checkSelfCall selfShadowed pShadowed fn args
      UncurriedEffectApp fn args -> checkSelfCall selfShadowed pShadowed fn args
      Let mbId lvl val body ->
        let lNm = identOf mbId lvl
        in selfCallsPreserveParam selfShadowed pShadowed val
             && selfCallsPreserveParam (selfShadowed || lNm == env.selfName) (pShadowed || lNm == env.pSan) body
      EffectBind mbId lvl val cont ->
        let lNm = identOf mbId lvl
        in selfCallsPreserveParam selfShadowed pShadowed val
             && selfCallsPreserveParam (selfShadowed || lNm == env.selfName) (pShadowed || lNm == env.pSan) cont
      Abs ps body ->
        let pNms = map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)
        in selfCallsPreserveParam (selfShadowed || Array.elem env.selfName pNms) (pShadowed || Array.elem env.pSan pNms) body
      UncurriedAbs ps body ->
        let pNms = map (\(Tuple m l) -> identOf m l) ps
        in selfCallsPreserveParam (selfShadowed || Array.elem env.selfName pNms) (pShadowed || Array.elem env.pSan pNms) body
      UncurriedEffectAbs ps body ->
        let pNms = map (\(Tuple m l) -> identOf m l) ps
        in selfCallsPreserveParam (selfShadowed || Array.elem env.selfName pNms) (pShadowed || Array.elem env.pSan pNms) body
      LetRec _ bindings body ->
        let bNms = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bindings)
            s' = selfShadowed || Array.elem env.selfName bNms
            p' = pShadowed || Array.elem env.pSan bNms
        in Array.all (\(Tuple _ bExpr) -> selfCallsPreserveParam s' p' bExpr) (NonEmptyArray.toArray bindings)
             && selfCallsPreserveParam s' p' body
      _ ->
        if calleeNameOf e == Just env.selfName then false
        else Array.all (selfCallsPreserveParam selfShadowed pShadowed) (exprChildren e)
  checkSelfCall selfShadowed pShadowed fn argsArr =
    if calleeNameOf fn == Just env.selfName then
      Array.length argsArr == env.selfArity
        && not pShadowed
        && (map localVarName (Array.index argsArr env.selfParamIdx) == Just (Just env.pSan))
        && Array.all (selfCallsPreserveParam selfShadowed pShadowed) argsArr
    else
      selfCallsPreserveParam selfShadowed pShadowed fn
        && Array.all (selfCallsPreserveParam selfShadowed pShadowed) argsArr
  isMutatingCallee nm =
    nm == "Data_Array_snoc" || nm == "Data_Array_snocImpl" || nm == "Data_Array_cons"
      || nm == "Data_Array_updateAt" || nm == "Data_Array__updateAt" || nm == "Data_Array_modifyAt"
      || nm == "Data_Array_deleteAt" || nm == "Data_Array__deleteAt"
      || nm == "Data_Array_insertAt" || nm == "Data_Array__insertAt"
      || nm == "Data_Array_reverse" || nm == "Data_Array_sortBy"
      || nm == "Data_Array_ST_unsafeThaw" || nm == "Data_Array_ST_unsafeThawImpl"
      || nm == "Data_Array_ST_thaw" || nm == "Data_Array_ST_thawImpl"
      || nm == "Data_Map_Internal_insert" || nm == "Data_Map_Internal_insertWith"
      || nm == "Data_Map_Internal_delete" || nm == "Data_Map_Internal_alter"
      || nm == "Data_Map_Internal_update" || nm == "Data_Map_Internal_union"
      || nm == "Data_Map_Internal_unionWith" || nm == "Data_Set_insert"
      || nm == "Data_Set_delete" || nm == "Data_Set_union"
      || nm == "Data_Traversable_traverse" || nm == "Data_Traversable_traverseArrayImpl"
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  calleeNameOf fn = case localVarName fn of
    Just nm -> Just nm
    Nothing -> directCallName env.currentMod fn
  argAcceptedByCallee inEff cNm arity idx = case cNm of
    Nothing -> false
    Just nm ->
      (case Map.lookup nm env.valBorrowFns of
        Just vIdxs -> Set.member idx vIdxs
        Nothing -> false)
      || (inEff && case Map.lookup nm env.stWorkerSpecs of
            Just sp | sp.arity == arity ->
              Set.member idx sp.borrowedRefParams || map _.paramIdx sp.borrowedAdtParam == Just idx
            _ -> false)
      || (inEff && case Map.lookup nm env.directEffBorrows of
            Just eb | eb.arity == arity -> Set.member idx eb.borrowedRefParams
            _ -> false)
  argBorrowOrGo inBranch e =
    if localVarName e == Just env.pSan then okBorrow else go inBranch false e
  checkBuiltInBorrowCall inBranch inEff cNm argsArr = case cNm, argsArr of
    Just "Data_Array_length", [ a0 ] -> Just (argBorrowOrGo inBranch a0)
    Just "Data_Array_unsafeIndexImpl", [ a0, idxE ] -> Just (mergeRes (argBorrowOrGo inBranch a0) (go inBranch false idxE))
    Just "Data_Array_unsafeIndex", [ dE, a0, idxE ] -> Just (mergeAll [ go inBranch false dE, argBorrowOrGo inBranch a0, go inBranch false idxE ])
    Just "Data_Array_index", [ a0, idxE ] -> Just (mergeRes (argBorrowOrGo inBranch a0) (go inBranch false idxE))
    Just "Data_Array__index", [ jE, nE, a0, idxE ] -> Just (mergeAll [ go inBranch false jE, go inBranch false nE, argBorrowOrGo inBranch a0, go inBranch false idxE ])
    Just "Data_Array_slice", [ sE, eE, a0 ] -> Just (mergeAll [ go inBranch false sE, go inBranch false eE, argBorrowOrGo inBranch a0 ])
    Just "Data_Array_sliceImpl", [ sE, eE, a0 ] -> Just (mergeAll [ go inBranch false sE, go inBranch false eE, argBorrowOrGo inBranch a0 ])
    Just "Data_String_CodePoints_fromCodePointArray", [ a0 ] -> Just (argBorrowOrGo inBranch a0)
    Just "Data_String_Common_joinWith", [ sepE, a0 ] -> Just (mergeRes (go inBranch false sepE) (argBorrowOrGo inBranch a0))
    Just "Control_Monad_ST_Internal_read", [ rE ] | inEff -> Just (argBorrowOrGo inBranch rE)
    Just "Effect_Ref_read", [ rE ] | inEff -> Just (argBorrowOrGo inBranch rE)
    Just "Control_Monad_ST_Internal_write", [ vE, rE ] | inEff -> Just (mergeRes (go inBranch false vE) (argBorrowOrGo inBranch rE))
    Just "Effect_Ref_write", [ vE, rE ] | inEff -> Just (mergeRes (go inBranch false vE) (argBorrowOrGo inBranch rE))
    Just "Data_Array_ST_length", [ a0 ] | inEff -> Just (argBorrowOrGo inBranch a0)
    Just "Data_Array_ST_lengthImpl", [ a0 ] | inEff -> Just (argBorrowOrGo inBranch a0)
    Just "Data_Array_ST_push", [ vE, a0 ] | inEff -> Just (mergeRes (go inBranch false vE) (argBorrowOrGo inBranch a0))
    Just "Data_Array_ST_pushImpl", [ vE, a0 ] | inEff -> Just (mergeRes (go inBranch false vE) (argBorrowOrGo inBranch a0))
    Just "Data_Array_ST_poke", [ iE, vE, a0 ] | inEff -> Just (mergeAll [ go inBranch false iE, go inBranch false vE, argBorrowOrGo inBranch a0 ])
    Just "Data_Array_ST_pokeImpl", [ iE, vE, a0 ] | inEff -> Just (mergeAll [ go inBranch false iE, go inBranch false vE, argBorrowOrGo inBranch a0 ])
    Just "Data_Array_ST_Partial_peek", [ iE, a0 ] | inEff -> Just (mergeRes (go inBranch false iE) (argBorrowOrGo inBranch a0))
    Just "Data_Array_ST_Partial_peek", [ dE, iE, a0 ] | inEff -> Just (mergeAll [ go inBranch false dE, go inBranch false iE, argBorrowOrGo inBranch a0 ])
    Just "Data_Array_ST_Partial_peekImpl", [ iE, a0 ] | inEff -> Just (mergeRes (go inBranch false iE) (argBorrowOrGo inBranch a0))
    Just "Data_Array_ST_Partial_poke", [ iE, vE, a0 ] | inEff -> Just (mergeAll [ go inBranch false iE, go inBranch false vE, argBorrowOrGo inBranch a0 ])
    Just "Data_Array_ST_Partial_poke", [ dE, iE, vE, a0 ] | inEff -> Just (mergeAll [ go inBranch false dE, go inBranch false iE, go inBranch false vE, argBorrowOrGo inBranch a0 ])
    Just "Data_Array_ST_Partial_pokeImpl", [ iE, vE, a0 ] | inEff -> Just (mergeAll [ go inBranch false iE, go inBranch false vE, argBorrowOrGo inBranch a0 ])
    Just "Data_Array_ST_peekImpl", [ jE, nE, iE, a0 ] | inEff -> Just (mergeAll [ go inBranch false jE, go inBranch false nE, go inBranch false iE, argBorrowOrGo inBranch a0 ])
    _, _ -> Nothing
  checkInlineLoop inBranch fn argsArr = case inlineEffectLoopCall env.currentMod fn argsArr of
    Just (InlineForLoop false lo hi lpBody) -> Just $
      mergeAll
        [ go inBranch false lo
        , go inBranch false hi
        , case stripCodegenWrappers lpBody of
            NeutralExpr (Abs ps inner) ->
              let pNms = map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)
              in if Array.elem env.pSan pNms then okPure
                 else if Array.elem env.selfName pNms then failRes
                 else go inBranch true (stripEffectLambda inner)
            _ -> if not (Set.member env.pSan (freeVariables lpBody)) && not (Set.member env.selfName (freeVariables lpBody)) then okPure else failRes
        ]
    Just (InlineWhileLoop false cond lpBody) ->
      Just (mergeRes (go inBranch true (stripEffectLambda cond)) (go inBranch true (stripEffectLambda lpBody)))
    Just (InlineUntilLoop false cond) ->
      Just (go inBranch true (stripEffectLambda cond))
    Just (InlineForeachLoop false arr lpBody) -> Just $
      mergeRes (go inBranch false arr) $ case stripCodegenWrappers lpBody of
        NeutralExpr (Abs ps inner) ->
          let pNms = map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)
          in if Array.elem env.pSan pNms then okPure
             else if Array.elem env.selfName pNms then failRes
             else go inBranch true (stripEffectLambda inner)
        _ -> if not (Set.member env.pSan (freeVariables lpBody)) && not (Set.member env.selfName (freeVariables lpBody)) then okPure else failRes
    _ -> Nothing
  checkCall inBranch inEff fn argsArr =
    case (if inEff then checkInlineLoop inBranch fn argsArr else Nothing) of
      Just r -> r
      Nothing ->
        let cNm = calleeNameOf fn
            ar = Array.length argsArr
        in if inEff && cNm == Just env.selfName && ar == env.selfArity then
             mergeAll (Array.mapWithIndex (\idx a ->
               if idx == env.selfParamIdx then
                 if localVarName a == Just env.pSan then okBorrow else failRes
               else go inBranch false a
             ) argsArr)
           else case checkBuiltInBorrowCall inBranch inEff cNm argsArr of
             Just r -> r
             Nothing ->
               if Set.member env.pSan (freeVariables fn) || Set.member env.selfName (freeVariables fn) then failRes
               else
                 let allowBranchOwn = inBranch && not (maybe false isMutatingCallee cNm)
                 in mergeAll (Array.mapWithIndex (\idx a ->
                      if localVarName a == Just env.pSan then
                        if argAcceptedByCallee inEff cNm ar idx then okBorrow
                        else if allowBranchOwn then okPure
                        else failRes
                      else go inBranch false a
                    ) argsArr)
  go inBranch inEff e@(NeutralExpr syn') =
    if not (Set.member env.pSan (freeVariables e)) && not (Set.member env.selfName (freeVariables e)) then okPure
    else case matchFusedOptCall env.currentMod e of
      Just (OptArrayIndex arrE idxE) | localVarName arrE == Just env.pSan -> mergeRes okBorrow (go inBranch false idxE)
      _ -> case syn' of
        Typed _ inner -> go inBranch inEff inner
        Syn.TypeApp inner _ -> go inBranch inEff inner
        EffectDefer inner ->
          if inEff then go inBranch true inner else failRes
        UncurriedEffectAbs [] inner ->
          if inEff then go inBranch true inner else failRes
        EffectPure inner -> go inBranch false inner
        PrimEffect (EffectRefRead rE) ->
          if inEff then argBorrowOrGo inBranch rE else failRes
        PrimEffect (EffectRefWrite rE vE) ->
          if inEff then mergeRes (argBorrowOrGo inBranch rE) (go inBranch false vE) else failRes
        Accessor base (GetProp _) | localVarName base == Just env.pSan -> okBorrow
        Accessor base (GetIndex idx) | idx >= 0 && localVarName base == Just env.pSan -> okBorrow
        PrimOp (Op1 OpArrayLength a) | localVarName a == Just env.pSan -> okBorrow
        PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just env.pSan -> okBorrow
        PrimOp (Op2 OpArrayIndex arrE idxE) | localVarName arrE == Just env.pSan -> mergeRes okBorrow (go inBranch false idxE)
        Update _ _ -> failRes
        App fn args -> checkCall inBranch inEff fn (NonEmptyArray.toArray args)
        UncurriedApp fn args -> checkCall inBranch false fn args
        UncurriedEffectApp fn args -> checkCall inBranch inEff fn args
        Branch pairs def ->
          let pairRes = mergeAll (map (\(Pair c a) -> mergeRes (go inBranch false c) (go true inEff a)) (NonEmptyArray.toArray pairs))
          in mergeRes pairRes (go true inEff def)
        Local mbId lvl ->
          let nm = identOf mbId lvl
          in if nm /= env.pSan && nm /= env.selfName then okPure else failRes
        Let mbId lvl val body ->
          let lNm = identOf mbId lvl
              vr = go inBranch false val
          in if lNm == env.pSan || lNm == env.selfName then vr else mergeRes vr (go inBranch inEff body)
        EffectBind mbId lvl val cont ->
          let lNm = identOf mbId lvl
          in if not inEff then failRes
             else
               let vr = go inBranch true val
               in if lNm == env.pSan || lNm == env.selfName then vr else mergeRes vr (go inBranch true cont)
        Abs _ _ -> failRes
        UncurriedAbs _ _ -> failRes
        UncurriedEffectAbs _ _ -> failRes
        LetRec _ _ _ -> failRes
        _ -> mergeAll (map (go inBranch false) (exprChildren e))

-- | Compute `borrowedRefParams` for a set of direct-effect candidates using a
-- | multi-pass fixpoint (bottom-up across intra-module and cross-module calls).
computeEffBorrowedRefParams
  :: forall r
   . ValueEnums
  -> String
  -> Map String DirectEffFnInfo
  -> Map String STWorkerSpec
  -> Map String (Set Int)
  -> Array { identName :: String, argTypes :: Array ExprType, params :: Array String, body :: NeutralExpr | r }
  -> Map String (Set Int)
computeEffBorrowedRefParams valueEnums currentMod externalDirectEffs stWorkerSpecs valBorrowFns cands =
  let extMap = map (\info -> { arity: Array.length info.argTypes, borrowedRefParams: info.borrowedRefParams }) externalDirectEffs
      initLocal = Map.fromFoldable (map (\c -> Tuple c.identName Set.empty) cands)
      step localMap =
        let combined = Map.union
              (Map.fromFoldable (map (\c -> Tuple c.identName { arity: Array.length c.argTypes, borrowedRefParams: fromMaybe Set.empty (Map.lookup c.identName localMap) }) cands))
              extMap
        in Map.fromFoldable (map (\c ->
             let ar = Array.length c.params
                 eligible = Array.catMaybes (Array.mapWithIndex (\i (Tuple pSan pTy) ->
                   if pSan /= "_"
                     && codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType"
                     && Set.member pSan (freeVariables c.body)
                     && isBorrowedRefParamInEffBody
                          { currentMod
                          , selfName: c.identName
                          , selfArity: ar
                          , selfParamIdx: i
                          , pSan
                          , directEffBorrows: combined
                          , stWorkerSpecs
                          , valBorrowFns
                          }
                          c.body
                   then Just i
                   else Nothing
                 ) (Array.zip c.params c.argTypes))
             in Tuple c.identName (Set.fromFoldable eligible)
           ) cands)
      goFix depth cur =
        if depth <= 0 || Array.null cands then cur
        else
          let next = step cur
          in if next == cur then cur else goFix (depth - 1) next
  in goFix 6 initLocal

-- | Fixpoint refinement of `STWorkerSpec.borrowedRefParams` across a module's
-- | worker call graph, accepting `valBorrowFns` for non-exported workers while
-- | keeping exported workers ABI-identical to `computeModuleExportedSTWorkers`.
refineSTWorkersBorrowedRefParams
  :: forall r
   . ValueEnums
  -> String
  -> Set String
  -> Map String DirectEffFnInfo
  -> Map String (Set Int)
  -> Array { name :: String, params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr | r }
  -> Map String STWorkerSpec
  -> Map String STWorkerSpec
refineSTWorkersBorrowedRefParams valueEnums currentMod exportedNames directEffFns valBorrowFns effDecls specs0 =
  let directBorrows = map (\info -> { arity: Array.length info.argTypes, borrowedRefParams: info.borrowedRefParams }) directEffFns
      step specs =
        Array.foldl (\acc d ->
          case Map.lookup d.name acc of
            Nothing -> acc
            Just sp ->
              let stIdxSet = Set.fromFoldable (map _.paramIdx sp.stParams)
                  mbAdtIdx = map _.paramIdx sp.borrowedAdtParam
                  ar = Array.length d.params
                  vBor = if Set.member d.name exportedNames then Map.empty else valBorrowFns
                  eligible = Array.catMaybes (Array.mapWithIndex (\i (Tuple pSan pTy) ->
                    if pSan /= "_"
                      && not (Set.member i stIdxSet)
                      && mbAdtIdx /= Just i
                      && codegenExprTypeWithValueEnums valueEnums currentMod false pTy == "crate::UnknownType"
                      && Set.member pSan (freeVariables d.body)
                      && isBorrowedRefParamInEffBody
                           { currentMod
                           , selfName: d.name
                           , selfArity: ar
                           , selfParamIdx: i
                           , pSan
                           , directEffBorrows: directBorrows
                           , stWorkerSpecs: acc
                           , valBorrowFns: vBor
                           }
                           d.body
                    then Just i
                    else Nothing
                  ) (Array.zip d.params d.argTypes))
                  newSet = Set.union sp.borrowedRefParams (Set.fromFoldable eligible)
              in if newSet == sp.borrowedRefParams then acc
                 else Map.insert d.name (sp { borrowedRefParams = newSet }) acc
        ) specs effDecls
      goFix depth cur =
        if depth <= 0 || Array.null effDecls then cur
        else
          let next = step cur
          in if next == cur then cur else goFix (depth - 1) next
  in goFix 6 specs0

inferPureValBorrowParams
  :: ValueEnums
  -> String
  -> String
  -> Array String
  -> Array ExprType
  -> NeutralExpr
  -> Set Int
inferPureValBorrowParams valueEnums modNameStr identName params argTypes body =
  let arity = Array.length argTypes
  in Set.fromFoldable $ Array.mapMaybe (\i -> do
    pNm <- Array.index params i
    ty <- Array.index argTypes i
    let pSan = sanitizeIdent pNm
    if pSan == "_" || not (Set.member pSan (freeVariables body))
       || codegenExprTypeWithValueEnums valueEnums modNameStr false ty /= "crate::UnknownType"
    then Nothing
    else if isBorrowedRefParamInEffBody
      { currentMod: modNameStr
      , selfName: identName
      , selfArity: arity
      , selfParamIdx: i
      , pSan
      , directEffBorrows: Map.empty
      , stWorkerSpecs: Map.empty
      , valBorrowFns: Map.empty
      } body
    then Just i else Nothing
  ) (Array.range 0 (arity - 1))
