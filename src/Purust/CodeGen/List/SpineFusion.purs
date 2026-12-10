-- | General tail-recursive ADT spine producer to StackListParam consumer fusion.
-- | Detects pure tail-recursive spine builders `f(..., acc) = if stop then acc else f(..., Ctor(acc, x))`
-- | and StackList-unwinding consumers `g(..., prog)` whose loop unwinds `Ctor(prev, x)` directly
-- | onto its `StackListParam`, fusing `g(..., f(..., base))` through a flat `Vec` with zero
-- | intermediate spine `Rc` allocations.
module Purust.CodeGen.List.SpineFusion
  ( analyzeSpineProducers
  , analyzeSpineConsumers
  , emitSpineCompanions
  , tryEmitSpineFusedCall
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorOrd(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Analysis (argLoopContext)
import Purust.CodeGen.Ir.Core (dedupArgs, inferTypeExpr, isStackMod)
import Purust.CodeGen.Ir.Simplify (simplifyCtorLets)
import Purust.CodeGen.List.Analysis (analyzeStackListParam, isListConsCtor)
import Purust.CodeGen.Loop.Analysis (extractLetRecAbs)
import Purust.CodeGen.TypeRepr (localIdentOf, boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, inlineLeadingJoins, localVarName, sanitizeIdent, stripCodegenWrappers)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, SpineConsumerInfo, SpineProducerInfo, StackAdtSpec)
import Purust.DataLayout (ValueEnums)

resolveMod :: String -> Maybe ModuleName -> String
resolveMod currentMod mbMod = case mbMod of
  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
  Nothing -> currentMod


matchSpineCtor :: String -> String -> NeutralExpr -> Maybe { adtMod :: String, adtType :: String, ctorName :: String, recFieldIdx :: Int, elemFieldIdx :: Int, elemExpr :: NeutralExpr }
matchSpineCtor currentMod accSan expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated (Qualified mbMod _) _ (ProperName tyNm) (Ident cNm) [ Tuple _ f0, Tuple _ f1 ]) ->
    let adtMod = resolveMod currentMod mbMod
        adtType = sanitizeIdent tyNm
        ctorName = sanitizeIdent cNm
    in if localVarName f0 == Just accSan && not (Set.member accSan (freeVariables f1)) then
         Just { adtMod, adtType, ctorName, recFieldIdx: 0, elemFieldIdx: 1, elemExpr: f1 }
       else if localVarName f1 == Just accSan && not (Set.member accSan (freeVariables f0)) then
         Just { adtMod, adtType, ctorName, recFieldIdx: 1, elemFieldIdx: 0, elemExpr: f0 }
       else Nothing
  _ -> Nothing

analyzeSpineProducers
  :: forall r
   . ValueEnums
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map String SpineProducerInfo
analyzeSpineProducers valueEnums modNameStr aritiesMap globalClassFields groups =
  Map.fromFoldable $ Array.concatMap (\g ->
    if not g.recursive then []
    else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          retType = extractFinalRetType fnTy
          retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
          arity = Array.length argTypes
          innerExpr = case expr of
            NeutralExpr (Typed _ i) -> i
            _ -> expr
      in if arity < 2 || String.indexOf (Pattern "std::rc::Rc<") retRepr /= Just 0 then Nothing
         else case extractAbsParams arity innerExpr of
           Nothing -> Nothing
           Just (Tuple params body) ->
             let deduped = dedupArgs params
                 sanParams = map sanitizeIdent deduped
                 bound0 = Map.fromFoldable (Array.zip sanParams argTypes)
                 tryAcc accIdx = do
                   accTy <- Array.index argTypes accIdx
                   accSan <- Array.index sanParams accIdx
                   guard (accSan /= "_" && codegenExprTypeWithValueEnums valueEnums modNameStr false accTy == retRepr)
                   let checkCall curBound fn args =
                         if directCallName modNameStr fn /= Just identName || Array.length args /= arity then Nothing
                         else do
                           let otherOk = Array.all (\(Tuple i a) -> i == accIdx || not (Set.member accSan (freeVariables a))) (Array.mapWithIndex Tuple args)
                           guard otherOk
                           accNext <- Array.index args accIdx
                           sc <- matchSpineCtor modNameStr accSan accNext
                           let elemTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound sc.elemExpr
                               elemRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false elemTy
                           pure [ { adtMod: sc.adtMod, adtType: sc.adtType, ctorName: sc.ctorName, recFieldIdx: sc.recFieldIdx, elemFieldIdx: sc.elemFieldIdx, elemTy, elemRepr } ]
                       checkBody curBound (NeutralExpr syn) = case syn of
                         Typed _ i -> checkBody curBound i
                         Syn.TypeApp i _ -> checkBody curBound i
                         Local mbId lvl -> if localIdentOf mbId lvl == accSan then Just [] else Nothing
                         Branch pairs def -> do
                           let pArr = NonEmptyArray.toArray pairs
                           guard (Array.all (\(Pair c _) -> not (Set.member accSan (freeVariables c))) pArr)
                           rs <- traverse (\(Pair _ b) -> checkBody curBound b) pArr
                           rd <- checkBody curBound def
                           pure (Array.concat rs <> rd)
                         Let mbId lvl v b -> do
                           guard (not (Set.member accSan (freeVariables v)))
                           let nm = localIdentOf mbId lvl
                           guard (nm /= accSan)
                           let vTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound v
                           checkBody (Map.insert nm vTy curBound) b
                         App fn args -> checkCall curBound fn (NonEmptyArray.toArray args)
                         UncurriedApp fn args -> checkCall curBound fn args
                         _ -> Nothing
                   steps <- checkBody bound0 body
                   first <- Array.head steps
                   guard (Array.all (\s -> s.adtMod == first.adtMod && s.adtType == first.adtType && s.ctorName == first.ctorName && s.recFieldIdx == first.recFieldIdx && s.elemRepr == first.elemRepr) steps)
                   pure $ Tuple identName
                     { fullName: identName
                     , adtMod: first.adtMod
                     , adtType: first.adtType
                     , ctorName: first.ctorName
                     , recFieldIdx: first.recFieldIdx
                     , elemFieldIdx: first.elemFieldIdx
                     , accIdx
                     , elemTy: first.elemTy
                     , elemRepr: first.elemRepr
                     }
             in Array.findMap tryAcc (Array.range 0 (arity - 1))
    ) g.bindings
  ) groups

sameSimpleLit :: NeutralExpr -> NeutralExpr -> Boolean
sameSimpleLit a b = case stripCodegenWrappers a, stripCodegenWrappers b of
  NeutralExpr (Lit (LitInt x)), NeutralExpr (Lit (LitInt y)) -> x == y
  NeutralExpr (Lit (LitBoolean x)), NeutralExpr (Lit (LitBoolean y)) -> x == y
  NeutralExpr (Lit (LitChar x)), NeutralExpr (Lit (LitChar y)) -> x == y
  NeutralExpr (Lit (LitNumber x)), NeutralExpr (Lit (LitNumber y)) -> x == y
  _, _ -> false

isNilStackCtor :: String -> StackAdtSpec -> NeutralExpr -> Boolean
isNilStackCtor currentMod spec expr =
  let nilSan = sanitizeIdent spec.nilCtorName
      tySan = sanitizeIdent spec.adtTypeName
  in case stripCodegenWrappers expr of
    NeutralExpr (CtorSaturated (Qualified mbMod _) _ (ProperName tyNm) (Ident cNm) []) ->
      isStackMod currentMod spec mbMod && sanitizeIdent tyNm == tySan && sanitizeIdent cNm == nilSan
    NeutralExpr (Var (Qualified mbMod (Ident cNm))) ->
      isStackMod currentMod spec mbMod && sanitizeIdent cNm == nilSan
    _ -> false

analyzeSpineConsumers
  :: forall r
   . ValueEnums
  -> String
  -> Map String StackAdtSpec
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map String SpineConsumerInfo
analyzeSpineConsumers valueEnums modNameStr localStackAdts aritiesMap globalClassFields groups =
  if Map.isEmpty localStackAdts then Map.empty
  else Map.fromFoldable $ Array.concatMap (\g ->
    if g.recursive then []
    else Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          arity = Array.length argTypes
          innerExpr = case expr of
            NeutralExpr (Typed _ i) -> i
            _ -> expr
      in if arity < 1 then Nothing
         else do
           Tuple params body <- extractAbsParams arity innerExpr
           let deduped = dedupArgs params
               sanParams = map sanitizeIdent deduped
               outerBound = Map.fromFoldable (Array.zip sanParams argTypes)
           case stripCodegenWrappers body of
             NeutralExpr (LetRec _ binds lrBody) -> case NonEmptyArray.toArray binds of
               [ Tuple (Ident lrRaw) lrVal ] -> do
                 let lrSan = sanitizeIdent lrRaw
                 guard (Set.member lrSan (freeVariables lrVal))
                 let lrValTy = inferTypeExpr modNameStr aritiesMap globalClassFields outerBound lrVal
                 lrInfo <- extractLetRecAbs lrValTy lrVal
                 let lrArity = Array.length lrInfo.argTypes
                     lrDeduped = dedupArgs lrInfo.params
                     lrSanParams = map sanitizeIdent lrDeduped
                     lrParamPairs = Array.zip lrDeduped lrInfo.argTypes
                     lrBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) outerBound lrParamPairs
                     lrInner = simplifyCtorLets 8 (inlineLeadingJoins lrInfo.body)
                 initArgs <- case stripCodegenWrappers lrBody of
                   NeutralExpr (App fn as) | localVarName fn == Just lrSan && NonEmptyArray.length as == lrArity ->
                     Just (NonEmptyArray.toArray as)
                   NeutralExpr (UncurriedApp fn as) | localVarName fn == Just lrSan && Array.length as == lrArity ->
                     Just as
                   _ -> Nothing
                 guard (Array.all (\a -> not (Set.member lrSan (freeVariables a))) initArgs)
                 sl <- analyzeStackListParam valueEnums modNameStr Map.empty Set.empty localStackAdts aritiesMap globalClassFields lrBound lrSan lrParamPairs lrInner
                 guard (isNothing sl.unboxedAdt)
                 slInit <- Array.index initArgs sl.paramIdx
                 guard (isNilStackCtor modNameStr sl.spec slInit)
                 -- Peel leading fast-entry branch (`if flag { fast } else { slow }`) when init flag is `false`.
                 let peelFastBranch e = case stripCodegenWrappers e of
                       NeutralExpr (Branch pairs fb)
                         | [ Pair cond _ ] <- NonEmptyArray.toArray pairs
                         , Just flgNm <- localVarName cond
                         , Just flgIdx <- Array.findIndex (_ == flgNm) lrSanParams
                         , Just flgInit <- Array.index initArgs flgIdx
                         , NeutralExpr (Lit (LitBoolean false)) <- stripCodegenWrappers flgInit ->
                             peelFastBranch fb
                       other -> other
                 -- Find consumer param `progIdx` passed directly to `loopProgIdx` and nowhere else.
                 let tryProg progIdx = do
                       progSan <- Array.index sanParams progIdx
                       progTy <- Array.index argTypes progIdx
                       let progRepr = codegenExprTypeWithValueEnums valueEnums modNameStr false progTy
                       guard (progSan /= "_" && String.indexOf (Pattern "std::rc::Rc<") progRepr == Just 0)
                       guard (not (Set.member progSan (freeVariables lrVal)))
                       loopProgIdx <- Array.findIndex (\a -> localVarName a == Just progSan) initArgs
                       guard (loopProgIdx /= sl.paramIdx)
                       guard (Array.all (\(Tuple i a) -> i == loopProgIdx || not (Set.member progSan (freeVariables a))) (Array.mapWithIndex Tuple initArgs))
                       loopProgSan <- Array.index lrSanParams loopProgIdx
                       case stripCodegenWrappers (peelFastBranch lrInner) of
                         NeutralExpr (Branch pairs _) ->
                           Array.findMap (\(Pair cond arm) ->
                             case stripCodegenWrappers cond of
                               NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbMod (Ident cNm))) target))
                                 | localVarName target == Just loopProgSan -> do
                                     let adtMod = resolveMod modNameStr mbMod
                                         ctorName = sanitizeIdent cNm
                                         matchField fEnv e = case stripCodegenWrappers e of
                                           NeutralExpr (Accessor base (GetCtorField (Qualified fMod _) _ (ProperName tyNm) (Ident fCn) _ fIdx))
                                             | localVarName base == Just loopProgSan
                                             , resolveMod modNameStr fMod == adtMod
                                             , sanitizeIdent fCn == ctorName ->
                                                 Just { adtType: sanitizeIdent tyNm, fIdx }
                                           _ -> localVarName e >>= \nm -> Map.lookup nm fEnv
                                         peelLets fEnv e = case stripCodegenWrappers e of
                                           NeutralExpr (Let mbId lvl v b) ->
                                             let nm = localIdentOf mbId lvl
                                             in case matchField fEnv v of
                                               Just fi -> peelLets (Map.insert nm fi fEnv) b
                                               Nothing -> Nothing
                                           other -> Just (Tuple fEnv other)
                                     Tuple fEnv callExpr <- peelLets Map.empty arm
                                     recArgs <- case stripCodegenWrappers callExpr of
                                       NeutralExpr (App fn as) | localVarName fn == Just lrSan && NonEmptyArray.length as == lrArity ->
                                         Just (NonEmptyArray.toArray as)
                                       NeutralExpr (UncurriedApp fn as) | localVarName fn == Just lrSan && Array.length as == lrArity ->
                                         Just as
                                       _ -> Nothing
                                     progNext <- Array.index recArgs loopProgIdx
                                     recF <- matchField fEnv progNext
                                     guard (recF.fIdx == 0 || recF.fIdx == 1)
                                     slNext <- Array.index recArgs sl.paramIdx
                                     Tuple pushedE tailE <- isListConsCtor modNameStr sl.spec slNext
                                     guard (localVarName tailE == Just sl.paramName)
                                     elemF <- matchField fEnv pushedE
                                     guard (elemF.adtType == recF.adtType && elemF.fIdx == 1 - recF.fIdx)
                                     let othersOk = Array.all (\k ->
                                           if k == loopProgIdx || k == sl.paramIdx then true
                                           else case Array.index recArgs k, Array.index lrSanParams k, Array.index initArgs k of
                                             Just rArg, Just pNm, Just iArg ->
                                               localVarName rArg == Just pNm || sameSimpleLit rArg iArg
                                             _, _, _ -> false
                                         ) (Array.range 0 (lrArity - 1))
                                     guard othersOk
                                     pure $ Tuple identName
                                       { fullName: identName
                                       , progIdx
                                       , adtMod
                                       , adtType: recF.adtType
                                       , ctorName
                                       , recFieldIdx: recF.fIdx
                                       , elemFieldIdx: elemF.fIdx
                                       , elemRepr: sl.spec.payloadRepr
                                       , slParamName: sl.paramName
                                       }
                               _ -> Nothing
                           ) (NonEmptyArray.toArray pairs)
                         _ -> Nothing
                 Array.findMap tryProg (Array.range 0 (arity - 1))
               _ -> Nothing
             _ -> Nothing
    ) g.bindings
  ) groups

-- | Detect simple counted upper bound `(hi - i).max(0) as usize` for `Vec::with_capacity`.
detectSpineCapacityExpr :: String -> Array String -> NeutralExpr -> Maybe String
detectSpineCapacityExpr accSan nonAccParams body =
  case stripCodegenWrappers body of
    NeutralExpr (Branch pairs def)
      | [ Pair cond arm ] <- NonEmptyArray.toArray pairs
      , localVarName arm == Just accSan ->
          case stripCodegenWrappers cond of
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpGte) a b))
              | Just iNm <- localVarName a
              , Just hiNm <- localVarName b
              , Array.elem iNm nonAccParams
              , Array.elem hiNm nonAccParams ->
                  Just ("((" <> hiNm <> ").saturating_sub(" <> iNm <> ").max(0) as usize)")
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpGt) a b))
              | Just iNm <- localVarName a
              , Just hiNm <- localVarName b
              , Array.elem iNm nonAccParams
              , Array.elem hiNm nonAccParams ->
                  Just ("(((" <> hiNm <> ").saturating_sub(" <> iNm <> ").saturating_add(1)).max(0) as usize)")
            _ -> Nothing
      | [ Pair cond _ ] <- NonEmptyArray.toArray pairs
      , localVarName def == Just accSan ->
          case stripCodegenWrappers cond of
            NeutralExpr (PrimOp (Op2 (OpIntOrd OpLt) a b))
              | Just iNm <- localVarName a
              , Just hiNm <- localVarName b
              , Array.elem iNm nonAccParams
              , Array.elem hiNm nonAccParams ->
                  Just ("((" <> hiNm <> ").saturating_sub(" <> iNm <> ").max(0) as usize)")
            _ -> Nothing
    _ -> Nothing

emitSpineCompanions
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Array String
  -> Array (Tuple String ExprType)
  -> ExprType
  -> NeutralExpr
  -> String
emitSpineCompanions emitExpr renames valueEnums modNameStr allZeroArity reuseContext aritiesMap globalClassFields bound identName deduped paramPairs retType body =
  let
    prodComp = case Map.lookup identName reuseContext.spineProducers of
      Nothing -> ""
      Just sp ->
        let accSan = sanitizeIdent (fromMaybe "_" (Array.index deduped sp.accIdx))
            nonAccPairs = Array.mapMaybe (\(Tuple i p) -> if i == sp.accIdx then Nothing else Just p) (Array.mapWithIndex Tuple paramPairs)
            nonAccSans = map (\(Tuple p _) -> sanitizeIdent p) nonAccPairs
            pCode = String.joinWith ", " $ map (\(Tuple p ty) ->
              let ps = sanitizeIdent p
              in (if ps == "_" then "" else "mut ") <> ps <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
            ) nonAccPairs
            capInit = case detectSpineCapacityExpr accSan nonAccSans body of
              Just capE -> "std::vec::Vec::with_capacity(" <> capE <> ")"
              Nothing -> "std::vec::Vec::new()"
            emitNode curBound curAlive (NeutralExpr syn) = case syn of
              Typed _ i -> emitNode curBound curAlive i
              Syn.TypeApp i _ -> emitNode curBound curAlive i
              Local mbId lvl | localIdentOf mbId lvl == accSan -> "__purust_sp_out"
              Branch pairs def ->
                let pArr = NonEmptyArray.toArray pairs
                    armCode = Array.mapWithIndex (\idx (Pair c b) ->
                      let bFree = freeVariables b
                          cAlive = Set.union curAlive bFree
                          cRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound cAlive false c
                          cTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound c
                          cCode = boxUnbox renames valueEnums globalClassFields modNameStr Boolean cTy cRaw
                          bCode = emitNode curBound curAlive b
                      in (if idx == 0 then "if " else " else if ") <> cCode <> " {\n        " <> bCode <> "\n    }"
                    ) pArr
                    dCode = emitNode curBound curAlive def
                in String.joinWith "" armCode <> " else {\n        " <> dCode <> "\n    }"
              Let mbId lvl v b ->
                let nm = localIdentOf mbId lvl
                    bFree = Set.delete nm (freeVariables b)
                    vRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive bFree) false v
                    vTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound v
                    bCode = emitNode (Map.insert nm vTy curBound) curAlive b
                in "{\n        let mut " <> nm <> " = " <> vRaw <> ";\n        " <> bCode <> "\n    }"
              App _ args -> emitCall curBound curAlive (NonEmptyArray.toArray args)
              UncurriedApp _ args -> emitCall curBound curAlive args
              _ -> "__purust_sp_out"
            emitCall curBound curAlive args =
              case Array.index args sp.accIdx >>= matchSpineCtor modNameStr accSan of
                Nothing -> "__purust_sp_out"
                Just sc ->
                  let otherArgs = Array.mapMaybe (\(Tuple i a) -> if i == sp.accIdx then Nothing else Just a) (Array.mapWithIndex Tuple args)
                      elemFree = freeVariables sc.elemExpr
                      otherFrees = map freeVariables otherArgs
                      argTempLines = Array.mapWithIndex (\i (Tuple a (Tuple p ty)) ->
                        let sub = Array.foldl Set.union elemFree (Array.drop (i + 1) otherFrees)
                            aAlive = Set.union curAlive sub
                            aRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aAlive false a
                            aTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound a
                            aCode = boxUnbox renames valueEnums globalClassFields modNameStr ty aTy aRaw
                            pSan = sanitizeIdent p
                        in if localVarName a == Just pSan then ""
                           else "let _sp_t_" <> show i <> " = " <> aCode <> "; "
                      ) (Array.zip otherArgs nonAccPairs)
                      eRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false sc.elemExpr
                      eTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound sc.elemExpr
                      eCode = boxUnbox renames valueEnums globalClassFields modNameStr sp.elemTy eTy eRaw
                      assignLines = Array.mapWithIndex (\i (Tuple a (Tuple p _)) ->
                        let pSan = sanitizeIdent p
                        in if localVarName a == Just pSan then ""
                           else pSan <> " = _sp_t_" <> show i <> "; "
                      ) (Array.zip otherArgs nonAccPairs)
                  in "{ " <> String.joinWith "" argTempLines <> "__purust_sp_out.push(" <> eCode <> "); " <> String.joinWith "" assignLines <> "continue; }"
            loopBody = emitNode bound Set.empty body
        in "#[inline]\nfn " <> identName <> "__into_spine(" <> pCode <> ") -> std::vec::Vec<" <> sp.elemRepr <> "> {\n"
           <> "    let mut __purust_sp_out: std::vec::Vec<" <> sp.elemRepr <> "> = " <> capInit <> ";\n"
           <> "    loop {\n        break " <> loopBody <> ";\n    }\n}\n\n"
    consComp = case Map.lookup identName reuseContext.spineConsumers of
      Nothing -> ""
      Just sc ->
        let pCode = String.joinWith ", " $ map (\(Tuple p ty) ->
              let ps = sanitizeIdent p
              in (if ps == "_" then "" else "mut ") <> ps <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty
            ) paramPairs
            fullParams = if pCode == "" then "mut __purust_sp_init: std::vec::Vec<" <> sc.elemRepr <> ">"
                         else pCode <> ", mut __purust_sp_init: std::vec::Vec<" <> sc.elemRepr <> ">"
            scCtx = reuseContext { spineInitVec = Just { slParamName: sc.slParamName, vecVar: "__purust_sp_init", elemRepr: sc.elemRepr } }
            rawBody = emitExpr renames valueEnums modNameStr allZeroArity scCtx Nothing aritiesMap globalClassFields bound Set.empty false body
            bodyTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound body
            bodyCode = boxUnbox renames valueEnums globalClassFields modNameStr retType bodyTy rawBody
            retStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
        in "#[inline]\nfn " <> identName <> "__with_spine(" <> fullParams <> ")" <> (if retStr == "" then "" else " -> " <> retStr) <> " {\n" <> bodyCode <> "\n}\n\n"
  in prodComp <> consComp

tryEmitSpineFusedCall
  :: EmitExprFn
  -> Map String String
  -> ValueEnums
  -> String
  -> Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> Set String
  -> ExprType
  -> String
  -> ExprType
  -> Array NeutralExpr
  -> Array String
  -> Array (Set String)
  -> Maybe String
tryEmitSpineFusedCall emitExpr renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fullName fnTy argsArray boxedArgs argsFree = do
  sc <- Map.lookup fullName reuseContext.spineConsumers
  progArg <- Array.index argsArray sc.progIdx
  Tuple prodName prodArgs <- case stripCodegenWrappers progArg of
    NeutralExpr (App pFn pAs) -> (\nm -> Tuple nm (NonEmptyArray.toArray pAs)) <$> directCallName modNameStr pFn
    NeutralExpr (UncurriedApp pFn pAs) -> (\nm -> Tuple nm pAs) <$> directCallName modNameStr pFn
    _ -> Nothing
  sp <- Map.lookup prodName reuseContext.spineProducers
  guard (sp.adtMod == sc.adtMod && sp.adtType == sc.adtType && sp.ctorName == sc.ctorName && sp.recFieldIdx == sc.recFieldIdx && sp.elemRepr == sc.elemRepr)
  let prodFnTy = fromMaybe Any (Map.lookup prodName aritiesMap)
      prodArgTys = extractAllArgTypes prodFnTy
  guard (Array.length prodArgs == Array.length prodArgTys)
  baseArg <- Array.index prodArgs sp.accIdx
  let consArgTys = extractAllArgTypes fnTy
      progExpectedTy = fromMaybe Any (Array.index consArgTys sc.progIdx)
      otherProdPairs = Array.mapMaybe (\(Tuple i (Tuple a t)) -> if i == sp.accIdx then Nothing else Just (Tuple a t)) (Array.mapWithIndex Tuple (Array.zip prodArgs prodArgTys))
      afterProgAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (sc.progIdx + 1) argsFree))
      baseFree = freeVariables baseArg
      otherProdFrees = map (\(Tuple a _) -> freeVariables a) otherProdPairs
      prodArgCodes = Array.mapWithIndex (\i (Tuple a t) ->
        let sub = Array.foldl Set.union (Set.union afterProgAlive baseFree) (Array.drop (i + 1) otherProdFrees)
            aRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound sub false a
            aTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound a
        in boxUnbox renames valueEnums globalClassFields modNameStr t aTy aRaw
      ) otherProdPairs
      baseRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound afterProgAlive false baseArg
      baseTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound baseArg
      baseCode = boxUnbox renames valueEnums globalClassFields modNameStr progExpectedTy baseTy baseRaw
      consCallArgs = Array.mapWithIndex (\i bArg -> if i == sc.progIdx then baseCode else bArg) boxedArgs
      fusedRaw = "{ let mut __purust_sp_v = " <> prodName <> "__into_spine(" <> String.joinWith ", " prodArgCodes <> "); __purust_sp_v.reverse(); " <> fullName <> "__with_spine(" <> String.joinWith ", " (Array.snoc consCallArgs "__purust_sp_v") <> ") }"
  pure (boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) fusedRaw)
