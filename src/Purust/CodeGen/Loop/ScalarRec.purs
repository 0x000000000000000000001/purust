-- | Scalar tail-rec record analysis, pure tail-rec recognition, LetRec abstraction extraction, and top-level beta application.
module Purust.CodeGen.Loop.ScalarRec
  ( analyzeScalarTailRecRecord
  , tailRecPureCall
  , extractLetRecAbs
  , betaApplyTopLetRec
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..), ProperName(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.Types (PureTailRecKind(..), ScalarFieldInfo)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, inlineLeadingJoins, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Analysis (isEffectOrSTType)
import Purust.CodeGen.Ir.Core (dedupArgs, directSelfCallsOnly, inferTypeExpr)

analyzeScalarTailRecRecord
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Boolean
  -> Maybe { fields :: Array ScalarFieldInfo, fieldMap :: Map.Map String ScalarFieldInfo, rewrittenBody :: NeutralExpr }
analyzeScalarTailRecRecord currentMod aritiesMap globalClassFields bound trParamName seed stepBody isEffect =
  case stripCodegenWrappers seed of
    NeutralExpr (Lit (LitRecord seedProps))
      | not (Array.null seedProps) && Array.length seedProps <= 16 ->
          let
            keys = map (\(Prop k _) -> k) seedProps
            distinct = Array.length (Array.nub keys) == Array.length keys
          in if not distinct then Nothing
             else
               let
                 scalarTyOf v = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound v) of
                   Int -> Int
                   Number -> Number
                   Boolean -> Boolean
                   Char -> Char
                   _ -> Any
                 fields = map (\(Prop k v) ->
                   { key: k
                   , varName: "__trf_" <> trParamName <> "_" <> sanitizeIdent k
                   , ty: scalarTyOf v
                   , initExpr: v
                   }) seedProps
                 fieldMap = Map.fromFoldable (map (\f -> Tuple f.key f) fields)
                 keySet = Set.fromFoldable keys
                 nameOf mbId lvl = case mbId of
                   Just (Ident n) -> sanitizeIdent n
                   Nothing -> "lvl_" <> show (unwrap lvl)

                 rewriteExpr :: NeutralExpr -> Maybe NeutralExpr
                 rewriteExpr e@(NeutralExpr syn)
                   | not (Set.member trParamName (freeVariables e)) = Just e
                   | otherwise = case syn of
                       Accessor base (GetProp k)
                         | localVarName base == Just trParamName ->
                             map (\f -> NeutralExpr (Local (Just (Ident f.varName)) (Level (-1)))) (Map.lookup k fieldMap)
                       Local mbId lvl
                         | nameOf mbId lvl == trParamName -> Nothing
                         | otherwise -> Just e
                       Typed ty inner -> case stripCodegenWrappers inner of
                         NeutralExpr (Accessor base (GetProp k))
                           | localVarName base == Just trParamName
                           , Just f <- Map.lookup k fieldMap
                           , unwrapType ty == Any && f.ty /= Any ->
                               Just (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) (Level (-1))))))
                         _ -> map (NeutralExpr <<< Typed ty) (rewriteExpr inner)
                       Syn.TypeApp inner t -> map (\i -> NeutralExpr (Syn.TypeApp i t)) (rewriteExpr inner)
                       Accessor base acc -> map (\b -> NeutralExpr (Accessor b acc)) (rewriteExpr base)
                       Update base props -> do
                         b' <- rewriteExpr base
                         ps' <- traverse (\(Prop k v) -> map (Prop k) (rewriteExpr v)) props
                         pure (NeutralExpr (Update b' ps'))
                       App fn args -> do
                         fn' <- rewriteExpr fn
                         args' <- traverse rewriteExpr args
                         pure (NeutralExpr (App fn' args'))
                       UncurriedApp fn args -> do
                         fn' <- rewriteExpr fn
                         args' <- traverse rewriteExpr args
                         pure (NeutralExpr (UncurriedApp fn' args'))
                       UncurriedEffectApp fn args -> do
                         fn' <- rewriteExpr fn
                         args' <- traverse rewriteExpr args
                         pure (NeutralExpr (UncurriedEffectApp fn' args'))
                       Branch bs def -> do
                         bs' <- traverse (\(Pair c b) -> Pair <$> rewriteExpr c <*> rewriteExpr b) bs
                         def' <- rewriteExpr def
                         pure (NeutralExpr (Branch bs' def'))
                       Let mbId lvl v b
                         | nameOf mbId lvl == trParamName -> Nothing
                         | otherwise -> NeutralExpr <$> (Let mbId lvl <$> rewriteExpr v <*> rewriteExpr b)
                       EffectBind mbId lvl v b
                         | nameOf mbId lvl == trParamName -> Nothing
                         | otherwise -> NeutralExpr <$> (EffectBind mbId lvl <$> rewriteExpr v <*> rewriteExpr b)
                       EffectPure v -> map (NeutralExpr <<< EffectPure) (rewriteExpr v)
                       EffectDefer v -> map (NeutralExpr <<< EffectDefer) (rewriteExpr v)
                       Abs ps b ->
                         if Array.any (\(Tuple m l) -> nameOf m l == trParamName) (NonEmptyArray.toArray ps) then Just e
                         else map (NeutralExpr <<< Abs ps) (rewriteExpr b)
                       PrimOp (Op1 op a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op a'))) (rewriteExpr a)
                       PrimOp (Op2 op a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> rewriteExpr a <*> rewriteExpr b
                       PrimEffect pe -> map (NeutralExpr <<< PrimEffect) (traverse rewriteExpr pe)
                       Lit (LitArray xs) -> map (NeutralExpr <<< Lit <<< LitArray) (traverse rewriteExpr xs)
                       Lit (LitRecord ps) -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (rewriteExpr v)) ps)
                       CtorSaturated q t tn cn fs ->
                         map (NeutralExpr <<< CtorSaturated q t tn cn) (traverse (\(Tuple nm v) -> map (Tuple nm) (rewriteExpr v)) fs)
                       _ -> Nothing

                 rewriteLoopNext :: NeutralExpr -> Maybe NeutralExpr
                 rewriteLoopNext nextExpr = case stripCodegenWrappers nextExpr of
                   NeutralExpr (Lit (LitRecord ps))
                     | Array.length ps == Array.length fields
                     , Array.all (\(Prop k _) -> Set.member k keySet) ps
                     , Array.length (Array.nub (map (\(Prop k _) -> k) ps)) == Array.length ps ->
                         map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (rewriteExpr v)) ps)
                   NeutralExpr (Update base ps)
                     | localVarName base == Just trParamName
                     , Array.all (\(Prop k _) -> Set.member k keySet) ps
                     , Array.length (Array.nub (map (\(Prop k _) -> k) ps)) == Array.length ps ->
                         map (NeutralExpr <<< Update base) (traverse (\(Prop k v) -> map (Prop k) (rewriteExpr v)) ps)
                   _ -> Nothing

                 rewriteStep :: NeutralExpr -> Maybe NeutralExpr
                 rewriteStep e = case stripCodegenWrappers e of
                   NeutralExpr (EffectDefer inner) | isEffect -> map (NeutralExpr <<< EffectDefer) (rewriteStep inner)
                   NeutralExpr (Branch bs def) -> do
                     bs' <- traverse (\(Pair c b) -> Pair <$> rewriteExpr c <*> rewriteStep b) bs
                     def' <- rewriteStep def
                     pure (NeutralExpr (Branch bs' def'))
                   NeutralExpr (Let mbId lvl v b)
                     | nameOf mbId lvl == trParamName -> Nothing
                     | isEffect
                     , NeutralExpr (EffectPure inner) <- stripCodegenWrappers b
                     , localVarName inner == Just (nameOf mbId lvl)
                     , not (Set.member (nameOf mbId lvl) (freeVariables v)) ->
                         rewriteStep (NeutralExpr (EffectPure v))
                     | not isEffect
                     , localVarName b == Just (nameOf mbId lvl)
                     , not (Set.member (nameOf mbId lvl) (freeVariables v)) ->
                         rewriteStep v
                     | otherwise -> NeutralExpr <$> (Let mbId lvl <$> rewriteExpr v <*> rewriteStep b)
                   NeutralExpr (EffectBind mbId lvl v b)
                     | isEffect
                     , nameOf mbId lvl /= trParamName ->
                         NeutralExpr <$> (EffectBind mbId lvl <$> rewriteExpr v <*> rewriteStep b)
                   NeutralExpr (Fail msg) -> Just (NeutralExpr (Fail msg))
                   NeutralExpr (EffectPure stepVal) | isEffect -> case stripCodegenWrappers stepVal of
                     NeutralExpr (CtorSaturated q t tn (Ident "Loop") [ Tuple fn nextExpr ]) -> do
                       next' <- rewriteLoopNext nextExpr
                       pure (NeutralExpr (EffectPure (NeutralExpr (CtorSaturated q t tn (Ident "Loop") [ Tuple fn next' ]))))
                     NeutralExpr (CtorSaturated q t tn (Ident "Done") [ Tuple fn doneExpr ]) -> do
                       done' <- rewriteExpr doneExpr
                       pure (NeutralExpr (EffectPure (NeutralExpr (CtorSaturated q t tn (Ident "Done") [ Tuple fn done' ]))))
                     _ -> Nothing
                   NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Left") [ Tuple fn errExpr ]) | not isEffect ->
                     map (\err' -> NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Left") [ Tuple fn err' ])) (rewriteExpr errExpr)
                   NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Right") [ Tuple fn stepVal ]) | not isEffect ->
                     case stripCodegenWrappers stepVal of
                       NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Loop") [ Tuple fn2 nextExpr ]) ->
                         map (\next' -> NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Right") [ Tuple fn (NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Loop") [ Tuple fn2 next' ])) ])) (rewriteLoopNext nextExpr)
                       NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Done") [ Tuple fn2 doneExpr ]) ->
                         map (\done' -> NeutralExpr (CtorSaturated q t (ProperName "Either") (Ident "Right") [ Tuple fn (NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Done") [ Tuple fn2 done' ])) ])) (rewriteExpr doneExpr)
                       _ -> Nothing
                   NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Nothing") []) | not isEffect ->
                     Just (NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Nothing") []))
                   NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Just") [ Tuple fn stepVal ]) | not isEffect ->
                     case stripCodegenWrappers stepVal of
                       NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Loop") [ Tuple fn2 nextExpr ]) ->
                         map (\next' -> NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Just") [ Tuple fn (NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Loop") [ Tuple fn2 next' ])) ])) (rewriteLoopNext nextExpr)
                       NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Done") [ Tuple fn2 doneExpr ]) ->
                         map (\done' -> NeutralExpr (CtorSaturated q t (ProperName "Maybe") (Ident "Just") [ Tuple fn (NeutralExpr (CtorSaturated q2 t2 tn2 (Ident "Done") [ Tuple fn2 done' ])) ])) (rewriteExpr doneExpr)
                       _ -> Nothing
                   _ -> Nothing
               in map (\rewrittenBody -> { fields, fieldMap, rewrittenBody }) (rewriteStep stepBody)
    _ -> Nothing

tailRecPureCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { kind :: PureTailRecKind, callback :: NeutralExpr, seed :: NeutralExpr }
tailRecPureCall currentMod fn args =
  let kindOf dict = case directCallName currentMod dict of
        Just "Control_Monad_Rec_Class_monadRecEither" -> Just TailRecEither
        Just "Control_Monad_Rec_Class_monadRecMaybe" -> Just TailRecMaybe
        _ -> Nothing
  in case stripCodegenWrappers fn, args of
    NeutralExpr (Accessor dict (GetProp "tailRecM")), [ callback, seed ]
      | Just kind <- kindOf dict -> Just { kind, callback, seed }
    _, [ dict, callback, seed ]
      | directCallName currentMod fn == Just "Control_Monad_Rec_Class_tailRecM"
      , Just kind <- kindOf dict -> Just { kind, callback, seed }
    _, _ -> Nothing

extractLetRecAbs :: ExprType -> NeutralExpr -> Maybe { params :: Array String, argTypes :: Array ExprType, retType :: ExprType, body :: NeutralExpr, isUncurried :: Boolean }
extractLetRecAbs valTy val =
  let
    isPureLambdaBind e = case stripCodegenWrappers e of
      NeutralExpr (Abs _ _) -> true
      NeutralExpr (UncurriedAbs _ _) -> true
      _ -> false
    peelLeadingLambdaLets acc e = case stripCodegenWrappers e of
      NeutralExpr (Let mbId lvl bindVal rest) | isPureLambdaBind bindVal ->
        let lName = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in peelLeadingLambdaLets (Array.snoc acc { mbId, lvl, bindVal, lName }) rest
      _ -> { lets: acc, inner: e }
    { lets, inner: coreVal } = peelLeadingLambdaLets [] val
    letNames = Set.fromFoldable (map _.lName lets)
    rewrapLets info =
      if Array.null lets then Just info
      else if Array.any (\p -> Set.member p letNames) info.params then Nothing
      else
        let wrappedBody = Array.foldr (\l acc -> NeutralExpr (Let l.mbId l.lvl l.bindVal acc)) info.body lets
        in Just (info { body = wrappedBody })
    allArgTypes = extractAllArgTypes valTy
    retType = extractFinalRetType valTy
    extracted = case stripCodegenWrappers coreVal of
      NeutralExpr (UncurriedAbs params body) | not (Array.null params) ->
        let pNames = map (\(Tuple mbId lvl) -> case mbId of
              Just (Ident x) -> sanitizeIdent x
              Nothing -> "lvl_" <> show (unwrap lvl)) params
            uArgTys = if Array.length allArgTypes == Array.length pNames then allArgTypes else map (\_ -> Any) pNames
            uRetTy = if Array.length allArgTypes == Array.length pNames then retType else Any
        in Just { params: pNames, argTypes: uArgTys, retType: uRetTy, body, isUncurried: true }
      _ ->
        if Array.length allArgTypes > 0 then
          case extractAbsParams (Array.length allArgTypes) coreVal of
            Just (Tuple params body) ->
              Just { params, argTypes: allArgTypes, retType, body, isUncurried: false }
            Nothing -> case stripCodegenWrappers coreVal of
              NeutralExpr (Abs params body) ->
                let pNames = map (\(Tuple mbId lvl) -> case mbId of
                      Just (Ident x) -> sanitizeIdent x
                      Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
                    pLen = Array.length pNames
                    pArgTys = Array.take pLen allArgTypes
                    remArgTys = Array.drop pLen allArgTypes
                    pRetTy = if Array.null remArgTys then retType else Func remArgTys retType
                in if pLen > 0 && Array.length pArgTys == pLen
                   then Just { params: pNames, argTypes: pArgTys, retType: pRetTy, body, isUncurried: false }
                   else Nothing
              _ -> Nothing
        else
          let findInnerAbs e = case e of
                NeutralExpr (Typed ty inner) -> case extractAllArgTypes ty of
                  ts | not (Array.null ts) ->
                    map (\(Tuple params body) -> { params, argTypes: ts, retType: extractFinalRetType ty, body, isUncurried: false })
                      (extractAbsParams (Array.length ts) inner)
                  _ -> findInnerAbs inner
                NeutralExpr (Syn.TypeApp inner _) -> findInnerAbs inner
                NeutralExpr (Abs params body) ->
                  let pNames = map (\(Tuple mbId lvl) -> case mbId of
                        Just (Ident x) -> sanitizeIdent x
                        Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
                  in Just { params: pNames, argTypes: map (\_ -> Any) pNames, retType: Any, body, isUncurried: false }
                _ -> Nothing
          in findInnerAbs coreVal
  in extracted >>= rewrapLets

betaApplyTopLetRec
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> ExprType
  -> Array String
  -> Array ExprType
  -> NeutralExpr
  -> Maybe NeutralExpr
betaApplyTopLetRec currentMod aritiesMap globalClassFields baseBound retType argNames remTypes body =
  let
    remLen = Array.length remTypes
    argExprs = Array.zipWith (\nm ty -> NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))) argNames remTypes
    isCheapBetaArg e = case stripCodegenWrappers e of
      NeutralExpr (Lit (LitInt _)) -> true
      NeutralExpr (Lit (LitNumber _)) -> true
      NeutralExpr (Lit (LitBoolean _)) -> true
      NeutralExpr (Lit (LitChar _)) -> true
      NeutralExpr (Lit (LitString _)) -> true
      NeutralExpr (Lit (LitArray xs)) -> Array.null xs
      NeutralExpr (Local _ _) -> true
      NeutralExpr (Var _) -> true
      NeutralExpr (CtorDef _ _ _ _) -> true
      NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.all (\(Tuple _ v) -> isCheapBetaArg v) fs
      NeutralExpr PrimUndefined -> true
      _ -> false
    tryDirectGroup lrLvl lrBinds lrBody =
      let bindsArr = NonEmptyArray.toArray lrBinds
          parsed = traverse (\(Tuple (Ident n) val) ->
            let nSan = sanitizeIdent n
                valTy = inferTypeExpr currentMod aritiesMap globalClassFields baseBound val
            in case extractLetRecAbs valTy val of
              Just lrInfo
                | arity <- Array.length lrInfo.argTypes
                , arity > 0 && arity <= maxNativeFunctionArity
                , not lrInfo.isUncurried
                , not (isEffectOrSTType lrInfo.retType) ->
                    Just { nSan, val, valTy, lrInfo, dedupedParams: dedupArgs lrInfo.params, innerExpr: inlineLeadingJoins lrInfo.body }
              _ -> Nothing
          ) bindsArr
      in case parsed of
        Nothing -> Nothing
        Just items ->
          let groupNamesSet = Set.fromFoldable (map _.nSan items)
              groupMap = Map.fromFoldable (map (\it -> Tuple it.nSan it.lrInfo) items)
              groupCapturesSet = Set.filter (\v -> not (Set.member v groupNamesSet) && not (Map.member v aritiesMap)) $
                Array.foldl (\acc it ->
                  Set.union acc (Set.difference (freeVariables it.val) (Set.union groupNamesSet (Set.fromFoldable it.dedupedParams)))
                ) Set.empty items
              nameOf' mbId l = case mbId of
                Just (Ident nm) -> sanitizeIdent nm
                Nothing -> "lvl_" <> show (unwrap l)
              noCapShadow shadowed node@(NeutralExpr syn')
                | Set.isEmpty groupCapturesSet = true
                | otherwise = case syn' of
                    Typed _ inner -> noCapShadow shadowed inner
                    Syn.TypeApp inner _ -> noCapShadow shadowed inner
                    EffectDefer inner -> noCapShadow shadowed inner
                    Local mbId l ->
                      let nm = nameOf' mbId l
                      in not (Set.member nm groupNamesSet) || Set.member nm shadowed || Set.isEmpty (Set.intersection groupCapturesSet shadowed)
                    Let mbId l v b ->
                      noCapShadow shadowed v && noCapShadow (Set.insert (nameOf' mbId l) shadowed) b
                    EffectBind mbId l v b ->
                      noCapShadow shadowed v && noCapShadow (Set.insert (nameOf' mbId l) shadowed) b
                    LetRec _ ibs ib ->
                      let ibArr = NonEmptyArray.toArray ibs
                          sh' = Set.union shadowed (Set.fromFoldable (map (\(Tuple (Ident bn) _) -> sanitizeIdent bn) ibArr))
                      in Array.all (\(Tuple _ bv) -> noCapShadow sh' bv) ibArr && noCapShadow sh' ib
                    Abs ps b ->
                      let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) (NonEmptyArray.toArray ps))
                      in noCapShadow (Set.union shadowed pSet) b
                    UncurriedAbs ps b ->
                      let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) ps)
                      in noCapShadow (Set.union shadowed pSet) b
                    UncurriedEffectAbs ps b ->
                      let pSet = Set.fromFoldable (map (\(Tuple m l) -> nameOf' m l) ps)
                      in noCapShadow (Set.union shadowed pSet) b
                    _ -> Array.all (noCapShadow shadowed) (exprChildren node)
              applyToGroupBody curBound e =
                let e' = inlineLeadingJoins e
                in case stripCodegenWrappers e' of
                  inner
                    | Just lrSan <- localVarName inner
                    , Just lrInfo <- Map.lookup lrSan groupMap
                    , Array.length lrInfo.argTypes == remLen ->
                        case NonEmptyArray.fromArray argExprs of
                          Just nea -> Just (NeutralExpr (App inner nea))
                          Nothing -> Just inner
                  NeutralExpr (App fn partialArgs)
                    | Just lrSan <- localVarName fn
                    , Just lrInfo <- Map.lookup lrSan groupMap
                    , partialArr <- NonEmptyArray.toArray partialArgs
                    , Array.length partialArr + remLen == Array.length lrInfo.argTypes
                    , Array.all isCheapBetaArg partialArr
                    , not (Array.any (\a -> not (Set.isEmpty (Set.intersection groupNamesSet (freeVariables a)))) partialArr) ->
                        map (\nea -> NeutralExpr (App fn nea)) (NonEmptyArray.fromArray (partialArr <> argExprs))
                  NeutralExpr (Let mbId lvl val inner)
                    | lName <- nameOf' mbId lvl
                    , not (Set.member lName groupNamesSet)
                    , not (Set.member lName groupCapturesSet)
                    , not (Array.elem lName argNames)
                    , isCheapBetaArg val
                    , Set.isEmpty (Set.intersection groupNamesSet (freeVariables val)) ->
                        let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                        in map (\b -> NeutralExpr (Let mbId lvl val b)) (applyToGroupBody (Map.insert lName vTy curBound) inner)
                  _ -> case extractAbsParams remLen e' of
                    Just (Tuple leafParams leafInner)
                      | not (Array.any (\p -> Set.member p groupNamesSet || Set.member p groupCapturesSet || Array.elem p argNames) leafParams) ->
                          let eTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound e'
                              leafArgTys = extractAllArgTypes eTy
                              typedArgs = Array.mapWithIndex (\i nm ->
                                let targetTy = fromMaybe (fromMaybe Any (Array.index remTypes i)) (Array.index leafArgTys i)
                                in NeutralExpr (Typed targetTy (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))
                              ) argNames
                              boundLeaf = Array.foldr (\(Tuple p argE) acc ->
                                if p == "_" then acc
                                else NeutralExpr (Let (Just (Ident p)) (Level (-1)) argE acc)
                              ) leafInner (Array.zip leafParams typedArgs)
                          in Just boundLeaf
                    _ -> Nothing
              groupBound = Array.foldl (\b it -> Map.insert it.nSan it.valTy b) baseBound items
          in if not (Array.all (\it -> noCapShadow (Set.fromFoldable it.dedupedParams) it.innerExpr) items) then Nothing
             else case applyToGroupBody groupBound lrBody of
               Just newBody | noCapShadow Set.empty newBody ->
                 Just (NeutralExpr (LetRec lrLvl lrBinds (NeutralExpr (Typed retType newBody))))
               _ -> Nothing
  in case stripCodegenWrappers body of
    NeutralExpr (LetRec lrLvl lrBinds lrBody) ->
      let singleRes = case NonEmptyArray.toArray lrBinds of
            [ Tuple (Ident lrName) lrVal ] ->
              let lrSan = sanitizeIdent lrName
                  lrValTy = inferTypeExpr currentMod aritiesMap globalClassFields baseBound lrVal
              in case extractLetRecAbs lrValTy lrVal of
                Just lrInfo
                  | lrArity <- Array.length lrInfo.argTypes
                  , Set.member lrSan (freeVariables lrVal)
                  , directSelfCallsOnly lrSan lrArity (inlineLeadingJoins lrInfo.body) ->
                      let applyToBody curBound e =
                            let e' = inlineLeadingJoins e
                            in case stripCodegenWrappers e' of
                              inner | localVarName inner == Just lrSan && lrArity == remLen ->
                                if lrInfo.isUncurried then Just (NeutralExpr (UncurriedApp inner argExprs))
                                else case NonEmptyArray.fromArray argExprs of
                                  Just nea -> Just (NeutralExpr (App inner nea))
                                  Nothing -> Just inner
                              NeutralExpr (App fn partialArgs)
                                | not lrInfo.isUncurried
                                , localVarName fn == Just lrSan
                                , partialArr <- NonEmptyArray.toArray partialArgs
                                , Array.length partialArr + remLen == lrArity
                                , not (Array.any (\a -> Set.member lrSan (freeVariables a)) partialArr) ->
                                    map (\nea -> NeutralExpr (App fn nea)) (NonEmptyArray.fromArray (partialArr <> argExprs))
                              NeutralExpr (Let mbId lvl val inner)
                                | lName <- case mbId of
                                    Just (Ident n) -> sanitizeIdent n
                                    Nothing -> "lvl_" <> show (unwrap lvl)
                                , lName /= lrSan
                                , not (Array.elem lName argNames)
                                , not (Set.member lrSan (freeVariables val)) ->
                                    let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                                    in map (\b -> NeutralExpr (Let mbId lvl val b)) (applyToBody (Map.insert lName vTy curBound) inner)
                              _ -> case extractAbsParams remLen e' of
                                Just (Tuple leafParams leafInner)
                                  | not (Array.any (\p -> p == lrSan || Array.elem p argNames) leafParams) ->
                                      let eTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound e'
                                          leafArgTys = extractAllArgTypes eTy
                                          typedArgs = Array.mapWithIndex (\i nm ->
                                            let targetTy = fromMaybe (fromMaybe Any (Array.index remTypes i)) (Array.index leafArgTys i)
                                            in NeutralExpr (Typed targetTy (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))
                                          ) argNames
                                          boundLeaf = Array.foldr (\(Tuple p argE) acc ->
                                            if p == "_" then acc
                                            else NeutralExpr (Let (Just (Ident p)) (Level (-1)) argE acc)
                                          ) leafInner (Array.zip leafParams typedArgs)
                                      in if directSelfCallsOnly lrSan lrArity (inlineLeadingJoins boundLeaf) then Just boundLeaf else Nothing
                                _ -> Nothing
                      in map (\newBody -> NeutralExpr (LetRec lrLvl lrBinds (NeutralExpr (Typed retType newBody))))
                           (applyToBody (Map.insert lrSan lrValTy baseBound) lrBody)
                _ -> Nothing
            _ -> Nothing
      in case singleRes of
        Just r -> Just r
        Nothing -> tryDirectGroup lrLvl lrBinds lrBody
    NeutralExpr (App fn partialArgs)
      | Just fnNm <- directCallName currentMod fn
      , Just fnTy <- Map.lookup fnNm aritiesMap
      , partialArr <- NonEmptyArray.toArray partialArgs
      , Array.length partialArr + Array.length remTypes == Array.length (extractAllArgTypes fnTy) ->
          map (\nea -> NeutralExpr (App fn nea)) (NonEmptyArray.fromArray (partialArr <> argExprs))
    _ -> Nothing

-- | Greatest-fixed-point analysis finding same-module and exported functions
-- | with read-only `String` parameters that can be passed by `&str` via a
-- | `pub fn <fn>__sborrow` companion (eliminating heap `String::clone`s across
-- | parsers, scanners, and cross-module helpers).
