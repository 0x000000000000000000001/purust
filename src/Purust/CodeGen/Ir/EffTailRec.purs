-- | Effect type checks, small direct-effect call expansion, and `tailRecM` callback extraction.
module Purust.CodeGen.Ir.EffTailRec
  ( module ExportEffInlineLets
  , stripEffectLambda
  , isEffectType
  , isEffectOrSTType
  , expandSmallDirectEffCalls
  , InlineEffectLetRecInfo
  , matchInlineEffectLetRec
  , extractSelfCallArgsEff
  , onlyTailSelfCallsEff
  , mergePayload
  , evalEffectCode
  , extractTailRecCallback
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (inferTypeExpr, isSTType, substLocalVar)
import Purust.CodeGen.Ir.EffInlineLets (inlineLocalNonEscapingEffectLets, stripEffectWrappers, tailRecEffectCall) as ExportEffInlineLets
import Purust.CodeGen.Ir.EffInlineLets (isGuaranteedEffValBody, stripEffectWrappers)
import Purust.CodeGen.TypeRepr (boundNames, directCallName, exprChildren, extractAllArgTypes, extractFinalRetType, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (DirectEffFnInfo, PayloadGuess(..))

stripEffectLambda :: NeutralExpr -> NeutralExpr
stripEffectLambda e@(NeutralExpr syntax) = case syntax of
  EffectDefer inner -> stripEffectLambda inner
  Abs _ inner -> stripEffectLambda inner
  UncurriedEffectAbs _ inner -> stripEffectLambda inner
  Let ident l v innerBody -> NeutralExpr (Let ident l v (stripEffectLambda innerBody))
  LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripEffectLambda innerBody))
  Typed ty inner -> NeutralExpr (Typed ty (stripEffectLambda inner))
  _ -> e

isEffectType :: ExprType -> Boolean
isEffectType ty = case unwrapType ty of
  ADT _ [ "Effect", "Effect" ] _ -> true
  _ -> false

isEffectOrSTType :: ExprType -> Boolean
isEffectOrSTType ty = isSTType ty || isEffectType ty

expandSmallDirectEffCalls
  :: String
  -> Map.Map String DirectEffFnInfo
  -> NeutralExpr
  -> NeutralExpr
expandSmallDirectEffCalls currentMod effFns =
  let
    hasInlinable = Array.any (isJust <<< _.inlineSpec) (Array.fromFoldable (Map.values effFns))
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    freshenBinders tag renameMap e@(NeutralExpr syn) = case syn of
      Local mbId lvl ->
        let nm = identOf mbId lvl
        in case Map.lookup nm renameMap of
          Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-970)))
          Nothing -> e
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = "__eff_in_" <> tag <> "_" <> nm
            v' = freshenBinders tag renameMap v
            b' = freshenBinders tag (Map.insert nm fresh renameMap) b
        in NeutralExpr (Let (Just (Ident fresh)) (Level (-970)) v' b')
      EffectBind mbId lvl v b ->
        let nm = identOf mbId lvl
            fresh = "__eff_in_" <> tag <> "_" <> nm
            v' = freshenBinders tag renameMap v
            b' = freshenBinders tag (Map.insert nm fresh renameMap) b
        in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-970)) v' b')
      _ -> NeutralExpr (map (freshenBinders tag renameMap) syn)
    bindEffFlat mbId lvl val cont = case stripCodegenWrappers val of
      NeutralExpr (EffectDefer inner) -> bindEffFlat mbId lvl inner cont
      NeutralExpr (EffectPure pureVal) -> NeutralExpr (Let mbId lvl pureVal cont)
      NeutralExpr (EffectBind iMbId iLvl iVal iCont) ->
        NeutralExpr (EffectBind iMbId iLvl iVal (bindEffFlat mbId lvl iCont cont))
      NeutralExpr (Let lMbId lLvl lVal lBody) ->
        NeutralExpr (Let lMbId lLvl lVal (bindEffFlat mbId lvl lBody cont))
      _ -> NeutralExpr (EffectBind mbId lvl val cont)
    inlineCall tag fn argsArr = do
      nm <- directCallName currentMod fn
      info <- Map.lookup nm effFns
      spec <- info.inlineSpec
      if Array.length argsArr /= Array.length spec.params then Nothing
      else
        let freshParams = Array.mapWithIndex (\i p -> Tuple p ("__eff_p_" <> tag <> "_" <> show i)) spec.params
            initRename = Map.fromFoldable freshParams
            freshBody = freshenBinders tag initRename spec.body
            countLocalUses target = goCnt
              where
              goCnt e@(NeutralExpr syn) = case syn of
                Local mbId lvl -> if identOf mbId lvl == target then 1 else 0
                Let mbId lvl v b -> goCnt v + (if identOf mbId lvl == target then 0 else goCnt b)
                EffectBind mbId lvl v b -> goCnt v + (if identOf mbId lvl == target then 0 else goCnt b)
                _ -> Array.foldl (\s ch -> s + goCnt ch) 0 (exprChildren e)
            applyParam (Tuple i (Tuple (Tuple _ fp) argE)) acc =
              case stripCodegenWrappers argE of
                NeutralExpr (Local _ _) -> substLocalVar fp argE acc
                NeutralExpr (Lit (LitInt _)) -> substLocalVar fp argE acc
                NeutralExpr (Lit (LitNumber _)) -> substLocalVar fp argE acc
                NeutralExpr (Lit (LitBoolean _)) -> substLocalVar fp argE acc
                NeutralExpr (Lit (LitChar _)) -> substLocalVar fp argE acc
                NeutralExpr (Accessor base (GetProp _))
                  | Just bNm <- localVarName base
                  , countLocalUses fp acc <= 1
                  , not (Set.member bNm (boundNames acc)) ->
                      substLocalVar fp argE acc
                _ ->
                  let argNm = "__eff_arg_" <> tag <> "_" <> show i
                      argLocal = NeutralExpr (Local (Just (Ident argNm)) (Level (-975)))
                  in NeutralExpr (Let (Just (Ident argNm)) (Level (-975)) argE (substLocalVar fp argLocal acc))
            substituted = Array.foldr applyParam freshBody (Array.mapWithIndex Tuple (Array.zip freshParams argsArr))
        in Just substituted
    inlineEffBindTarget bName repl = goT
      where
      replFvs = freeVariables repl
      goT e@(NeutralExpr syn) =
        if not (Set.member bName (freeVariables e)) then Just { count: 0, expr: e }
        else case syn of
          Typed ty inner -> map (\r -> r { expr = NeutralExpr (Typed ty r.expr) }) (goT inner)
          Syn.TypeApp inner t -> map (\r -> r { expr = NeutralExpr (Syn.TypeApp r.expr t) }) (goT inner)
          EffectDefer inner -> map (\r -> r { expr = NeutralExpr (EffectDefer r.expr) }) (goT inner)
          EffectBind ebMbId ebLvl ebVal ebCont ->
            let ebNm = identOf ebMbId ebLvl
            in if localVarName (stripEffectWrappers ebVal) == Just bName && not (Set.member bName (freeVariables ebCont)) then
                 Just { count: 1, expr: bindEffFlat ebMbId ebLvl repl ebCont }
               else do
                 rv <- goT ebVal
                 if ebNm == bName then Just { count: rv.count, expr: NeutralExpr (EffectBind ebMbId ebLvl rv.expr ebCont) }
                 else do
                   guard (not (Set.member ebNm replFvs && Set.member bName (freeVariables ebCont)))
                   rc <- goT ebCont
                   guard (rv.count + rc.count <= 1)
                   Just { count: rv.count + rc.count, expr: NeutralExpr (EffectBind ebMbId ebLvl rv.expr rc.expr) }
          Let lMbId lLvl lVal lBody ->
            let lNm = identOf lMbId lLvl
            in if Set.member bName (freeVariables lVal) then Nothing
               else if lNm == bName then Just { count: 0, expr: e }
               else do
                 guard (not (Set.member lNm replFvs))
                 rb <- goT lBody
                 Just { count: rb.count, expr: NeutralExpr (Let lMbId lLvl lVal rb.expr) }
          Branch bs def -> do
            guard (not (Array.any (\(Pair c _) -> Set.member bName (freeVariables c)) (NonEmptyArray.toArray bs)))
            rbs <- traverse (\(Pair c b) -> map (\r -> { c, r }) (goT b)) bs
            rd <- goT def
            let total = rd.count + Array.foldl (\s x -> s + x.r.count) 0 (NonEmptyArray.toArray rbs)
            guard (total <= 1)
            Just { count: total, expr: NeutralExpr (Branch (map (\x -> Pair x.c x.r.expr) rbs) rd.expr) }
          _ -> Nothing
    go depth tag e@(NeutralExpr syn)
      | depth >= 2 = e
      | otherwise = case syn of
          Let mbId lvl val body ->
            let bName = identOf mbId lvl
            in case stripCodegenWrappers val of
              NeutralExpr (App fn args) ->
                let args' = Array.mapWithIndex (\i a -> go depth (tag <> "a" <> show i) a) (NonEmptyArray.toArray args)
                in case inlineCall (tag <> "l") fn args' of
                  Just inl ->
                    let inlExp = go (depth + 1) (tag <> "i") inl
                    in case stripEffectWrappers body of
                      NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
                        | localVarName (stripEffectWrappers ebVal) == Just bName
                        , not (Set.member bName (freeVariables ebCont)) ->
                            bindEffFlat ebMbId ebLvl inlExp (go depth (tag <> "c") ebCont)
                      _ | localVarName body == Just bName -> inlExp
                      _ -> case inlineEffBindTarget bName inlExp body of
                        Just r | r.count == 1 -> go depth (tag <> "b") r.expr
                        _ -> NeutralExpr (Let mbId lvl (go depth (tag <> "v") val) (go depth (tag <> "b") body))
                  Nothing -> NeutralExpr (Let mbId lvl (go depth (tag <> "v") val) (go depth (tag <> "b") body))
              _ -> NeutralExpr (Let mbId lvl (go depth (tag <> "v") val) (go depth (tag <> "b") body))
          EffectBind mbId lvl val cont ->
            let cont' = go depth (tag <> "c") cont
            in case stripCodegenWrappers val of
              NeutralExpr (App fn args) ->
                let args' = Array.mapWithIndex (\i a -> go depth (tag <> "a" <> show i) a) (NonEmptyArray.toArray args)
                in case inlineCall (tag <> "e") fn args' of
                  Just inl -> bindEffFlat mbId lvl (go (depth + 1) (tag <> "i") inl) cont'
                  Nothing -> NeutralExpr (EffectBind mbId lvl (go depth (tag <> "v") val) cont')
              _ -> NeutralExpr (EffectBind mbId lvl (go depth (tag <> "v") val) cont')
          App fn args ->
            let args' = Array.mapWithIndex (\i a -> go depth (tag <> "a" <> show i) a) (NonEmptyArray.toArray args)
            in case inlineCall (tag <> "x") fn args' of
              Just inl -> go (depth + 1) (tag <> "i") inl
              Nothing -> NeutralExpr (App (go depth (tag <> "f") fn) (NonEmptyArray.mapWithIndex (\i a -> go depth (tag <> "p" <> show i) a) args))
          Branch bs def ->
            NeutralExpr (Branch (NonEmptyArray.mapWithIndex (\i (Pair c b) -> Pair (go depth (tag <> "g" <> show i) c) (go depth (tag <> "r" <> show i) b)) bs) (go depth (tag <> "d") def))
          Typed ty inner -> NeutralExpr (Typed ty (go depth tag inner))
          Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (go depth tag inner) t)
          EffectDefer inner -> NeutralExpr (EffectDefer (go depth tag inner))
          _ -> e
  in if hasInlinable then go 0 "0" else identity


type InlineEffectLetRecInfo =
  { name :: String
  , params :: Array String
  , argTypes :: Array ExprType
  , retType :: ExprType
  , rhsBody :: NeutralExpr
  , val :: NeutralExpr
  }

extractSelfCallArgsEff :: String -> Int -> NeutralExpr -> Maybe (Array NeutralExpr)
extractSelfCallArgsEff target arity expr =
  let
    peel e = case stripCodegenWrappers e of
      NeutralExpr (App fn args) ->
        let inner = peel fn
        in { head: inner.head, args: inner.args <> NonEmptyArray.toArray args }
      NeutralExpr (UncurriedApp fn args) ->
        { head: fn, args }
      other -> { head: other, args: [] }
    pa = peel expr
  in if localVarName pa.head == Just target && Array.length pa.args == arity then
       Just pa.args
     else Nothing

onlyTailSelfCallsEff :: String -> Int -> NeutralExpr -> Boolean
onlyTailSelfCallsEff target arity root = go true root && hasTail root
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  go inTail e@(NeutralExpr syn) = case extractSelfCallArgsEff target arity e of
    Just callArgs -> inTail && Array.all (go false) callArgs
    Nothing -> case syn of
      Typed _ inner -> go inTail inner
      Syn.TypeApp inner _ -> go inTail inner
      EffectDefer inner -> go inTail inner
      UncurriedEffectAbs [] inner -> go inTail inner
      Let mbId lvl v b ->
        go false v && (identOf mbId lvl == target || go inTail b)
      EffectBind mbId lvl v b ->
        go false v && (identOf mbId lvl == target || go inTail b)
      Branch bs fb ->
        Array.all (\(Pair c a) -> go false c && go inTail a) (NonEmptyArray.toArray bs)
          && go inTail fb
      Local mbId lvl -> identOf mbId lvl /= target
      _ -> Array.all (go false) (exprChildren e)
  hasTail e@(NeutralExpr syn) = case extractSelfCallArgsEff target arity e of
    Just _ -> true
    Nothing -> case syn of
      Typed _ inner -> hasTail inner
      Syn.TypeApp inner _ -> hasTail inner
      EffectDefer inner -> hasTail inner
      UncurriedEffectAbs [] inner -> hasTail inner
      Let mbId lvl _ b -> identOf mbId lvl /= target && hasTail b
      EffectBind mbId lvl _ b -> identOf mbId lvl /= target && hasTail b
      Branch bs fb -> hasTail fb || Array.any (\(Pair _ a) -> hasTail a) (NonEmptyArray.toArray bs)
      _ -> false

-- | Match a singleton self-tail-recursive `LetRec` inside an `ST`/`Effect` block
-- | whose body only invokes the binding directly (without escaping), allowing
-- | inline `loop` emission in the enclosing scope with full access to local
-- | `STArray`/`STRef` stack variables.
matchInlineEffectLetRec :: String -> ExprType -> Array (Tuple Ident NeutralExpr) -> NeutralExpr -> Maybe InlineEffectLetRecInfo
matchInlineEffectLetRec currentMod valTy bindsArray body = case bindsArray of
  [ Tuple (Ident n) val ] ->
    let
      nSan = sanitizeIdent n
      identOf mbId lvl = case mbId of
        Just (Ident s) -> sanitizeIdent s
        Nothing -> "lvl_" <> show (unwrap lvl)
      peelAbs curTy accParams accArgTys e = case e of
        NeutralExpr (Typed t inner) -> peelAbs t accParams accArgTys inner
        NeutralExpr (Syn.TypeApp inner _) -> peelAbs curTy accParams accArgTys inner
        NeutralExpr (Abs ps inner) ->
          let pNames = map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps)
              tArgs = extractAllArgTypes curTy
              pTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index tArgs i)) pNames
              remArgs = Array.drop (Array.length pNames) tArgs
              remRet = extractFinalRetType curTy
              nextTy = if Array.null remArgs then remRet else Func remArgs remRet
          in peelAbs nextTy (accParams <> pNames) (accArgTys <> pTys) inner
        NeutralExpr (UncurriedAbs ps inner) ->
          let pNames = map (\(Tuple m l) -> identOf m l) ps
              tArgs = extractAllArgTypes curTy
              pTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index tArgs i)) pNames
              remArgs = Array.drop (Array.length pNames) tArgs
              remRet = extractFinalRetType curTy
              nextTy = if Array.null remArgs then remRet else Func remArgs remRet
          in peelAbs nextTy (accParams <> pNames) (accArgTys <> pTys) inner
        other ->
          if Array.null accParams then Nothing
          else Just { params: accParams, argTypes: accArgTys, retType: curTy, rhsBody: other }
      valFvs = Set.delete nSan (freeVariables val)
      onlyDirectInBody arity = goB
        where
        goB e@(NeutralExpr syn) =
          if not (Set.member nSan (freeVariables e)) then true
          else case extractSelfCallArgsEff nSan arity e of
            Just callArgs -> Array.all (\a -> not (Set.member nSan (freeVariables a))) callArgs
            Nothing -> case syn of
              Typed _ inner -> goB inner
              Syn.TypeApp inner _ -> goB inner
              EffectDefer inner -> goB inner
              UncurriedEffectAbs [] inner -> goB inner
              EffectBind mbId lvl v b ->
                let bNm = identOf mbId lvl
                in if not (Set.member nSan (freeVariables v)) then
                     bNm == nSan || (not (Set.member bNm valFvs) && goB b)
                   else if not (Set.member nSan (freeVariables b)) then
                     goB v
                   else false
              Let mbId lvl v b ->
                let bNm = identOf mbId lvl
                in if not (Set.member nSan (freeVariables v)) then
                     bNm == nSan || (not (Set.member bNm valFvs) && goB b)
                   else if not (Set.member nSan (freeVariables b)) then
                     case stripEffectWrappers b of
                       NeutralExpr (EffectBind _ _ ebVal ebCont)
                         | localVarName (stripEffectWrappers ebVal) == Just bNm
                         , not (Set.member bNm (freeVariables ebCont)) -> goB v
                       other | localVarName other == Just bNm -> goB v
                       _ -> false
                   else false
              Branch bs def ->
                Array.all (\(Pair c _) -> not (Set.member nSan (freeVariables c))) (NonEmptyArray.toArray bs)
                  && Array.all (\(Pair _ a) -> goB a) (NonEmptyArray.toArray bs)
                  && goB def
              _ -> false
    in if nSan == "_" || not (Set.member nSan (freeVariables val)) then Nothing
       else do
         absInfo <- peelAbs valTy [] [] val
         let arity = Array.length absInfo.params
         guard (arity >= 1 && arity <= 8)
         guard (onlyTailSelfCallsEff nSan arity absInfo.rhsBody)
         guard (isGuaranteedEffValBody currentMod (Just { name: nSan, arity }) absInfo.rhsBody)
         guard (onlyDirectInBody arity body)
         pure
           { name: nSan
           , params: absInfo.params
           , argTypes: absInfo.argTypes
           , retType: absInfo.retType
           , rhsBody: absInfo.rhsBody
           , val
           }
  _ -> Nothing

mergePayload :: PayloadGuess -> PayloadGuess -> PayloadGuess
mergePayload PayloadEmpty x = x
mergePayload x PayloadEmpty = x
mergePayload (PayloadType a) (PayloadType b) | a == b = PayloadType a
mergePayload _ _ = PayloadOpaque

evalEffectCode :: String -> String
evalEffectCode raw =
  "(&(" <> raw <> ")).call_effect_ref()"

extractTailRecCallback
  :: String
  -> Map.Map String DirectEffFnInfo
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Maybe { trParamName :: String, paramTy :: ExprType, stepBody :: NeutralExpr, preludeLets :: Array { name :: String, val :: NeutralExpr, ty :: ExprType }, innerBound :: Map.Map String ExprType }
extractTailRecCallback currentMod directEffFns aritiesMap globalClassFields bound cbExpr =
  let
    cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound cbExpr
    paramTy = case extractAllArgTypes cbTy of
      arr | Just t <- Array.head arr -> t
      _ -> Any
    identOf mbId lvl = case mbId of
      Just (Ident nm) -> sanitizeIdent nm
      Nothing -> "lvl_" <> show (unwrap lvl)
    alphaRenameSpec spec =
      let freshen renameMap e@(NeutralExpr syn) = case syn of
            Local mbId lvl ->
              let nm = identOf mbId lvl
              in case Map.lookup nm renameMap of
                Just fresh -> NeutralExpr (Local (Just (Ident fresh)) (Level (-975)))
                Nothing -> e
            Let mbId lvl v b ->
              let nm = identOf mbId lvl
                  fresh = "__tr_in_" <> nm
              in NeutralExpr (Let (Just (Ident fresh)) (Level (-975)) (freshen renameMap v) (freshen (Map.insert nm fresh renameMap) b))
            EffectBind mbId lvl v b ->
              let nm = identOf mbId lvl
                  fresh = "__tr_in_" <> nm
              in NeutralExpr (EffectBind (Just (Ident fresh)) (Level (-975)) (freshen renameMap v) (freshen (Map.insert nm fresh renameMap) b))
            LetRec lvl bs b ->
              let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray bs)
                  r' = Array.foldl (\m n -> Map.insert n ("__tr_in_" <> n) m) renameMap names
                  bs' = map (\(Tuple (Ident n) v) -> Tuple (Ident ("__tr_in_" <> sanitizeIdent n)) (freshen r' v)) bs
              in NeutralExpr (LetRec lvl bs' (freshen r' b))
            Abs ps b ->
              let psArr = NonEmptyArray.toArray ps
                  r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n ("__tr_in_" <> n) m) renameMap psArr
                  ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident ("__tr_in_" <> n))) (Level (-975))) ps
              in NeutralExpr (Abs ps' (freshen r' b))
            UncurriedAbs ps b ->
              let r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n ("__tr_in_" <> n) m) renameMap ps
                  ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident ("__tr_in_" <> n))) (Level (-975))) ps
              in NeutralExpr (UncurriedAbs ps' (freshen r' b))
            UncurriedEffectAbs ps b ->
              let r' = Array.foldl (\m (Tuple mId l) -> let n = identOf mId l in if n == "_" then m else Map.insert n ("__tr_in_" <> n) m) renameMap ps
                  ps' = map (\(Tuple mId l) -> let n = identOf mId l in if n == "_" then Tuple mId l else Tuple (Just (Ident ("__tr_in_" <> n))) (Level (-975))) ps
              in NeutralExpr (UncurriedEffectAbs ps' (freshen r' b))
            App f as -> NeutralExpr (App (freshen renameMap f) (map (freshen renameMap) as))
            UncurriedApp f as -> NeutralExpr (UncurriedApp (freshen renameMap f) (map (freshen renameMap) as))
            UncurriedEffectApp f as -> NeutralExpr (UncurriedEffectApp (freshen renameMap f) (map (freshen renameMap) as))
            Accessor b acc -> NeutralExpr (Accessor (freshen renameMap b) acc)
            Update b ps -> NeutralExpr (Update (freshen renameMap b) (map (\(Prop k v) -> Prop k (freshen renameMap v)) ps))
            CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (freshen renameMap v)) fs))
            Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map (freshen renameMap) xs)))
            Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (freshen renameMap v)) ps)))
            PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (freshen renameMap a)))
            PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (freshen renameMap a) (freshen renameMap b)))
            PrimEffect pe -> NeutralExpr (PrimEffect (map (freshen renameMap) pe))
            Branch pairs def -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (freshen renameMap c) (freshen renameMap b)) pairs) (freshen renameMap def))
            Typed ty inner -> NeutralExpr (Typed ty (freshen renameMap inner))
            Syn.TypeApp inner ts -> NeutralExpr (Syn.TypeApp (freshen renameMap inner) ts)
            EffectPure inner -> NeutralExpr (EffectPure (freshen renameMap inner))
            EffectDefer inner -> NeutralExpr (EffectDefer (freshen renameMap inner))
            _ -> e
          initMap = Map.fromFoldable (map (\p -> Tuple p ("__tr_in_" <> p)) spec.params)
          freshParams = map (\p -> Tuple (Just (Ident ("__tr_in_" <> p))) (Level (-975))) spec.params
      in case NonEmptyArray.fromArray freshParams of
        Just ne -> Just (NeutralExpr (Abs ne (NeutralExpr (EffectDefer (freshen initMap spec.body)))))
        Nothing -> Nothing
    bindsVar target (NeutralExpr syn) = case syn of
      Let mbId lvl v b -> identOf mbId lvl == target || bindsVar target v || bindsVar target b
      EffectBind mbId lvl v b -> identOf mbId lvl == target || bindsVar target v || bindsVar target b
      LetRec _ bs b -> Array.any (\(Tuple (Ident n) v) -> sanitizeIdent n == target || bindsVar target v) (NonEmptyArray.toArray bs) || bindsVar target b
      Abs ps b -> Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == target) (NonEmptyArray.toArray ps) || bindsVar target b
      UncurriedAbs ps b -> Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == target) ps || bindsVar target b
      UncurriedEffectAbs ps b -> Array.any (\(Tuple mbId lvl) -> identOf mbId lvl == target) ps || bindsVar target b
      _ -> Array.any (bindsVar target) (exprChildren (NeutralExpr syn))
    collectApps e = case stripCodegenWrappers e of
      NeutralExpr (App f as) ->
        let Tuple h prev = collectApps f
        in Tuple h (prev <> NonEmptyArray.toArray as)
      other -> Tuple other []
    go fuel curBound accLets e
      | fuel <= 0 = Nothing
      | otherwise = case stripCodegenWrappers e of
          NeutralExpr (Abs params stepBody)
            | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
                let trParamName = identOf mbId lvl
                in if trParamName == "_" then Nothing
                   else Just { trParamName, paramTy, stepBody, preludeLets: accLets, innerBound: curBound }
          NeutralExpr (Let mbId lvl v b) ->
            let bName = identOf mbId lvl
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
            in if bName == "_" || Map.member bName curBound then Nothing
               else go (fuel - 1) (Map.insert bName vTy curBound) (Array.snoc accLets { name: bName, val: v, ty: vTy }) b
          NeutralExpr (App _ _) ->
            let Tuple headFn allArgs = collectApps e
            in case stripCodegenWrappers headFn of
              NeutralExpr (Abs params body) ->
                let pArr = NonEmptyArray.toArray params
                    k = min (Array.length pArr) (Array.length allArgs)
                in if k < 1 then Nothing
                   else
                     let usedPs = Array.take k pArr
                         usedAs = Array.take k allArgs
                         remPs = Array.drop k pArr
                         remAs = Array.drop k allArgs
                         afterAbs = case NonEmptyArray.fromArray remPs of
                           Just ne -> NeutralExpr (Abs ne body)
                           Nothing -> body
                         usedParamNames = map (\(Tuple mbId lvl) -> identOf mbId lvl) usedPs
                         stepOne i st = case Array.index usedPs i, Array.index usedAs i of
                           Just (Tuple mbId lvl), Just argE ->
                             let pName = identOf mbId lvl
                                 laterPs = Array.drop (i + 1) usedParamNames
                                 argTy = inferTypeExpr currentMod aritiesMap globalClassFields st.b argE
                             in if pName == "_" then
                                  case stripCodegenWrappers argE of
                                    NeutralExpr (Local _ _) -> Just st
                                    NeutralExpr (Lit (LitInt _)) -> Just st
                                    NeutralExpr (Lit (LitNumber _)) -> Just st
                                    NeutralExpr (Lit (LitBoolean _)) -> Just st
                                    NeutralExpr (Lit (LitChar _)) -> Just st
                                    _ -> Nothing
                                else case stripCodegenWrappers argE of
                                  NeutralExpr (Local _ _)
                                    | Just argNm <- localVarName argE
                                    , argNm /= pName
                                    , not (Array.elem argNm laterPs)
                                    , not (bindsVar argNm st.expr)
                                    , unwrapType argTy == unwrapType (fromMaybe Any (Map.lookup argNm st.b)) ->
                                        Just (st { expr = substLocalVar pName argE st.expr })
                                  NeutralExpr (Lit (LitInt _)) ->
                                    Just (st { expr = substLocalVar pName argE st.expr })
                                  NeutralExpr (Lit (LitNumber _)) ->
                                    Just (st { expr = substLocalVar pName argE st.expr })
                                  NeutralExpr (Lit (LitBoolean _)) ->
                                    Just (st { expr = substLocalVar pName argE st.expr })
                                  NeutralExpr (Lit (LitChar _)) ->
                                    Just (st { expr = substLocalVar pName argE st.expr })
                                  _ ->
                                    if Map.member pName st.b || bindsVar pName st.expr then Nothing
                                    else Just { b: Map.insert pName argTy st.b, lets: Array.snoc st.lets { name: pName, val: argE, ty: argTy }, expr: st.expr }
                           _, _ -> Just st
                         initSt = { b: curBound, lets: accLets, expr: afterAbs }
                         finalSt = Array.foldl (\mb i -> mb >>= stepOne i) (Just initSt) (Array.range 0 (k - 1))
                     in finalSt >>= \st ->
                          let nextE = case NonEmptyArray.fromArray remAs of
                                Just ne -> NeutralExpr (App st.expr ne)
                                Nothing -> st.expr
                          in go (fuel - 1) st.b st.lets nextE
              _ -> case directCallName currentMod headFn >>= \nm -> Map.lookup nm directEffFns of
                Just info
                  | Just spec <- info.tailRecSpec
                  , Array.length allArgs + 1 == Array.length spec.params
                  , Just absSpec <- alphaRenameSpec spec ->
                      let typedArgs = Array.mapWithIndex (\i a ->
                            case Array.index info.argTypes i of
                              Just expTy | unwrapType expTy /= Any -> NeutralExpr (Typed expTy a)
                              _ -> a
                          ) allArgs
                      in case NonEmptyArray.fromArray typedArgs of
                        Just neArgs -> go (fuel - 1) curBound accLets (NeutralExpr (App absSpec neArgs))
                        Nothing -> Nothing
                _ -> Nothing
          NeutralExpr (Var _) -> case directCallName currentMod e >>= \nm -> Map.lookup nm directEffFns of
            Just info
              | Just spec <- info.tailRecSpec
              , Array.length spec.params == 1
              , Just absSpec <- alphaRenameSpec spec ->
                  go (fuel - 1) curBound accLets absSpec
            _ -> Nothing
          _ -> Nothing
  in go 12 bound [] cbExpr
