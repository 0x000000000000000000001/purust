-- | Analysis detecting self-recursive functions with non-escaping lexically scoped `Map k v` (`k ∈ {String, Int}`) environments.
module Purust.Opt.ScopedEnvMap
  ( collectScopedEnvFns
  , extractScopedInsertChain
  , scopedEnvMatchesKeyOrd
  , scopedEnvRustType
  , scopedEnvNewExpr
  , scopedEnvValExprType
  , scopedEnvValRustType
  , scopedEnvBoxVal
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.Core (dedupArgs)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, freeVariables, inlineLeadingJoins, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ScopedEnvFnSpec, ScopedEnvKeyKind(..), ScopedEnvValKind(..))
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..), matchMapIntrinsicCall)

scopedEnvMatchesKeyOrd :: ScopedEnvKeyKind -> KeyOrd -> Boolean
scopedEnvMatchesKeyOrd ScopedKeyString OrdString = true
scopedEnvMatchesKeyOrd ScopedKeyInt OrdInt = true
scopedEnvMatchesKeyOrd _ _ = false

scopedEnvValExprType :: ScopedEnvValKind -> ExprType
scopedEnvValExprType = case _ of
  ScopedValInt -> Int
  ScopedValNumber -> Number
  ScopedValBool -> Boolean
  ScopedValChar -> Char
  ScopedValBoxed -> Any

scopedEnvValRustType :: ScopedEnvValKind -> String
scopedEnvValRustType = case _ of
  ScopedValInt -> "i64"
  ScopedValNumber -> "f64"
  ScopedValBool -> "bool"
  ScopedValChar -> "char"
  ScopedValBoxed -> "crate::UnknownType"

scopedEnvBoxVal :: ScopedEnvValKind -> String -> String
scopedEnvBoxVal kind var = case kind of
  ScopedValInt -> "crate::mk_int(" <> var <> ")"
  ScopedValNumber -> "purust_core::Value::Number(" <> var <> ")"
  ScopedValBool -> "crate::mk_bool(" <> var <> ")"
  ScopedValChar -> "crate::mk_char(" <> var <> ")"
  ScopedValBoxed -> var

scopedEnvRustType :: String -> ScopedEnvKeyKind -> ScopedEnvValKind -> String
scopedEnvRustType mapPrefix keyKind valKind = case keyKind, valKind of
  ScopedKeyString, ScopedValBoxed -> mapPrefix <> "__PurustScopedStrEnv<'__se>"
  ScopedKeyString, _ -> mapPrefix <> "__PurustScopedStrScalarEnv<'__se, " <> scopedEnvValRustType valKind <> ">"
  ScopedKeyInt, ScopedValBoxed -> mapPrefix <> "__PurustScopedIntEnv<'__se>"
  ScopedKeyInt, _ -> mapPrefix <> "__PurustScopedIntScalarEnv<'__se, " <> scopedEnvValRustType valKind <> ">"

scopedEnvNewExpr :: String -> ScopedEnvKeyKind -> ScopedEnvValKind -> String -> String
scopedEnvNewExpr mapPrefix keyKind valKind baseRef = case keyKind, valKind of
  ScopedKeyString, ScopedValBoxed -> mapPrefix <> "__PurustScopedStrEnv::new(" <> baseRef <> ")"
  ScopedKeyString, _ -> mapPrefix <> "__PurustScopedStrScalarEnv::<'_, " <> scopedEnvValRustType valKind <> ">::new(" <> baseRef <> ")"
  ScopedKeyInt, ScopedValBoxed -> mapPrefix <> "__PurustScopedIntEnv::new(" <> baseRef <> ")"
  ScopedKeyInt, _ -> mapPrefix <> "__PurustScopedIntScalarEnv::<'_, " <> scopedEnvValRustType valKind <> ">::new(" <> baseRef <> ")"

peelMapCallValTy :: NeutralExpr -> Maybe ExprType
peelMapCallValTy expr = case collect [] expr of
  [ _, vTy ] | unwrapType vTy /= Any -> Just vTy
  _ -> Nothing
  where
  collect acc (NeutralExpr (Typed _ inner)) = collect acc inner
  collect acc (NeutralExpr (Syn.TypeApp inner tyArg)) = collect (Array.cons tyArg acc) inner
  collect acc _ = acc

keyKindForOrd :: KeyOrd -> Maybe ScopedEnvKeyKind
keyKindForOrd OrdString = Just ScopedKeyString
keyKindForOrd OrdInt = Just ScopedKeyInt
keyKindForOrd _ = Nothing

-- | Peels a chain of `Map.insert ord kN vN (... (Map.insert ord k1 v1 envVar) ...)`
-- | into push order `[ { key: k1, val: v1, valTy: mbTy }, ... ]` for the given key kind.
extractScopedInsertChainWithTys
  :: String
  -> Map.Map String KeyOrd
  -> ScopedEnvKeyKind
  -> String
  -> NeutralExpr
  -> Maybe (Array { key :: NeutralExpr, val :: NeutralExpr, valTy :: Maybe ExprType })
extractScopedInsertChainWithTys currentMod localOrdKinds expectedKeyKind envVar = go []
  where
  valTyOf fn val = case peelMapCallValTy fn of
    Just t -> Just t
    Nothing -> case val of
      NeutralExpr (Typed t _) | unwrapType t /= Any -> Just t
      _ -> Nothing
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) | localVarName e == Just envVar -> Just acc
    NeutralExpr (App fn argsNe) ->
      case matchMapIntrinsicCall currentMod localOrdKinds true true fn (NonEmptyArray.toArray argsNe) of
        Just (MapInsert { keyKind: Just kOrd, key, val, map: inner }) | scopedEnvMatchesKeyOrd expectedKeyKind kOrd ->
          go (Array.cons { key, val, valTy: valTyOf fn val } acc) inner
        _ -> Nothing
    NeutralExpr (UncurriedApp fn args) ->
      case matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
        Just (MapInsert { keyKind: Just kOrd, key, val, map: inner }) | scopedEnvMatchesKeyOrd expectedKeyKind kOrd ->
          go (Array.cons { key, val, valTy: valTyOf fn val } acc) inner
        _ -> Nothing
    _ -> Nothing

extractScopedInsertChain
  :: String
  -> Map.Map String KeyOrd
  -> ScopedEnvKeyKind
  -> String
  -> NeutralExpr
  -> Maybe (Array { key :: NeutralExpr, val :: NeutralExpr })
extractScopedInsertChain currentMod localOrdKinds expectedKeyKind envVar =
  map (map (\x -> { key: x.key, val: x.val })) <<< extractScopedInsertChainWithTys currentMod localOrdKinds expectedKeyKind envVar

stripForAll :: ExprType -> ExprType
stripForAll (ForAll _ inner) = stripForAll inner
stripForAll t = t

valKindOfExprType :: ExprType -> ScopedEnvValKind
valKindOfExprType ty = case unwrapType ty of
  Int -> ScopedValInt
  Number -> ScopedValNumber
  Boolean -> ScopedValBool
  Char -> ScopedValChar
  _ -> ScopedValBoxed

-- | Inspects a `Map k v` type and classifies supported key (`String`/`Int`)
-- | and value (`Int`/`Number`/`Boolean`/`Char`/boxed) kinds, or `Nothing` if erased.
classifyScopedMapTy :: ExprType -> Maybe { keyKind :: ScopedEnvKeyKind, valKind :: ScopedEnvValKind }
classifyScopedMapTy ty =
  let mk kTy vTy = case unwrapType kTy of
        String -> Just { keyKind: ScopedKeyString, valKind: valKindOfExprType vTy }
        Int -> Just { keyKind: ScopedKeyInt, valKind: valKindOfExprType vTy }
        _ -> Nothing
  in case stripForAll (unwrapType ty) of
    ADT "Map" _ [ kTy, vTy ] -> mk kTy vTy
    CoreFn.TypeApp f [ kTy, vTy ] -> case unwrapType f of
      ADT "Map" _ _ -> mk kTy vTy
      _ -> Nothing
    CoreFn.TypeApp f [ vTy ] -> case stripForAll (unwrapType f) of
      CoreFn.TypeApp g [ kTy ] -> case unwrapType g of
        ADT "Map" _ _ -> mk kTy vTy
        _ -> Nothing
      _ -> Nothing
    _ -> Nothing

inferUniformValKind :: Array ExprType -> ScopedEnvValKind
inferUniformValKind tys = case Array.head tys of
  Nothing -> ScopedValBoxed
  Just first ->
    let k = valKindOfExprType first
    in if k /= ScopedValBoxed && Array.all (\t -> valKindOfExprType t == k) tys then k else ScopedValBoxed

isCtorDef :: NeutralExpr -> Boolean
isCtorDef e = case stripCodegenWrappers e of
  NeutralExpr (CtorDef _ _ _ _) -> true
  _ -> false

collectScopedEnvFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String KeyOrd
  -> Set.Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String ScopedEnvFnSpec
collectScopedEnvFns valueEnums modNameStr aritiesMap localOrdKinds blockedNames namedGroups =
  if not hasMapAdt then Map.empty
  else Map.fromFoldable (Array.mapMaybe analyzeGroup namedGroups)
  where
  hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
    && Map.member "Data_Tuple_Tuple" aritiesMap
    && Map.member "Data_Maybe_Just" aritiesMap
    && Map.member "Data_Ord_ordInt" aritiesMap
  mapPrefix = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
  mapRepr = "std::rc::Rc<" <> mapPrefix <> "Map>"
  repr = codegenExprTypeWithValueEnums valueEnums modNameStr false

  analyzeGroup g =
    if not g.recursive then Nothing
    else case g.bindings of
      [ Tuple (Ident rawNm) bExpr ] ->
        let fullName = modNameStr <> "_" <> sanitizeIdent rawNm
        in if rawNm == "main" || Set.member fullName blockedNames || isCtorDef bExpr then Nothing
           else case Map.lookup fullName aritiesMap of
             Nothing -> Nothing
             Just fnTy ->
               let argTypes = extractAllArgTypes fnTy
                   arity = Array.length argTypes
                   innerE = case bExpr of
                     NeutralExpr (Typed _ inn) -> inn
                     _ -> bExpr
               in if arity < 1 then Nothing
                  else case extractAbsParams arity innerE of
                    Nothing -> Nothing
                    Just (Tuple rawPs rawBody) ->
                      let body = inlineLeadingJoins rawBody
                          params = dedupArgs rawPs
                          candIdxs = Array.catMaybes $ Array.mapWithIndex (\i t ->
                            if repr t == mapRepr then
                              case Array.index params i of
                                Just p | sanitizeIdent p /= "_" -> Just { idx: i, param: sanitizeIdent p, ty: t }
                                _ -> Nothing
                            else Nothing
                          ) argTypes
                      in Array.findMap (checkCandidate fullName arity body) candIdxs
      _ -> Nothing

  checkCandidate fullName arity body cand =
    let tryKeyKind keyKind mbValKind =
          let checkRes = walkEnv fullName arity cand.idx cand.param keyKind body
          in if checkRes.safe && checkRes.hasInsert then
               let valKind = case mbValKind of
                     Just vk -> vk
                     Nothing -> inferUniformValKind checkRes.valTys
               in Just (Tuple fullName { fullName, arity, envIdx: cand.idx, keyKind, valKind })
             else Nothing
    in case classifyScopedMapTy cand.ty of
      Just { keyKind, valKind } -> tryKeyKind keyKind (Just valKind)
      Nothing -> case tryKeyKind ScopedKeyString Nothing of
        Just hit -> Just hit
        Nothing -> tryKeyKind ScopedKeyInt Nothing

  mergeRes a b = { safe: a.safe && b.safe, hasInsert: a.hasInsert || b.hasInsert, valTys: a.valTys <> b.valTys }
  okNoIns = { safe: true, hasInsert: false, valTys: [] }
  badRes = { safe: false, hasInsert: false, valTys: [] }

  walkEnv fullName arity envIdx envParam expectedKeyKind = go
    where
    goList xs = Array.foldl (\acc x -> if acc.safe then mergeRes acc (go x) else badRes) okNoIns xs
    checkMapCall fn args = case matchMapIntrinsicCall modNameStr localOrdKinds true true fn args of
      Just (MapLookup { keyKind: Just kOrd, key, map: mp })
        | localVarName mp == Just envParam && keyKindForOrd kOrd == Just expectedKeyKind ->
            let r = go key
                vt = case peelMapCallValTy fn of
                  Just t -> [ t ]
                  Nothing -> []
            in Just (r { valTys = r.valTys <> vt })
      Just (MapMember { keyKind: Just kOrd, key, map: mp })
        | localVarName mp == Just envParam && keyKindForOrd kOrd == Just expectedKeyKind ->
            Just (go key)
      _ -> Nothing
    go e@(NeutralExpr syn) = case syn of
      Typed _ inner -> go inner
      Syn.TypeApp inner _ -> go inner
      Local _ _ -> if localVarName e == Just envParam then badRes else okNoIns
      App fn argsNe ->
        let args = NonEmptyArray.toArray argsNe
        in case checkMapCall fn args of
          Just r -> r
          Nothing ->
            if directCallName modNameStr fn == Just fullName && Array.length args == arity then
              case Array.index args envIdx >>= extractScopedInsertChainWithTys modNameStr localOrdKinds expectedKeyKind envParam of
                Nothing -> badRes
                Just inserts ->
                  let otherArgs = Array.catMaybes (Array.mapWithIndex (\i a -> if i == envIdx then Nothing else Just a) args)
                      insExprs = Array.concatMap (\ins -> [ ins.key, ins.val ]) inserts
                      insTys = Array.mapMaybe _.valTy inserts
                      r0 = mergeRes (goList otherArgs) (goList insExprs)
                  in r0 { hasInsert = r0.hasInsert || not (Array.null inserts), valTys = r0.valTys <> insTys }
            else mergeRes (go fn) (goList args)
      UncurriedApp fn args ->
        case checkMapCall fn args of
          Just r -> r
          Nothing -> mergeRes (go fn) (goList args)
      Branch brs def ->
        let brRes = Array.foldl (\acc (Pair c a) -> if acc.safe then mergeRes (mergeRes acc (go c)) (go a) else badRes) okNoIns (NonEmptyArray.toArray brs)
        in if brRes.safe then mergeRes brRes (go def) else badRes
      Let mbI lv v b ->
        let rV = go v
        in if not rV.safe then badRes
           else if localIdentOf mbI lv == envParam then rV
           else mergeRes rV (go b)
      Abs _ _ -> if Set.member envParam (freeVariables e) then badRes else okNoIns
      UncurriedAbs _ _ -> if Set.member envParam (freeVariables e) then badRes else okNoIns
      UncurriedEffectAbs _ _ -> if Set.member envParam (freeVariables e) then badRes else okNoIns
      EffectDefer _ -> if Set.member envParam (freeVariables e) then badRes else okNoIns
      LetRec _ _ _ -> if Set.member envParam (freeVariables e) then badRes else okNoIns
      _ -> goList (exprChildren e)
