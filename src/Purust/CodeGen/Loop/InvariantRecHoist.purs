-- | Loop-invariant parameter alias tracking and record-field hoisting for TCO loops.
module Purust.CodeGen.Loop.InvariantRecHoist
  ( paramIsInvariantWithAliases
  , hoistInvariantRecordFields
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.Array as Array
import Data.String as String
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.TypeRepr (unwrapType, exprChildren, boundNames, stripCodegenWrappers, directCallName, localVarName, freeVariables, fieldBase, sanitizeIdent, strVarIsBorrowSafe)

-- | Check whether loop parameter `pName` at index `pIdx` is invariant across
-- | every tail self-call in `body`, tracing direct `Let alias = pName` chains.
paramIsInvariantWithAliases :: String -> String -> Int -> String -> NeutralExpr -> Boolean
paramIsInvariantWithAliases currentMod fnName pIdx pName = go (Set.singleton pName)
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  effectPureVar e = case stripCodegenWrappers e of
    NeutralExpr (EffectPure inner) -> localVarName inner
    _ -> Nothing
  go aliases e@(NeutralExpr syn) = case syn of
    Typed _ inner -> go aliases inner
    Syn.TypeApp inner _ -> go aliases inner
    EffectDefer inner -> go aliases inner
    EffectPure inner -> go aliases inner
    Let mbId lvl v b ->
      let nm = identOf mbId lvl
          nextAliases = case localVarName v of
            Just src | Set.member src aliases -> Set.insert nm aliases
            _ -> Set.delete nm aliases
      in go aliases v && go nextAliases b
    EffectBind mbId lvl v b ->
      let nm = identOf mbId lvl
          nextAliases = case effectPureVar v of
            Just src | Set.member src aliases -> Set.insert nm aliases
            _ -> Set.delete nm aliases
      in go aliases v && go nextAliases b
    App fn args ->
      let argsArr = NonEmptyArray.toArray args
      in case directCallName currentMod fn of
        Just callNm | callNm == fnName ->
          case Array.index argsArr pIdx >>= localVarName of
            Just argNm -> Set.member argNm aliases && Array.all (go aliases) argsArr
            Nothing -> false
        _ -> go aliases fn && Array.all (go aliases) argsArr
    _ -> Array.all (go aliases) (exprChildren e)

-- | Hoist loop-invariant record field projections (`env.field`) out of a TCO
-- | loop body, peeling a zero-iteration exit guard when present so empty loops
-- | never touch record fields.
hoistInvariantRecordFields
  :: Map String String
  -> String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String (Set Int)
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> { decls :: Array { varName :: String, param :: String, prop :: String, ty :: ExprType, isBorrowStr :: Boolean }
     , declsCode :: String
     , body :: NeutralExpr
     , peelExit :: Maybe { exitCond :: NeutralExpr, exitArm :: NeutralExpr }
     }
hoistInvariantRecordFields renames currentMod aritiesMap _globalClassFields strBorrowFns _bound fnName paramPairs body =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    effectPureVar e = case stripCodegenWrappers e of
      NeutralExpr (EffectPure inner) -> localVarName inner
      _ -> Nothing
    isRecTy ty = case unwrapType ty of
      Record _ -> true
      _ -> false
    invParams = Array.mapMaybe (\(Tuple idx (Tuple pNm pTy)) ->
      let p = sanitizeIdent pNm
      in if p /= "_" && (unwrapType pTy == Any || isRecTy pTy)
            && paramIsInvariantWithAliases currentMod fnName idx p body
         then Just { idx, p, ty: pTy }
         else Nothing
    ) (Array.mapWithIndex Tuple paramPairs)
    invParamMap = Map.fromFoldable (map (\ip -> Tuple ip.p ip.ty) invParams)
    invParamIdxMap = Map.fromFoldable (map (\ip -> Tuple ip.p ip.idx) invParams)
    paramOnlyReadViaProps pIdx rootP = go (Set.singleton rootP)
      where
      bindBetaParams aliases ps argsArr =
        Array.foldl (\acc (Tuple (Tuple m l) a) ->
          let nm = identOf m l
          in case localVarName a of
            Just src | Set.member src aliases -> Set.insert nm acc
            _ -> Set.delete nm acc
        ) aliases (Array.zip ps argsArr)
      go aliases e@(NeutralExpr syn) = case syn of
        Typed _ inner -> go aliases inner
        Syn.TypeApp inner _ -> go aliases inner
        Accessor base (GetProp _) -> case localVarName base of
          Just v | Set.member v aliases -> true
          _ -> go aliases base
        Local mbId lvl -> not (Set.member (identOf mbId lvl) aliases)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case localVarName v of
            Just src | Set.member src aliases -> go (Set.insert nm aliases) b
            _ -> go aliases v && go (Set.delete nm aliases) b
        EffectBind mbId lvl v b ->
          let nm = identOf mbId lvl
          in case effectPureVar v of
            Just src | Set.member src aliases -> go (Set.insert nm aliases) b
            _ -> go aliases v && go (Set.delete nm aliases) b
        Abs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
          in go (Set.difference aliases shadowed) b
        UncurriedAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
          in go (Set.difference aliases shadowed) b
        UncurriedEffectAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
          in go (Set.difference aliases shadowed) b
        LetRec _ bs b ->
          let shadowed = Set.fromFoldable (map (\(Tuple (Ident r) _) -> sanitizeIdent r) (NonEmptyArray.toArray bs))
              nextAliases = Set.difference aliases shadowed
          in Array.all (\(Tuple _ rv) -> go nextAliases rv) (NonEmptyArray.toArray bs) && go nextAliases b
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in case directCallName currentMod fn of
            Just callNm | callNm == fnName ->
              Array.all (\(Tuple i a) ->
                if i == pIdx then
                  case localVarName a of
                    Just argNm -> Set.member argNm aliases
                    Nothing -> false
                else go aliases a
              ) (Array.mapWithIndex Tuple argsArr)
            _ -> case stripCodegenWrappers fn of
              NeutralExpr (Abs ps b) | NonEmptyArray.length ps == Array.length argsArr ->
                let psArr = NonEmptyArray.toArray ps
                    nonAliasArgsOk = Array.all (\(Tuple _ a) -> case localVarName a of
                      Just src | Set.member src aliases -> true
                      _ -> go aliases a
                    ) (Array.zip psArr argsArr)
                in nonAliasArgsOk && go (bindBetaParams aliases psArr argsArr) b
              NeutralExpr (Branch bs def) ->
                let condsOk = Array.all (\(Pair c _) -> go aliases c) (NonEmptyArray.toArray bs)
                    armsOk = Array.all (\(Pair _ b) -> go aliases (NeutralExpr (App b args))) (NonEmptyArray.toArray bs)
                in condsOk && armsOk && go aliases (NeutralExpr (App def args))
              _ -> go aliases fn && Array.all (go aliases) argsArr
        _ -> Array.all (go aliases) (exprChildren e)
    readOnlyInvParams = Set.fromFoldable (Array.mapMaybe (\ip ->
      if paramOnlyReadViaProps ip.idx ip.p body then Just ip.p else Nothing
    ) invParams)
    peelCandidate = case stripCodegenWrappers body of
      NeutralExpr (Branch bs def) | [ Pair exitCond exitArm ] <- NonEmptyArray.toArray bs ->
        if not (exprMentionsCall fnName exitCond) && not (exprMentionsCall fnName exitArm) && exprMentionsCall fnName def
          then Just { exitCond, exitArm, stepArm: def }
          else Nothing
      _ -> Nothing
    exprMentionsCall target e = case stripCodegenWrappers e of
      NeutralExpr (Var _) -> directCallName currentMod e == Just target
      _ -> Array.any (exprMentionsCall target) (exprChildren e)
    primOp1ExpectedTy op = case op of
      OpIntNegate -> Int
      OpIntBitNot -> Int
      OpNumberNegate -> Number
      OpBooleanNot -> Boolean
      _ -> Any
    primOp2ExpectedTy op = case op of
      OpIntNum _ -> Int
      OpIntOrd _ -> Int
      OpIntBitAnd -> Int
      OpIntBitOr -> Int
      OpIntBitXor -> Int
      OpIntBitShiftLeft -> Int
      OpIntBitShiftRight -> Int
      OpIntBitZeroFillShiftRight -> Int
      OpNumberNum _ -> Number
      OpNumberOrd _ -> Number
      OpBooleanAnd -> Boolean
      OpBooleanOr -> Boolean
      OpBooleanOrd _ -> Boolean
      OpCharOrd _ -> Char
      OpStringAppend -> String
      OpStringOrd _ -> String
      _ -> Any
    collectProps :: Map String String -> NeutralExpr -> Map (Tuple String String) ExprType
    collectProps initAl = go initAl Any
      where
      mergeTy a b = case unwrapType a, unwrapType b of
        Any, _ -> b
        _, Any -> a
        ta, tb | ta == tb -> a
        _, _ -> Any
      mergeMap = Map.unionWith mergeTy
      fieldTyFor rootP k annTy expTy =
        let staticTy = case Map.lookup rootP invParamMap of
              Just (Record (Row ps _)) -> fromMaybe Any (Array.findMap (\(Tuple pk pt) -> if pk == k then Just pt else Nothing) ps)
              _ -> Any
        in mergeTy (mergeTy annTy staticTy) expTy
      bindBetaMap aliases ps argsArr =
        Array.foldl (\acc (Tuple (Tuple m l) a) ->
          let nm = identOf m l
          in case localVarName a >>= \src -> Map.lookup src aliases of
            Just rootP -> Map.insert nm rootP acc
            Nothing -> Map.delete nm acc
        ) aliases (Array.zip ps argsArr)
      go aliases expTy e@(NeutralExpr syn) = case syn of
        Typed ty inner -> case stripCodegenWrappers inner of
          NeutralExpr (Accessor base (GetProp k))
            | Just v <- localVarName base
            , Just rootP <- Map.lookup v aliases ->
                Map.singleton (Tuple rootP k) (fieldTyFor rootP k ty expTy)
          _ -> go aliases (mergeTy ty expTy) inner
        Syn.TypeApp inner _ -> go aliases expTy inner
        Accessor base (GetProp k)
          | Just v <- localVarName base
          , Just rootP <- Map.lookup v aliases ->
              Map.singleton (Tuple rootP k) (fieldTyFor rootP k Any expTy)
        PrimOp (Op1 op a) -> go aliases (primOp1ExpectedTy op) a
        PrimOp (Op2 op a b) ->
          let opTy = primOp2ExpectedTy op
          in mergeMap (go aliases opTy a) (go aliases opTy b)
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in case stripCodegenWrappers fn of
            NeutralExpr (Abs ps b) | NonEmptyArray.length ps == Array.length argsArr ->
              let psArr = NonEmptyArray.toArray ps
                  argsMap = Array.foldl (\acc a -> mergeMap acc (go aliases Any a)) Map.empty argsArr
              in mergeMap argsMap (go (bindBetaMap aliases psArr argsArr) Any b)
            NeutralExpr (Branch bs def) ->
              let condsMap = Array.foldl (\acc (Pair c _) -> mergeMap acc (go aliases Boolean c)) Map.empty (NonEmptyArray.toArray bs)
                  armsMap = Array.foldl (\acc (Pair _ b) -> mergeMap acc (go aliases Any (NeutralExpr (App b args)))) Map.empty (NonEmptyArray.toArray bs)
              in mergeMap (mergeMap condsMap armsMap) (go aliases Any (NeutralExpr (App def args)))
            _ -> Array.foldl (\acc a -> mergeMap acc (go aliases Any a)) (go aliases Any fn) argsArr
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
              nextAliases = case localVarName v >>= \src -> Map.lookup src aliases of
                Just rootP -> Map.insert nm rootP aliases
                Nothing -> Map.delete nm aliases
          in mergeMap (go aliases Any v) (go nextAliases Any b)
        EffectBind mbId lvl v b ->
          let nm = identOf mbId lvl
              nextAliases = case effectPureVar v >>= \src -> Map.lookup src aliases of
                Just rootP -> Map.insert nm rootP aliases
                Nothing -> Map.delete nm aliases
          in mergeMap (go aliases Any v) (go nextAliases Any b)
        Abs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in go nextAliases Any b
        UncurriedAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in go nextAliases Any b
        UncurriedEffectAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in go nextAliases Any b
        LetRec _ bs b ->
          let shadowed = Set.fromFoldable (map (\(Tuple (Ident r) _) -> sanitizeIdent r) (NonEmptyArray.toArray bs))
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in Array.foldl (\acc (Tuple _ rv) -> mergeMap acc (go nextAliases Any rv)) (go nextAliases Any b) (NonEmptyArray.toArray bs)
        _ -> Array.foldl (\acc ch -> mergeMap acc (go aliases Any ch)) Map.empty (exprChildren e)
    initAliases = Map.fromFoldable (map (\ip -> Tuple ip.p ip.p) invParams)
    foundMap = collectProps initAliases body
    exitUsesAnyHoisted = case peelCandidate of
      Just pe ->
        let ecMap = collectProps initAliases pe.exitCond
            eaMap = collectProps initAliases pe.exitArm
        in not (Map.isEmpty ecMap) || not (Map.isEmpty eaMap)
      Nothing -> true
    canPeel = isJust peelCandidate && not exitUsesAnyHoisted
    staticHasField p k = case Map.lookup p invParamMap of
      Just (Record (Row ps _)) -> Array.any (\(Tuple pk _) -> pk == k) ps
      _ -> false
    isCopyScalarTy ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      _ -> false
    eligibleEntries = Array.filter (\(Tuple (Tuple p k) rawTy) ->
      (canPeel || staticHasField p k)
      && (isCopyScalarTy rawTy || Set.member p readOnlyInvParams)
    ) (Map.toUnfoldable foundMap)
    usedNames = Set.union (boundNames body) (Set.fromFoldable (map (sanitizeIdent <<< (\(Tuple p _) -> p)) paramPairs))
    rawDecls = Array.mapWithIndex (\i (Tuple (Tuple p k) rawTy) ->
      let vName = "__inv_" <> p <> "_" <> fieldBase renames k
          normTy = case unwrapType rawTy of
            Int -> Int
            Number -> Number
            Boolean -> Boolean
            Char -> Char
            String -> String
            _ -> Any
      in { varName: vName, param: p, prop: k, ty: normTy, lvl: Level (-800 - i) }
    ) (Array.filter (\(Tuple (Tuple p k) _) -> not (Set.member ("__inv_" <> p <> "_" <> fieldBase renames k) usedNames)) eligibleEntries)
    declMap = Map.fromFoldable (map (\d -> Tuple (Tuple d.param d.prop) d) rawDecls)
    rewriteProps :: Map String String -> NeutralExpr -> NeutralExpr
    rewriteProps aliases = go
      where
      go (NeutralExpr syn) = case syn of
        Typed ty inner -> case stripCodegenWrappers inner of
          NeutralExpr (Accessor base (GetProp k))
            | Just v <- localVarName base
            , Just rootP <- Map.lookup v aliases
            , Just d <- Map.lookup (Tuple rootP k) declMap ->
                NeutralExpr (Typed ty (NeutralExpr (Typed d.ty (NeutralExpr (Local (Just (Ident d.varName)) d.lvl)))))
          _ -> NeutralExpr (Typed ty (go inner))
        Accessor base (GetProp k)
          | Just v <- localVarName base
          , Just rootP <- Map.lookup v aliases
          , Just d <- Map.lookup (Tuple rootP k) declMap ->
              NeutralExpr (Typed d.ty (NeutralExpr (Local (Just (Ident d.varName)) d.lvl)))
        App fn args ->
          let argsArr = NonEmptyArray.toArray args
          in if directCallName currentMod fn == Just fnName then
               let newArgs = NonEmptyArray.fromArray $ Array.mapWithIndex (\i a ->
                     case localVarName a >>= \v -> Map.lookup v aliases of
                       Just rootP | Map.lookup rootP invParamIdxMap == Just i ->
                         NeutralExpr (Local (Just (Ident rootP)) (Level 0))
                       _ -> go a
                   ) argsArr
               in NeutralExpr (App (go fn) (fromMaybe args newArgs))
             else case stripCodegenWrappers fn of
               NeutralExpr (Abs ps b) | NonEmptyArray.length ps == Array.length argsArr ->
                 let psArr = NonEmptyArray.toArray ps
                     nextAliases = Array.foldl (\acc (Tuple (Tuple m l) a) ->
                       let nm = identOf m l
                       in case localVarName a >>= \src -> Map.lookup src aliases of
                         Just rootP -> Map.insert nm rootP acc
                         Nothing -> Map.delete nm acc
                     ) aliases (Array.zip psArr argsArr)
                 in NeutralExpr (App (NeutralExpr (Abs ps (rewriteProps nextAliases b))) (map go args))
               _ -> NeutralExpr (App (go fn) (map go args))
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
              isAlias = isJust (localVarName v >>= \src -> Map.lookup src aliases)
              nextAliases = case localVarName v >>= \src -> Map.lookup src aliases of
                Just rootP -> Map.insert nm rootP aliases
                Nothing -> Map.delete nm aliases
              b' = rewriteProps nextAliases b
          in if isAlias && not (Set.member nm (freeVariables b')) then b'
             else NeutralExpr (Let mbId lvl (go v) b')
        EffectBind mbId lvl v b ->
          let nm = identOf mbId lvl
              nextAliases = case effectPureVar v >>= \src -> Map.lookup src aliases of
                Just rootP -> Map.insert nm rootP aliases
                Nothing -> Map.delete nm aliases
          in NeutralExpr (EffectBind mbId lvl (go v) (rewriteProps nextAliases b))
        Abs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) (NonEmptyArray.toArray ps))
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in NeutralExpr (Abs ps (rewriteProps nextAliases b))
        UncurriedAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in NeutralExpr (UncurriedAbs ps (rewriteProps nextAliases b))
        UncurriedEffectAbs ps b ->
          let shadowed = Set.fromFoldable (map (\(Tuple m l) -> identOf m l) ps)
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in NeutralExpr (UncurriedEffectAbs ps (rewriteProps nextAliases b))
        LetRec l bs b ->
          let shadowed = Set.fromFoldable (map (\(Tuple (Ident r) _) -> sanitizeIdent r) (NonEmptyArray.toArray bs))
              nextAliases = Array.foldl (flip Map.delete) aliases (Array.fromFoldable shadowed)
          in NeutralExpr (LetRec l (map (\(Tuple n rv) -> Tuple n (rewriteProps nextAliases rv)) bs) (rewriteProps nextAliases b))
        _ -> NeutralExpr (map go syn)
    rewrittenBody = if Array.null rawDecls then body else rewriteProps initAliases body
    finalDecls = map (\d ->
      let isBStr = d.ty == String && strVarIsBorrowSafe currentMod aritiesMap strBorrowFns Nothing d.varName rewrittenBody
          effTy = if d.ty == String && not isBStr then Any else d.ty
      in { varName: d.varName, param: d.param, prop: d.prop, ty: effTy, isBorrowStr: isBStr }
    ) rawDecls
    emitDecl d =
      let fb = fieldBase renames d.prop
      in case d.ty of
        Int -> "let " <> d.varName <> ": i64 = ((&" <> d.param <> ").__purust_borrow_" <> fb <> "()).unwrap_int();\n    "
        Number -> "let " <> d.varName <> ": f64 = ((&" <> d.param <> ").__purust_borrow_" <> fb <> "()).unwrap_number();\n    "
        Boolean -> "let " <> d.varName <> ": bool = ((&" <> d.param <> ").__purust_borrow_" <> fb <> "()).unwrap_bool();\n    "
        Char -> "let " <> d.varName <> ": char = ((&" <> d.param <> ").__purust_borrow_" <> fb <> "()).unwrap_char();\n    "
        String | d.isBorrowStr -> "let " <> d.varName <> "_guard = (&" <> d.param <> ").__purust_borrow_" <> fb <> "();\n    let " <> d.varName <> ": &str = (" <> d.varName <> "_guard).unwrap_string_ref();\n    "
        _ -> "let " <> d.varName <> ": crate::UnknownType = (" <> d.param <> ").get_" <> fb <> "();\n    "
    declsCode = String.joinWith "" (map emitDecl finalDecls)
    peelExit = if canPeel && not (Array.null finalDecls)
      then map (\pe -> { exitCond: pe.exitCond, exitArm: pe.exitArm }) peelCandidate
      else Nothing
  in if Array.null finalDecls
     then { decls: [], declsCode: "", body, peelExit: Nothing }
     else { decls: finalDecls, declsCode, body: rewrittenBody, peelExit }
