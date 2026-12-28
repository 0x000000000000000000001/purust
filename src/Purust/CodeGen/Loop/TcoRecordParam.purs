-- | TCO scalar closed-record parameter analysis.
module Purust.CodeGen.Loop.TcoRecordParam
  ( analyzeTcoScalarRecordParam
  , computeTcoRecValFns
  , matchTcoRecValCall
  , substRecordDeltaReads
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Analysis.RecordLayouts (TypedRecordLayouts, fieldKindBoxExpr, fieldKindMatchesType, fieldKindReadExpr, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldBoxExpr)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.TypeRepr (closedRecordStruct, codegenExprTypeWithValueEnums, extractAbsParams, extractAllArgTypes, extractFinalRetType, unwrapType, exprChildren, boundNames, stripCodegenWrappers, directCallName, localVarName, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent)
import Purust.CodeGen.Ir.Core (dedupArgs, hasTailSelfCall, inferTypeExpr)

analyzeTcoScalarRecordParam
  :: TypedRecordLayouts
  -> Map String String
  -> String
  -> Set.Set String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe
       { param :: String
       , paramIdx :: Int
       , dirtyVar :: String
       , structName :: Maybe String
       , exitFields :: Array { prop :: String, varName :: String, ty :: ExprType }
       , readOnlyBound :: Array (Tuple String ExprType)
       , extraParams :: Array String
       , extraParamPairs :: Array (Tuple String ExprType)
       , initCode :: String
       , initCodeBorrowed :: String
       , body :: NeutralExpr
       }
analyzeTcoScalarRecordParam typedLayouts renames currentMod knownRecordShapes aritiesMap globalClassFields bound fnName paramPairs body =
  let
    arity = Array.length paramPairs
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    matchesSelfHead h = directCallName currentMod h == Just fnName || localVarName h == Just fnName
    mentionsSelfExpr node = matchesSelfHead node || Array.any mentionsSelfExpr (exprChildren node)
    isSupportedScalarTy t = case unwrapType t of
      Int -> true
      Number -> true
      Boolean -> true
      _ -> false
    tryParam (Tuple pIdx (Tuple pNm pTy)) =
      let p = sanitizeIdent pNm
          isRecLike = case unwrapType pTy of
            Any -> true
            Record _ -> true
            _ -> false
          recFieldTy k = case unwrapType pTy of
            Record (Row fs _) -> case Array.find (\(Tuple fk _) -> fk == k) fs of
              Just (Tuple _ ft) | isSupportedScalarTy ft -> Just (unwrapType ft)
              _ -> Nothing
            _ -> Nothing
          mbStruct = map _.structName (closedRecordStruct typedLayouts renames knownRecordShapes pTy)
      in if p == "_" || not isRecLike || Set.member p (boundNames body) then Nothing
         else
           let
             emptySt = { fieldTys: Map.empty, updF: Set.empty, anyF: Set.empty, conflict: false, sawUpdate: false }
             mergeFieldTys m1 m2 =
               Array.foldl (\st (Tuple k t) -> case Map.lookup k st.m of
                 Nothing -> st { m = Map.insert k t st.m }
                 Just t0 -> if t0 == t then st else st { conflict = true }
               ) { m: m1, conflict: false } (Map.toUnfoldable m2 :: Array (Tuple String ExprType))
             mergeSt a b =
               let mf = mergeFieldTys a.fieldTys b.fieldTys
               in { fieldTys: mf.m, updF: Set.union a.updF b.updF, anyF: Set.union a.anyF b.anyF, conflict: a.conflict || b.conflict || mf.conflict, sawUpdate: a.sawUpdate || b.sawUpdate }
             addFieldTy k t st = case Map.lookup k st.fieldTys of
               Nothing -> st { fieldTys = Map.insert k t st.fieldTys }
               Just t0 -> if t0 == t then st else st { conflict = true }
             op1Exp op = case op of
               OpIntNegate -> Int
               OpIntBitNot -> Int
               OpNumberNegate -> Number
               OpBooleanNot -> Boolean
               _ -> Any
             op2Exp op = case op of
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
               OpBooleanOrd _ -> Boolean
               OpBooleanAnd -> Boolean
               OpBooleanOr -> Boolean
               _ -> Any
             checkExpr aliases isTail expTy curBound e@(NeutralExpr syn) = case syn of
               Typed ty inner ->
                 let nextExp = case unwrapType ty of
                       Any -> expTy
                       other -> other
                 in case stripCodegenWrappers inner of
                   NeutralExpr (Accessor base (GetProp k))
                     | Just v <- localVarName base, Set.member v aliases ->
                         let effT = if isSupportedScalarTy nextExp then nextExp else fromMaybe Any (recFieldTy k)
                         in if isSupportedScalarTy effT then Just (addFieldTy k effT emptySt)
                            else if effT == Any then Just (emptySt { anyF = Set.singleton k })
                            else Nothing
                   _ -> checkExpr aliases isTail nextExp curBound inner
               Syn.TypeApp inner _ -> checkExpr aliases isTail expTy curBound inner
               Accessor base (GetProp k)
                 | Just v <- localVarName base, Set.member v aliases ->
                     let fTy = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound e)
                         effTy = if isSupportedScalarTy fTy then fTy
                                 else if isSupportedScalarTy (unwrapType expTy) then unwrapType expTy
                                 else fromMaybe Any (recFieldTy k)
                     in if isSupportedScalarTy effTy then Just (addFieldTy k effTy emptySt)
                        else if effTy == Any then Just (emptySt { anyF = Set.singleton k })
                        else Nothing
               PrimOp (Op1 op a) ->
                 checkExpr aliases false (op1Exp op) curBound a
               PrimOp (Op2 op a b) -> do
                 let oExp = op2Exp op
                 ra <- checkExpr aliases false oExp curBound a
                 rb <- checkExpr aliases false oExp curBound b
                 pure (mergeSt ra rb)
               Local mbId lvl ->
                 let nm = identOf mbId lvl
                 in if Set.member nm aliases then
                      if isTail then Just emptySt else Nothing
                    else Just emptySt
               Let mbId lvl v b ->
                 let nm = identOf mbId lvl
                 in case localVarName v of
                   Just src | Set.member src aliases ->
                     checkExpr (Set.insert nm aliases) isTail expTy curBound b
                   _ -> do
                     rv <- checkExpr aliases false Any curBound v
                     let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                     rb <- checkExpr (Set.delete nm aliases) isTail expTy (Map.insert nm vTy curBound) b
                     pure (mergeSt rv rb)
               EffectPure v ->
                 checkExpr aliases isTail expTy curBound v
               EffectBind mbId lvl v b ->
                 let nm = identOf mbId lvl
                 in do
                   rv <- checkExpr aliases false Any curBound v
                   let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                   rb <- checkExpr (Set.delete nm aliases) isTail expTy (Map.insert nm vTy curBound) b
                   pure (mergeSt rv rb)
               Branch bs def -> do
                 rConds <- traverse (\(Pair c _) -> checkExpr aliases false Boolean curBound c) (NonEmptyArray.toArray bs)
                 rArms <- traverse (\(Pair _ b) -> checkExpr aliases isTail expTy curBound b) (NonEmptyArray.toArray bs)
                 rDef <- checkExpr aliases isTail expTy curBound def
                 pure (Array.foldl mergeSt rDef (rConds <> rArms))
               App _ _ ->
                 let peelApp expr = case stripCodegenWrappers expr of
                       NeutralExpr (App f as) ->
                         let inner = peelApp f
                         in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
                       other -> { head: other, args: [] }
                     pa = peelApp e
                     isCtorHead h = case stripCodegenWrappers h of
                       NeutralExpr (CtorDef _ _ _ _) -> true
                       NeutralExpr (Var (Qualified _ (Ident nm))) ->
                         case SCU.charAt 0 nm of
                           Just ch -> ch >= 'A' && ch <= 'Z'
                           Nothing -> false
                       _ -> false
                 in if matchesSelfHead pa.head && Array.length pa.args == arity then
                      if not isTail then Nothing
                      else
                        Array.foldl (\mbAcc (Tuple i a) -> do
                          acc <- mbAcc
                          if i == pIdx then
                            case stripCodegenWrappers a of
                              NeutralExpr (Local _ _) | Just v <- localVarName a, Set.member v aliases ->
                                pure acc
                              NeutralExpr (Update uBase props)
                                | Just v <- localVarName uBase, Set.member v aliases ->
                                    Array.foldl (\mbP (Prop k pv) -> do
                                      pAcc <- mbP
                                      let pvInf = unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields curBound pv)
                                          pvTy = if isSupportedScalarTy pvInf then pvInf else fromMaybe pvInf (recFieldTy k)
                                          isAliasFieldCopy = case stripCodegenWrappers pv of
                                            NeutralExpr (Accessor ab (GetProp _)) ->
                                              case localVarName ab of
                                                Just av -> Set.member av aliases
                                                Nothing -> false
                                            _ -> false
                                      guard (isSupportedScalarTy pvTy || (pvTy == Any && isAliasFieldCopy))
                                      rPv <- checkExpr aliases false (if isSupportedScalarTy pvTy then pvTy else Any) curBound pv
                                      let st1 = if isSupportedScalarTy pvTy
                                            then addFieldTy k pvTy (rPv { updF = Set.insert k rPv.updF, sawUpdate = true })
                                            else rPv { anyF = Set.insert k rPv.anyF, updF = Set.insert k rPv.updF, sawUpdate = true }
                                      pure (mergeSt pAcc st1)
                                    ) (Just acc) props
                              _ -> Nothing
                          else do
                            ra <- checkExpr aliases false Any curBound a
                            pure (mergeSt acc ra)
                        ) (Just emptySt) (Array.mapWithIndex Tuple pa.args)
                    else if isTail && (isCtorHead pa.head || not (mentionsSelfExpr e)) then
                      Array.foldl (\mbAcc a -> do
                        acc <- mbAcc
                        ra <- checkExpr aliases true Any curBound a
                        pure (mergeSt acc ra)
                      ) (Just emptySt) pa.args
                    else
                      Array.foldl (\mbAcc ch -> do
                        acc <- mbAcc
                        rc <- checkExpr aliases false Any curBound ch
                        pure (mergeSt acc rc)
                      ) (Just emptySt) (exprChildren e)
               Lit (LitRecord props) ->
                 Array.foldl (\mbAcc (Prop _ fv) -> do
                   acc <- mbAcc
                   rf <- checkExpr aliases isTail Any curBound fv
                   pure (mergeSt acc rf)
                 ) (Just emptySt) props
               CtorSaturated _ _ _ _ fs ->
                 Array.foldl (\mbAcc (Tuple _ fv) -> do
                   acc <- mbAcc
                   rf <- checkExpr aliases isTail Any curBound fv
                   pure (mergeSt acc rf)
                 ) (Just emptySt) fs
               Abs _ _ -> if Set.isEmpty (Set.intersection aliases (freeVariables e)) then Just emptySt else Nothing
               UncurriedAbs _ _ -> if Set.isEmpty (Set.intersection aliases (freeVariables e)) then Just emptySt else Nothing
               UncurriedEffectAbs _ _ -> if Set.isEmpty (Set.intersection aliases (freeVariables e)) then Just emptySt else Nothing
               LetRec _ _ _ -> if Set.isEmpty (Set.intersection aliases (freeVariables e)) then Just emptySt else Nothing
               Update uBase props ->
                 if Set.isEmpty (Set.intersection aliases (freeVariables uBase)) then
                   let propTail = isTail && not (mentionsSelfExpr e)
                   in Array.foldl (\mbAcc (Prop _ pv) -> do
                     acc <- mbAcc
                     rp <- checkExpr aliases propTail Any curBound pv
                     pure (mergeSt acc rp)
                   ) (Just emptySt) props
                 else Nothing
               _ ->
                 Array.foldl (\mbAcc ch -> do
                   acc <- mbAcc
                   rc <- checkExpr aliases false Any curBound ch
                   pure (mergeSt acc rc)
                 ) (Just emptySt) (exprChildren e)
           in case checkExpr (Set.singleton p) true Any bound body of
             Just st | st.sawUpdate && not st.conflict && Set.isEmpty (Set.difference st.anyF (Set.fromFoldable (Map.keys st.fieldTys))) ->
               let allFields = Array.sort (Array.fromFoldable (Map.keys st.fieldTys))
                   usedNms = Set.union (boundNames body) (Set.fromFoldable (map (sanitizeIdent <<< (\(Tuple n _) -> n)) paramPairs))
                   dirtyVar = "__tsr_dirty_" <> p
                   fieldSpecs = Array.mapWithIndex (\i k ->
                     { prop: k
                     , varName: "__tsr_" <> p <> "_" <> fieldBase renames k
                     , ty: fromMaybe Int (Map.lookup k st.fieldTys)
                     , updated: Set.member k st.updF
                     , lvl: Level (-700 - i)
                     }
                   ) allFields
                   updatedSpecs = Array.filter _.updated fieldSpecs
                   readOnlySpecs = Array.filter (not <<< _.updated) fieldSpecs
                   fieldMap = Map.fromFoldable (map (\f -> Tuple f.prop f) fieldSpecs)
                   noClash = not (Set.member dirtyVar usedNms) && Array.all (\f -> not (Set.member f.varName usedNms)) fieldSpecs
               in if Array.length allFields >= 1 && Array.length allFields <= 10 && not (Array.null updatedSpecs) && noClash then
                    let
                      dirtyLvl = Level (-749)
                      dirtyExpr = NeutralExpr (Typed Boolean (NeutralExpr (Local (Just (Ident dirtyVar)) dirtyLvl)))
                      pLocalExpr = NeutralExpr (Typed pTy (NeutralExpr (Local (Just (Ident p)) (Level (-1)))))
                      rewrite aliases e@(NeutralExpr syn) = case syn of
                        Typed ty inner -> case stripCodegenWrappers inner of
                          NeutralExpr (Accessor base (GetProp k))
                            | Just v <- localVarName base, Set.member v aliases, Just f <- Map.lookup k fieldMap ->
                                NeutralExpr (Typed ty (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))))
                          _ -> NeutralExpr (Typed ty (rewrite aliases inner))
                        Accessor base (GetProp k)
                          | Just v <- localVarName base, Set.member v aliases, Just f <- Map.lookup k fieldMap ->
                              NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))
                        Local mbId lvl ->
                          let nm = identOf mbId lvl
                          in if Set.member nm aliases then pLocalExpr else e
                        Let mbId lvl v b ->
                          let nm = identOf mbId lvl
                          in case localVarName v of
                            Just src | Set.member src aliases ->
                              rewrite (Set.insert nm aliases) b
                            _ -> NeutralExpr (Let mbId lvl (rewrite aliases v) (rewrite (Set.delete nm aliases) b))
                        EffectPure v -> NeutralExpr (EffectPure (rewrite aliases v))
                        EffectBind mbId lvl v b ->
                          let nm = identOf mbId lvl
                          in NeutralExpr (EffectBind mbId lvl (rewrite aliases v) (rewrite (Set.delete nm aliases) b))
                        App _ _ ->
                          let peelApp expr = case stripCodegenWrappers expr of
                                NeutralExpr (App f as) ->
                                  let inner = peelApp f
                                  in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
                                other -> { head: other, args: [] }
                              pa = peelApp e
                          in if matchesSelfHead pa.head && Array.length pa.args == arity then
                               let updInfo = case Array.index pa.args pIdx >>= (Just <<< stripCodegenWrappers) of
                                     Just (NeutralExpr (Update _ props)) ->
                                       let pm = Map.fromFoldable (map (\(Prop k pv) -> Tuple k (rewrite aliases pv)) props)
                                       in { isUpd: true, propMap: pm }
                                     _ -> { isUpd: false, propMap: Map.empty }
                                   baseArgs = Array.mapWithIndex (\i a -> if i == pIdx then pLocalExpr else rewrite aliases a) pa.args
                                   extraArgs = map (\f ->
                                     fromMaybe (NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))) (Map.lookup f.prop updInfo.propMap)
                                   ) updatedSpecs <> [ if updInfo.isUpd then NeutralExpr (Typed Boolean (NeutralExpr (Lit (LitBoolean true)))) else dirtyExpr ]
                               in case NonEmptyArray.fromArray (baseArgs <> extraArgs) of
                                 Just nea -> NeutralExpr (App pa.head nea)
                                 Nothing -> e
                             else NeutralExpr (map (rewrite aliases) syn)
                        _ -> NeutralExpr (map (rewrite aliases) syn)
                      rustTyOf t = case unwrapType t of
                        Number -> "f64"
                        Boolean -> "bool"
                        _ -> "i64"
                      unwrapOf t = case unwrapType t of
                        Number -> "unwrap_number()"
                        Boolean -> "unwrap_bool()"
                        _ -> "unwrap_int()"
                      initField isBorrowed f =
                        let mutKw = if f.updated then "mut " else ""
                            pRef = if isBorrowed then p else "&" <> p
                            readExpr = case mbStruct of
                              Just sn ->
                                let directVal = case lookupRecordFieldKind typedLayouts sn f.prop of
                                      Just fk ->
                                        if fieldKindMatchesType fk f.ty then fieldKindReadExpr currentMod fk ("__rr." <> recordFieldIdent renames f.prop)
                                        else fieldKindBoxExpr fk ("__rr." <> recordFieldIdent renames f.prop) <> "." <> unwrapOf f.ty
                                      Nothing -> case lookupRecordRefFieldKind typedLayouts sn f.prop of
                                        Just rk -> refFieldBoxExpr rk ("__rr." <> recordFieldIdent renames f.prop) <> "." <> unwrapOf f.ty
                                        Nothing -> "__rr." <> recordFieldIdent renames f.prop <> ".as_ref().unwrap()." <> unwrapOf f.ty
                                in "{ let __rb = " <> pRef <> "; if let std::option::Option::Some(__rr) = purust_core::" <> sn <> "::borrow_from_value(__rb) { " <> directVal <> " } else { (__rb.__purust_borrow_" <> fieldBase renames f.prop <> "_slow())." <> unwrapOf f.ty <> " } }"
                              Nothing -> "((" <> pRef <> ").__purust_borrow_" <> fieldBase renames f.prop <> "())." <> unwrapOf f.ty
                        in "let " <> mutKw <> f.varName <> ": " <> rustTyOf f.ty <> " = " <> readExpr <> ";\n    "
                      initCode =
                        String.joinWith "" (map (initField false) fieldSpecs) <> "let mut " <> dirtyVar <> ": bool = false;\n    "
                      initCodeBorrowed =
                        String.joinWith "" (map (initField true) fieldSpecs) <> "let mut " <> dirtyVar <> ": bool = false;\n    "
                      readOnlyBound = map (\f -> Tuple f.varName f.ty) readOnlySpecs
                      extraParams = map _.varName updatedSpecs <> [ dirtyVar ]
                      extraParamPairs = map (\f -> Tuple f.varName f.ty) updatedSpecs <> [ Tuple dirtyVar Boolean ]
                      exitFields = map (\f -> { prop: f.prop, varName: f.varName, ty: f.ty }) updatedSpecs
                    in Just
                         { param: p
                         , paramIdx: pIdx
                         , dirtyVar
                         , structName: mbStruct
                         , exitFields
                         , readOnlyBound
                         , extraParams
                         , extraParamPairs
                         , initCode
                         , initCodeBorrowed
                         , body: rewrite (Set.singleton p) body
                         }
                  else Nothing
             _ -> Nothing
  in Array.findMap tryParam (Array.mapWithIndex Tuple paramPairs)

allExitsAreParam :: String -> String -> String -> Int -> NeutralExpr -> Boolean
allExitsAreParam currentMod fnName paramName arity = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  peel e = case stripCodegenWrappers e of
    NeutralExpr (App f as) ->
      let inner = peel f
      in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
    other -> { head: other, args: [] }
  go e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> localVarName e == Just paramName
    NeutralExpr (Branch bs def) ->
      Array.all (\(Pair _ b) -> go b) (NonEmptyArray.toArray bs) && go def
    NeutralExpr (Let mbId lvl _ b) ->
      identOf mbId lvl /= paramName && go b
    NeutralExpr (App _ _) ->
      let pa = peel e
      in (directCallName currentMod pa.head == Just fnName || localVarName pa.head == Just fnName)
           && Array.length pa.args == arity
    NeutralExpr (Fail _) -> true
    _ -> false

substRecordDeltaReads
  :: String
  -> NeutralExpr
  -> Map String { varName :: String, ty :: ExprType, lvl :: Level }
  -> NeutralExpr
  -> NeutralExpr
substRecordDeltaReads targetName rInExpr deltaMap = go
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  replaceBase e@(NeutralExpr syn) = case syn of
    Typed ty inner -> NeutralExpr (Typed ty (replaceBase inner))
    Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (replaceBase inner) t)
    Local _ _ | localVarName e == Just targetName -> stripCodegenWrappers rInExpr
    _ -> e
  go e@(NeutralExpr syn) =
    if not (Set.member targetName (freeVariables e)) then e
    else case syn of
      Accessor base (GetProp k) | localVarName base == Just targetName ->
        case Map.lookup k deltaMap of
          Just f -> NeutralExpr (Typed f.ty (NeutralExpr (Local (Just (Ident f.varName)) f.lvl)))
          Nothing -> NeutralExpr (Accessor (replaceBase base) (GetProp k))
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
        in NeutralExpr (Let mbId lvl (go v) (if nm == targetName then b else go b))
      EffectBind mbId lvl v b ->
        let nm = identOf mbId lvl
        in NeutralExpr (EffectBind mbId lvl (go v) (if nm == targetName then b else go b))
      Abs ps b ->
        if Array.any (\(Tuple m l) -> identOf m l == targetName) (NonEmptyArray.toArray ps) then e
        else NeutralExpr (Abs ps (go b))
      UncurriedAbs ps b ->
        if Array.any (\(Tuple m l) -> identOf m l == targetName) ps then e
        else NeutralExpr (UncurriedAbs ps (go b))
      UncurriedEffectAbs ps b ->
        if Array.any (\(Tuple m l) -> identOf m l == targetName) ps then e
        else NeutralExpr (UncurriedEffectAbs ps (go b))
      LetRec l bs b ->
        if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetName) (NonEmptyArray.toArray bs) then e
        else NeutralExpr (LetRec l (map (\(Tuple n v) -> Tuple n (go v)) bs) (go b))
      _ -> NeutralExpr (map go syn)

matchTcoRecValCall
  :: String
  -> Map String { structName :: Maybe String, recIdx :: Int, arity :: Int, deltaFields :: Maybe (Array (Tuple String ExprType)) }
  -> NeutralExpr
  -> Maybe { fnName :: String, structName :: Maybe String, recIdx :: Int, arity :: Int, deltaFields :: Maybe (Array (Tuple String ExprType)), args :: Array NeutralExpr }
matchTcoRecValCall currentMod tcoRecValFns expr =
  let peel e = case stripCodegenWrappers e of
        NeutralExpr (App f as) ->
          let inner = peel f
          in { head: inner.head, args: inner.args <> NonEmptyArray.toArray as }
        NeutralExpr (UncurriedApp f as) -> { head: f, args: as }
        other -> { head: other, args: [] }
      p = peel expr
  in do
    fnName <- directCallName currentMod p.head
    info <- Map.lookup fnName tcoRecValFns
    guard (Array.length p.args == info.arity)
    pure { fnName, structName: info.structName, recIdx: info.recIdx, arity: info.arity, deltaFields: info.deltaFields, args: p.args }

computeTcoRecValFns
  :: TypedRecordLayouts
  -> Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Set.Set String
  -> Boolean
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String { structName :: Maybe String, recIdx :: Int, arity :: Int, deltaFields :: Maybe (Array (Tuple String ExprType)) }
computeTcoRecValFns typedLayouts renames valueEnums modNameStr knownRecordShapes aritiesMap globalClassFields blockedNames skipStandardMod groups =
  if skipStandardMod then Map.empty
  else Map.fromFoldable $ Array.concatMap (\g ->
    if not (g.recursive && Array.length g.bindings == 1) then []
    else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) -> do
      let rawSan = sanitizeIdent rawNm
          identName = modNameStr <> "_" <> rawSan
      guard (rawSan /= "main" && not (Set.member identName blockedNames))
      let inferredType = fromMaybe (inferTypeExpr modNameStr aritiesMap globalClassFields Map.empty bExpr) (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes inferredType
          retType = extractFinalRetType inferredType
      guard (Array.length argTypes > 0)
      guard (not (Array.any (\t -> case unwrapType t of
        Func _ _ -> true
        _ -> false) argTypes))
      guard (codegenExprTypeWithValueEnums valueEnums modNameStr true retType == "crate::UnknownType")
      let innerExpr = case bExpr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> bExpr
      Tuple paramsArr body <- extractAbsParams (Array.length argTypes) innerExpr
      let deduped = dedupArgs paramsArr
          paramPairs = Array.zip deduped argTypes
          bound = Map.fromFoldable (map (\(Tuple k v) -> Tuple (if k == "_" then "_" else sanitizeIdent k) v) paramPairs)
          mbLoop = Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
      guard (hasTailSelfCall modNameStr mbLoop body)
      sr <- analyzeTcoScalarRecordParam typedLayouts renames modNameStr knownRecordShapes aritiesMap globalClassFields bound identName paramPairs body
      pTy <- Array.index argTypes sr.paramIdx
      guard (codegenExprTypeWithValueEnums valueEnums modNameStr true pTy == "crate::UnknownType")
      let isAllParam = allExitsAreParam modNameStr identName sr.param (Array.length argTypes + Array.length sr.extraParams) sr.body
          deltaFields = if isAllParam then Just (map (\f -> Tuple f.prop f.ty) sr.exitFields) else Nothing
          mbClosedSn = do
            recRet <- closedRecordStruct typedLayouts renames knownRecordShapes retType
            guard (recRet.structName /= "Record_a" && sr.structName == Just recRet.structName)
            pure recRet.structName
      guard (isJust deltaFields || isJust mbClosedSn)
      pure (Tuple identName { structName: mbClosedSn, recIdx: sr.paramIdx, arity: Array.length argTypes, deltaFields })
    ) g.bindings
  ) groups

