-- | Two-list amortized FIFO queue loop parameter, pop-let, and update analysis.
module Purust.CodeGen.List.TwoListQueueAnalysis
  ( queueAliasesFor
  , matchTwoListPopHelper
  , rewriteTwoListPopJustArm
  , matchTwoListPopLet
  , matchTwoListQueueUpdate
  , matchTwoListQueueLetUpdate
  , emitTwoListQueueInit
  , analyzeTwoListQueueParam
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.RecordLayouts (TypedRecordLayouts, fieldKindBoxExpr, lookupRecordFieldKind, lookupRecordRefFieldKind, refFieldBoxExpr)
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (ArrayIntrinsic(..), QueueElemKind(..), TwoListQueueInfo, TwoListQueueUpdate(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boundNames, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAllArgTypes, extractFoldStep2, fieldBase, freeVariables, inlineJoinThunk, localVarName, recordFieldIdent, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, substLocalVar)
import Purust.CodeGen.Ir.Analysis (uniqueRecordShapeForField, extractFusedPeekBranch)
import Purust.CodeGen.List.StackListAnalysis (isListConsCtor)

queueAliasesFor :: TwoListQueueInfo -> Map String TwoListQueueInfo -> Set String
queueAliasesFor ql qMap =
  Set.fromFoldable $ Array.mapMaybe (\(Tuple k v) -> if v.varName == ql.varName then Just k else Nothing) (Map.toUnfoldable qMap :: Array (Tuple String TwoListQueueInfo))

matchTwoListPopHelper
  :: String
  -> Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> NeutralExpr
  -> Maybe { frontField :: String, backField :: String, qExpr :: NeutralExpr }
matchTwoListPopHelper currentMod localCtorHelpers expr =
  let callParts = case stripCodegenWrappers expr of
        NeutralExpr (App fn args) | [ qE ] <- NonEmptyArray.toArray args ->
          directCallName currentMod fn <#> \fnNm -> { fnNm, qExpr: qE }
        NeutralExpr (UncurriedApp fn [ qE ]) ->
          directCallName currentMod fn <#> \fnNm -> { fnNm, qExpr: qE }
        _ -> Nothing
      isListTag c e = case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) subj))
          | (mbM == Just (ModuleName "Data.List.Types") || (isNothing mbM && currentMod == "Data_List_Types"))
          , sanitizeIdent cn == c -> Just subj
        _ -> Nothing
      isPropOf pNm e = case stripCodegenWrappers e of
        NeutralExpr (Accessor base (GetProp k)) | localVarName base == Just pNm -> Just k
        _ -> Nothing
      isListField fIdx subj e = case stripCodegenWrappers e of
        NeutralExpr (Accessor b (GetCtorField (Qualified mbM _) _ (ProperName "List") (Ident "Cons") _ idx))
          | idx == fIdx && (mbM == Just (ModuleName "Data.List.Types") || (isNothing mbM && currentMod == "Data_List_Types")) ->
              subj b
        _ -> false
      isNilList e = case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "List") (Ident "Nil") []) ->
          mbM == Just (ModuleName "Data.List.Types") || (isNothing mbM && currentMod == "Data_List_Types")
        NeutralExpr (Var (Qualified mbM (Ident "Nil"))) ->
          mbM == Just (ModuleName "Data.List.Types") || (isNothing mbM && currentMod == "Data_List_Types")
        _ -> false
      isNothingMaybe e = case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "Maybe") (Ident "Nothing") []) ->
          mbM == Just (ModuleName "Data.Maybe") || (isNothing mbM && currentMod == "Data_Maybe")
        NeutralExpr (Var (Qualified mbM (Ident "Nothing"))) ->
          mbM == Just (ModuleName "Data.Maybe") || (isNothing mbM && currentMod == "Data_Maybe")
        _ -> false
      matchJustTuple e = case stripCodegenWrappers e of
        NeutralExpr (CtorSaturated (Qualified mbM _) _ (ProperName "Maybe") (Ident "Just") [ Tuple _ inner ])
          | mbM == Just (ModuleName "Data.Maybe") || (isNothing mbM && currentMod == "Data_Maybe") ->
              case stripCodegenWrappers inner of
                NeutralExpr (CtorSaturated (Qualified tMbM _) _ (ProperName "Tuple") (Ident "Tuple") [ Tuple _ a, Tuple _ b ])
                  | tMbM == Just (ModuleName "Data.Tuple") || (isNothing tMbM && currentMod == "Data_Tuple") -> Just (Tuple a b)
                NeutralExpr (App tFn tAs)
                  | directCallName currentMod tFn == Just "Data_Tuple_Tuple"
                  , [ a, b ] <- NonEmptyArray.toArray tAs -> Just (Tuple a b)
                _ -> Nothing
        _ -> Nothing
      isReverseOf pNm e = case stripCodegenWrappers e of
        NeutralExpr (App fn args)
          | directCallName currentMod fn == Just "Data_List_reverse"
          , [ arg ] <- NonEmptyArray.toArray args -> isPropOf pNm arg
        NeutralExpr (UncurriedApp fn [ arg ])
          | directCallName currentMod fn == Just "Data_List_reverse" -> isPropOf pNm arg
        _ -> Nothing
      checkBody p0 body = case stripCodegenWrappers body of
        NeutralExpr (Branch bs def) ->
          let arms = NonEmptyArray.toArray bs
              matchedArms = case arms of
                [ Pair c1 a1, Pair c2 a2 ] -> do
                  s1 <- isListTag "Cons" c1
                  ff <- isPropOf p0 s1
                  s2 <- isListTag "Nil" c2
                  ff2 <- isPropOf p0 s2
                  guard (ff == ff2)
                  pure { frontField: ff, consArm: a1, nilArm: a2 }
                [ Pair c1 a1 ] -> do
                  s1 <- isListTag "Cons" c1
                  ff <- isPropOf p0 s1
                  pure { frontField: ff, consArm: a1, nilArm: def }
                _ -> Nothing
          in do
            { frontField, consArm, nilArm } <- matchedArms
            Tuple cHead cTail <- matchJustTuple consArm
            let isFrontProp b = isPropOf p0 b == Just frontField
            guard (isListField 0 isFrontProp cHead)
            -- Verify nilArm reverses backField and splits Cons/Nil
            { revId, revLvl, revVal, revBody } <- case stripCodegenWrappers nilArm of
              NeutralExpr (Let revId revLvl revVal revBody) -> Just { revId, revLvl, revVal, revBody }
              _ -> Nothing
            backField <- isReverseOf p0 revVal
            guard (backField /= frontField)
            let revNm = fromMaybe ("lvl_" <> show (unwrap revLvl)) (map (\(Ident n) -> sanitizeIdent n) revId)
            -- Verify cTail is Update p0 [front = tail(p0.front)] or LitRecord { front = tail(p0.front), back = p0.back }
            let tailOk = case stripCodegenWrappers cTail of
                  NeutralExpr (Update b [ Prop k v ]) ->
                    localVarName b == Just p0 && k == frontField && isListField 1 isFrontProp v
                  NeutralExpr (Lit (LitRecord ps)) | Array.length ps == 2 ->
                    Array.any (\(Prop k v) -> k == frontField && isListField 1 isFrontProp v) ps
                      && Array.any (\(Prop k v) -> k == backField && isPropOf p0 v == Just backField) ps
                  _ -> false
            guard tailOk
            { rbs, rdef } <- case stripCodegenWrappers revBody of
              NeutralExpr (Branch rbs rdef) -> Just { rbs, rdef }
              _ -> Nothing
            let rMatched = case NonEmptyArray.toArray rbs of
                  [ Pair rc1 ra1, Pair rc2 ra2 ] -> do
                    rs1 <- isListTag "Cons" rc1
                    guard (localVarName rs1 == Just revNm)
                    rs2 <- isListTag "Nil" rc2
                    guard (localVarName rs2 == Just revNm)
                    pure { rCons: ra1, rNil: ra2 }
                  [ Pair rc1 ra1 ] -> do
                    rs1 <- isListTag "Cons" rc1
                    guard (localVarName rs1 == Just revNm)
                    pure { rCons: ra1, rNil: rdef }
                  _ -> Nothing
            { rCons, rNil } <- rMatched
            guard (isNothingMaybe rNil)
            Tuple rHead rTail <- matchJustTuple rCons
            guard (isListField 0 (\b -> localVarName b == Just revNm) rHead)
            rps <- case stripCodegenWrappers rTail of
              NeutralExpr (Lit (LitRecord rps)) -> Just rps
              _ -> Nothing
            guard (Array.length rps == 2)
            guard (Array.any (\(Prop k v) -> k == frontField && isListField 1 (\b -> localVarName b == Just revNm) v) rps)
            guard (Array.any (\(Prop k v) -> k == backField && isNilList v) rps)
            pure { frontField, backField }
        _ -> Nothing
  in do
    { fnNm, qExpr } <- callParts
    helper <- Map.lookup fnNm localCtorHelpers
    p0 <- case helper.params of
      [ p0 ] -> Just p0
      _ -> Nothing
    { frontField, backField } <- checkBody p0 helper.body
    pure { frontField, backField, qExpr }

rewriteTwoListPopJustArm :: String -> String -> String -> String -> NeutralExpr -> Maybe NeutralExpr
rewriteTwoListPopJustArm currentMod fieldVar elemVar qTailVar = go (Set.singleton fieldVar)
  where
  identOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)
  isTupleProj fIdx aliases e = case stripCodegenWrappers e of
    NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName "Tuple") (Ident "Tuple") _ idx))
      | idx == fIdx
      , mbM == Just (ModuleName "Data.Tuple") || (isNothing mbM && currentMod == "Data_Tuple")
      , Just bNm <- localVarName base
      , Set.member bNm aliases -> true
    _ -> false
  go aliases e@(NeutralExpr syn)
    | Set.isEmpty (Set.intersection aliases (freeVariables e)) = Just e
    | isTupleProj 0 aliases e = Just (NeutralExpr (Local (Just (Ident elemVar)) (Level (-960))))
    | isTupleProj 1 aliases e = Just (NeutralExpr (Local (Just (Ident qTailVar)) (Level (-961))))
    | otherwise = case syn of
        Typed ty inn -> map (NeutralExpr <<< Typed ty) (go aliases inn)
        Syn.TypeApp inn t -> map (\i -> NeutralExpr (Syn.TypeApp i t)) (go aliases inn)
        Local mbId lvl
          | Set.member (identOf mbId lvl) aliases -> Nothing
          | otherwise -> Just e
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case localVarName v of
            Just vNm | Set.member vNm aliases -> go (Set.insert nm aliases) b
            _ ->
              if isTupleProj 0 aliases v && nm /= elemVar && not (Set.member elemVar (boundNames b)) then
                go (Set.delete nm aliases) (substLocalVar nm (NeutralExpr (Local (Just (Ident elemVar)) (Level (-960)))) b)
              else if isTupleProj 1 aliases v && nm /= qTailVar && not (Set.member qTailVar (boundNames b)) then
                go (Set.delete nm aliases) (substLocalVar nm (NeutralExpr (Local (Just (Ident qTailVar)) (Level (-961)))) b)
              else do
                v' <- go aliases v
                b' <- go (Set.delete nm aliases) b
                pure (NeutralExpr (Let mbId lvl v' b'))
        App fn args -> NeutralExpr <$> (App <$> go aliases fn <*> traverse (go aliases) args)
        UncurriedApp fn args -> NeutralExpr <$> (UncurriedApp <$> go aliases fn <*> traverse (go aliases) args)
        UncurriedEffectApp fn args -> NeutralExpr <$> (UncurriedEffectApp <$> go aliases fn <*> traverse (go aliases) args)
        Accessor base acc -> map (\b -> NeutralExpr (Accessor b acc)) (go aliases base)
        Update base ps -> NeutralExpr <$> (Update <$> go aliases base <*> traverse (\(Prop k v) -> map (Prop k) (go aliases v)) ps)
        CtorSaturated q ct tn cn fs -> map (NeutralExpr <<< CtorSaturated q ct tn cn) (traverse (\(Tuple k v) -> map (Tuple k) (go aliases v)) fs)
        PrimOp (Op1 op a) -> map (\a' -> NeutralExpr (PrimOp (Op1 op a'))) (go aliases a)
        PrimOp (Op2 op a b) -> (\a' b' -> NeutralExpr (PrimOp (Op2 op a' b'))) <$> go aliases a <*> go aliases b
        Lit (LitArray xs) -> map (NeutralExpr <<< Lit <<< LitArray) (traverse (go aliases) xs)
        Lit (LitRecord ps) -> map (NeutralExpr <<< Lit <<< LitRecord) (traverse (\(Prop k v) -> map (Prop k) (go aliases v)) ps)
        Branch bs def -> do
          bs' <- traverse (\(Pair c b) -> Pair <$> go aliases c <*> go aliases b) bs
          def' <- go aliases def
          pure (NeutralExpr (Branch bs' def'))
        Abs ps b ->
          if Array.any (\(Tuple m l) -> Set.member (identOf m l) aliases) (NonEmptyArray.toArray ps) then Just e
          else map (NeutralExpr <<< Abs ps) (go aliases b)
        UncurriedAbs ps b ->
          if Array.any (\(Tuple m l) -> Set.member (identOf m l) aliases) ps then Just e
          else map (NeutralExpr <<< UncurriedAbs ps) (go aliases b)
        _ -> Nothing

matchTwoListPopLet
  :: String
  -> Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> Map String TwoListQueueInfo
  -> String
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { ql :: TwoListQueueInfo, elemVar :: String, qTailVar :: String, rwJustArm :: NeutralExpr, nothingArm :: NeutralExpr }
matchTwoListPopLet currentMod localCtorHelpers twoListQueues name val body = do
  popInfo <- matchTwoListPopHelper currentMod localCtorHelpers val
  qNm <- localVarName popInfo.qExpr
  ql <- Map.lookup qNm twoListQueues
  guard (ql.frontField == popInfo.frontField && ql.backField == popInfo.backField)
  let chkVar = "__vd_chk_" <> name
      elemVar = "__vd_el_" <> name
      qTailVar = "__vd_tl_" <> name
  br <- extractFusedPeekBranch name chkVar body
  rwJustArm <- rewriteTwoListPopJustArm currentMod chkVar elemVar qTailVar br.justArm
  pure { ql, elemVar, qTailVar, rwJustArm, nothingArm: br.nothingArm }

matchTwoListQueueUpdate :: String -> Set String -> String -> String -> NeutralExpr -> Maybe TwoListQueueUpdate
matchTwoListQueueUpdate currentMod aliases frontField backField expr =
  let stdListSpec =
        { adtMod: "Data_List_Types"
        , adtModDotted: "Data.List.Types"
        , adtTypeName: "List"
        , nilCtorName: "Nil"
        , consCtorName: "Cons"
        , payloadTy: Any
        , payloadRepr: "crate::UnknownType"
        , payloadIsValue: true
        , payloadIsCopy: false
        }
  in case localVarName expr of
    Just nm | Set.member nm aliases -> Just QueueUpdSame
    _ -> case stripCodegenWrappers expr of
      NeutralExpr (Update base [ Prop k val ])
        | k == backField
        , Just bNm <- localVarName base
        , Set.member bNm aliases
        , Just (Tuple elem tl) <- isListConsCtor currentMod stdListSpec val
        , NeutralExpr (Accessor tlBase (GetProp tlK)) <- stripCodegenWrappers tl
        , tlK == backField
        , localVarName tlBase == Just bNm ->
            Just (QueueUpdPush elem)
      NeutralExpr (Lit (LitRecord ps))
        | Array.length ps == 2 ->
            let mbFront = Array.find (\(Prop k _) -> k == frontField) ps
                mbBack = Array.find (\(Prop k _) -> k == backField) ps
            in case mbFront, mbBack of
              Just (Prop _ fVal), Just (Prop _ bVal)
                | NeutralExpr (Accessor fBase (GetProp fK)) <- stripCodegenWrappers fVal
                , fK == frontField
                , Just bNm <- localVarName fBase
                , Set.member bNm aliases
                , Just (Tuple elem tl) <- isListConsCtor currentMod stdListSpec bVal
                , NeutralExpr (Accessor tlBase (GetProp tlK)) <- stripCodegenWrappers tl
                , tlK == backField
                , localVarName tlBase == Just bNm ->
                    Just (QueueUpdPush elem)
              _, _ -> Nothing
      _ -> Nothing

matchTwoListQueueLetUpdate
  :: String
  -> Map String TwoListQueueInfo
  -> NeutralExpr
  -> NeutralExpr
  -> Maybe { ql :: TwoListQueueInfo }
matchTwoListQueueLetUpdate currentMod twoListQueues val body =
  if Map.isEmpty twoListQueues then Nothing
  else
  let bodyFvs = freeVariables body
  in Array.findMap (\ql ->
    let aliases = queueAliasesFor ql twoListQueues
    in case matchTwoListQueueUpdate currentMod aliases ql.frontField ql.backField val of
      Just _ | Set.isEmpty (Set.intersection aliases bodyFvs) -> Just { ql }
      _ -> Nothing
  ) (Array.fromFoldable twoListQueues)

emitTwoListQueueInit :: TypedRecordLayouts -> Map String String -> Set String -> String -> TwoListQueueInfo -> String
emitTwoListQueueInit typedLayouts renames knownRecordShapes currentMod ql =
  let listPrefix = if currentMod == "Data_List_Types" then "crate::" else "Purs_Data_List_Types::"
      tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
      elemRustTy = case ql.elemKind of
        QueueTupleIntInt -> "(i64, i64)"
        QueueInt -> "i64"
        QueueValue -> "crate::UnknownType"
      unboxEl hRef = case ql.elemKind of
        QueueTupleIntInt ->
          "{ let " <> tuplePrefix <> "Tuple::Tuple(ref __vt0, ref __vt1) = *" <> hRef <> ".unwrap_class::<" <> tuplePrefix <> "Tuple>(); (__vt0.unwrap_int(), __vt1.unwrap_int()) }"
        QueueInt -> hRef <> ".unwrap_int()"
        QueueValue -> hRef <> ".clone()"
      borrowProp prop =
        case uniqueRecordShapeForField renames knownRecordShapes prop of
          Just rec -> case lookupRecordFieldKind typedLayouts rec.structName prop of
            Just fk ->
              "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> ql.paramName <> ") { std::borrow::Cow::Owned(" <> fieldKindBoxExpr fk ("__rr." <> recordFieldIdent renames prop) <> ") } else { (&" <> ql.paramName <> ").__purust_dyn_borrow_slow(" <> show prop <> ") }"
            Nothing -> case lookupRecordRefFieldKind typedLayouts rec.structName prop of
              Just rk ->
                "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> ql.paramName <> ") { std::borrow::Cow::Owned(" <> refFieldBoxExpr rk ("__rr." <> recordFieldIdent renames prop) <> ") } else { (&" <> ql.paramName <> ").__purust_dyn_borrow_slow(" <> show prop <> ") }"
              Nothing ->
                "if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&" <> ql.paramName <> ") { std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames prop <> ".as_ref().unwrap()) } else { (&" <> ql.paramName <> ").__purust_dyn_borrow_slow(" <> show prop <> ") }"
          Nothing ->
            "(&" <> ql.paramName <> ").__purust_borrow_" <> fieldBase renames prop <> "()"
  in "let mut " <> ql.varName <> ": std::collections::VecDeque<" <> elemRustTy <> "> = {\n"
     <> "            let mut __vd_init: std::collections::VecDeque<" <> elemRustTy <> "> = std::collections::VecDeque::with_capacity(64);\n"
     <> "            let __vd_f_cow = " <> borrowProp ql.frontField <> ";\n"
     <> "            let mut __vd_fc: &" <> listPrefix <> "List = __vd_f_cow.unwrap_class::<" <> listPrefix <> "List>();\n"
     <> "            while let " <> listPrefix <> "List::Cons(ref __vd_h, ref __vd_t) = *__vd_fc {\n"
     <> "                __vd_init.push_back(" <> unboxEl "__vd_h" <> ");\n"
     <> "                __vd_fc = __vd_t.as_ref();\n"
     <> "            }\n"
     <> "            let __vd_b_cow = " <> borrowProp ql.backField <> ";\n"
     <> "            let mut __vd_bc: &" <> listPrefix <> "List = __vd_b_cow.unwrap_class::<" <> listPrefix <> "List>();\n"
     <> "            let mut __vd_btmp: Vec<" <> elemRustTy <> "> = Vec::new();\n"
     <> "            while let " <> listPrefix <> "List::Cons(ref __vd_h, ref __vd_t) = *__vd_bc {\n"
     <> "                __vd_btmp.push(" <> unboxEl "__vd_h" <> ");\n"
     <> "                __vd_bc = __vd_t.as_ref();\n"
     <> "            }\n"
     <> "            for __vd_el in __vd_btmp.into_iter().rev() {\n"
     <> "                __vd_init.push_back(__vd_el);\n"
     <> "            }\n"
     <> "            __vd_init\n"
     <> "        };\n        drop(" <> ql.paramName <> ");\n        "

analyzeTwoListQueueParam
  :: ValueEnums
  -> String
  -> Map String { params :: Array String, argTypes :: Array ExprType, body :: NeutralExpr }
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe TwoListQueueInfo
analyzeTwoListQueueParam valueEnums currentMod localCtorHelpers aritiesMap globalClassFields initBound fnName paramPairs innerExpr =
  let
    arity = Array.length paramPairs
    identOf mbId lvl = case mbId of
      Just (Ident nm) -> sanitizeIdent nm
      Nothing -> "lvl_" <> show (unwrap lvl)
    overlaps s1 s2 = not (Set.isEmpty (Set.intersection s1 s2))
    checkTailOnlyCalls isTail e@(NeutralExpr syn) =
      if not (Set.member fnName (freeVariables e)) then Just false
      else case syn of
        Typed _ inner -> checkTailOnlyCalls isTail inner
        Syn.TypeApp inner _ -> checkTailOnlyCalls isTail inner
        App fn args
          | localVarName fn == Just fnName ->
              if isTail && NonEmptyArray.length args == arity
                 && Array.all (\a -> not (Set.member fnName (freeVariables a))) (NonEmptyArray.toArray args)
              then Just true
              else Nothing
        UncurriedApp fn args
          | localVarName fn == Just fnName ->
              if isTail && Array.length args == arity
                 && Array.all (\a -> not (Set.member fnName (freeVariables a))) args
              then Just true
              else Nothing
        Branch pairs def -> do
          let pArr = NonEmptyArray.toArray pairs
          if Array.any (\(Pair c _) -> Set.member fnName (freeVariables c)) pArr then Nothing
          else do
            rs <- traverse (\(Pair _ b) -> checkTailOnlyCalls isTail b) pArr
            rd <- checkTailOnlyCalls isTail def
            pure (rd || Array.any identity rs)
        Let mbId lvl v b ->
          let nm = identOf mbId lvl
          in case inlineJoinThunk nm v b of
            Just inlined -> checkTailOnlyCalls isTail inlined
            Nothing ->
              if Set.member fnName (freeVariables v) then Nothing
              else if nm == fnName then Just false
              else checkTailOnlyCalls isTail b
        _ -> Nothing

    checkNoUse aliases e = if overlaps aliases (freeVariables e) then Nothing else Just []

    checkUpd frontField backField curBound aliases e =
      case matchTwoListQueueUpdate currentMod aliases frontField backField e of
        Just QueueUpdSame -> Just []
        Just (QueueUpdPush elemExpr) ->
          if overlaps aliases (freeVariables elemExpr) then Nothing
          else Just [ { elem: elemExpr, pushBound: curBound } ]
        Nothing -> Nothing

    checkScalarFold frontField backField curBound pIdx aliases letName val body =
      let foldMb = case stripCodegenWrappers val of
            NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
              Just (FoldArray r) | not r.isRight -> Just r
              _ -> Nothing
            NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
              Just (FoldArray r) | not r.isRight -> Just r
              _ -> Nothing
            _ -> Nothing
      in case foldMb of
        Just fSpec -> case extractFoldStep2 fSpec.fn, stripCodegenWrappers fSpec.init of
          Just (Tuple params stepBody), NeutralExpr (Lit (LitRecord initProps))
            | Array.length initProps >= 1 && Array.length initProps <= 8 ->
                let accParam = fromMaybe "_" (Array.index params 0)
                    elParam = fromMaybe "_" (Array.index params 1)
                    keys = Set.fromFoldable (map (\(Prop k _) -> k) initProps)
                    isAliasExpr v = case localVarName v of
                      Just nm -> Set.member nm aliases
                      Nothing -> false
                    aliasProps = Array.filter (\(Prop _ v) -> isAliasExpr v) initProps
                    otherProps = Array.filter (\(Prop _ v) -> not (isAliasExpr v)) initProps
                    onlyReadsRecProps e@(NeutralExpr syn') = case syn' of
                      Typed _ inner -> onlyReadsRecProps inner
                      Syn.TypeApp inner _ -> onlyReadsRecProps inner
                      Accessor base (GetProp k) | localVarName base == Just letName -> Set.member k keys
                      Local mbId' lvl' -> identOf mbId' lvl' /= letName
                      Let mbId' lvl' v b -> onlyReadsRecProps v && (identOf mbId' lvl' == letName || onlyReadsRecProps b)
                      Abs _ _ -> not (exprMentionsVar letName e)
                      UncurriedAbs _ _ -> not (exprMentionsVar letName e)
                      LetRec _ _ _ -> not (exprMentionsVar letName e)
                      _ -> Array.all onlyReadsRecProps (exprChildren e)
                    fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields curBound fSpec.fn)
                    elTy = fromMaybe Any (Array.index fnArgTys 1)
                    stepBound = if elParam == "_" then curBound else Map.insert elParam elTy curBound
                in case aliasProps of
                  [ Prop aliasKey _ ]
                    | accParam /= "_"
                    , not (overlaps aliases (freeVariables stepBody))
                    , not (overlaps aliases (freeVariables body))
                    , not (overlaps aliases (freeVariables fSpec.arr))
                    , Array.all (\(Prop _ pv) -> not (overlaps aliases (freeVariables pv))) otherProps
                    , Set.member letName (freeVariables body)
                    , onlyReadsRecProps body ->
                        let fieldVar = "__fl_r_" <> letName <> "_" <> sanitizeIdent aliasKey
                            replaceProp targetVar e@(NeutralExpr syn') = case syn' of
                              Typed ty inner -> case stripCodegenWrappers inner of
                                NeutralExpr (Accessor base (GetProp k))
                                  | localVarName base == Just targetVar && k == aliasKey ->
                                      NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident fieldVar)) (Level (-925)))))
                                _ -> NeutralExpr (Typed ty (replaceProp targetVar inner))
                              Syn.TypeApp inner t -> NeutralExpr (Syn.TypeApp (replaceProp targetVar inner) t)
                              Accessor base (GetProp k)
                                | localVarName base == Just targetVar && k == aliasKey ->
                                    NeutralExpr (Local (Just (Ident fieldVar)) (Level (-925)))
                              App f as -> NeutralExpr (App (replaceProp targetVar f) (map (replaceProp targetVar) as))
                              UncurriedApp f as -> NeutralExpr (UncurriedApp (replaceProp targetVar f) (map (replaceProp targetVar) as))
                              PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (replaceProp targetVar a)))
                              PrimOp (Op2 op a b) -> NeutralExpr (PrimOp (Op2 op (replaceProp targetVar a) (replaceProp targetVar b)))
                              Branch ps d -> NeutralExpr (Branch (map (\(Pair c b) -> Pair (replaceProp targetVar c) (replaceProp targetVar b)) ps) (replaceProp targetVar d))
                              Let lId lLvl lV lB ->
                                if identOf lId lLvl == targetVar then NeutralExpr (Let lId lLvl (replaceProp targetVar lV) lB)
                                else NeutralExpr (Let lId lLvl (replaceProp targetVar lV) (replaceProp targetVar lB))
                              Lit (LitRecord ps) -> NeutralExpr (Lit (LitRecord (map (\(Prop k v) -> Prop k (replaceProp targetVar v)) ps)))
                              Lit (LitArray xs) -> NeutralExpr (Lit (LitArray (map (replaceProp targetVar) xs)))
                              Accessor base acc -> NeutralExpr (Accessor (replaceProp targetVar base) acc)
                              Update base ps -> NeutralExpr (Update (replaceProp targetVar base) (map (\(Prop k v) -> Prop k (replaceProp targetVar v)) ps))
                              CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (replaceProp targetVar v)) fs))
                              _ -> e
                            stepAliases = Set.singleton fieldVar
                            checkStepLeaf sb e = case stripCodegenWrappers e of
                              NeutralExpr (Local _ _) | localVarName e == Just accParam -> Just []
                              NeutralExpr (Lit (LitRecord outProps))
                                | Array.length outProps == Array.length initProps
                                , Array.all (\(Prop k _) -> Set.member k keys) outProps ->
                                    map Array.concat $ traverse (\(Prop k v) ->
                                      let v' = replaceProp accParam v
                                      in if k == aliasKey then checkUpd frontField backField sb stepAliases v'
                                         else checkNoUse stepAliases v'
                                    ) outProps
                              NeutralExpr (Branch ps d) -> do
                                rs <- traverse (\(Pair c b) -> (<>) <$> checkNoUse stepAliases (replaceProp accParam c) <*> checkStepLeaf sb b) (NonEmptyArray.toArray ps)
                                rd <- checkStepLeaf sb d
                                pure (Array.concat rs <> rd)
                              NeutralExpr (Let lId lLvl lV lB)
                                | identOf lId lLvl /= accParam -> do
                                    rv <- checkNoUse stepAliases (replaceProp accParam lV)
                                    let sb' = Map.insert (identOf lId lLvl) (inferTypeExpr currentMod aritiesMap globalClassFields sb lV) sb
                                    rb <- checkStepLeaf sb' lB
                                    pure (rv <> rb)
                              _ -> Nothing
                        in if elParam == fieldVar || Set.member fieldVar (freeVariables stepBody) || Set.member fieldVar (freeVariables body)
                           then Nothing
                           else do
                             rStep <- checkStepLeaf stepBound stepBody
                             rCont <- checkTail frontField backField curBound pIdx stepAliases (replaceProp letName body)
                             pure (rStep <> rCont)
                  _ -> Nothing
          _, _ -> Nothing
        Nothing -> Nothing

    checkTail frontField backField curBound pIdx aliases e@(NeutralExpr syn) = case syn of
      Typed _ inner -> checkTail frontField backField curBound pIdx aliases inner
      Syn.TypeApp inner _ -> checkTail frontField backField curBound pIdx aliases inner
      Branch pairs def -> do
        rs <- traverse (\(Pair c b) -> (<>) <$> checkNoUse aliases c <*> checkTail frontField backField curBound pIdx aliases b) (NonEmptyArray.toArray pairs)
        rd <- checkTail frontField backField curBound pIdx aliases def
        pure (Array.concat rs <> rd)
      App fn args
        | localVarName fn == Just fnName && NonEmptyArray.length args == arity ->
            map Array.concat $ traverse (\(Tuple idx a) ->
              if idx == pIdx then checkUpd frontField backField curBound aliases a
              else checkNoUse aliases a
            ) (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
      UncurriedApp fn args
        | localVarName fn == Just fnName && Array.length args == arity ->
            map Array.concat $ traverse (\(Tuple idx a) ->
              if idx == pIdx then checkUpd frontField backField curBound aliases a
              else checkNoUse aliases a
            ) (Array.mapWithIndex Tuple args)
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
        in case inlineJoinThunk nm v b of
          Just inlined -> checkTail frontField backField curBound pIdx aliases inlined
          Nothing -> case checkScalarFold frontField backField curBound pIdx aliases nm v b of
            Just r -> Just r
            Nothing -> case checkUpd frontField backField curBound aliases v of
              Just rv | not (overlaps aliases (freeVariables b)) ->
                (rv <> _) <$> checkTail frontField backField curBound pIdx (Set.singleton nm) b
              _ -> do
                rv <- checkNoUse aliases v
                let nextBound = Map.insert nm (inferTypeExpr currentMod aritiesMap globalClassFields curBound v) curBound
                rb <- checkTail frontField backField nextBound pIdx (Set.delete nm aliases) b
                pure (rv <> rb)
      _ -> checkNoUse aliases e

    classifyElem pushed =
      let isTupleIntInt { elem, pushBound } =
            let parts = case stripCodegenWrappers elem of
                  NeutralExpr (CtorSaturated _ _ _ (Ident "Tuple") [ Tuple _ e0, Tuple _ e1 ]) -> Just (Tuple e0 e1)
                  NeutralExpr (App fn args) | directCallName currentMod fn == Just "Data_Tuple_Tuple", [ e0, e1 ] <- NonEmptyArray.toArray args -> Just (Tuple e0 e1)
                  NeutralExpr (UncurriedApp fn [ e0, e1 ]) | directCallName currentMod fn == Just "Data_Tuple_Tuple" -> Just (Tuple e0 e1)
                  _ -> Nothing
            in case parts of
              Just (Tuple e0 e1) ->
                unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields pushBound e0) == Int
                  && unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields pushBound e1) == Int
              Nothing -> false
          isIntEl { elem, pushBound } =
            unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields pushBound elem) == Int
      in if Array.null pushed then QueueValue
         else if Array.all isTupleIntInt pushed then QueueTupleIntInt
         else if Array.all isIntEl pushed then QueueInt
         else QueueValue

    tryParam pIdx pSan = case stripCodegenWrappers innerExpr of
      NeutralExpr (Let popId popLvl popVal popBody) -> do
        let popNm = identOf popId popLvl
        popInfo <- matchTwoListPopHelper currentMod localCtorHelpers popVal
        guard (localVarName popInfo.qExpr == Just pSan)
        let chkVar = "__vd_chk_" <> popNm
            elemVar = "__vd_el_" <> popNm
            qTailVar = "__vd_tl_" <> popNm
        br <- extractFusedPeekBranch popNm chkVar popBody
        guard (not (Set.member pSan (freeVariables br.nothingArm)))
        guard (not (Set.member pSan (freeVariables br.justArm)))
        rwJustArm <- rewriteTwoListPopJustArm currentMod chkVar elemVar qTailVar br.justArm
        pushed <- checkTail popInfo.frontField popInfo.backField initBound pIdx (Set.singleton qTailVar) rwJustArm
        guard (not (Array.null pushed))
        pure
          { paramIdx: pIdx
          , paramName: pSan
          , varName: "__vd_" <> pSan
          , frontField: popInfo.frontField
          , backField: popInfo.backField
          , elemKind: classifyElem pushed
          }
      _ -> Nothing

  in if checkTailOnlyCalls true innerExpr /= Just true then Nothing
     else Array.findMap (\(Tuple i (Tuple pRaw pTy)) ->
       let pSan = sanitizeIdent pRaw
           repr = codegenExprTypeWithValueEnums valueEnums currentMod false pTy
       in if pSan /= "_" && repr == "crate::UnknownType" then tryParam i pSan
          else Nothing
     ) (Array.mapWithIndex Tuple paramPairs)

-- | Detect pure right-nested `Data.List.Types.Cons` difference-list builders
-- | (e.g. `Purust.EndoWorkers` list builders or hand-written `go tree acc`) so
-- | `Data.List.foldl f z (builder args... Nil)` can deforest directly into a
-- | zero-allocation recursive fold without allocating `List::Cons` cells.
