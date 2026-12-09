-- | Stack-list, two-list queue, Endo/reverse-accumulator, and TRMC list filter analyzers.
module Purust.CodeGen.ListAnalysis
  ( isListConsCtor
  , isListHeadExpr
  , isListTailExpr
  , matchStackListTagTest
  , matchStackListHeadAccess
  , matchStackListUpdate
  , emitStackListInit
  , emitStackListPop
  , analyzeStackListParam
  , queueAliasesFor
  , matchTwoListPopHelper
  , rewriteTwoListPopJustArm
  , matchTwoListPopLet
  , matchTwoListQueueUpdate
  , matchTwoListQueueLetUpdate
  , emitTwoListQueueInit
  , analyzeTwoListQueueParam
  , computeEndoListBuilders
  , analyzeTrmcListFilter
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums, isValueEnum)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Purust.CodeGen.Types (StackAdtSpec, StackListInfo, StackListUpdate(..), QueueElemKind(..), TwoListQueueInfo, TwoListQueueUpdate(..), ArrayIntrinsic(..), TrmcListFilterSpec)
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, exprMentionsVar, extractAllArgTypes, extractFinalRetType, extractAbsParams, exprChildren, boundNames, stripCodegenWrappers, directCallName, inlineLeadingJoins, inlineJoinThunk, arrayIntrinsicCall, localVarName, extractFoldStep2, freeVariables, fieldBase, recordFieldIdent, sanitizeIdent)
import Purust.CodeGen.IrCore (inferTypeExpr, dedupArgs, isStackMod, substLocalVar)
import Purust.CodeGen.IrAnalysis (uniqueRecordShapeForField, extractFusedPeekBranch)

isListConsCtor :: String -> StackAdtSpec -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
isListConsCtor currentMod spec expr =
  let consSan = sanitizeIdent spec.consCtorName
      tySan = sanitizeIdent spec.adtTypeName
      consFqn = spec.adtMod <> "_" <> consSan
  in case stripCodegenWrappers expr of
    NeutralExpr (CtorSaturated (Qualified mbMod _) _ (ProperName tyNm) (Ident cNm) [ Tuple _ h, Tuple _ t ])
      | isStackMod currentMod spec mbMod && sanitizeIdent tyNm == tySan && sanitizeIdent cNm == consSan ->
          Just (Tuple h t)
    NeutralExpr (App fn args)
      | directCallName currentMod fn == Just consFqn
      , [ h, t ] <- NonEmptyArray.toArray args ->
          Just (Tuple h t)
    NeutralExpr (UncurriedApp fn [ h, t ])
      | directCallName currentMod fn == Just consFqn ->
          Just (Tuple h t)
    _ -> Nothing

isListHeadExpr :: String -> StackAdtSpec -> String -> NeutralExpr -> Boolean
isListHeadExpr currentMod spec pName expr = case stripCodegenWrappers expr of
  NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident cNm) _ 0)) ->
    localVarName base == Just pName
      && isStackMod currentMod spec mbMod
      && sanitizeIdent tyNm == sanitizeIdent spec.adtTypeName
      && sanitizeIdent cNm == sanitizeIdent spec.consCtorName
  _ -> false

isListTailExpr :: String -> StackAdtSpec -> String -> NeutralExpr -> Boolean
isListTailExpr currentMod spec pName expr = case stripCodegenWrappers expr of
  NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident cNm) _ 1)) ->
    localVarName base == Just pName
      && isStackMod currentMod spec mbMod
      && sanitizeIdent tyNm == sanitizeIdent spec.adtTypeName
      && sanitizeIdent cNm == sanitizeIdent spec.consCtorName
  _ -> false

matchStackListTagTest :: String -> Map String StackListInfo -> String -> String -> NeutralExpr -> Maybe String
matchStackListTagTest currentMod stackLists ctorModule ctorName target =
  case localVarName target >>= \nm -> Map.lookup nm stackLists of
    Just sl ->
      if ctorModule == sl.spec.adtMod && ctorName == sanitizeIdent sl.spec.consCtorName then Just sl.neVar
      else if ctorModule == sl.spec.adtMod && ctorName == sanitizeIdent sl.spec.nilCtorName then Just ("(!" <> sl.neVar <> ")")
      else Nothing
    Nothing ->
      let ctorFqn = ctorModule <> "_" <> ctorName
      in Array.findMap (\sl -> case sl.unboxedAdt of
        Just ua | isListHeadExpr currentMod sl.spec sl.paramName target ->
          map (\c -> "(" <> sl.tagVar <> " == " <> show c.tag <> "u8)")
            (Array.find (\c -> c.ctorFqn == ctorFqn) ua.ctors)
        _ -> Nothing
      ) (Array.fromFoldable stackLists)

matchStackListHeadAccess :: String -> Map String StackListInfo -> NeutralExpr -> Maybe { sl :: StackListInfo, isInt :: Boolean }
matchStackListHeadAccess currentMod stackLists expr =
  Array.findMap (\sl -> case sl.unboxedAdt of
    Nothing -> if isListHeadExpr currentMod sl.spec sl.paramName expr then Just { sl, isInt: false } else Nothing
    Just ua -> case stripCodegenWrappers expr of
      NeutralExpr (Accessor inner (GetCtorField (Qualified mbMod _) _ _ (Ident ctorName) _ 0))
        | isListHeadExpr currentMod sl.spec sl.paramName inner ->
            let modName = case mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> currentMod
                ctorFqn = modName <> "_" <> sanitizeIdent ctorName
            in map (\c -> { sl, isInt: c.isInt }) (Array.find (\c -> c.ctorFqn == ctorFqn && c.arity == 1) ua.ctors)
      _ -> Nothing
  ) (Array.fromFoldable stackLists)

matchStackListUpdate :: String -> StackAdtSpec -> String -> NeutralExpr -> Maybe StackListUpdate
matchStackListUpdate currentMod spec pName expr =
  if localVarName expr == Just pName then Just StackSame
  else if isListTailExpr currentMod spec pName expr then Just StackTail
  else case isListConsCtor currentMod spec expr of
    Just (Tuple h t) -> map (StackCons h) (matchStackListUpdate currentMod spec pName t)
    Nothing ->
      let foldMb = case stripCodegenWrappers expr of
            NeutralExpr (App fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn (NonEmptyArray.toArray fArgs) of
              Just (FoldArray r) | r.isRight -> Just r
              _ -> Nothing
            NeutralExpr (UncurriedApp fFn fArgs) -> case arrayIntrinsicCall currentMod false fFn fArgs of
              Just (FoldArray r) | r.isRight -> Just r
              _ -> Nothing
            _ -> Nothing
      in case foldMb of
        Just fSpec -> case extractFoldStep2 fSpec.fn of
          Just (Tuple params stepBody) ->
            let elParam = fromMaybe "_" (Array.index params 0)
                accParam = fromMaybe "_" (Array.index params 1)
            in case isListConsCtor currentMod spec stepBody of
              Just (Tuple elemExpr tailExpr)
                | accParam /= "_"
                , localVarName tailExpr == Just accParam
                , not (Set.member accParam (freeVariables elemExpr)) ->
                    map (StackFoldrCons fSpec.arr fSpec.fn elParam elemExpr) (matchStackListUpdate currentMod spec pName fSpec.init)
              _ -> Nothing
          Nothing -> Nothing
        Nothing -> Nothing

emitStackListInit :: String -> StackListInfo -> String
emitStackListInit currentMod sl =
  let adtPrefix = if sl.spec.adtMod == currentMod then "crate::" else "Purs_" <> sl.spec.adtMod <> "::"
      adtPath = adtPrefix <> sanitizeIdent sl.spec.adtTypeName
      Tuple enumDecl ovTy = case sl.unboxedAdt of
        Just ua | ua.hasIntPayload ->
          Tuple ("enum " <> sl.elEnumName <> " { Int(u8, i64), Val(u8, crate::UnknownType) }\n        ") ("Vec<" <> sl.elEnumName <> ">")
        Just _ -> Tuple "" "Vec<(u8, crate::UnknownType)>"
        Nothing -> Tuple "" ("Vec<" <> sl.spec.payloadRepr <> ">")
  in enumDecl
     <> "let mut " <> sl.baseVar <> ": &" <> adtPath <> " = " <> sl.paramName <> ".as_ref();\n        "
     <> "let mut " <> sl.ovVar <> ": " <> ovTy <> " = Vec::with_capacity(256);\n        "

emitStackListPop :: String -> StackListInfo -> String
emitStackListPop currentMod sl =
  let adtPrefix = if sl.spec.adtMod == currentMod then "crate::" else "Purs_" <> sl.spec.adtMod <> "::"
      consPath = adtPrefix <> sanitizeIdent sl.spec.adtTypeName <> "::" <> sanitizeIdent sl.spec.consCtorName
  in if not sl.spec.payloadIsValue then
       "let mut " <> sl.valVar <> ": std::option::Option<" <> sl.spec.payloadRepr <> "> = "
         <> "if let std::option::Option::Some(__sv) = " <> sl.ovVar <> ".pop() { std::option::Option::Some(__sv) } "
         <> "else if let " <> consPath <> "(ref __sh, ref __stl) = *" <> sl.baseVar <> " { " <> sl.baseVar <> " = __stl.as_ref(); std::option::Option::Some(__sh.clone()) } "
         <> "else { std::option::Option::None };\n            "
         <> "let " <> sl.neVar <> ": bool = " <> sl.valVar <> ".is_some();\n            "
     else case sl.unboxedAdt of
       Nothing ->
         "let (" <> sl.neVar <> ", mut " <> sl.valVar <> "): (bool, crate::UnknownType) = "
           <> "if let std::option::Option::Some(__sv) = " <> sl.ovVar <> ".pop() { (true, __sv) } "
           <> "else if let " <> consPath <> "(ref __sh, ref __stl) = *" <> sl.baseVar <> " { " <> sl.baseVar <> " = __stl.as_ref(); (true, __sh.clone()) } "
           <> "else { (false, purust_core::Value::Unit) };\n            "
       Just ua | ua.hasIntPayload ->
         let arms = String.joinWith " " (map (\c ->
               if c.arity == 0 then c.rustCtor <> " => (true, " <> show c.tag <> "u8, 0_i64, purust_core::Value::Unit),"
               else if c.isInt then c.rustCtor <> "(ref __sf) => (true, " <> show c.tag <> "u8, __sf.unwrap_int(), purust_core::Value::Unit),"
               else c.rustCtor <> "(ref __sf) => (true, " <> show c.tag <> "u8, 0_i64, __sf.clone()),"
             ) ua.ctors)
         in "let (" <> sl.neVar <> ", " <> sl.tagVar <> ", " <> sl.intValVar <> ", mut " <> sl.valVar <> "): (bool, u8, i64, crate::UnknownType) = "
           <> "if let std::option::Option::Some(__sel) = " <> sl.ovVar <> ".pop() { match __sel { " <> sl.elEnumName <> "::Int(__st, __si) => (true, __st, __si, purust_core::Value::Unit), " <> sl.elEnumName <> "::Val(__st, __sv) => (true, __st, 0_i64, __sv) } } "
           <> "else if let " <> consPath <> "(ref __sh, ref __stl) = *" <> sl.baseVar <> " { " <> sl.baseVar <> " = __stl.as_ref(); "
           <> "match __sh.unwrap_class::<" <> ua.adtRepr <> ">() { " <> arms <> " _ => (true, 254u8, 0_i64, purust_core::Value::Unit) } } "
           <> "else { (false, 255u8, 0_i64, purust_core::Value::Unit) };\n            "
       Just ua ->
         let arms = String.joinWith " " (map (\c ->
               if c.arity == 0 then c.rustCtor <> " => (true, " <> show c.tag <> "u8, purust_core::Value::Unit),"
               else c.rustCtor <> "(ref __sf) => (true, " <> show c.tag <> "u8, __sf.clone()),"
             ) ua.ctors)
         in "let (" <> sl.neVar <> ", " <> sl.tagVar <> ", mut " <> sl.valVar <> "): (bool, u8, crate::UnknownType) = "
           <> "if let std::option::Option::Some((__st, __sv)) = " <> sl.ovVar <> ".pop() { (true, __st, __sv) } "
           <> "else if let " <> consPath <> "(ref __sh, ref __stl) = *" <> sl.baseVar <> " { " <> sl.baseVar <> " = __stl.as_ref(); "
           <> "match __sh.unwrap_class::<" <> ua.adtRepr <> ">() { " <> arms <> " _ => (true, 254u8, purust_core::Value::Unit) } } "
           <> "else { (false, 255u8, purust_core::Value::Unit) };\n            "

-- | Detect a non-escaping 2-constructor linear stack/worklist ADT parameter
-- | (`Nil`/`Cons`, `DoneK`/`PushK`, monomorphic lists, etc.) of a tail-recursive
-- | local worker that is only inspected at its head/tag and updated via tail /
-- | push / `foldr Cons` pushes. Replaces heap `Rc<Cons>` churn with a borrowed
-- | base cursor + `Vec` overlay, and unboxes single-field ADT elements when
-- | the stack payload is boxed `Value`.
analyzeStackListParam
  :: ValueEnums
  -> String
  -> Map String StackAdtSpec
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe StackListInfo
analyzeStackListParam valueEnums currentMod localStackAdts aritiesMap globalClassFields initBound fnName paramPairs innerExpr =
  let
    arity = Array.length paramPairs
    identOf mbId lvl = case mbId of
      Just (Ident nm) -> sanitizeIdent nm
      Nothing -> "lvl_" <> show (unwrap lvl)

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

    zeroSt = { sawPush: false, sawSame: false, rawHead: false, adtCtors: [] :: Array { modName :: String, tyName :: String, ctorName :: String, arity :: Int }, pushedExprs: [] :: Array { expr :: NeutralExpr, pushBound :: Map String ExprType } }
    mergeSt a b =
      { sawPush: a.sawPush || b.sawPush
      , sawSame: a.sawSame || b.sawSame
      , rawHead: a.rawHead || b.rawHead
      , adtCtors: a.adtCtors <> b.adtCtors
      , pushedExprs: a.pushedExprs <> b.pushedExprs
      }

    ctorMeta modName ctorName =
      let ctorFqn = modName <> "_" <> ctorName
      in case Map.lookup ctorFqn aritiesMap of
        Just ty ->
          let argTys = extractAllArgTypes ty
              ar = Array.length argTys
              fieldOk = ar == 0 || (ar == 1 && case Array.index argTys 0 of
                Just fTy ->
                  let r = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                  in r == "crate::UnknownType" || r == "purust_core::Value"
                Nothing -> false)
          in case unwrapType (extractFinalRetType ty) of
            ADT tyName fqn _ | fieldOk ->
              let adtMod = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                  actualTy = fromMaybe tyName (Array.last fqn)
              in if not (isValueEnum valueEnums adtMod actualTy) then
                   Just { modName: adtMod, tyName: actualTy, ctorName, arity: ar }
                 else Nothing
            _ -> Nothing
        Nothing -> Nothing

    checkRead spec pSan e@(NeutralExpr syn) =
      if not (Set.member pSan (freeVariables e)) then Just zeroSt
      else case syn of
        Typed _ inner -> checkRead spec pSan inner
        Syn.TypeApp inner _ -> checkRead spec pSan inner
        PrimOp (Op1 (OpIsTag (Qualified mbMod (Ident cn))) a)
          | localVarName a == Just pSan ->
              let m = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  c = sanitizeIdent cn
              in if m == spec.adtMod && (c == sanitizeIdent spec.consCtorName || c == sanitizeIdent spec.nilCtorName) then Just zeroSt
                 else Nothing
          | isListHeadExpr currentMod spec pSan a ->
              let m = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  c = sanitizeIdent cn
              in if spec.payloadIsValue then
                   case ctorMeta m c of
                     Just cm -> Just (zeroSt { adtCtors = [ cm ] })
                     Nothing -> Just (zeroSt { rawHead = true })
                 else Just (zeroSt { rawHead = true })
        Accessor inner (GetCtorField (Qualified mbMod _) _ _ (Ident cn) _ 0)
          | isListHeadExpr currentMod spec pSan inner ->
              let m = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                    Nothing -> currentMod
                  c = sanitizeIdent cn
              in if spec.payloadIsValue then
                   case ctorMeta m c of
                     Just cm | cm.arity == 1 -> Just (zeroSt { adtCtors = [ cm ] })
                     _ -> Just (zeroSt { rawHead = true })
                 else Just (zeroSt { rawHead = true })
        Accessor _ (GetCtorField _ _ _ _ _ _)
          | isListHeadExpr currentMod spec pSan e -> Just (zeroSt { rawHead = true })
        Local mbId lvl -> if identOf mbId lvl == pSan then Nothing else Just zeroSt
        Branch pairs def -> do
          rs <- traverse (\(Pair c b) -> mergeSt <$> checkRead spec pSan c <*> checkRead spec pSan b) (NonEmptyArray.toArray pairs)
          rd <- checkRead spec pSan def
          pure (Array.foldl mergeSt rd rs)
        Let mbId lvl v b -> do
          rv <- checkRead spec pSan v
          let nm = identOf mbId lvl
          if nm == pSan then pure rv
          else mergeSt rv <$> checkRead spec pSan b
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        LetRec _ _ _ -> Nothing
        _ -> do
          rs <- traverse (checkRead spec pSan) (exprChildren e)
          pure (Array.foldl mergeSt zeroSt rs)

    checkUpd spec curBound pSan = case _ of
      StackTail -> Just zeroSt
      StackSame -> Just (zeroSt { sawSame = true })
      StackCons h rest -> do
        rh <- checkRead spec pSan h
        rr <- checkUpd spec curBound pSan rest
        pure (mergeSt (rh { sawPush = true, pushedExprs = Array.snoc rh.pushedExprs { expr: h, pushBound: curBound } }) rr)
      StackFoldrCons arr fnExpr elParam elemExpr rest -> do
        ra <- checkRead spec pSan arr
        re <- if elParam == pSan then Just zeroSt else checkRead spec pSan elemExpr
        rr <- checkUpd spec curBound pSan rest
        let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound fnExpr
            elTyFromFn = fromMaybe Any (Array.index (extractAllArgTypes fnTy) 0)
            arrTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound arr
            elTy = if unwrapType elTyFromFn == Any then case unwrapType arrTy of
                ADT "Array" _ [ t ] -> t
                _ -> Any
              else elTyFromFn
            elBound = if elParam == "_" then curBound else Map.insert elParam elTy curBound
        pure (mergeSt (mergeSt ra (re { sawPush = true, pushedExprs = Array.snoc re.pushedExprs { expr: elemExpr, pushBound: elBound } })) rr)

    checkTail spec curBound pIdx pSan e@(NeutralExpr syn) = case syn of
      Typed _ inner -> checkTail spec curBound pIdx pSan inner
      Syn.TypeApp inner _ -> checkTail spec curBound pIdx pSan inner
      Branch pairs def -> do
        rs <- traverse (\(Pair c b) -> mergeSt <$> checkRead spec pSan c <*> checkTail spec curBound pIdx pSan b) (NonEmptyArray.toArray pairs)
        rd <- checkTail spec curBound pIdx pSan def
        pure (Array.foldl mergeSt rd rs)
      App fn args
        | localVarName fn == Just fnName && NonEmptyArray.length args == arity -> do
            rs <- traverse (\(Tuple idx a) ->
              if idx == pIdx then matchStackListUpdate currentMod spec pSan a >>= checkUpd spec curBound pSan
              else checkRead spec pSan a
            ) (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
            pure (Array.foldl mergeSt zeroSt rs)
      UncurriedApp fn args
        | localVarName fn == Just fnName && Array.length args == arity -> do
            rs <- traverse (\(Tuple idx a) ->
              if idx == pIdx then matchStackListUpdate currentMod spec pSan a >>= checkUpd spec curBound pSan
              else checkRead spec pSan a
            ) (Array.mapWithIndex Tuple args)
            pure (Array.foldl mergeSt zeroSt rs)
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
        in case inlineJoinThunk nm v b of
          Just inlined -> checkTail spec curBound pIdx pSan inlined
          Nothing -> do
            rv <- checkRead spec pSan v
            if nm == pSan then pure rv
            else
              let nextBound = Map.insert nm (inferTypeExpr currentMod aritiesMap globalClassFields curBound v) curBound
              in mergeSt rv <$> checkTail spec nextBound pIdx pSan b
      _ -> checkRead spec pSan e

    extractPushedCtor { expr, pushBound } = case stripCodegenWrappers expr of
      NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) fields) ->
        let m = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
        in ctorMeta m (sanitizeIdent cn) >>= \cm ->
             if cm.arity == Array.length fields then
               let isIntArg = case fields of
                     [ Tuple _ aE ] -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields pushBound aE) == Int
                     _ -> false
               in Just { meta: cm, isIntArg }
             else Nothing
      NeutralExpr (App fn args) -> do
        fnNm <- directCallName currentMod fn
        let parts = String.split (Pattern "_") fnNm
        cn <- Array.last parts
        let m = String.joinWith "_" (Array.dropEnd 1 parts)
        cm <- ctorMeta m cn
        let as = NonEmptyArray.toArray args
        if cm.arity == Array.length as then
          let isIntArg = case as of
                [ aE ] -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields pushBound aE) == Int
                _ -> false
          in Just { meta: cm, isIntArg }
        else Nothing
      NeutralExpr (UncurriedApp fn args) -> do
        fnNm <- directCallName currentMod fn
        let parts = String.split (Pattern "_") fnNm
        cn <- Array.last parts
        let m = String.joinWith "_" (Array.dropEnd 1 parts)
        cm <- ctorMeta m cn
        if cm.arity == Array.length args then
          let isIntArg = case args of
                [ aE ] -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields pushBound aE) == Int
                _ -> false
          in Just { meta: cm, isIntArg }
        else Nothing
      NeutralExpr (Var (Qualified mbMod (Ident cn))) ->
        let m = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
        in ctorMeta m (sanitizeIdent cn) >>= \cm -> if cm.arity == 0 then Just { meta: cm, isIntArg: false } else Nothing
      _ -> Nothing

    buildUnboxedAdt st =
      if st.rawHead then Nothing
      else case traverse extractPushedCtor st.pushedExprs of
        Nothing -> Nothing
        Just pushedInfo ->
          let pushedMetas = map _.meta pushedInfo
              allMetas = st.adtCtors <> pushedMetas
          in case Array.head allMetas of
            Nothing -> Nothing
            Just first ->
              if Array.all (\m -> m.modName == first.modName && m.tyName == first.tyName) allMetas then
                let adtRepr = (if first.modName == currentMod then "crate::" else "Purs_" <> first.modName <> "::") <> sanitizeIdent first.tyName
                    uniq = Array.nubByEq (\a b -> a.ctorName == b.ctorName) allMetas
                    ctors = Array.mapWithIndex (\idx m ->
                      let matchingPushes = Array.filter (\p -> p.meta.ctorName == m.ctorName) pushedInfo
                          isInt = m.arity == 1 && not (Array.null matchingPushes) && Array.all _.isIntArg matchingPushes
                      in
                        { ctorFqn: m.modName <> "_" <> m.ctorName
                        , rustCtor: adtRepr <> "::" <> m.ctorName
                        , arity: m.arity
                        , tag: idx
                        , isInt
                        }
                    ) uniq
                in Just { adtRepr, ctors, hasIntPayload: Array.any _.isInt ctors }
              else Nothing

  in if checkTailOnlyCalls true innerExpr /= Just true then Nothing
     else Array.findMap (\(Tuple i (Tuple pRaw pTy)) ->
       let pSan = sanitizeIdent pRaw
           repr = codegenExprTypeWithValueEnums valueEnums currentMod false pTy
       in if pSan /= "_" then
            case Map.lookup repr localStackAdts of
              Just spec ->
                case checkTail spec initBound i pSan innerExpr of
                  Just st | st.sawPush ->
                    Just
                      { paramIdx: i
                      , paramName: pSan
                      , spec
                      , baseVar: "__stk_base_" <> pSan
                      , ovVar: "__stk_ov_" <> pSan
                      , neVar: "__stk_ne_" <> pSan
                      , tagVar: "__stk_tag_" <> pSan
                      , valVar: "__stk_val_" <> pSan
                      , intValVar: "__stk_ival_" <> pSan
                      , elEnumName: "__PurustStkEl_" <> pSan
                      , hasSame: st.sawSame
                      , unboxedAdt: if spec.payloadIsValue then buildUnboxedAdt st else Nothing
                      }
                  _ -> Nothing
              Nothing -> Nothing
          else Nothing
     ) (Array.mapWithIndex Tuple paramPairs)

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
  let bodyFvs = freeVariables body
  in Array.findMap (\ql ->
    let aliases = queueAliasesFor ql twoListQueues
    in case matchTwoListQueueUpdate currentMod aliases ql.frontField ql.backField val of
      Just _ | Set.isEmpty (Set.intersection aliases bodyFvs) -> Just { ql }
      _ -> Nothing
  ) (Array.fromFoldable twoListQueues)

emitTwoListQueueInit :: Map String String -> Set String -> String -> TwoListQueueInfo -> String
emitTwoListQueueInit renames knownRecordShapes currentMod ql =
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
          Just rec ->
            "match &" <> ql.paramName <> " { purust_core::Value::" <> rec.structName <> "(ref __rr) => std::borrow::Cow::Borrowed(__rr." <> recordFieldIdent renames prop <> ".as_ref().unwrap()), __rb => __rb.__purust_borrow_" <> fieldBase renames prop <> "() }"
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
computeEndoListBuilders
  :: String
  -> Map String ExprType
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map String { params :: Array (Tuple String ExprType), accParam :: String, body :: NeutralExpr }
computeEndoListBuilders modNameStr aritiesMap groups =
  let
    isListTy ty = case unwrapType ty of
      ADT _ [ "Data", "List", "Types", "List" ] _ -> true
      CoreFn.TypeApp (ADT _ [ "Data", "List", "Types", "List" ] _) _ -> true
      _ -> false
    matchCons e = case stripCodegenWrappers e of
      NeutralExpr (CtorSaturated (Qualified (Just (ModuleName "Data.List.Types")) _) _ _ (Ident "Cons") [ Tuple _ el, Tuple _ rest ]) ->
        Just { el, rest }
      NeutralExpr (App f as)
        | directCallName modNameStr f == Just "Data_List_Types_Cons"
        , [ el, rest ] <- NonEmptyArray.toArray as ->
            Just { el, rest }
      _ -> Nothing
    isValidBuilder fnName arity accParam = go
      where
      noAccOrSelf e = not (Set.member accParam (freeVariables e)) && not (mentionsSelf e)
      mentionsSelf e =
        directCallName modNameStr e == Just fnName || Array.any mentionsSelf (exprChildren e)
      go e = case stripCodegenWrappers e of
        NeutralExpr (Fail _) -> true
        NeutralExpr (Local _ _) -> localVarName e == Just accParam
        _ -> case matchCons e of
          Just c -> noAccOrSelf c.el && go c.rest
          Nothing -> case stripCodegenWrappers e of
            NeutralExpr (App fn args)
              | directCallName modNameStr fn == Just fnName && NonEmptyArray.length args == arity ->
                  let as = NonEmptyArray.toArray args
                  in case Array.unsnoc as of
                    Just { init: preArgs, last: restArg } -> Array.all noAccOrSelf preArgs && go restArg
                    Nothing -> false
            NeutralExpr (Branch bs def) ->
              Array.all (\(Pair c b) -> noAccOrSelf c && go b) (NonEmptyArray.toArray bs) && go def
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
              in nm /= accParam && noAccOrSelf v && go b
            _ -> false
    analyzeGroup g = case g.recursive, g.bindings of
      true, [ Tuple (Ident rawNm) expr ] ->
        let fnName = modNameStr <> "_" <> sanitizeIdent rawNm
            fnTy = fromMaybe Any (Map.lookup fnName aritiesMap)
            argTys = extractAllArgTypes fnTy
            retTy = extractFinalRetType fnTy
            arity = Array.length argTys
            innerExpr = case expr of
              NeutralExpr (Typed _ i) -> i
              _ -> expr
        in if arity < 2 || not (isListTy retTy) then Nothing
           else case Array.unsnoc argTys, extractAbsParams arity innerExpr of
             Just { init: preTys, last: accTy }, Just (Tuple params body)
               | isListTy accTy ->
                   let deduped = dedupArgs params
                   in case Array.unsnoc deduped of
                     Just { init: prePs, last: rawAccP } ->
                       let accParam = sanitizeIdent rawAccP
                           prePairs = Array.zip (map sanitizeIdent prePs) preTys
                       in if accParam /= "_" && Array.all (\(Tuple p _) -> p /= "_") prePairs && isValidBuilder fnName arity accParam body
                          then Just (Tuple fnName { params: prePairs, accParam, body })
                          else Nothing
                     Nothing -> Nothing
             _, _ -> Nothing
      _, _ -> Nothing
  in Map.fromFoldable (Array.mapMaybe analyzeGroup groups)

-- | Detect a 1-parameter recursive filter `LetRec` over any 2-constructor
-- | `Nil() | Cons(head, tail)` list ADT so it lowers to an iterative,
-- | stack-safe, in-place TRMC pointer-splicing loop (zero allocation on unique
-- | lists, immutable shared-suffix rebuild on shared lists).
analyzeTrmcListFilter
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> Array (Tuple String ExprType)
  -> ExprType
  -> NeutralExpr
  -> Maybe TrmcListFilterSpec
analyzeTrmcListFilter valueEnums currentMod aritiesMap fnName paramPairs capPairs refinedRetType innerExpr =
  case paramPairs of
    [ Tuple pRaw pTy ] ->
      let
        pSan = sanitizeIdent pRaw
        listRepr = codegenExprTypeWithValueEnums valueEnums currentMod false pTy
        retRepr = codegenExprTypeWithValueEnums valueEnums currentMod true refinedRetType
        isBoxedAdt = pSan /= "_"
          && String.indexOf (Pattern "std::rc::Rc<") listRepr == Just 0
          && SCU.takeRight 1 listRepr == ">"
          && retRepr == listRepr
        innerAdt = SCU.dropRight 1 (SCU.drop 12 listRepr)
        identOf mbId lvl = case mbId of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        modOf mbM = case mbM of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        matchTagOnP e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified mbM (Ident cn))) a))
            | localVarName a == Just pSan -> Just { modName: modOf mbM, ctorName: sanitizeIdent cn }
          _ -> Nothing
        isNilReturn nilMod nilCn e = case stripCodegenWrappers e of
          NeutralExpr (Local _ _) -> localVarName e == Just pSan
          NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) fs) ->
            Array.null fs && modOf mbM == nilMod && sanitizeIdent cn == nilCn
          NeutralExpr (Var _) -> directCallName currentMod e == Just (nilMod <> "_" <> nilCn)
          _ -> false
        isFailExpr e = case stripCodegenWrappers e of
          NeutralExpr (Fail _) -> true
          _ -> false
        extractNilAndCons = case stripCodegenWrappers (inlineLeadingJoins innerExpr) of
          NeutralExpr (Branch bs def) -> case NonEmptyArray.toArray bs of
            [ Pair c1 a1 ] -> case matchTagOnP c1 of
              Just t1 | isNilReturn t1.modName t1.ctorName a1 ->
                Just { nilMod: t1.modName, nilCn: t1.ctorName, consArm: def }
              _ -> Nothing
            [ Pair c1 a1, Pair c2 a2 ] -> case matchTagOnP c1, matchTagOnP c2 of
              Just t1, Just _ | isNilReturn t1.modName t1.ctorName a1 && (isFailExpr def || isNilReturn t1.modName t1.ctorName def) ->
                Just { nilMod: t1.modName, nilCn: t1.ctorName, consArm: a2 }
              Just _, Just t2 | isNilReturn t2.modName t2.ctorName a2 && (isFailExpr def || isNilReturn t2.modName t2.ctorName def) ->
                Just { nilMod: t2.modName, nilCn: t2.ctorName, consArm: a1 }
              _, _ -> Nothing
            _ -> Nothing
          _ -> Nothing
        isHeadAcc consMod consCn e = case stripCodegenWrappers e of
          NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ 0)) ->
            localVarName base == Just pSan && modOf mbM == consMod && sanitizeIdent cn == consCn
          _ -> false
        isTailAcc consMod consCn e = case stripCodegenWrappers e of
          NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ (Ident cn) _ 1)) ->
            localVarName base == Just pSan && modOf mbM == consMod && sanitizeIdent cn == consCn
          _ -> false
        findConsTagFromArm nilMod e = go e
          where
          go x@(NeutralExpr syn) = case syn of
            CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ _, _ ] | modOf mbM == nilMod ->
              Just (sanitizeIdent cn)
            App fn args | NonEmptyArray.length args == 2 -> case directCallName currentMod fn of
              Just fqn | String.indexOf (Pattern (nilMod <> "_")) fqn == Just 0 ->
                Just (SCU.drop (SCU.length nilMod + 1) fqn)
              _ -> Array.findMap go (exprChildren x)
            _ -> Array.findMap go (exprChildren x)
        validateAdt nilMod nilCn consCn =
          let nilFqn = nilMod <> "_" <> nilCn
              consFqn = nilMod <> "_" <> consCn
          in case Map.lookup nilFqn aritiesMap, Map.lookup consFqn aritiesMap of
            Just nilTy, Just consTy
              | Array.null (extractAllArgTypes nilTy)
              , codegenExprTypeWithValueEnums valueEnums currentMod false (extractFinalRetType nilTy) == listRepr
              , [ headTy, tailTy ] <- extractAllArgTypes consTy
              , codegenExprTypeWithValueEnums valueEnums currentMod false tailTy == listRepr
              , codegenExprTypeWithValueEnums valueEnums currentMod false (extractFinalRetType consTy) == listRepr ->
                  Just { headRustTy: codegenExprTypeWithValueEnums valueEnums currentMod false headTy }
            _, _ -> Nothing
        peelConsLets consMod consCn headAliases tailAliases e = case stripCodegenWrappers e of
          NeutralExpr (Let mbId lvl v b) ->
            let nm = identOf mbId lvl
            in if nm /= "_" && nm /= pSan && nm /= fnName && not (Set.member nm (boundNames b)) then
                 if isHeadAcc consMod consCn v then
                   peelConsLets consMod consCn (Map.insert nm v headAliases) tailAliases b
                 else if isTailAcc consMod consCn v then
                   peelConsLets consMod consCn headAliases (Set.insert nm tailAliases) b
                 else { headAliases, tailAliases, body: e }
               else { headAliases, tailAliases, body: e }
          _ -> { headAliases, tailAliases, body: e }
        isHeadExpr consMod consCn headAliases e =
          isHeadAcc consMod consCn e || case localVarName e of
            Just nm -> Map.member nm headAliases
            Nothing -> false
        isTailExpr consMod consCn tailAliases e =
          isTailAcc consMod consCn e || case localVarName e of
            Just nm -> Set.member nm tailAliases
            Nothing -> false
        isSelfTailCall consMod consCn tailAliases e = case stripCodegenWrappers e of
          NeutralExpr (App fn args)
            | localVarName fn == Just fnName
            , [ a ] <- NonEmptyArray.toArray args -> isTailExpr consMod consCn tailAliases a
          NeutralExpr (UncurriedApp fn [ a ])
            | localVarName fn == Just fnName -> isTailExpr consMod consCn tailAliases a
          _ -> false
        isKeepArm consMod consCn headAliases tailAliases e = case stripCodegenWrappers e of
          NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ h, Tuple _ r ])
            | modOf mbM == consMod && sanitizeIdent cn == consCn ->
                isHeadExpr consMod consCn headAliases h && isSelfTailCall consMod consCn tailAliases r
          NeutralExpr (App fn args)
            | directCallName currentMod fn == Just (consMod <> "_" <> consCn)
            , [ h, r ] <- NonEmptyArray.toArray args ->
                isHeadExpr consMod consCn headAliases h && isSelfTailCall consMod consCn tailAliases r
          _ -> false
        predOnlyReadsHead consMod consCn e@(NeutralExpr syn) =
          if not (Set.member pSan (freeVariables e)) then true
          else if isHeadAcc consMod consCn e then true
          else case syn of
            Typed _ inner -> predOnlyReadsHead consMod consCn inner
            Syn.TypeApp inner _ -> predOnlyReadsHead consMod consCn inner
            Local _ _ -> false
            Abs _ _ -> false
            UncurriedAbs _ _ -> false
            UncurriedEffectAbs _ _ -> false
            LetRec _ _ _ -> false
            _ -> Array.all (predOnlyReadsHead consMod consCn) (exprChildren e)
        varUsedOnlyAsInt target expr =
          Set.member target (freeVariables expr) && not (Set.member target (boundNames expr)) && go expr
          where
          isIntBinOp = case _ of
            OpIntNum _ -> true
            OpIntOrd _ -> true
            OpIntBitAnd -> true
            OpIntBitOr -> true
            OpIntBitXor -> true
            OpIntBitShiftLeft -> true
            OpIntBitShiftRight -> true
            OpIntBitZeroFillShiftRight -> true
            _ -> false
          go e@(NeutralExpr syn) =
            if not (Set.member target (freeVariables e)) then true
            else case syn of
              Typed ty inner | unwrapType ty == Int && localVarName inner == Just target -> true
              Typed _ inner -> go inner
              Syn.TypeApp inner _ -> go inner
              PrimOp (Op1 op a)
                | (op == OpIntNegate || op == OpIntBitNot) ->
                    localVarName a == Just target || go a
              PrimOp (Op2 op a b)
                | isIntBinOp op ->
                    (localVarName a == Just target || go a) && (localVarName b == Just target || go b)
              Local _ _ -> false
              Abs _ _ -> false
              UncurriedAbs _ _ -> false
              UncurriedEffectAbs _ _ -> false
              LetRec _ _ _ -> false
              _ -> Array.all go (exprChildren e)
      in if not isBoxedAdt then Nothing
         else do
           nc <- extractNilAndCons
           consCn <- findConsTagFromArm nc.nilMod nc.consArm
           adtMeta <- validateAdt nc.nilMod nc.nilCn consCn
           let peeled = peelConsLets nc.nilMod consCn Map.empty Set.empty nc.consArm
           case stripCodegenWrappers peeled.body of
             NeutralExpr (Branch bs armB) | [ Pair rawPred armA ] <- NonEmptyArray.toArray bs ->
               let keepA = isKeepArm nc.nilMod consCn peeled.headAliases peeled.tailAliases armA
                   dropB = isSelfTailCall nc.nilMod consCn peeled.tailAliases armB
                   dropA = isSelfTailCall nc.nilMod consCn peeled.tailAliases armA
                   keepB = isKeepArm nc.nilMod consCn peeled.headAliases peeled.tailAliases armB
                   substPred = Array.foldl (\acc (Tuple hNm hVal) -> substLocalVar hNm hVal acc) rawPred (Map.toUnfoldable peeled.headAliases :: Array (Tuple String NeutralExpr))
                   predFvs = freeVariables substPred
                   predOk = not (Set.member fnName predFvs)
                     && Set.isEmpty (Set.intersection peeled.tailAliases predFvs)
                     && predOnlyReadsHead nc.nilMod consCn substPred
                     && not (Set.member pSan (boundNames substPred))
                   hoistedIntCaps = Array.mapMaybe (\(Tuple c cTy) ->
                     let cSan = sanitizeIdent c
                         cRepr = codegenExprTypeWithValueEnums valueEnums currentMod false cTy
                     in if cRepr == "crate::UnknownType" && varUsedOnlyAsInt cSan substPred then Just cSan else Nothing
                   ) capPairs
               in if predOk && keepA && dropB then
                    Just
                      { paramName: pSan
                      , innerAdt
                      , nilRust: nc.nilCn
                      , consRust: consCn
                      , headRustTy: adtMeta.headRustTy
                      , predExpr: substPred
                      , invertPred: false
                      , hoistedIntCaps
                      }
                  else if predOk && dropA && keepB then
                    Just
                      { paramName: pSan
                      , innerAdt
                      , nilRust: nc.nilCn
                      , consRust: consCn
                      , headRustTy: adtMeta.headRustTy
                      , predExpr: substPred
                      , invertPred: true
                      , hoistedIntCaps
                      }
                  else Nothing
             _ -> Nothing
    _ -> Nothing
