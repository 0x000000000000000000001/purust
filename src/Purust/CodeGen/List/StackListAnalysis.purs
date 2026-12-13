-- | Stack-backed singly-linked list loop parameter and lazy-pop analysis.
module Purust.CodeGen.List.StackListAnalysis
  ( isListConsCtor
  , isListHeadExpr
  , isListTailExpr
  , matchStackListTagTest
  , matchStackListHeadAccess
  , matchStackListUpdate
  , emitStackListInit
  , emitStackListPop
  , analyzeStackListParam
  , analyzeLazyStackListBranch
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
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
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Purust.CodeGen.Types (ArrayIntrinsic(..), StackAdtSpec, StackListInfo, StackListUpdate(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAllArgTypes, extractFinalRetType, extractFoldStep2, freeVariables, inlineJoinThunk, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr, isStackMod)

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

emitStackListInit :: String -> Boolean -> StackListInfo -> String
emitStackListInit currentMod useVec sl =
  let adtPrefix = if sl.spec.adtMod == currentMod then "crate::" else "Purs_" <> sl.spec.adtMod <> "::"
      adtPath = adtPrefix <> sanitizeIdent sl.spec.adtTypeName
      Tuple enumDecl (Tuple elTy inlineCap) = case sl.unboxedAdt of
        Just ua | ua.hasIntPayload && ua.valIsRef ->
          Tuple ("const __PURUST_STK_UNIT: purust_core::Value = purust_core::Value::Unit;\n        #[derive(Clone, Copy)]\n        enum " <> sl.elEnumName <> "<'__stk> { Int(u8, i64), Val(u8, &'__stk crate::UnknownType) }\n        ") (Tuple (sl.elEnumName <> "<'_>") 128)
        Just ua | ua.hasIntPayload ->
          Tuple ("enum " <> sl.elEnumName <> " { Int(u8, i64), Val(u8, crate::UnknownType) }\n        ") (Tuple sl.elEnumName 64)
        Just ua | ua.valIsRef ->
          Tuple "const __PURUST_STK_UNIT: purust_core::Value = purust_core::Value::Unit;\n        " (Tuple "(u8, &crate::UnknownType)" 128)
        Just _ -> Tuple "" (Tuple "(u8, crate::UnknownType)" 64)
        Nothing -> Tuple "" (Tuple sl.spec.payloadRepr (if sl.spec.payloadIsValue then 64 else 128))
      ovDecl =
        if useVec then "let mut " <> sl.ovVar <> ": Vec<" <> elTy <> "> = Vec::with_capacity(256);\n        "
        else "let mut " <> sl.ovVar <> ": purust_core::SmallStack<" <> elTy <> ", " <> show inlineCap <> "> = purust_core::SmallStack::new();\n        "
  in enumDecl
     <> "let mut " <> sl.baseVar <> ": &" <> adtPath <> " = " <> sl.paramName <> ".as_ref();\n        "
     <> ovDecl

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
       Just ua | ua.hasIntPayload && ua.valIsRef ->
         let arms = String.joinWith " " (map (\c ->
               if c.arity == 0 then c.rustCtor <> " => (true, " <> show c.tag <> "u8, 0_i64, &__PURUST_STK_UNIT),"
               else if c.isInt then c.rustCtor <> "(ref __sf) => (true, " <> show c.tag <> "u8, __sf.unwrap_int(), &__PURUST_STK_UNIT),"
               else c.rustCtor <> "(ref __sf) => (true, " <> show c.tag <> "u8, 0_i64, __sf),"
             ) ua.ctors)
         in "let (" <> sl.neVar <> ", " <> sl.tagVar <> ", " <> sl.intValVar <> ", " <> sl.valVar <> "): (bool, u8, i64, &crate::UnknownType) = "
           <> "if let std::option::Option::Some(__sel) = " <> sl.ovVar <> ".pop() { match __sel { " <> sl.elEnumName <> "::Int(__st, __si) => (true, __st, __si, &__PURUST_STK_UNIT), " <> sl.elEnumName <> "::Val(__st, __sv) => (true, __st, 0_i64, __sv) } } "
           <> "else if let " <> consPath <> "(ref __sh, ref __stl) = *" <> sl.baseVar <> " { " <> sl.baseVar <> " = __stl.as_ref(); "
           <> "match __sh.unwrap_class::<" <> ua.adtRepr <> ">() { " <> arms <> " _ => (true, 254u8, 0_i64, &__PURUST_STK_UNIT) } } "
           <> "else { (false, 255u8, 0_i64, &__PURUST_STK_UNIT) };\n            "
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
       Just ua | ua.valIsRef ->
         let arms = String.joinWith " " (map (\c ->
               if c.arity == 0 then c.rustCtor <> " => (true, " <> show c.tag <> "u8, &__PURUST_STK_UNIT),"
               else c.rustCtor <> "(ref __sf) => (true, " <> show c.tag <> "u8, __sf),"
             ) ua.ctors)
         in "let (" <> sl.neVar <> ", " <> sl.tagVar <> ", " <> sl.valVar <> "): (bool, u8, &crate::UnknownType) = "
           <> "if let std::option::Option::Some((__st, __sv)) = " <> sl.ovVar <> ".pop() { (true, __st, __sv) } "
           <> "else if let " <> consPath <> "(ref __sh, ref __stl) = *" <> sl.baseVar <> " { " <> sl.baseVar <> " = __stl.as_ref(); "
           <> "match __sh.unwrap_class::<" <> ua.adtRepr <> ">() { " <> arms <> " _ => (true, 254u8, &__PURUST_STK_UNIT) } } "
           <> "else { (false, 255u8, &__PURUST_STK_UNIT) };\n            "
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
  -> Map String KeyOrd
  -> Set String
  -> Map String StackAdtSpec
  -> Map String ExprType
  -> Map String (Array (Tuple String ExprType))
  -> Map String ExprType
  -> String
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> Maybe StackListInfo
analyzeStackListParam valueEnums currentMod localOrdKinds flagMapVars localStackAdts aritiesMap globalClassFields initBound fnName paramPairs innerExpr =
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

    zeroSt = { sawPush: false, sawSame: false, rawHead: false, adtCtors: [] :: Array { modName :: String, tyName :: String, ctorName :: String, arity :: Int }, pushedExprs: [] :: Array { expr :: NeutralExpr, pushBound :: Map String ExprType, flagLookups :: Set String } }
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

    isFlagMapLookupExpr v = case stripCodegenWrappers v of
      NeutralExpr (App fn args) -> case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn (NonEmptyArray.toArray args) of
        Just (MapLookup { keyKind: Just OrdInt, map: mp }) -> maybe false (\m -> Set.member m flagMapVars) (localVarName mp)
        _ -> false
      NeutralExpr (UncurriedApp fn args) -> case MapIntrinsics.matchMapIntrinsicCall currentMod localOrdKinds true true fn args of
        Just (MapLookup { keyKind: Just OrdInt, map: mp }) -> maybe false (\m -> Set.member m flagMapVars) (localVarName mp)
        _ -> false
      _ -> false
    isFlagLookupSndExpr flagLookups aE = case stripCodegenWrappers aE of
      NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident "Tuple") _ 1)) ->
        case localVarName base of
          Just m -> Set.member m flagLookups
          Nothing -> case stripCodegenWrappers base of
            NeutralExpr (Accessor base2 (GetCtorField _ _ _ (Ident "Just") _ 0)) ->
              maybe false (\m -> Set.member m flagLookups) (localVarName base2)
            _ -> false
      _ -> false
    checkUpd spec curBound flagLookups pSan = case _ of
      StackTail -> Just zeroSt
      StackSame -> Just (zeroSt { sawSame = true })
      StackCons h rest -> do
        rh <- checkRead spec pSan h
        rr <- checkUpd spec curBound flagLookups pSan rest
        pure (mergeSt (rh { sawPush = true, pushedExprs = Array.snoc rh.pushedExprs { expr: h, pushBound: curBound, flagLookups } }) rr)
      StackFoldrCons arr fnExpr elParam elemExpr rest -> do
        ra <- checkRead spec pSan arr
        re <- if elParam == pSan then Just zeroSt else checkRead spec pSan elemExpr
        rr <- checkUpd spec curBound flagLookups pSan rest
        let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound fnExpr
            elTyFromFn = fromMaybe Any (Array.index (extractAllArgTypes fnTy) 0)
            arrTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound arr
            elTy = if unwrapType elTyFromFn == Any then case unwrapType arrTy of
                ADT "Array" _ [ t ] -> t
                _ -> Any
              else elTyFromFn
            elBound = if elParam == "_" then curBound else Map.insert elParam elTy curBound
        pure (mergeSt (mergeSt ra (re { sawPush = true, pushedExprs = Array.snoc re.pushedExprs { expr: elemExpr, pushBound: elBound, flagLookups: Set.delete elParam flagLookups } })) rr)

    checkTail spec curBound flagLookups pIdx pSan e@(NeutralExpr syn) = case syn of
      Typed _ inner -> checkTail spec curBound flagLookups pIdx pSan inner
      Syn.TypeApp inner _ -> checkTail spec curBound flagLookups pIdx pSan inner
      Branch pairs def -> do
        rs <- traverse (\(Pair c b) -> mergeSt <$> checkRead spec pSan c <*> checkTail spec curBound flagLookups pIdx pSan b) (NonEmptyArray.toArray pairs)
        rd <- checkTail spec curBound flagLookups pIdx pSan def
        pure (Array.foldl mergeSt rd rs)
      App fn args
        | localVarName fn == Just fnName && NonEmptyArray.length args == arity -> do
            rs <- traverse (\(Tuple idx a) ->
              if idx == pIdx then matchStackListUpdate currentMod spec pSan a >>= checkUpd spec curBound flagLookups pSan
              else checkRead spec pSan a
            ) (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
            pure (Array.foldl mergeSt zeroSt rs)
      UncurriedApp fn args
        | localVarName fn == Just fnName && Array.length args == arity -> do
            rs <- traverse (\(Tuple idx a) ->
              if idx == pIdx then matchStackListUpdate currentMod spec pSan a >>= checkUpd spec curBound flagLookups pSan
              else checkRead spec pSan a
            ) (Array.mapWithIndex Tuple args)
            pure (Array.foldl mergeSt zeroSt rs)
      Let mbId lvl v b ->
        let nm = identOf mbId lvl
        in case inlineJoinThunk nm v b of
          Just inlined -> checkTail spec curBound flagLookups pIdx pSan inlined
          Nothing -> do
            rv <- checkRead spec pSan v
            if nm == pSan then pure rv
            else
              let nextBound = Map.insert nm (inferTypeExpr currentMod aritiesMap globalClassFields curBound v) curBound
                  nextFlags = if isFlagMapLookupExpr v then Set.insert nm flagLookups else Set.delete nm flagLookups
              in mergeSt rv <$> checkTail spec nextBound nextFlags pIdx pSan b
      _ -> checkRead spec pSan e

    extractPushedCtor { expr, pushBound, flagLookups } = case stripCodegenWrappers expr of
      NeutralExpr (CtorSaturated (Qualified mbMod _) _ _ (Ident cn) fields) ->
        let m = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
        in ctorMeta m (sanitizeIdent cn) >>= \cm ->
             if cm.arity == Array.length fields then
               let isIntArg = case fields of
                     [ Tuple _ aE ] -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields pushBound aE) == Int
                     _ -> false
                   isBorrowedVal = case fields of
                     [ Tuple _ aE ] -> isFlagLookupSndExpr flagLookups aE
                     _ -> false
               in Just { meta: cm, isIntArg, isBorrowedVal }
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
              isBorrowedVal = case as of
                [ aE ] -> isFlagLookupSndExpr flagLookups aE
                _ -> false
          in Just { meta: cm, isIntArg, isBorrowedVal }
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
              isBorrowedVal = case args of
                [ aE ] -> isFlagLookupSndExpr flagLookups aE
                _ -> false
          in Just { meta: cm, isIntArg, isBorrowedVal }
        else Nothing
      NeutralExpr (Var (Qualified mbMod (Ident cn))) ->
        let m = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
              Nothing -> currentMod
        in ctorMeta m (sanitizeIdent cn) >>= \cm -> if cm.arity == 0 then Just { meta: cm, isIntArg: false, isBorrowedVal: false } else Nothing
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
                    hasBorrowedValPush = Array.any (\p -> p.meta.arity == 1 && not p.isIntArg && p.isBorrowedVal) pushedInfo
                    valIsRef = hasBorrowedValPush && Array.all (\p -> p.meta.arity == 0 || p.isIntArg || p.isBorrowedVal) pushedInfo
                in Just { adtRepr, ctors, hasIntPayload: Array.any _.isInt ctors, valIsRef }
              else Nothing

  in if checkTailOnlyCalls true innerExpr /= Just true then Nothing
     else Array.findMap (\(Tuple i (Tuple pRaw pTy)) ->
       let pSan = sanitizeIdent pRaw
           repr = codegenExprTypeWithValueEnums valueEnums currentMod false pTy
       in if pSan /= "_" then
            case Map.lookup repr localStackAdts of
              Just spec ->
                case checkTail spec initBound Set.empty i pSan innerExpr of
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
                      , lazyUnpopped: false
                      , unboxedAdt: if spec.payloadIsValue then buildUnboxedAdt st else Nothing
                      }
                  _ -> Nothing
              Nothing -> Nothing
          else Nothing
     ) (Array.mapWithIndex Tuple paramPairs)

analyzeLazyStackListBranch
  :: String
  -> String
  -> StackListInfo
  -> NeutralExpr
  -> Maybe { popInThen :: Boolean, cond :: NeutralExpr, thenArm :: NeutralExpr, elseArm :: NeutralExpr }
analyzeLazyStackListBranch currentMod fnName sl innerExpr =
  case stripCodegenWrappers innerExpr of
    NeutralExpr (Branch pairs elseArm)
      | [ Pair cond thenArm ] <- NonEmptyArray.toArray pairs
      , not (Set.member sl.paramName (freeVariables cond)) ->
          let isSameRootedUpd u = case u of
                StackSame -> true
                StackTail -> false
                StackCons h rest -> not (Set.member sl.paramName (freeVariables h)) && isSameRootedUpd rest
                StackFoldrCons arr initFn _ body rest ->
                  not (Set.member sl.paramName (freeVariables arr))
                    && not (Set.member sl.paramName (freeVariables initFn))
                    && not (Set.member sl.paramName (freeVariables body))
                    && isSameRootedUpd rest
              onlyUnpopped e@(NeutralExpr syn) =
                if not (Set.member sl.paramName (freeVariables e)) then true
                else case syn of
                  Typed _ inner -> onlyUnpopped inner
                  Syn.TypeApp inner _ -> onlyUnpopped inner
                  Branch ps def ->
                    Array.all (\(Pair c b) -> not (Set.member sl.paramName (freeVariables c)) && onlyUnpopped b) (NonEmptyArray.toArray ps)
                      && onlyUnpopped def
                  Let mbId _ v b ->
                    not (Set.member sl.paramName (freeVariables v))
                      && (case mbId of
                            Just (Ident ln) | sanitizeIdent ln == sl.paramName -> true
                            _ -> onlyUnpopped b)
                  App fn args
                    | localVarName fn == Just fnName
                    , Just pArg <- Array.index (NonEmptyArray.toArray args) sl.paramIdx ->
                        case matchStackListUpdate currentMod sl.spec sl.paramName pArg of
                          Just upd | isSameRootedUpd upd ->
                            Array.all (\(Tuple idx a) -> idx == sl.paramIdx || not (Set.member sl.paramName (freeVariables a))) (Array.mapWithIndex Tuple (NonEmptyArray.toArray args))
                          _ -> false
                  UncurriedApp fn args
                    | localVarName fn == Just fnName
                    , Just pArg <- Array.index args sl.paramIdx ->
                        case matchStackListUpdate currentMod sl.spec sl.paramName pArg of
                          Just upd | isSameRootedUpd upd ->
                            Array.all (\(Tuple idx a) -> idx == sl.paramIdx || not (Set.member sl.paramName (freeVariables a))) (Array.mapWithIndex Tuple args)
                          _ -> false
                  _ -> false
          in if onlyUnpopped elseArm && Set.member sl.paramName (freeVariables thenArm) then
               Just { popInThen: true, cond, thenArm, elseArm }
             else if onlyUnpopped thenArm && Set.member sl.paramName (freeVariables elseArm) then
               Just { popInThen: false, cond, thenArm, elseArm }
             else Nothing
    _ -> Nothing
