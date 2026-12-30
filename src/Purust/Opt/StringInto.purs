-- | Destination-passing string companions (`__into(&mut String)`) for zero-intermediate-allocation builders.
module Purust.Opt.StringInto
  ( hasStringBuildExpr
  , isSimpleCrossStringIntoRepr
  , computeStringIntoFns
  , emitStringIntoCompanion
  , emitExprIntoStringBuilder
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.EmitSort (emitArraySort)
import Purust.CodeGen.Expr.StringIntoCall (tryEmitStringIntoCall)
import Purust.CodeGen.Ir.Analysis (extractFusedPeekBranch, matchFusedOptCall)
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, inferTypeExpr)
import Purust.CodeGen.Loop.EffBorrow (inferPureValBorrowParams)
import Purust.CodeGen.ReuseContextOps (borrowValueLocalExpr, isDirectValueLocal, shadowReuseVars, substLocalVar)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boundNames, boxUnbox, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, isEffectNode, localIdentOf, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, FusedOptCall(..), ReuseContext, StringIntoSpec)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.StringLiteralEmit (emitPushLitIntoOutExpr, tryEmitBorrowedArrayStrPush)
import Purust.Utf16 (rustStrLiteral)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), lookupEnumFieldKindCtx)

isSimpleCrossStringIntoRepr :: String -> Boolean
isSimpleCrossStringIntoRepr r =
  r == "i64" || r == "f64" || r == "bool" || r == "char" || r == "()" || r == "purust_core::PursString" || r == "crate::UnknownType"
    || (not (String.contains (Pattern "crate::") r)
        && (isJust (String.stripPrefix (Pattern "std::rc::Rc<Purs_") r) || isJust (String.stripPrefix (Pattern "std::sync::Arc<Purs_") r)))

hasStringBuildExpr :: String -> NeutralExpr -> Boolean
hasStringBuildExpr modNameStr = go
  where
  go e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 OpStringAppend _ _)) -> true
    NeutralExpr (App fn as) ->
      let argsArr = NonEmptyArray.toArray as
      in case arrayIntrinsicCall modNameStr false fn argsArr of
        Just (FoldMapStringArray _) -> true
        Just (JoinWithMapArray _) -> true
        _ -> case directCallName modNameStr fn of
          Just "Data_String_Common_joinWith" -> true
          Just "Data_String_CodePoints_fromCodePointArray" -> true
          Just "Data_Show_showIntImpl" -> true
          Just "Data_Show_showNumberImpl" -> true
          Just "Data_Show_showCharImpl" -> true
          Just "Data_Show_showStringImpl" -> true
          Just "Data_String_CodeUnits_singleton" -> true
          Just "Data_Semigroup_concatString" -> true
          _ -> Array.any go (exprChildren e)
    NeutralExpr (Branch _ _) -> true
    NeutralExpr (LetRec _ _ _) -> true
    _ -> Array.any go (exprChildren e)

-- | Compute the set of top-level String-returning functions in the current
-- | module that benefit from an `__into(..., __purust_out: &mut String)`
-- | destination-passing companion (private or `pub` when cross-module safe).
computeStringIntoFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Set.Set Int)
  -> Map.Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  -> Map.Map String (Array Int)
  -> Set.Set Ident
  -> Set.Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String StringIntoSpec
computeStringIntoFns valueEnums modNameStr aritiesMap strBorrowFns adtBorrowFns sborrowAsciiFns exportedIdents blockedNames groups =
  let
    hasStringBuild = hasStringBuildExpr modNameStr
    exportedNames = Set.map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) exportedIdents

    candidates = Array.concatMap (\g ->
      let isRec = g.recursive && Array.length g.bindings == 1
      in Array.mapMaybe (\(Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
            fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
            argTypes = extractAllArgTypes fnTy
            retType = extractFinalRetType fnTy
            innerExpr = case expr of
              NeutralExpr (Typed _ inner) -> inner
              _ -> expr
        in if rawNm == "main"
              || Array.null argTypes
              || unwrapType retType /= String
              || Set.member identName blockedNames
              || isEffectNode innerExpr
           then Nothing
           else case extractAbsParams (Array.length argTypes) innerExpr of
             Just (Tuple params body) | not (isEffectNode body) && hasStringBuild body ->
               let mbStr = Map.lookup identName strBorrowFns
                   mbAdt = case mbStr of
                     Just _ -> Nothing
                     Nothing -> case Map.lookup identName adtBorrowFns of
                       Just ab | not ab.rcBorrow -> Just { paramIdx: ab.paramIdx, adtRepr: ab.adtRepr, innerAdt: ab.innerAdt }
                       _ -> Nothing
                   valBorrow = if isJust mbStr || isJust mbAdt then Set.empty else inferPureValBorrowParams valueEnums modNameStr identName params argTypes body
                   asciiIdxs = maybe [] (\_ -> fromMaybe [] (Map.lookup identName sborrowAsciiFns)) mbStr
                   crossSafe = Set.member identName exportedNames && isNothing mbAdt && isNothing mbStr && Array.null asciiIdxs && Array.all (\ty -> isSimpleCrossStringIntoRepr (codegenExprTypeWithValueEnums valueEnums modNameStr true ty)) argTypes
                   spec :: StringIntoSpec
                   spec = { arity: Array.length argTypes, fnPath: identName <> "__into", isPublic: crossSafe, adtBorrow: mbAdt, strBorrow: mbStr, valBorrow, asciiIdxs }
               in Just { identName, isRec, crossSafe, spec, body }
             _ -> Nothing
      ) g.bindings
    ) groups

    candSet = Set.fromFoldable (map _.identName candidates)

    isPushVar nm x = case stripCodegenWrappers x of
      NeutralExpr (EffectDefer inner) -> isPushVar nm inner
      NeutralExpr (App f as) | directCallName modNameStr f == Just "Data_Array_ST_push", [ v, _ ] <- NonEmptyArray.toArray as -> localVarName v == Just nm
      NeutralExpr (UncurriedEffectApp f [ v, _ ]) | directCallName modNameStr f == Just "Data_Array_ST_pushImpl" -> localVarName v == Just nm
      _ -> false
    collectCallsInSink :: Boolean -> NeutralExpr -> Set.Set String
    collectCallsInSink inSink e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 OpStringAppend l r)) ->
        Set.union (collectCallsInSink true l) (collectCallsInSink true r)
      NeutralExpr (App fn as) ->
        let argsArr = NonEmptyArray.toArray as
            selfCall = case directCallName modNameStr fn of
              Just fNm | inSink && Set.member fNm candSet -> Set.singleton fNm
              _ -> Set.empty
            innerFromIntr = case arrayIntrinsicCall modNameStr false fn argsArr of
              Just (FoldMapStringArray { fn: fE, arr }) ->
                let fCall = case directCallName modNameStr fE of
                      Just n | Set.member n candSet -> Set.singleton n
                      _ -> collectCallsInSink true fE
                in Set.union fCall (collectCallsInSink false arr)
              Just (JoinWithMapArray { sep, fn: fE, arr }) ->
                let fCall = case directCallName modNameStr fE of
                      Just n | Set.member n candSet -> Set.singleton n
                      _ -> collectCallsInSink true fE
                in Set.unions [ collectCallsInSink false sep, fCall, collectCallsInSink false arr ]
              _ -> case directCallName modNameStr fn, argsArr of
                Just "Data_Semigroup_concatString", [ l, r ] ->
                  Set.union (collectCallsInSink true l) (collectCallsInSink true r)
                Just "Data_Array_ST_push", [ valE, arrE ] ->
                  Set.union (collectCallsInSink true valE) (collectCallsInSink false arrE)
                _, _ ->
                  Array.foldl (\acc a -> Set.union acc (collectCallsInSink false a)) Set.empty argsArr
        in Set.union selfCall innerFromIntr
      NeutralExpr (UncurriedEffectApp fn argsArr) -> case directCallName modNameStr fn, argsArr of
        Just "Data_Array_ST_pushImpl", [ valE, arrE ] ->
          Set.union (collectCallsInSink true valE) (collectCallsInSink false arrE)
        _, _ -> Array.foldl (\acc a -> Set.union acc (collectCallsInSink false a)) Set.empty argsArr
      NeutralExpr (EffectDefer inner) -> collectCallsInSink inSink inner
      NeutralExpr (UncurriedEffectAbs _ inner) -> collectCallsInSink inSink inner
      NeutralExpr (EffectPure inner) -> collectCallsInSink inSink inner
      NeutralExpr (EffectBind _ _ v b) -> Set.union (collectCallsInSink false v) (collectCallsInSink inSink b)
      NeutralExpr (Branch pairs def) ->
        Array.foldl (\acc (Pair c arm) -> Set.unions [ acc, collectCallsInSink false c, collectCallsInSink inSink arm ])
          (collectCallsInSink inSink def) (NonEmptyArray.toArray pairs)
      NeutralExpr (Let mbId lvl val b) ->
        let nm = localIdentOf mbId lvl
            isPushSink = case stripCodegenWrappers b of
              NeutralExpr (EffectDefer (NeutralExpr (EffectBind _ _ ebV _))) -> isPushVar nm ebV
              NeutralExpr (EffectBind _ _ ebV _) -> isPushVar nm ebV
              other -> isPushVar nm other
        in Set.union (collectCallsInSink isPushSink val) (collectCallsInSink inSink b)
      NeutralExpr (LetRec _ bs b) ->
        let bsCalls = Array.foldl (\acc (Tuple _ v) -> Set.union acc (collectCallsInSink false v)) Set.empty (NonEmptyArray.toArray bs)
        in Set.union bsCalls (collectCallsInSink inSink b)
      NeutralExpr (Abs _ b) -> collectCallsInSink inSink b
      NeutralExpr (UncurriedAbs _ b) -> collectCallsInSink inSink b
      _ ->
        Array.foldl (\acc ch -> Set.union acc (collectCallsInSink false ch)) Set.empty (exprChildren e)

    usedInSinks = Array.foldl (\acc g ->
      Array.foldl (\acc2 (Tuple (Ident rawNm) expr) ->
        let identName = modNameStr <> "_" <> sanitizeIdent rawNm
            inCand = Set.member identName candSet
        in Set.union acc2 (collectCallsInSink inCand expr)
      ) acc g.bindings
    ) Set.empty groups

    kept = Array.filter (\c -> c.isRec || c.crossSafe || Set.member c.identName usedInSinks) candidates
  in Map.fromFoldable (map (\c -> Tuple c.identName c.spec) kept)

type LocalIntoRec =
  { fnName :: String
  , accIdx :: Int
  , capNames :: Array String
  , capAsciiVars :: Array String
  , paramTypes :: Array ExprType
  }

-- | Emit `fn <identName>__into(..., __purust_out: &mut String)` when `identName`
-- | is registered in `reuseContext.stringIntoFns`.
emitStringIntoCompanion
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> Boolean
  -> Array (Tuple String ExprType)
  -> NeutralExpr
  -> String
emitStringIntoCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext aritiesMap globalClassFields bound identName isSelfRecursive paramPairs body =
  case Map.lookup identName reuseContext.stringIntoFns of
    Nothing -> ""
    Just spec ->
      let
        lt = case spec.adtBorrow of
          Just _ -> "<'__pa>"
          Nothing -> case spec.strBorrow of
            Just _ | isSelfRecursive -> "<'__ps>"
            _ -> ""
        paramDecls = Array.mapWithIndex (\i (Tuple pName ty) ->
          let p = sanitizeIdent pName
              tyStr = case spec.strBorrow of
                Just sIdxs | Set.member i sIdxs -> if isSelfRecursive then "&'__ps str" else "&str"
                _ -> case spec.adtBorrow of
                  Just ab | i == ab.paramIdx -> "&'__pa " <> ab.innerAdt
                  _ -> if Set.member i spec.valBorrow then "&crate::UnknownType" else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
          in (if p == "_" || Set.member i spec.valBorrow then "" else "mut ") <> p <> ": " <> tyStr
        ) paramPairs
        asciiDecls = map (\i -> "__purust_ascii_" <> show i <> ": bool") spec.asciiIdxs
        allParams = String.joinWith ", " (paramDecls <> asciiDecls <> [ "__purust_out: &mut String" ])
        asciiMap = Map.fromFoldable $ Array.mapMaybe (\i -> map (\(Tuple pNm _) -> Tuple (sanitizeIdent pNm) ("__purust_ascii_" <> show i)) (Array.index paramPairs i)) spec.asciiIdxs
        valBorNames = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple pNm _) -> if Set.member i spec.valBorrow && pNm /= "_" then Just (sanitizeIdent pNm) else Nothing) paramPairs
        fnReuse0 = case spec.strBorrow, spec.adtBorrow of
          Just sIdxs, _ ->
            let sNames = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i (Tuple pNm _) -> if Set.member i sIdxs then Just (sanitizeIdent pNm) else Nothing) paramPairs
            in reuseContext { borrowedStrVars = Set.union reuseContext.borrowedStrVars sNames, knownAsciiStrVars = Map.union asciiMap reuseContext.knownAsciiStrVars }
          Nothing, Just ab ->
            case Array.index paramPairs ab.paramIdx of
              Just (Tuple pNm _) | pNm /= "_" -> reuseContext { borrowedAdtVars = Set.insert (sanitizeIdent pNm) reuseContext.borrowedAdtVars }
              _ -> reuseContext
          Nothing, Nothing -> if Set.isEmpty valBorNames then reuseContext else reuseContext { borrowedRefValVars = Set.union reuseContext.borrowedRefValVars valBorNames }
        fnReuse = fnReuse0 { targetStrOut = Nothing, targetArrayPush = Nothing, targetUnboxedRet = Nothing }
        bodyCode = emitIntoExprWithOut emitExpr renames valueEnums modNameStr allZeroArity aritiesMap globalClassFields Map.empty "__purust_out" fnReuse bound Set.empty body
        inlineAttr = if not isSelfRecursive && exprSizeWithin 60 body then "#[inline]\n" else ""
        pubKw = if spec.isPublic then "pub " else ""
      in inlineAttr <> pubKw <> "fn " <> identName <> "__into" <> lt <> "(" <> allParams <> ") {\n" <> bodyCode <> "\n}\n\n"

emitExprIntoStringBuilder
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> String
emitExprIntoStringBuilder emitExpr renames valueEnums currentMod allZeroArity aritiesMap globalClassFields outExpr =
  emitIntoExprWithOut emitExpr renames valueEnums currentMod allZeroArity aritiesMap globalClassFields Map.empty outExpr

emitIntoExprWithOut
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String LocalIntoRec
  -> String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> String
emitIntoExprWithOut emitExpr renames valueEnums currentMod allZeroArity aritiesMap globalClassFields localIntoRecs outExpr = go
  where
  outMut = "&mut *" <> outExpr
  emitPlain curReuse curBound curAlive e =
    emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetStrOut = Nothing, targetArrayPush = Nothing, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields curBound curAlive false e

  boxTo targetTy curReuse curBound curAlive e =
    let raw = emitPlain curReuse curBound curAlive e
    in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound e) raw

  emitBorrowedStrRef curReuse curBound curAlive e = case stripCodegenWrappers e of
    NeutralExpr (Lit (LitString s)) ->
      let lit = rustStrLiteral s
      in { bind: "", ref: lit, ascii: lit <> ".is_ascii()", pursLocal: Nothing }
    _ -> case localVarName e of
      Just nm | Set.member nm curReuse.borrowedStrVars ->
        { bind: "", ref: nm, ascii: fromMaybe (nm <> ".is_ascii()") (Map.lookup nm curReuse.knownAsciiStrVars), pursLocal: Nothing }
      Just nm | Set.member nm curReuse.stackStrVars ->
        { bind: "", ref: nm <> ".as_str()", ascii: nm <> ".is_ascii()", pursLocal: Nothing }
      Just nm | not (Map.member nm curReuse.unboxedVars) && not (Map.member nm curReuse.packedStr7Vars) && not (Set.member nm curReuse.stackStrAccParams) && map unwrapType (Map.lookup nm curBound) == Just String ->
        { bind: "", ref: nm <> ".as_str()", ascii: fromMaybe ("(" <> nm <> ").is_ascii_fast()") (Map.lookup nm curReuse.knownAsciiStrVars), pursLocal: Just nm }
      _ ->
        { bind: "let __si_str: purust_core::PursString = " <> boxTo String curReuse curBound curAlive e <> "; ", ref: "__si_str.as_str()", ascii: "__si_str.is_ascii_fast()", pursLocal: Just "__si_str" }

  isStreamingStrExpr curReuse e = case stripCodegenWrappers e of
    NeutralExpr (PrimOp (Op2 OpStringAppend _ _)) -> true
    NeutralExpr (Branch _ _) -> true
    NeutralExpr (Let _ _ _ b) -> isStreamingStrExpr curReuse b
    NeutralExpr (App fn _) -> case directCallName currentMod fn of
      Just n ->
        n == "Data_Show_showNumberImpl" || n == "Data_Show_showIntImpl"
          || n == "Data_Show_showCharImpl" || n == "Data_Show_showStringImpl"
          || n == "Data_String_CodePoints_fromCodePointArray" || n == "Data_String_Common_joinWith"
          || n == "Data_String_CodeUnits_slice" || n == "Data_String_CodeUnits_take"
          || n == "Data_String_CodeUnits_drop" || n == "Data_Semigroup_concatString"
          || Map.member n curReuse.stringIntoFns
      Nothing -> false
    _ -> false

  isTotalStrExpr e = case stripCodegenWrappers e of
    NeutralExpr (Lit _) -> true
    NeutralExpr (Local _ _) -> true
    NeutralExpr (PrimOp (Op2 OpStringAppend l r)) -> isTotalStrExpr l && isTotalStrExpr r
    NeutralExpr (App fn as) -> case directCallName currentMod fn, NonEmptyArray.toArray as of
      Just "Data_Show_showNumberImpl", [ a ] -> isTotalStrExpr a
      Just "Data_Show_showIntImpl", [ a ] -> isTotalStrExpr a
      Just "Data_Show_showCharImpl", [ a ] -> isTotalStrExpr a
      Just "Data_Show_showStringImpl", [ a ] -> isTotalStrExpr a
      Just "Data_String_CodeUnits_singleton", [ a ] -> isTotalStrExpr a
      Just "Data_String_CodeUnits_take", [ a, b ] -> isTotalStrExpr a && isTotalStrExpr b
      Just "Data_String_CodeUnits_drop", [ a, b ] -> isTotalStrExpr a && isTotalStrExpr b
      Just "Data_String_CodeUnits_slice", [ a, b, c ] -> isTotalStrExpr a && isTotalStrExpr b && isTotalStrExpr c
      Just "Data_Semigroup_concatString", [ a, b ] -> isTotalStrExpr a && isTotalStrExpr b
      _, _ -> false
    _ -> false

  analyzePathUses target = goU
    where
    addU a b = { minU: a.minU + b.minU, maxU: a.maxU + b.maxU, inLam: a.inLam || b.inLam }
    altU a b = { minU: min a.minU b.minU, maxU: max a.maxU b.maxU, inLam: a.inLam || b.inLam }
    zeroU = { minU: 0, maxU: 0, inLam: false }
    goU e@(NeutralExpr syn) =
      if not (Set.member target (freeVariables e)) then zeroU
      else case syn of
        Local mbId lvl -> if localIdentOf mbId lvl == target then { minU: 1, maxU: 1, inLam: false } else zeroU
        Abs _ _ -> { minU: 0, maxU: 2, inLam: true }
        UncurriedAbs _ _ -> { minU: 0, maxU: 2, inLam: true }
        UncurriedEffectAbs _ _ -> { minU: 0, maxU: 2, inLam: true }
        EffectDefer _ -> { minU: 0, maxU: 2, inLam: true }
        LetRec _ _ _ -> { minU: 0, maxU: 2, inLam: true }
        Let mbId lvl v b ->
          let nm = localIdentOf mbId lvl
          in if nm == target then goU v else addU (goU v) (goU b)
        Branch pairs def ->
          let pArr = NonEmptyArray.toArray pairs
              condSum = Array.foldl (\acc (Pair c _) -> addU acc (goU c)) zeroU pArr
              armsAlt = Array.foldl (\acc (Pair _ a) -> altU acc (goU a)) (goU def) pArr
          in addU condSum armsAlt
        _ -> Array.foldl (\acc ch -> addU acc (goU ch)) zeroU (exprChildren e)

  emitCtorStrBorrow curReuse _curBound e = case stripCodegenWrappers e of
    NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNm) (Ident ctorNm) _ fIdx))
      | Just bNm <- localVarName base
      , Set.member bNm curReuse.borrowedAdtVars ->
          let bMod = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              bEnum = if bMod == currentMod then "crate::" <> sanitizeIdent tyNm else "Purs_" <> bMod <> "::" <> sanitizeIdent tyNm
              bCtor = sanitizeIdent ctorNm
              bFqn = bMod <> "_" <> bCtor
              fTy = case Map.lookup bFqn aritiesMap of
                Just cT -> fromMaybe Any (Array.index (extractAllArgTypes cT) fIdx)
                Nothing -> Any
              fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
              mArgs = String.joinWith ", " (map (\i -> if i == fIdx then "ref __f" else "_") (Array.range 0 fIdx)) <> ", .."
          in if (bMod == "Data_Map_Internal" && tyNm == "Map") || lookupEnumFieldKindCtx curReuse renames valueEnums aritiesMap globalClassFields bMod tyNm ctorNm fIdx /= EnumFieldDefault then Nothing
             else if fRepr == "purust_core::PursString" || fRepr == "String" then
               Just (outExpr <> ".push_str({ match " <> bNm <> " { " <> bEnum <> "::" <> bCtor <> "(" <> mArgs <> ") => (&**__f), _ => unreachable!() } });")
             else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
               Just (outExpr <> ".push_str({ match " <> bNm <> " { " <> bEnum <> "::" <> bCtor <> "(" <> mArgs <> ") => __f.unwrap_string_ref(), _ => unreachable!() } });")
             else Nothing
    _ -> Nothing

  go curReuse curBound curAlive expr = case stripCodegenWrappers expr of
    NeutralExpr (Lit (LitString "")) -> "{}"
    NeutralExpr (Lit (LitString s)) -> emitPushLitIntoOutExpr outExpr s
    NeutralExpr (Fail _) -> "unimplemented!()"
    NeutralExpr (PrimOp (Op2 OpStringAppend l r)) ->
      let lCode = go curReuse curBound (Set.union curAlive (freeVariables r)) l
          rCode = go curReuse curBound curAlive r
      in "{\n" <> lCode <> "\n" <> rCode <> "\n}"
    NeutralExpr (Branch pairs def) ->
      let pArr = NonEmptyArray.toArray pairs
          emitArm i (Pair c arm) =
            let restFvs = Set.union (freeVariables def) (Array.foldl (\acc (Pair c2 a2) -> Set.union acc (Set.union (freeVariables c2) (freeVariables a2))) Set.empty (Array.drop (i + 1) pArr))
                cCode = boxTo Boolean curReuse curBound (Set.unions [ curAlive, freeVariables arm, restFvs ]) c
                armCode = go curReuse curBound curAlive arm
            in "if " <> cCode <> " {\n" <> armCode <> "\n}"
          arms = Array.mapWithIndex emitArm pArr
          defCode = go curReuse curBound curAlive def
      in String.joinWith " else " arms <> " else {\n" <> defCode <> "\n}"
    NeutralExpr (Let mbId lvl val b) ->
      let lNm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
          valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
          valFvs = freeVariables val
          mutVars = Set.unions [ Map.keys curReuse.intRefVars, Map.keys curReuse.valRefVars, Map.keys curReuse.intSTArrVars, Map.keys curReuse.strBuilderVars, Map.keys curReuse.cpBuilderVars ]
          canDefer =
            lNm /= "_"
              && unwrapType valTy == String
              && exprSizeWithin 45 val
              && not (isEffectNode val)
              && Set.isEmpty (Set.intersection valFvs (boundNames b))
              && Set.isEmpty (Set.intersection valFvs mutVars)
              && isStreamingStrExpr curReuse val
              && (let pu = analyzePathUses lNm b
                  in not pu.inLam && pu.maxU <= 1 && (pu.minU == 1 || isTotalStrExpr val))
      in if canDefer then
           go curReuse curBound curAlive (substLocalVar lNm val b)
         else
           let bFree = freeVariables b
               valAlive = Set.union curAlive (Set.delete lNm bFree)
               valCode = boxTo valTy curReuse curBound valAlive val
               bReuse = shadowReuseVars [ lNm ] curReuse
               bBound = Map.insert lNm valTy curBound
           in "{\n    let mut " <> lNm <> " = " <> valCode <> ";\n" <> go bReuse bBound curAlive b <> "\n}"
    NeutralExpr (LetRec _ bs body) ->
      case (if outExpr == "__purust_out" then tryEmitRightAppendLetRec curReuse curBound curAlive bs body else Nothing) of
        Just code -> code
        Nothing ->
          let sCode = boxTo String curReuse curBound curAlive expr
          in "{ let __si_s: purust_core::PursString = " <> sCode <> "; " <> outExpr <> ".push_str(__si_s.as_str()); }"
    NeutralExpr (App fn as) ->
      let asArr = NonEmptyArray.toArray as
          fNmMb = directCallName currentMod fn
          localNmMb = localVarName fn
      in case localNmMb >>= \n -> Map.lookup n localIntoRecs of
        Just lr | Array.length asArr == Array.length lr.paramTypes ->
          let accArg = fromMaybe (NeutralExpr (Lit (LitString ""))) (Array.index asArr lr.accIdx)
              initCode = go curReuse curBound (Set.union curAlive (Set.unions (map freeVariables asArr))) accArg
              argsFree = map freeVariables asArr
              nonAccArgs = Array.catMaybes $ Array.mapWithIndex (\i a ->
                if i == lr.accIdx then Nothing
                else
                  let aAlive = Set.union curAlive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                      pTy = fromMaybe Any (Array.index lr.paramTypes i)
                  in Just (boxTo pTy curReuse curBound aAlive a)
              ) asArr
              capArgs = lr.capNames
              fastCapAsc c = case Map.lookup c curReuse.knownAsciiStrVars of
                Just av -> av
                Nothing ->
                  if Set.member c curReuse.borrowedStrVars || Set.member c curReuse.stackStrVars then c <> ".is_ascii()"
                  else if not (Map.member c curReuse.unboxedVars) && not (Map.member c curReuse.packedStr7Vars) && not (Set.member c curReuse.stackStrAccParams) && map unwrapType (Map.lookup c curBound) == Just String then
                    "(" <> c <> ").is_ascii_fast()"
                  else if not (Map.member c curReuse.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup c curBound) == Just "crate::UnknownType" then
                    "(" <> c <> ").str_is_ascii_fast()"
                  else c <> ".is_ascii()"
              capAsciiArgs = map fastCapAsc lr.capAsciiVars
              callStmt = lr.fnName <> "(" <> String.joinWith ", " (capArgs <> nonAccArgs <> capAsciiArgs <> [ outMut ]) <> ");"
          in "{\n" <> initCode <> "\n" <> callStmt <> "\n}"
        _ -> case arrayIntrinsicCall currentMod false fn asArr of
          Just intr@(FoldMapStringArray _) ->
            emitArraySort emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetStrOut = Just outMut }) Nothing aritiesMap globalClassFields curBound curAlive String intr <> ";"
          Just intr@(JoinWithMapArray _) ->
            emitArraySort emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetStrOut = Just outMut }) Nothing aritiesMap globalClassFields curBound curAlive String intr <> ";"
          _ ->
            let calleeDefArgs = case fNmMb >>= \n -> Map.lookup n aritiesMap of
                  Just fTy -> extractAllArgTypes fTy
                  Nothing -> []
                bEnv =
                  { emitExpr, renames, valueEnums, modNameStr: currentMod, allZeroArity
                  , reuseContext: curReuse, argBaseCtx: curReuse { targetArrayPush = Nothing, targetUnboxedRet = Nothing, targetStrOut = Nothing }
                  , mbLoop: Nothing, aritiesMap, globalClassFields, bound: curBound, alive: curAlive
                  , calleeDefArgs, argsArray: asArr, argsFree: map freeVariables asArr, isTco: false
                  }
            in case fNmMb >>= \n -> tryEmitStringIntoCall bEnv outMut n of
              Just intoStmt -> intoStmt
              Nothing -> case fNmMb, asArr of
                Just "Data_Semigroup_concatString", [ l, r ] ->
                  let lCode = go curReuse curBound (Set.union curAlive (freeVariables r)) l
                      rCode = go curReuse curBound curAlive r
                  in "{\n" <> lCode <> "\n" <> rCode <> "\n}"
                Just "Data_Show_showIntImpl", [ a ] ->
                  "purust_core::purust_show_int_into(" <> outMut <> ", " <> boxTo Int curReuse curBound curAlive a <> ");"
                Just "Data_Show_showNumberImpl", [ a ] ->
                  "purust_core::purust_show_number_into(" <> outMut <> ", " <> boxTo Number curReuse curBound curAlive a <> ");"
                Just "Data_Show_showCharImpl", [ a ] ->
                  "purust_core::purust_show_char_into(" <> outMut <> ", " <> boxTo Char curReuse curBound curAlive a <> ");"
                Just "Data_String_CodeUnits_singleton", [ a ] ->
                  outExpr <> ".push(" <> boxTo Char curReuse curBound curAlive a <> ");"
                Just "Data_Show_showStringImpl", [ a ] -> case localVarName a of
                  Just nm | Set.member nm curReuse.borrowedStrVars ->
                    "purust_core::purust_show_string_into(" <> outMut <> ", " <> nm <> ");"
                  Just nm | map unwrapType (Map.lookup nm curBound) == Just String ->
                    "purust_core::purust_show_string_into(" <> outMut <> ", " <> nm <> ".as_str());"
                  _ ->
                    "{ let __si_ps: purust_core::PursString = " <> boxTo String curReuse curBound curAlive a <> "; purust_core::purust_show_string_into(" <> outMut <> ", __si_ps.as_str()); }"
                Just "Data_String_CodeUnits_slice", [ bE, eE, sE ] ->
                  let bCode = boxTo Int curReuse curBound (Set.unions [ curAlive, freeVariables eE, freeVariables sE ]) bE
                      eCode = boxTo Int curReuse curBound (Set.union curAlive (freeVariables sE)) eE
                      sInfo = emitBorrowedStrRef curReuse curBound curAlive sE
                  in case sInfo.pursLocal of
                    Just pNm -> "{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sInfo.bind <> "(" <> pNm <> ").slice_cu_into(__sl_b, __sl_e, " <> outMut <> "); }"
                    Nothing -> "{ let __sl_b: i64 = " <> bCode <> "; let __sl_e: i64 = " <> eCode <> "; " <> sInfo.bind <> "purust_core::purust_str_cu_slice_into(" <> outMut <> ", __sl_b, __sl_e, " <> sInfo.ref <> ", " <> sInfo.ascii <> "); }"
                Just "Data_String_CodeUnits_take", [ nE, sE ] ->
                  let nCode = boxTo Int curReuse curBound (Set.union curAlive (freeVariables sE)) nE
                      sInfo = emitBorrowedStrRef curReuse curBound curAlive sE
                  in "{ let __tk_n: i64 = " <> nCode <> "; " <> sInfo.bind <> outExpr <> ".push_str(purust_core::str_cu_take_slice(__tk_n, " <> sInfo.ref <> ")); }"
                Just "Data_String_CodeUnits_drop", [ nE, sE ] ->
                  let nCode = boxTo Int curReuse curBound (Set.union curAlive (freeVariables sE)) nE
                      sInfo = emitBorrowedStrRef curReuse curBound curAlive sE
                  in "{ let __dr_n: i64 = " <> nCode <> "; " <> sInfo.bind <> outExpr <> ".push_str(purust_core::purust_str_cu_drop_ref(__dr_n, " <> sInfo.ref <> ")); }"
                Just "Data_String_Common_joinWith", [ sepE, arrE ] ->
                  case localVarName arrE >>= \fnm -> Map.lookup fnm curReuse.strBuilderFrozenVars of
                    Just fb ->
                      if fb.isDirectOut then "{}" else outExpr <> ".push_str(" <> fb.sbVar <> ".as_str());"
                    Nothing ->
                      let sepAlive = Set.union curAlive (freeVariables arrE)
                          Tuple sepBind sepRef = case stripCodegenWrappers sepE of
                            NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
                            _ -> case localVarName sepE of
                              Just nm | Set.member nm curReuse.borrowedStrVars -> Tuple "" nm
                              Just nm | Set.member nm curReuse.stackStrVars -> Tuple "" (nm <> ".as_str()")
                              Just nm | not (Map.member nm curReuse.unboxedVars) && not (Map.member nm curReuse.packedStr7Vars) && not (Set.member nm curReuse.stackStrAccParams) && map unwrapType (Map.lookup nm curBound) == Just String -> Tuple "" (nm <> ".as_str()")
                              _ -> Tuple ("let __si_sep: purust_core::PursString = " <> boxTo String curReuse curBound sepAlive sepE <> "; ") "__si_sep.as_str()"
                          arrAlive = if String.null sepBind then Set.union curAlive (freeVariables sepE) else curAlive
                          Tuple arrBind arrRef = case localVarName arrE of
                            Just nm | isDirectValueLocal curReuse nm && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup nm curBound) == Just "crate::UnknownType" ->
                              Tuple "" (borrowValueLocalExpr curReuse nm)
                            _ -> Tuple ("let __si_arr: crate::UnknownType = " <> boxTo Any curReuse curBound arrAlive arrE <> "; ") "&__si_arr"
                      in "{ " <> sepBind <> arrBind <> "purust_core::purust_str_join_with_into(" <> outMut <> ", " <> sepRef <> ", " <> arrRef <> "); }"
                Just "Data_String_CodePoints_fromCodePointArray", [ arrE ] ->
                  case localVarName arrE >>= \fnm -> Map.lookup fnm curReuse.cpBuilderFrozenVars of
                    Just cpVar -> "(" <> cpVar <> ").finish_into(" <> outMut <> ");"
                    Nothing ->
                      let matchSlice e = case stripCodegenWrappers e of
                            NeutralExpr (App sf sArgs)
                              | fnm <- directCallName currentMod sf
                              , fnm == Just "Data_Array_slice" || fnm == Just "Data_Array_sliceImpl"
                              , [ s0, s1, src ] <- NonEmptyArray.toArray sArgs -> Just { s0, s1, src }
                            NeutralExpr (UncurriedApp sf [ s0, s1, src ])
                              | directCallName currentMod sf == Just "Data_Array_sliceImpl" -> Just { s0, s1, src }
                            _ -> Nothing
                      in case matchSlice arrE of
                        Just sl ->
                          let s0Code = boxTo Int curReuse curBound (Set.unions [ curAlive, freeVariables sl.s1, freeVariables sl.src ]) sl.s0
                              s1Code = boxTo Int curReuse curBound (Set.union curAlive (freeVariables sl.src)) sl.s1
                              Tuple srcBind srcRef = case localVarName sl.src of
                                Just nm | isDirectValueLocal curReuse nm && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup nm curBound) == Just "crate::UnknownType" ->
                                  Tuple "" (borrowValueLocalExpr curReuse nm)
                                _ -> Tuple ("let __si_src: crate::UnknownType = " <> boxTo Any curReuse curBound curAlive sl.src <> "; ") "&__si_src"
                          in "{ let __fcp_s: i64 = " <> s0Code <> "; let __fcp_e: i64 = " <> s1Code <> "; " <> srcBind <> "purust_core::purust_from_code_point_slice_into(" <> outMut <> ", " <> srcRef <> ", __fcp_s, __fcp_e); }"
                        Nothing ->
                          let Tuple arrBind arrRef = case localVarName arrE of
                                Just nm | isDirectValueLocal curReuse nm && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup nm curBound) == Just "crate::UnknownType" ->
                                  Tuple "" (borrowValueLocalExpr curReuse nm)
                                _ -> Tuple ("let __si_arr: crate::UnknownType = " <> boxTo Any curReuse curBound curAlive arrE <> "; ") "&__si_arr"
                          in "{ " <> arrBind <> "purust_core::purust_from_code_point_array_into(" <> outMut <> ", " <> arrRef <> "); }"
                Just "Control_Monad_ST_Internal_run", [ _ ] ->
                  let raw = emitExpr renames valueEnums currentMod allZeroArity (curReuse { targetStrOut = Just outExpr, targetArrayPush = Nothing, targetUnboxedRet = Nothing }) Nothing aritiesMap globalClassFields curBound curAlive false expr
                      sCode = boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
                  in "{ let __si_s: purust_core::PursString = " <> sCode <> "; if !__si_s.is_empty() { " <> outExpr <> ".push_str(__si_s.as_str()); } }"
                _, _ ->
                  let sCode = boxTo String curReuse curBound curAlive expr
                  in "{ let __si_s: purust_core::PursString = " <> sCode <> "; " <> outExpr <> ".push_str(__si_s.as_str()); }"
    _ -> case emitCtorStrBorrow curReuse curBound expr of
      Just stmt -> stmt
      Nothing -> case localVarName expr of
        Just nm | Set.member nm curReuse.borrowedStrVars -> outExpr <> ".push_str(" <> nm <> ");"
        Just nm | Set.member nm curReuse.stackStrVars -> outExpr <> ".push_str(" <> nm <> ".as_str());"
        Just nm | not (Map.member nm curReuse.unboxedVars) && not (Map.member nm curReuse.packedStr7Vars) && not (Set.member nm curReuse.stackStrAccParams) && map unwrapType (Map.lookup nm curBound) == Just String -> outExpr <> ".push_str(" <> nm <> ".as_str());"
        _ -> fromMaybe ("{ let __si_s: purust_core::PursString = " <> boxTo String curReuse curBound curAlive expr <> "; " <> outExpr <> ".push_str(__si_s.as_str()); }") (tryEmitBorrowedArrayStrPush (\r b a t e -> boxTo t r b a e) valueEnums currentMod aritiesMap globalClassFields outExpr curReuse curBound curAlive expr)

  -- | Recognize a single self-recursive TCO worker `w(p0..acc..pn)` whose
  -- | `String` accumulator `acc` is only appended to on the right and returned
  -- | directly at base cases, lowering it to a zero-alloc loop pushing directly
  -- | into `__purust_out`.
  tryEmitRightAppendLetRec curReuse curBound curAlive bs body = case NonEmptyArray.toArray bs of
    [ Tuple (Ident wRaw) wVal ] ->
      let wSan = sanitizeIdent wRaw
          wTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound wVal
          wArgTys = extractAllArgTypes wTy
          wRetTy = extractFinalRetType wTy
          wArity = Array.length wArgTys
      in if wArity == 0 || unwrapType wRetTy /= String then Nothing
         else case extractAbsParams wArity wVal of
           Nothing -> Nothing
           Just (Tuple rawParams wBody) ->
             let wParams = dedupArgs rawParams
                 findAccIdx = Array.findMap (\i ->
                   case Array.index wParams i, Array.index wArgTys i of
                     Just pNm, Just pTy | pNm /= "_" && unwrapType pTy == String ->
                       let pSan = sanitizeIdent pNm
                       in if isRightAppendWorker wSan pSan i wArity wBody then Just (Tuple i pSan) else Nothing
                     _, _ -> Nothing
                 ) (Array.range 0 (wArity - 1))
             in case findAccIdx of
               Nothing -> Nothing
               Just (Tuple accIdx accNm) ->
                 let paramSet = Set.fromFoldable (map sanitizeIdent wParams)
                     bodyFree = Set.delete wSan (Set.difference (freeVariables wBody) paramSet)
                     capNames = Array.filter (\v -> Map.member v curBound || Set.member v curReuse.borrowedStrVars || Set.member v curReuse.borrowedAdtVars) (Array.fromFoldable bodyFree)
                     -- Only capture borrowed &str or Copy scalars to keep signatures simple and borrow-safe.
                     canCap v =
                       Set.member v curReuse.borrowedStrVars
                         || case map unwrapType (Map.lookup v curBound) of
                              Just Int -> true
                              Just Number -> true
                              Just Boolean -> true
                              Just Char -> true
                              Just Unit -> true
                              _ -> false
                 in if not (Array.all canCap capNames) || not (allUsesInDirectIntoSink wSan accIdx wArity body) then Nothing
                    else
                      let capAsciiVars = Array.filter (\v -> Set.member v curReuse.borrowedStrVars && Map.member v curReuse.knownAsciiStrVars) capNames
                          hasStrCap = Array.any (\v -> Set.member v curReuse.borrowedStrVars) capNames
                          wFnName = wSan <> "__into"
                          lt = if hasStrCap then "<'__ps>" else ""
                          capDecls = map (\v ->
                            if Set.member v curReuse.borrowedStrVars then "mut " <> v <> ": &'__ps str"
                            else
                              let ty = fromMaybe Any (Map.lookup v curBound)
                              in "mut " <> v <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod true ty
                          ) capNames
                          nonAccPairs = Array.catMaybes $ Array.mapWithIndex (\i pNm ->
                            if i == accIdx then Nothing
                            else Just { idx: i, name: sanitizeIdent pNm, ty: fromMaybe Any (Array.index wArgTys i) }
                          ) wParams
                          nonAccDecls = map (\p -> (if p.name == "_" then "" else "mut ") <> p.name <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod true p.ty) nonAccPairs
                          capAsciiDecls = map (\v -> "__purust_cap_ascii_" <> v <> ": bool") capAsciiVars
                          wBound = Array.foldl (\acc p -> if p.name /= "_" then Map.insert p.name p.ty acc else acc) curBound nonAccPairs
                          wReuseBase = shadowReuseVars (map _.name nonAccPairs) curReuse
                          wCapAsciiMap = Map.fromFoldable (map (\v -> Tuple v ("__purust_cap_ascii_" <> v)) capAsciiVars)
                          wReuseGen = wReuseBase { knownAsciiStrVars = Map.union wCapAsciiMap wReuseBase.knownAsciiStrVars }
                          emitLoopBody rCtx =
                            "loop {\n" <> emitRecArm rCtx wBound wSan accNm accIdx nonAccPairs wBody <> "\n}"
                          loopCode = case capAsciiVars of
                            [ v ] ->
                              let rTrue = wReuseGen { knownAsciiStrVars = Map.insert v "true" wReuseGen.knownAsciiStrVars }
                              in "if __purust_cap_ascii_" <> v <> " {\n" <> emitLoopBody rTrue <> "\n} else {\n" <> emitLoopBody wReuseGen <> "\n}"
                            _ -> emitLoopBody wReuseGen
                          fnDef = "fn " <> wFnName <> lt <> "(" <> String.joinWith ", " (capDecls <> nonAccDecls <> capAsciiDecls <> [ "__purust_out: &mut String" ]) <> ") {\n" <> loopCode <> "\n}\n"
                          lr :: LocalIntoRec
                          lr = { fnName: wFnName, accIdx, capNames, capAsciiVars, paramTypes: wArgTys }
                          nextRecs = Map.insert wSan lr localIntoRecs
                          bodyCode = emitIntoExprWithOut emitExpr renames valueEnums currentMod allZeroArity aritiesMap globalClassFields nextRecs outExpr curReuse curBound curAlive body
                      in Just ("{\n" <> fnDef <> bodyCode <> "\n}")
    _ -> Nothing

  allUsesInDirectIntoSink wSan accIdx wArity = goCheck
    where
    goCheck e =
      if not (exprMentionsVar wSan e) then true
      else case stripCodegenWrappers e of
        NeutralExpr (PrimOp (Op2 OpStringAppend l r)) ->
          goCheck l && goCheck r
        NeutralExpr (Branch pairs def) ->
          Array.all (\(Pair c arm) -> not (exprMentionsVar wSan c) && goCheck arm) (NonEmptyArray.toArray pairs)
            && goCheck def
        NeutralExpr (Let mbId lvl val b) ->
          let lNm = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in not (exprMentionsVar wSan val) && (lNm == wSan || goCheck b)
        NeutralExpr (App fn as) ->
          let asArr = NonEmptyArray.toArray as
          in if localVarName fn == Just wSan && Array.length asArr == wArity then
               Array.all (\i -> case Array.index asArr i of
                 Nothing -> false
                 Just a -> if i == accIdx then goCheck a else not (exprMentionsVar wSan a)
               ) (Array.range 0 (wArity - 1))
             else case directCallName currentMod fn, asArr of
               Just "Data_Semigroup_concatString", [ l, r ] -> goCheck l && goCheck r
               _, _ -> false
        _ -> false

  splitRightAppend accNm e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) | localVarName e == Just accNm -> Just Nothing
    NeutralExpr (PrimOp (Op2 OpStringAppend l r)) ->
      if localVarName l == Just accNm && not (exprMentionsVar accNm r) then Just (Just r)
      else case splitRightAppend accNm l of
        Just (Just lRest) | not (exprMentionsVar accNm r) ->
          Just (Just (NeutralExpr (PrimOp (Op2 OpStringAppend lRest r))))
        _ -> Nothing
    NeutralExpr (App f as)
      | directCallName currentMod f == Just "Data_Semigroup_concatString"
      , [ l, r ] <- NonEmptyArray.toArray as ->
          if localVarName l == Just accNm && not (exprMentionsVar accNm r) then Just (Just r)
          else Nothing
    _ -> Nothing

  isRightAppendWorker wSan accNm accIdx wArity = goW
    where
    goW e = case stripCodegenWrappers e of
      NeutralExpr (Branch pairs def) ->
        Array.all (\(Pair c arm) -> not (exprMentionsVar accNm c) && not (exprMentionsVar wSan c) && goW arm) (NonEmptyArray.toArray pairs) && goW def
      NeutralExpr (Let mbId lvl val b) ->
        let lNm = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
        in not (exprMentionsVar accNm val) && not (exprMentionsVar wSan val) && (lNm == accNm || lNm == wSan || goW b)
      NeutralExpr (App fn as)
        | localVarName fn == Just wSan && NonEmptyArray.length as == wArity ->
            let asArr = NonEmptyArray.toArray as
                okArgs = Array.all (\i -> case Array.index asArr i of
                  Nothing -> false
                  Just a ->
                    if i == accIdx then isJust (splitRightAppend accNm a) && not (exprMentionsVar wSan a)
                    else not (exprMentionsVar accNm a) && not (exprMentionsVar wSan a)
                ) (Array.range 0 (wArity - 1))
            in okArgs
      NeutralExpr (Fail _) -> true
      other -> isJust (splitRightAppend accNm other) && not (exprMentionsVar wSan other)

  emitRecArm rCtx rBound wSan accNm accIdx nonAccPairs = goA rCtx rBound
    where
    goA curR curB e = case stripCodegenWrappers e of
      NeutralExpr (Fail _) -> "unimplemented!()"
      NeutralExpr (Branch pairs def) ->
        let emitArm (Pair c arm) =
              let cCode = boxTo Boolean curR curB (freeVariables arm) c
              in "if " <> cCode <> " {\n" <> goA curR curB arm <> "\n}"
            arms = map emitArm (NonEmptyArray.toArray pairs)
        in String.joinWith " else " arms <> " else {\n" <> goA curR curB def <> "\n}"
      NeutralExpr (Let mbId lvl val b) ->
        let lNm = case mbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap lvl)
            optChar = case matchFusedOptCall currentMod val of
              Just (OptCharAt idxE strE) -> case extractFusedPeekBranch lNm ("__purust_opt_" <> lNm) b of
                Just br -> Just { idxE, strE, br }
                Nothing -> Nothing
              _ -> Nothing
        in case optChar of
          Just oc ->
            let idxCode = boxTo Int curR curB (Set.union (freeVariables oc.strE) (freeVariables b)) oc.idxE
                cuPrefix = if currentMod == "Data_String_CodeUnits" then "crate::" else "Purs_Data_String_CodeUnits::"
                cuCall = case localVarName oc.strE >>= \nm -> Map.lookup nm curR.knownAsciiStrVars of
                  Just av ->
                    let strRef = case localVarName oc.strE of
                          Just nm | Set.member nm curR.borrowedStrVars -> nm
                          Just nm | map unwrapType (Map.lookup nm curB) == Just String -> nm <> ".as_str()"
                          _ -> "(" <> boxTo String curR curB (freeVariables b) oc.strE <> ").as_str()"
                    in cuPrefix <> "Data_String_CodeUnits__charAt_fast_ascii(" <> idxCode <> ", " <> strRef <> ", " <> av <> ")"
                  Nothing -> case localVarName oc.strE of
                    Just nm | Set.member nm curR.borrowedStrVars ->
                      cuPrefix <> "Data_String_CodeUnits__charAt_fast(" <> idxCode <> ", " <> nm <> ")"
                    Just nm | not (Set.member nm curR.stackStrVars) && not (Map.member nm curR.packedStr7Vars) && not (Set.member nm curR.stackStrAccParams) && map unwrapType (Map.lookup nm curB) == Just String ->
                      "(&" <> nm <> ").char_at_cu(" <> idxCode <> ")"
                    _ ->
                      "{ let __purust_cu_i: i64 = " <> idxCode <> "; let __purust_cu_s: purust_core::PursString = " <> boxTo String curR curB (freeVariables b) oc.strE <> "; (&__purust_cu_s).char_at_cu(__purust_cu_i) }"
                jVar = "__purust_opt_" <> lNm
                jBound = Map.insert jVar Char curB
                jReuse = shadowReuseVars [ jVar ] curR
            in "if let std::option::Option::Some(mut " <> jVar <> ") = " <> cuCall <> " {\n" <> goA jReuse jBound oc.br.justArm <> "\n} else {\n" <> goA curR curB oc.br.nothingArm <> "\n}"
          Nothing ->
            let valTy = inferTypeExpr currentMod aritiesMap globalClassFields curB val
                valCode = boxTo valTy curR curB (Set.delete lNm (freeVariables b)) val
                bR = shadowReuseVars [ lNm ] curR
                bB = Map.insert lNm valTy curB
            in "{\n    let mut " <> lNm <> " = " <> valCode <> ";\n" <> goA bR bB b <> "\n}"
      NeutralExpr (App fn as)
        | localVarName fn == Just wSan ->
            let asArr = NonEmptyArray.toArray as
                mbChunk = fromMaybe Nothing (Array.index asArr accIdx >>= splitRightAppend accNm)
                chunkFree = fromMaybe Set.empty (map freeVariables mbChunk)
                argsFree = map freeVariables asArr
                temps = Array.catMaybes $ map (\p ->
                  case Array.index asArr p.idx of
                    Just a | localVarName a == Just p.name -> Nothing
                    Just a ->
                      let aAlive = Set.union chunkFree (Array.foldl Set.union Set.empty (Array.drop (p.idx + 1) argsFree))
                          aCode = boxTo p.ty curR curB aAlive a
                      in Just { tmp: "_tco_temp_" <> show p.idx, name: p.name, code: aCode }
                    Nothing -> Nothing
                ) nonAccPairs
                tempDecls = String.joinWith "\n" (map (\t -> "    let " <> t.tmp <> " = " <> t.code <> ";") temps)
                pushChunk = case mbChunk of
                  Just ch -> go curR curB Set.empty ch <> "\n"
                  Nothing -> ""
                assigns = String.joinWith "\n" (map (\t -> "    " <> t.name <> " = " <> t.tmp <> ";") temps)
            in "{\n" <> tempDecls <> "\n" <> pushChunk <> assigns <> "\n    continue;\n}"
      other -> case splitRightAppend accNm other of
        Just (Just suffix) -> "{\n" <> go curR curB Set.empty suffix <> "\n    break;\n}"
        _ -> "break;"
