-- | Top-level function companion builders (borrow/unboxed, HO, Eq dictionary, and uncurried FnN).
module Purust.CodeGen.Bindings.Companions
  ( BorrowCompanionSpec
  , buildBorrowCompanion
  , buildHoCompanion
  , buildEqCompanion
  , emitUncurriedBinding
  ) where

import Prelude
import Data.Array as Array
import Data.Foldable (foldMap)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.CodeGen.Ir.Analysis (continuesLoop)
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, extractUncurriedAbs, hasTailSelfCall, inferTypeExpr, tcoLoopHead)
import Purust.CodeGen.Loop.Analysis (betaApplyTopLetRec)
import Purust.CodeGen.Loop.ForkJoinRec (tryEmitForkJoinRec)
import Purust.CodeGen.TypeRepr (boxUnbox, boxUnboxedRet, codegenExprTypeWithValueEnums, extractAbsParams, leadingAbsArity, localIdentOf, sanitizeIdent, unboxedRetRustType, unwrapType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind)
import Purust.DataLayout (ValueEnums)
import Purust.MapIntrinsics as MapIntrinsics

type BorrowCompanionSpec =
  { suffix :: String
  , lifetime :: String
  , borrowedParams :: String
  , workerRetCode :: Maybe String
  , sborrowMiddle :: Maybe { suffix :: String, isPub :: Boolean, lifetime :: String, params :: String, body :: String }
  , xunboxedPub :: Maybe { params :: String, ret :: String, body :: String }
  , wrapperCall :: String
  , wrapperInline :: Boolean
  }

type BorrowCompanionInput =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , modNameStr :: String
  , allZeroArity :: Set.Set String
  , reuseContext :: ReuseContext
  , fnReuseContext :: ReuseContext
  , mergedArities :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , identName :: String
  , isSelfRecursive :: Boolean
  , threaded :: Boolean
  , mbLoop :: Maybe LoopContext
  , deduped :: Array String
  , argTypes :: Array ExprType
  , paramPairs :: Array (Tuple String ExprType)
  , pCode :: String
  , borrowedPCode :: String
  , retType :: ExprType
  , extracted :: Maybe (Tuple (Array String) NeutralExpr)
  , mbUnboxedRet :: Maybe UnboxedRetKind
  , mbStrBorrow :: Maybe (Set.Set Int)
  , mbAdtBorrow :: Maybe { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
  , mbValBorrow :: Maybe (Set.Set Int)
  , isPubPborrow :: Boolean
  , mbUnboxedAscii :: Maybe (Array Int)
  , mbSborrowAscii :: Maybe (Array Int)
  }

buildBorrowCompanion :: BorrowCompanionInput -> Maybe BorrowCompanionSpec
buildBorrowCompanion
  { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, fnReuseContext, mergedArities, globalClassFields, bound
  , identName, isSelfRecursive, threaded, mbLoop, deduped, argTypes, paramPairs, pCode, borrowedPCode, retType, extracted
  , mbUnboxedRet, mbStrBorrow, mbAdtBorrow, mbValBorrow, isPubPborrow, mbUnboxedAscii, mbSborrowAscii
  } =
  let isExportedUnboxed = Set.member identName reuseContext.exportedUnboxedRetFnKeys && not (Set.member identName reuseContext.privateWorkers)
  in case mbUnboxedRet, mbStrBorrow, mbAdtBorrow of
    Just urk, Just sIdxs, _ ->
      let sCallArgs = Array.mapWithIndex (\i pName ->
            let p = sanitizeIdent pName
            in if Set.member i sIdxs then p <> ".as_str()" else p) deduped
          asciiIdxs = fromMaybe [] mbUnboxedAscii
          lt = if isSelfRecursive then "<'__ps>" else ""
          uRetCode = unboxedRetRustType valueEnums modNameStr urk
          Tuple workerLt (Tuple uParams middleCall) = case asciiIdxs of
            [ i0 ] ->
              let cName = "__PURUST_ASCII_" <> show i0
                  wLt = if isSelfRecursive then "<'__ps, const " <> cName <> ": bool>" else "<const " <> cName <> ": bool>"
                  p0 = sanitizeIdent (fromMaybe "" (Array.index deduped i0))
                  aList = String.joinWith ", " (map sanitizeIdent deduped)
                  disp = "(if " <> p0 <> ".is_ascii() { " <> identName <> "__unboxed::<true>(" <> aList <> ") } else { " <> identName <> "__unboxed::<false>(" <> aList <> ") })"
              in Tuple wLt (Tuple borrowedPCode disp)
            _ ->
              let asciiParamDecls = map (\i -> "__purust_ascii_" <> show i <> ": bool") asciiIdxs
                  asciiInitArgs = map (\i -> sanitizeIdent (fromMaybe "" (Array.index deduped i)) <> ".is_ascii()") asciiIdxs
                  paramsS = if Array.null asciiParamDecls then borrowedPCode else borrowedPCode <> ", " <> String.joinWith ", " asciiParamDecls
                  uCallArgs = map sanitizeIdent deduped <> asciiInitArgs
              in Tuple lt (Tuple paramsS (identName <> "__unboxed(" <> String.joinWith ", " uCallArgs <> ")"))
          wrapCall = case asciiIdxs of
            [ i0 ] ->
              let p0 = sanitizeIdent (fromMaybe "" (Array.index deduped i0))
                  inner = "(if " <> p0 <> ".is_ascii_fast() { " <> identName <> "__unboxed::<true>(" <> String.joinWith ", " sCallArgs <> ") } else { " <> identName <> "__unboxed::<false>(" <> String.joinWith ", " sCallArgs <> ") })"
              in boxUnboxedRet fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk inner
            _ | not (Array.null asciiIdxs) ->
              let wrapAscArgs = map (\i -> sanitizeIdent (fromMaybe "" (Array.index deduped i)) <> ".is_ascii_fast()") asciiIdxs
              in boxUnboxedRet fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk (identName <> "__unboxed(" <> String.joinWith ", " (sCallArgs <> wrapAscArgs) <> ")")
            _ -> identName <> "__sborrow(" <> String.joinWith ", " sCallArgs <> ")"
      in Just
        { suffix: "__unboxed"
        , lifetime: workerLt
        , borrowedParams: uParams
        , workerRetCode: Just uRetCode
        , sborrowMiddle: Just { suffix: "__sborrow", isPub: true, lifetime: lt, params: borrowedPCode, body: boxUnboxedRet fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk middleCall }
        , xunboxedPub: if isExportedUnboxed then Just { params: borrowedPCode, ret: uRetCode, body: middleCall } else Nothing
        , wrapperCall: wrapCall
        , wrapperInline: true
        }
    Just urk, Nothing, Just ab | not ab.rcBorrow || codegenExprTypeWithValueEnums valueEnums modNameStr true retType /= ab.adtRepr ->
      let isAbPubPborrow = Set.member identName reuseContext.exportedPborrowFns
          midSuffix = if isAbPubPborrow then "__pborrow" else "__aborrow"
          aCallArgs = Array.mapWithIndex (\i pName ->
            let p = sanitizeIdent pName
            in if i == ab.paramIdx then (if ab.rcBorrow then "&" <> p else p <> ".as_ref()") else p) deduped
          uCallArgs = map sanitizeIdent deduped
          uRetCode = unboxedRetRustType valueEnums modNameStr urk
      in Just
        { suffix: "__unboxed"
        , lifetime: "<'__pa>"
        , borrowedParams: borrowedPCode
        , workerRetCode: Just uRetCode
        , sborrowMiddle: Just
            { suffix: midSuffix
            , isPub: isAbPubPborrow
            , lifetime: "<'__pa>"
            , params: borrowedPCode
            , body: boxUnboxedRet fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk (identName <> "__unboxed(" <> String.joinWith ", " uCallArgs <> ")")
            }
        , xunboxedPub: if isExportedUnboxed then Just { params: pCode, ret: uRetCode, body: identName <> "__unboxed(" <> String.joinWith ", " aCallArgs <> ")" } else Nothing
        , wrapperCall: identName <> midSuffix <> "(" <> String.joinWith ", " aCallArgs <> ")"
        , wrapperInline: true
        }
    Just urk, Nothing, _ ->
      let uCallArgs = map sanitizeIdent deduped
          uRetCode = unboxedRetRustType valueEnums modNameStr urk
      in case mbValBorrow of
        Just vIdxs ->
          let vWrapArgs = Array.mapWithIndex (\i pName ->
                let p = sanitizeIdent pName
                in if Set.member i vIdxs then "&" <> p else p) deduped
              midSuffix = if isPubPborrow then "__pborrow" else "__vborrow"
          in Just
            { suffix: "__unboxed"
            , lifetime: ""
            , borrowedParams: borrowedPCode
            , workerRetCode: Just uRetCode
            , sborrowMiddle: Just
                { suffix: midSuffix
                , isPub: isPubPborrow
                , lifetime: ""
                , params: borrowedPCode
                , body: boxUnboxedRet fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk (identName <> "__unboxed(" <> String.joinWith ", " uCallArgs <> ")")
                }
            , xunboxedPub:
                if isExportedUnboxed then
                  if isPubPborrow then Just { params: borrowedPCode, ret: uRetCode, body: identName <> "__unboxed(" <> String.joinWith ", " uCallArgs <> ")" }
                  else Just { params: pCode, ret: uRetCode, body: identName <> "__unboxed(" <> String.joinWith ", " vWrapArgs <> ")" }
                else Nothing
            , wrapperCall: identName <> midSuffix <> "(" <> String.joinWith ", " vWrapArgs <> ")"
            , wrapperInline: true
            }
        Nothing -> Just
          { suffix: "__unboxed"
          , lifetime: ""
          , borrowedParams: pCode
          , workerRetCode: Just uRetCode
          , sborrowMiddle: Nothing
          , xunboxedPub: if isExportedUnboxed then Just { params: pCode, ret: uRetCode, body: identName <> "__unboxed(" <> String.joinWith ", " uCallArgs <> ")" } else Nothing
          , wrapperCall: boxUnboxedRet fnReuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr urk (identName <> "__unboxed(" <> String.joinWith ", " uCallArgs <> ")")
          , wrapperInline: true
          }
    Nothing, Just sIdxs, _ ->
      let callArgs = Array.mapWithIndex (\i pName ->
            let p = sanitizeIdent pName
            in if Set.member i sIdxs then p <> ".as_str()" else p) deduped
          lt = if isSelfRecursive then "<'__ps>" else ""
      in case mbSborrowAscii of
        Just [ i0 ] ->
          let cName = "__PURUST_ASCII_" <> show i0
              workerLt = if isSelfRecursive then "<'__ps, const " <> cName <> ": bool>" else "<const " <> cName <> ": bool>"
              p0 = sanitizeIdent (fromMaybe "" (Array.index deduped i0))
              aList = String.joinWith ", " (map sanitizeIdent deduped)
          in Just
            { suffix: "__sborrow_ascii"
            , lifetime: workerLt
            , borrowedParams: borrowedPCode
            , workerRetCode: Nothing
            , sborrowMiddle: Just { suffix: "__sborrow", isPub: true, lifetime: lt, params: borrowedPCode, body: "if " <> p0 <> ".is_ascii() { " <> identName <> "__sborrow_ascii::<true>(" <> aList <> ") } else { " <> identName <> "__sborrow_ascii::<false>(" <> aList <> ") }" }
            , xunboxedPub: Nothing
            , wrapperCall: "if " <> p0 <> ".is_ascii_fast() { " <> identName <> "__sborrow_ascii::<true>(" <> String.joinWith ", " callArgs <> ") } else { " <> identName <> "__sborrow_ascii::<false>(" <> String.joinWith ", " callArgs <> ") }"
            , wrapperInline: true
            }
        Just aIdxs | not (Array.null aIdxs) ->
          let asciiParamDecls = map (\i -> "__purust_ascii_" <> show i <> ": bool") aIdxs
              asciiInitArgs = map (\i -> sanitizeIdent (fromMaybe "" (Array.index deduped i)) <> ".is_ascii()") aIdxs
              wrapAsciiArgs = map (\i -> sanitizeIdent (fromMaybe "" (Array.index deduped i)) <> ".is_ascii_fast()") aIdxs
              uParams = borrowedPCode <> ", " <> String.joinWith ", " asciiParamDecls
              uCallArgs = map sanitizeIdent deduped <> asciiInitArgs
          in Just
            { suffix: "__sborrow_ascii"
            , lifetime: lt
            , borrowedParams: uParams
            , workerRetCode: Nothing
            , sborrowMiddle: Just { suffix: "__sborrow", isPub: true, lifetime: lt, params: borrowedPCode, body: identName <> "__sborrow_ascii(" <> String.joinWith ", " uCallArgs <> ")" }
            , xunboxedPub: Nothing
            , wrapperCall: identName <> "__sborrow_ascii(" <> String.joinWith ", " (callArgs <> wrapAsciiArgs) <> ")"
            , wrapperInline: true
            }
        _ ->
          Just { suffix: "__sborrow", lifetime: lt, borrowedParams: borrowedPCode, workerRetCode: Nothing, sborrowMiddle: Nothing, xunboxedPub: Nothing, wrapperCall: identName <> "__sborrow(" <> String.joinWith ", " callArgs <> ")", wrapperInline: true }
    Nothing, Nothing, Just ab ->
      let abSuffix = if Set.member identName reuseContext.exportedPborrowFns then "__pborrow" else "__aborrow"
          callArgs = Array.mapWithIndex (\i pName ->
            let p = sanitizeIdent pName
            in if i == ab.paramIdx then (if ab.rcBorrow then "&" <> p else p <> ".as_ref()") else p) deduped
          borrowCall = identName <> abSuffix <> "(" <> String.joinWith ", " callArgs <> ")"
          isTreeRewriter = ab.rcBorrow && codegenExprTypeWithValueEnums valueEnums modNameStr true retType == ab.adtRepr
          hybridOwned = case extracted of
            Just (Tuple _ body) | isTreeRewriter ->
              let pSan = sanitizeIdent (fromMaybe "" (Array.index deduped ab.paramIdx))
                  guardStmt = "if std::rc::Rc::strong_count(&" <> pSan <> ") > 1 {\n        return " <> borrowCall <> ";\n    }\n    "
                  mbFj = tryEmitForkJoinRec
                    { emitExpr, renames, valueEnums, modNameStr, allZeroArity
                    , fnReuseContext: reuseContext, mergedArities, globalClassFields, bound
                    , identName, isSelfRecursive, threaded, mbLoop, deduped, argTypes, paramPairs, retType
                    , mbStrBorrow: Nothing, mbAdtBorrow: Nothing, mbValBorrow: Nothing, mbUnboxedRet: Nothing
                    } body
              in case mbFj of
                Just fjCode -> Just (guardStmt <> fjCode)
                Nothing ->
                  let hasTail = isSelfRecursive && hasTailSelfCall modNameStr mbLoop body
                      ownedLoop = if hasTail then mbLoop else Nothing
                      ownedRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext ownedLoop mergedArities globalClassFields bound Set.empty false body
                      ownedTy = inferTypeExpr modNameStr mergedArities globalClassFields bound body
                      ownedRes = if continuesLoop modNameStr ownedLoop body then ownedRaw
                                 else boxUnbox renames valueEnums globalClassFields modNameStr retType ownedTy ownedRaw
                  in if hasTail
                    then Just (tcoLoopHead identName ownedRes <> "\n    " <> guardStmt <> "break " <> ownedRes <> ";\n}")
                    else Just (guardStmt <> ownedRes)
            _ -> Nothing
      in case hybridOwned of
        Just ownedCode ->
          Just { suffix: abSuffix, lifetime: "<'__pa>", borrowedParams: borrowedPCode, workerRetCode: Nothing, sborrowMiddle: Nothing, xunboxedPub: Nothing, wrapperCall: ownedCode, wrapperInline: false }
        Nothing ->
          Just { suffix: abSuffix, lifetime: "<'__pa>", borrowedParams: borrowedPCode, workerRetCode: Nothing, sborrowMiddle: Nothing, xunboxedPub: Nothing, wrapperCall: borrowCall, wrapperInline: true }
    Nothing, Nothing, Nothing -> case mbValBorrow of
      Just vIdxs ->
        let callArgs = Array.mapWithIndex (\i pName ->
              let p = sanitizeIdent pName
              in if Set.member i vIdxs then "&" <> p else p) deduped
            midSuffix = if isPubPborrow then "__pborrow" else "__vborrow"
        in Just { suffix: midSuffix, lifetime: "", borrowedParams: borrowedPCode, workerRetCode: Nothing, sborrowMiddle: Nothing, xunboxedPub: Nothing, wrapperCall: identName <> midSuffix <> "(" <> String.joinWith ", " callArgs <> ")", wrapperInline: true }
      Nothing -> Nothing

type HoCompanionInput =
  { emitExpr :: EmitExprFn
  , renames :: Map.Map String String
  , valueEnums :: ValueEnums
  , modNameStr :: String
  , allZeroArity :: Set.Set String
  , reuseContext :: ReuseContext
  , mergedArities :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , bound :: Map.Map String ExprType
  , identName :: String
  , isSelfRecursive :: Boolean
  , mbLoop :: Maybe LoopContext
  , expr :: NeutralExpr
  , deduped :: Array String
  , argTypes :: Array ExprType
  , paramPairs :: Array (Tuple String ExprType)
  , retType :: ExprType
  , extracted :: Maybe (Tuple (Array String) NeutralExpr)
  , hasBorrowComp :: Boolean
  }

buildHoCompanion :: HoCompanionInput -> String
buildHoCompanion { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, bound, identName, isSelfRecursive, mbLoop, expr, deduped, argTypes, paramPairs, retType, extracted, hasBorrowComp } =
  case Map.lookup identName reuseContext.hoSpecFns of
    Nothing -> ""
    Just hoInfo | hasBorrowComp && not hoInfo.isBorrowedDyn -> ""
    Just hoInfo ->
      let tyStr t = codegenExprTypeWithValueEnums valueEnums modNameStr true t
          isBorrowed = hoInfo.isBorrowedDyn
          isIntHoSig sig = not isBorrowed && Array.all (\t -> unwrapType t == Int) sig.argTys && unwrapType sig.retTy == Int
          dynFnTy sig = "&dyn Fn(" <> String.joinWith ", " (map tyStr sig.argTys) <> ") -> " <> tyStr sig.retTy
          genDecls =
            if isBorrowed then []
            else Array.mapMaybe (\i ->
              map (\sig ->
                if isIntHoSig sig then
                  "__F" <> show i <> ": Fn(" <> String.joinWith ", " (map (const "i32") sig.argTys) <> ") -> i32 + Clone + 'static"
                else
                  "__F" <> show i <> ": Fn(" <> String.joinWith ", " (map tyStr sig.argTys) <> ") -> " <> tyStr sig.retTy <> " + Clone + 'static"
              ) (Map.lookup i hoInfo.hoParams)
            ) (Array.range 0 (Array.length argTypes - 1))
          hoPCode = String.joinWith ", " $ Array.mapWithIndex (\i (Tuple pName ty) ->
            let p = sanitizeIdent pName
                tS = case Map.lookup i hoInfo.hoParams of
                  Just sig -> if isBorrowed then dynFnTy sig else "__F" <> show i
                  Nothing -> tyStr ty
            in (if p == "_" then "" else "mut ") <> p <> ": " <> tS) paramPairs
          hoRetStr = tyStr retType
          mkVarSig sig = { argTys: sig.argTys, retTy: sig.retTy, isBorrowedDyn: isBorrowed }
          hoBodyMb =
            if hoInfo.isCountedIter then
              case deduped of
                [ cnt, cb, sd ] ->
                  let isI32Iter = unwrapType retType == Int && fromMaybe false (map isIntHoSig (Map.lookup 1 hoInfo.hoParams))
                  in if isI32Iter then
                    Just ("if " <> cnt <> " >= 0 { let mut _function_result: i32 = (" <> sd <> ") as i32; for _ in 0.." <> cnt <> " { _function_result = (" <> cb <> ")(_function_result); } _function_result as i64 } else { #[cold] #[inline(never)] fn __ho_neg<__F: Fn(i32) -> i32 + 'static>(n: i64, f: __F, x: i64) -> i64 { " <> identName <> "(n, purust_core::Func1::Shared(std::rc::Rc::new(move |__ho_x: i64| -> i64 { (f(__ho_x as i32)) as i64 })), x) } __ho_neg(" <> cnt <> ", " <> cb <> ", " <> sd <> ") }")
                  else
                    Just ("if " <> cnt <> " >= 0 { let mut _function_result = " <> sd <> "; for _ in 0.." <> cnt <> " { _function_result = (" <> cb <> ")(_function_result); } _function_result } else { #[cold] #[inline(never)] fn __ho_neg<__F: Fn(" <> hoRetStr <> ") -> " <> hoRetStr <> " + 'static>(n: i64, f: __F, x: " <> hoRetStr <> ") -> " <> hoRetStr <> " { " <> identName <> "(n, purust_core::Func1::Shared(std::rc::Rc::new(f)), x) } __ho_neg(" <> cnt <> ", " <> cb <> ", " <> sd <> ") }")
                _ -> Nothing
            else case extracted of
              Just (Tuple _ body) ->
                let hoVarMap = Map.fromFoldable (Array.mapMaybe (\(Tuple i pNm) ->
                      map (\sig -> Tuple (sanitizeIdent pNm) (mkVarSig sig)) (Map.lookup i hoInfo.hoParams)) (Array.mapWithIndex Tuple deduped))
                    hoReuse = reuseContext { hoParamVars = hoVarMap }
                    hoHasTail = isBorrowed && isSelfRecursive && hasTailSelfCall modNameStr mbLoop body
                    hoLoop = if hoHasTail then mbLoop else Nothing
                    hoRaw = emitExpr renames valueEnums modNameStr allZeroArity hoReuse hoLoop mergedArities globalClassFields bound Set.empty false body
                    hoTy = inferTypeExpr modNameStr mergedArities globalClassFields bound body
                    hoConv = if continuesLoop modNameStr hoLoop body then hoRaw
                             else boxUnbox renames valueEnums globalClassFields modNameStr retType hoTy hoRaw
                in Just (if hoHasTail then tcoLoopHead identName hoConv <> "\n    break " <> hoConv <> ";\n}" else hoConv)
              Nothing ->
                let prefixArity = leadingAbsArity expr
                in if not isBorrowed && prefixArity > 0 && prefixArity < Array.length argTypes then
                  case extractAbsParams prefixArity expr of
                    Just (Tuple prefixParams body) ->
                      let prefixTypes = Array.take prefixArity argTypes
                          remTypes = Array.drop prefixArity argTypes
                          prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams prefixTypes))
                          argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                          allHoNames = Array.mapWithIndex (\i nm -> Tuple i (sanitizeIdent nm)) prefixParams <> Array.mapWithIndex (\i nm -> Tuple (prefixArity + i) nm) argNames
                          hoVarMap = Map.fromFoldable (Array.mapMaybe (\(Tuple idx nm) -> map (\sig -> Tuple nm (mkVarSig sig)) (Map.lookup idx hoInfo.hoParams)) allHoNames)
                          hoReuse = reuseContext { hoParamVars = hoVarMap }
                      in case betaApplyTopLetRec modNameStr mergedArities globalClassFields prefixBound retType argNames remTypes body of
                        Just applied ->
                          let extBound = Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) prefixBound (Array.zip argNames remTypes)
                              moveArgs = Array.mapWithIndex (\i ty ->
                                let idx = prefixArity + i
                                    tS = if Map.member idx hoInfo.hoParams then "__F" <> show idx else tyStr ty
                                in "    let mut __purust_arg_" <> show i <> ": " <> tS <> " = a" <> show idx <> ";\n") remTypes
                              aliases = Array.mapWithIndex (\i nm -> if nm == "_" then "" else "    let mut " <> nm <> " = a" <> show i <> ";\n") prefixParams
                              bCode = emitExpr renames valueEnums modNameStr allZeroArity hoReuse Nothing mergedArities globalClassFields extBound Set.empty false applied
                              bTy = inferTypeExpr modNameStr mergedArities globalClassFields extBound applied
                          in Just (foldMap identity moveArgs <> foldMap identity aliases <> boxUnbox renames valueEnums globalClassFields modNameStr retType bTy bCode)
                        Nothing -> Nothing
                    Nothing -> Nothing
                else Nothing
      in case hoBodyMb of
        Just hb | isBorrowed && not (Map.isEmpty hoInfo.hoParams) ->
          "fn " <> identName <> "__ho(" <> hoPCode <> ")" <> (if hoRetStr == "" then "" else " -> " <> hoRetStr) <> " {\n" <> hb <> "\n}\n\n"
        Just hb | not (Array.null genDecls) ->
          "#[inline(always)]\nfn " <> identName <> "__ho<" <> String.joinWith ", " genDecls <> ">(" <> hoPCode <> ")" <> (if hoRetStr == "" then "" else " -> " <> hoRetStr) <> " {\n" <> hb <> "\n}\n\n"
        _ -> ""

buildEqCompanion
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> String
  -> Maybe { comp :: String, body :: String }
buildEqCompanion emitExpr renames valueEnums modNameStr allZeroArity reuseContext mergedArities globalClassFields identName =
  map (\eqW ->
    let eqBound = Map.fromFoldable [ Tuple eqW.param0 eqW.adtTy, Tuple eqW.param1 eqW.adtTy ]
        eqReuse = reuseContext { borrowedAdtVars = Set.fromFoldable [ eqW.param0, eqW.param1 ] }
        eqRaw = emitExpr renames valueEnums modNameStr allZeroArity eqReuse Nothing mergedArities globalClassFields eqBound Set.empty false eqW.body
        eqTy = inferTypeExpr modNameStr mergedArities globalClassFields eqBound eqW.body
        eqBodyFinal = boxUnbox renames valueEnums globalClassFields modNameStr Boolean eqTy eqRaw
        eqEntryName = if eqW.reflexive then eqW.workerName <> "__fast" else eqW.workerName
        eqInline = if not (String.contains (Pattern (eqW.workerName <> "(")) eqBodyFinal) && not (String.contains (Pattern (eqW.workerName <> "__fast(")) eqBodyFinal) && exprSizeWithin 60 eqW.body then "#[inline]\n" else ""
        fastWrapper =
          if eqW.reflexive then
            "#[inline(always)]\nfn " <> eqW.workerName <> "__fast(a: &" <> eqW.enumName <> ", b: &" <> eqW.enumName <> ") -> bool {\n    std::ptr::eq(a, b) || (std::mem::discriminant(a) == std::mem::discriminant(b) && " <> eqW.workerName <> "(a, b))\n}\n\n"
          else ""
        eqFnCode = eqInline <> "fn " <> eqW.workerName <> "(mut " <> eqW.param0 <> ": &" <> eqW.enumName <> ", mut " <> eqW.param1 <> ": &" <> eqW.enumName <> ") -> bool {\n    " <> eqBodyFinal <> "\n}\n\n" <> fastWrapper
        eqPrefix = if modNameStr == "Data_Eq" then "crate::" else "Purs_Data_Eq::"
        dictBody = "std::rc::Rc::new(" <> eqPrefix <> "Eq { eq: purust_core::Func2::Static(|mut _a0: crate::UnknownType, mut _a1: crate::UnknownType| -> bool { " <> eqEntryName <> "((_a0).unwrap_class::<" <> eqW.enumName <> ">(), (_a1).unwrap_class::<" <> eqW.enumName <> ">()) } as fn(crate::UnknownType, crate::UnknownType) -> bool) })"
    in { comp: eqFnCode, body: dictBody }
  ) (Map.lookup identName reuseContext.localEqWorkers)

emitUncurriedBinding
  :: { emitExpr :: EmitExprFn
     , threaded :: Boolean
     , renames :: Map.Map String String
     , valueEnums :: ValueEnums
     , modNameStr :: String
     , allZeroArity :: Set.Set String
     , reuseContext :: ReuseContext
     , mergedArities :: Map.Map String ExprType
     , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
     , rawIdentName :: String
     , identName :: String
     , retCode :: String
     , bodyCodeFinal :: String
     , rawBodyCode :: String
     , memoizeCaf :: Boolean
     , expr :: NeutralExpr
     , sig :: { argTypes :: Array ExprType, retType :: ExprType }
     }
  -> String
emitUncurriedBinding { emitExpr, threaded, renames, valueEnums, modNameStr, allZeroArity, reuseContext, mergedArities, globalClassFields, rawIdentName, identName, retCode, bodyCodeFinal, rawBodyCode, memoizeCaf, expr, sig } =
  let
    fnCompanionName = identName <> "__purust_fn"
    n = Array.length sig.argTypes
    companionRetStr = codegenExprTypeWithValueEnums valueEnums modNameStr true sig.retType
    fallbackParams = Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) sig.argTypes
    fallbackBoxedArgs = Array.mapWithIndex (\i ty -> boxUnbox renames valueEnums globalClassFields modNameStr Any ty ("_a" <> show i)) sig.argTypes
    fallbackCallOn targetExpr =
      boxUnbox renames valueEnums globalClassFields modNameStr sig.retType Any ("(" <> targetExpr <> ").call_func" <> show n <> "(" <> String.joinWith ", " fallbackBoxedArgs <> ")")
    fallbackCompanion =
      "pub fn " <> fnCompanionName <> "(" <> String.joinWith ", " fallbackParams <> ") -> " <> companionRetStr <> " {\n" <>
      "    " <> fallbackCallOn (identName <> "()") <> "\n" <>
      "}\n\n"
    memoizedFallbackPair =
      let cellTy = "purust_core::module_values::Cell<" <> retCode <> ">"
      in if threaded then
        let cellHelper = identName <> "__purust_cell_get"
        in "#[inline]\nfn " <> cellHelper <> "() -> &'static " <> retCode <> " {\n" <>
           "    static __PURUST_MODULE_VALUE: " <> cellTy <> " = purust_core::module_values::Cell::new();\n" <>
           "    __PURUST_MODULE_VALUE.get_or_init(\"" <> identName <> "\", || {\n" <> rawBodyCode <> "\n    })\n" <>
           "}\n\n" <>
           "pub fn " <> identName <> "() -> " <> retCode <> " {\n" <>
           "    " <> cellHelper <> "().clone()\n" <>
           "}\n\n" <>
           "pub fn " <> fnCompanionName <> "(" <> String.joinWith ", " fallbackParams <> ") -> " <> companionRetStr <> " {\n" <>
           "    let __purust_caf_v = " <> cellHelper <> "();\n" <>
           "    " <> fallbackCallOn "__purust_caf_v" <> "\n" <>
           "}\n\n"
      else
        let cellHelper = identName <> "__purust_cell_with"
        in "#[inline]\nfn " <> cellHelper <> "<__R>(__f: impl FnOnce(&" <> retCode <> ") -> __R) -> __R {\n" <>
           "    std::thread_local! { static __PURUST_MODULE_VALUE: " <> cellTy <> " = const { purust_core::module_values::Cell::new() }; }\n" <>
           "    __PURUST_MODULE_VALUE.with(|slot| __f(slot.get_or_init(\"" <> identName <> "\", || {\n" <> rawBodyCode <> "\n    })))\n" <>
           "}\n\n" <>
           "pub fn " <> identName <> "() -> " <> retCode <> " {\n" <>
           "    " <> cellHelper <> "(|__purust_caf_v| __purust_caf_v.clone())\n" <>
           "}\n\n" <>
           "pub fn " <> fnCompanionName <> "(" <> String.joinWith ", " fallbackParams <> ") -> " <> companionRetStr <> " {\n" <>
           "    " <> cellHelper <> "(|__purust_caf_v| " <> fallbackCallOn "__purust_caf_v" <> ")\n" <>
           "}\n\n"
  in case extractUncurriedAbs expr of
    Just (Tuple rawParams uBody) | Array.length rawParams == n ->
      let
        rawNames = map (\(Tuple mbId lvl) -> localIdentOf mbId lvl) rawParams
        deduped = dedupArgs rawNames
        paramPairs = Array.zip deduped sig.argTypes
        companionParams = String.joinWith ", " $ map (\(Tuple pName ty) ->
          (if pName == "_" then "" else "mut ") <> pName <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) paramPairs
        uBound = Map.fromFoldable (Array.filter (\(Tuple k _) -> k /= "_") paramPairs)
        uBodyFinal = case if reuseContext.hasStandardMap then MapIntrinsics.overrideMapUncurriedBinding rawIdentName deduped else Nothing of
          Just nativeMapBody -> nativeMapBody
          Nothing ->
            let uBodyRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields uBound Set.empty false uBody
                uBodyTy = inferTypeExpr modNameStr mergedArities globalClassFields uBound uBody
            in boxUnbox renames valueEnums globalClassFields modNameStr sig.retType uBodyTy uBodyRaw
        companionFn =
          "pub fn " <> fnCompanionName <> "(" <> companionParams <> ") -> " <> companionRetStr <> " {\n" <>
          uBodyFinal <> "\n" <>
          "}\n\n"
        wrapperParams = Array.mapWithIndex (\i _ -> "mut _a" <> show i <> ": crate::UnknownType") sig.argTypes
        wrapperArgs = Array.mapWithIndex (\i ty -> boxUnbox renames valueEnums globalClassFields modNameStr ty Any ("_a" <> show i)) sig.argTypes
        wrapperFnTypes = Array.replicate n "crate::UnknownType"
        wrapperCall = fnCompanionName <> "(" <> String.joinWith ", " wrapperArgs <> ")"
        dynWrapperBody =
          "purust_core::Value::Func" <> show n <> "(purust_core::Func" <> show n <> "::Static(|" <>
          String.joinWith ", " wrapperParams <> "| -> crate::UnknownType {\n    " <>
          boxUnbox renames valueEnums globalClassFields modNameStr Any sig.retType wrapperCall <>
          "\n} as fn(" <> String.joinWith ", " wrapperFnTypes <> ") -> crate::UnknownType))"
        typedArgStrs = map (codegenExprTypeWithValueEnums valueEnums modNameStr true) sig.argTypes
        allAnySig = Array.all (_ == "crate::UnknownType") typedArgStrs && companionRetStr == "crate::UnknownType"
        typedFuncTyStr = "purust_core::Func" <> show n <> "<" <> String.joinWith ", " (typedArgStrs <> [ companionRetStr ]) <> ">"
        wrapperBody =
          if allAnySig then dynWrapperBody
          else
            "purust_core::Value::mk_typed_func_lazy::<" <> typedFuncTyStr <> ", _>(purust_core::Func" <> show n <> "::Static(" <> fnCompanionName <> " as fn(" <> String.joinWith ", " typedArgStrs <> ") -> " <> companionRetStr <> "), |_: " <> typedFuncTyStr <> "| " <> dynWrapperBody <> ")"
      in
        companionFn <>
        "pub fn " <> identName <> "() -> " <> retCode <> " {\n" <>
        "    " <> wrapperBody <> "\n" <>
        "}\n\n"
    _ ->
      if memoizeCaf then memoizedFallbackPair
      else
        "pub fn " <> identName <> "()" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
        bodyCodeFinal <> "\n" <>
        "}\n\n" <>
        fallbackCompanion
