-- | Phase 9.4: General lazy VRAM residency (`GpuResidentWords`) for flat bit-exact
-- | `Array Record`, `Array (Tuple Int Int)`, and flat Product/Sum `Array Adt`.
-- | Allows `map mkCell (range 0 n) >>> iterateN k (map stepCell) >>> map scoreCell`
-- | to remain 100% resident in VRAM with zero intermediate CPU `Value` materialization.
module Purust.CodeGen.Array.AutoGpuWords
  ( FlatWordSpec
  , tryEmitFlatWordsMap
  , tryPlanRangeMapWords
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Either (Either(..))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType(..), Ident(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), lookupRecordFieldKind)
import Purust.Cache.Bin as Bin
import Purust.CodeGen.Array.AutoGpu (collectFreeLocals, gpuMinLenForCost, gpuWorthTrying, lookupBinder, prepareCaptures, rustRawWgsl, verifyParamsStructLayout)
import Purust.CodeGen.Array.AutoGpuClosure (buildClosureModulesAndTypes, hasLargeConstIntMulAcross)
import Purust.CodeGen.Array.AutoPar (ParPlan, estimateExprCost)
import Purust.CodeGen.TypeRepr (closedRecordStruct, codegenExprTypeWithValueEnums, recordFieldIdent, sanitizeIdent, unwrapType)
import Purust.CodeGen.Types (ReuseContext)
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purwgsl.Kernel as Kernel
import Purwgsl.Layout (FieldLayout, StructLayout)
import Purwgsl.Types (StructKind(..))
import Purwgsl.WgslAst (WgslType(..))

type FlatWordSpec =
  { strideWords :: Int
  , layoutHashLit :: String
  , packExpr :: String
  , unpackFnDef :: String
  , unpackFnName :: String
  }

data FlatFieldRepr
  = FRecField { psName :: String, rustField :: String, isBool :: Boolean, kind :: Maybe RecordFieldKind, wordIdx :: Int }

data FlatAdtField
  = FAdtInt { rustTy :: String, wordIdx :: Int }
  | FAdtBool { rustTy :: String, wordIdx :: Int }

type FlatAdtCtor =
  { ctorName :: String
  , tag :: Int
  , fields :: Array FlatAdtField
  }

isFlatScalarWgsl :: FieldLayout -> Boolean
isFlatScalarWgsl f =
  (f.ty == TI32 || (f.ty == TU32 && f.isBoolAsU32))
    && f.size == 4
    && mod f.offset 4 == 0

layoutHashLiteral :: StructLayout -> String
layoutHashLiteral sl =
  let
    prefix = case sl.info.kind of
      RecordStruct _ -> "rec:"
      ProductAdtStruct p -> "padt:" <> p.fqn <> ":"
      SumAdtStruct s -> "sadt:" <> s.fqn <> ":"
    sig = prefix <> show (sl.stride / 4) <> ":"
      <> String.joinWith "," (map (\f -> f.wgslName <> "@" <> show f.offset <> ":" <> show f.isBoolAsU32) sl.fields)
  in
    "0x" <> String.take 16 (Bin.sha256Utf8 sig) <> "u64"

isFlatRecordCandidate :: ExprType -> Boolean
isFlatRecordCandidate ty = case unwrapType ty of
  Record (Row fields Nothing) ->
    let k = Array.length fields
    in k >= 1 && k <= 16
         && Array.all (\(Tuple _ ft) -> let u = unwrapType ft in u == Int || u == Boolean) fields
  _ -> false

adtFqnOf :: String -> Array String -> String
adtFqnOf name parts =
  if String.contains (Pattern ".") name then name
  else if Array.null parts then name
  else String.joinWith "." parts

isFlatAdtCandidate :: ValueEnums -> String -> ReuseContext -> ExprType -> Boolean
isFlatAdtCandidate valueEnums currentMod ctx ty = case unwrapType ty of
  ADT name parts typeArgs ->
    let
      fqn = adtFqnOf name parts
      modStr = adtModPrefix fqn
    in
      fqn /= "Prim.Array"
        && fqn /= "Prim.String"
        && fqn /= "Prim.Number"
        && not (isValueEnum valueEnums modStr (adtShortName fqn))
        && Array.all (\a -> let u = unwrapType a in u == Int || u == Boolean) typeArgs
        && isJust (lookupAdtDecl currentMod ctx fqn)
  _ -> false

adtModPrefix :: String -> String
adtModPrefix fqn =
  let segs = String.split (Pattern ".") fqn
  in String.joinWith "_" (Array.dropEnd 1 segs)

adtShortName :: String -> String
adtShortName fqn = fromMaybe fqn (Array.last (String.split (Pattern ".") fqn))

standardAdtDecls :: Map String { modStr :: String, decl :: DataDecl }
standardAdtDecls = Map.fromFoldable
  [ Tuple "Data.Tuple.Tuple"
      { modStr: "Data_Tuple"
      , decl:
          { name: "Tuple"
          , vars: [ "a", "b" ]
          , constructors: [ { name: "Tuple", fields: [ TypeVar "a", TypeVar "b" ] } ]
          }
      }
  , Tuple "Data.Maybe.Maybe"
      { modStr: "Data_Maybe"
      , decl:
          { name: "Maybe"
          , vars: [ "a" ]
          , constructors:
              [ { name: "Nothing", fields: [] }
              , { name: "Just", fields: [ TypeVar "a" ] }
              ]
          }
      }
  , Tuple "Data.Either.Either"
      { modStr: "Data_Either"
      , decl:
          { name: "Either"
          , vars: [ "a", "b" ]
          , constructors:
              [ { name: "Left", fields: [ TypeVar "a" ] }
              , { name: "Right", fields: [ TypeVar "b" ] }
              ]
          }
      }
  ]

lookupAdtDecl :: String -> ReuseContext -> String -> Maybe { modStr :: String, decl :: DataDecl }
lookupAdtDecl currentMod ctx fqn =
  case Map.lookup fqn standardAdtDecls of
    Just std -> Just std
    Nothing ->
      let
        shortNm = adtShortName fqn
        modStr = adtModPrefix fqn
        inCurrent = ctx.gpuCtx >>= \bm ->
          if modStr == currentMod then
            map (\d -> { modStr: currentMod, decl: d }) (Array.find (\d -> d.name == shortNm) bm.dataDecls)
          else Nothing
      in case inCurrent of
        Just found -> Just found
        Nothing ->
          let modKey = String.replaceAll (Pattern "_") (Replacement ".") modStr
          in Map.lookup modKey ctx.extGpuMods >>= \gm ->
               map (\d -> { modStr, decl: d }) (Array.find (\d -> d.name == shortNm) gm.dataDecls)

buildFlatWordSpec
  :: ValueEnums
  -> String
  -> Map String String
  -> ReuseContext
  -> String
  -> ExprType
  -> WgslType
  -> Kernel.KernelArtifact
  -> Maybe FlatWordSpec
buildFlatWordSpec valueEnums currentMod renames ctx unpackFnName psTy wgslTy art = case wgslTy of
  TStruct sName -> do
    sl <- Map.lookup sName art.layoutBundle.layouts
    let strideWords = sl.stride / 4
    if sl.stride /= sl.size || mod sl.stride 4 /= 0 || strideWords < 1 || strideWords > 16 then Nothing
    else case sl.info.kind of
      RecordStruct _ -> buildRecordSpec renames ctx unpackFnName psTy sl strideWords
      ProductAdtStruct p -> buildAdtSpec valueEnums currentMod ctx unpackFnName psTy sl strideWords p.fqn false
      SumAdtStruct s -> buildAdtSpec valueEnums currentMod ctx unpackFnName psTy sl strideWords s.fqn true
  _ -> Nothing

buildRecordSpec
  :: Map String String
  -> ReuseContext
  -> String
  -> ExprType
  -> StructLayout
  -> Int
  -> Maybe FlatWordSpec
buildRecordSpec renames ctx unpackFnName recTy sl strideWords = do
  rec <- closedRecordStruct ctx.typedRecordLayouts renames ctx.knownRecordShapes recTy
  recFields <- traverse (\fl ->
    if not (isFlatScalarWgsl fl) then Nothing
    else
      let
        fk = lookupRecordFieldKind ctx.typedRecordLayouts rec.structName fl.psName
        rf = recordFieldIdent renames fl.psName
        isBool = fl.isBoolAsU32
        okKind = case fk of
          Nothing -> true
          Just FieldInt -> not isBool
          Just FieldBoolean -> isBool
          Just _ -> false
      in if okKind then Just (FRecField { psName: fl.psName, rustField: rf, isBool, kind: fk, wordIdx: fl.offset / 4 }) else Nothing
  ) sl.fields
  let
    hashLit = layoutHashLiteral sl
    packFastField (FRecField f) =
      let
        valExpr = case f.kind of
          Just FieldInt -> "__rr." <> f.rustField
          Just FieldBoolean -> "(if __rr." <> f.rustField <> " { 1i32 } else { 0i32 })"
          _ ->
            if f.isBool then "(if __rr." <> f.rustField <> ".as_ref().unwrap().unwrap_bool() { 1i32 } else { 0i32 })"
            else "(__rr." <> f.rustField <> ".as_ref().unwrap().unwrap_int() as i32)"
      in "__w[" <> show f.wordIdx <> "] = " <> valExpr <> ";"
    packSlowField (FRecField f) =
      let
        valExpr =
          if f.isBool then "(if (&*__el.__purust_field_borrow(" <> show f.psName <> ")?).unwrap_bool() { 1i32 } else { 0i32 })"
          else "((&*__el.__purust_field_borrow(" <> show f.psName <> ")?).unwrap_int() as i32)"
      in "__w[" <> show f.wordIdx <> "] = " <> valExpr <> ";"
    packExpr =
      "|__arr_v: &purust_core::Value| -> std::option::Option<std::vec::Vec<i32>> {\n"
        <> "            let __n = __arr_v.array_len();\n"
        <> "            let mut __out: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__n * " <> show strideWords <> "usize);\n"
        <> "            for __el in __arr_v.array_iter() {\n"
        <> "                let mut __w = [0i32; " <> show strideWords <> "];\n"
        <> "                if let std::option::Option::Some(__rr) = purust_core::" <> rec.structName <> "::borrow_from_value(&__el) {\n"
        <> "                    " <> String.joinWith " " (map packFastField recFields) <> "\n"
        <> "                } else {\n"
        <> "                    " <> String.joinWith " " (map packSlowField recFields) <> "\n"
        <> "                }\n"
        <> "                __out.extend_from_slice(&__w);\n"
        <> "            }\n"
        <> "            std::option::Option::Some(__out)\n"
        <> "        }"
    unpackField (FRecField f) =
      let wAt = "__chunk[" <> show f.wordIdx <> "]"
      in case f.kind of
        Just FieldInt -> f.rustField <> ": " <> wAt
        Just FieldBoolean -> f.rustField <> ": (" <> wAt <> " != 0)"
        _ ->
          if f.isBool then f.rustField <> ": std::option::Option::Some(purust_core::mk_bool(" <> wAt <> " != 0))"
          else f.rustField <> ": std::option::Option::Some(purust_core::mk_int((" <> wAt <> ") as i64))"
    unpackFnDef =
      "fn " <> unpackFnName <> "(__ws: &[i32]) -> std::vec::Vec<purust_core::Value> {\n"
        <> "            __ws.chunks_exact(" <> show strideWords <> "usize).map(|__chunk| {\n"
        <> "                purust_core::" <> rec.structName <> "::into_value(purust_core::" <> rec.structName
        <> " { " <> String.joinWith ", " (map unpackField recFields) <> ", ..Default::default() })\n"
        <> "            }).collect()\n"
        <> "        }"
  Just { strideWords, layoutHashLit: hashLit, packExpr, unpackFnDef, unpackFnName }

buildAdtSpec
  :: ValueEnums
  -> String
  -> ReuseContext
  -> String
  -> ExprType
  -> StructLayout
  -> Int
  -> String
  -> Boolean
  -> Maybe FlatWordSpec
buildAdtSpec valueEnums currentMod ctx unpackFnName _psTy sl strideWords fqn isSum = do
  { modStr, decl } <- lookupAdtDecl currentMod ctx fqn
  if isValueEnum valueEnums modStr decl.name then Nothing
  else do
    let
      enumPath = (if modStr == currentMod then "crate::" else "Purs_" <> modStr <> "::") <> sanitizeIdent decl.name
      fieldByWgsl = Map.fromFoldable (map (\fl -> Tuple fl.wgslName fl) sl.fields)
      mkField rustTy fl =
        if not (isFlatScalarWgsl fl) then Nothing
        else if fl.isBoolAsU32 then Just (FAdtBool { rustTy, wordIdx: fl.offset / 4 })
        else Just (FAdtInt { rustTy, wordIdx: fl.offset / 4 })
    ctors <- case sl.info.kind of
      ProductAdtStruct p -> do
        cDecl <- Array.find (\c -> c.name == p.ctorName) decl.constructors
        if Array.length cDecl.fields /= Array.length p.fields then Nothing
        else do
          fs <- traverse (\(Tuple rawF sf) -> do
            fl <- Map.lookup sf.wgslName fieldByWgsl
            let rTy = codegenExprTypeWithValueEnums valueEnums modStr false rawF
            mkField rTy fl
          ) (Array.zip cDecl.fields p.fields)
          Just [ { ctorName: sanitizeIdent p.ctorName, tag: 0, fields: fs } ]
      SumAdtStruct s ->
        traverse (\sc -> do
          cDecl <- Array.find (\c -> c.name == sc.name) decl.constructors
          if Array.length cDecl.fields /= Array.length sc.fields then Nothing
          else do
            fs <- traverse (\(Tuple rawF sf) -> do
              fl <- Map.lookup sf.wgslName fieldByWgsl
              let rTy = codegenExprTypeWithValueEnums valueEnums modStr false rawF
              mkField rTy fl
            ) (Array.zip cDecl.fields sc.fields)
            Just { ctorName: sanitizeIdent sc.name, tag: sc.tag, fields: fs }
        ) s.constructors
      _ -> Nothing
    let
      hashLit = layoutHashLiteral sl
      packFieldExpr i = case _ of
        FAdtInt { rustTy, wordIdx } ->
          let vExpr = if rustTy == "i64" then "(*__f" <> show i <> " as i32)" else "(__f" <> show i <> ".unwrap_int() as i32)"
          in "__w[" <> show wordIdx <> "] = " <> vExpr <> ";"
        FAdtBool { rustTy, wordIdx } ->
          let vExpr = if rustTy == "bool" then "(if *__f" <> show i <> " { 1i32 } else { 0i32 })" else "(if __f" <> show i <> ".unwrap_bool() { 1i32 } else { 0i32 })"
          in "__w[" <> show wordIdx <> "] = " <> vExpr <> ";"
      packArm ctor =
        let
          pat =
            if Array.null ctor.fields then enumPath <> "::" <> ctor.ctorName
            else enumPath <> "::" <> ctor.ctorName <> "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> "__f" <> show i) ctor.fields) <> ")"
          tagStmt = if isSum then "__w[0] = " <> show ctor.tag <> "i32; " else ""
          fStmts = String.joinWith " " (Array.mapWithIndex packFieldExpr ctor.fields)
        in pat <> " => { " <> tagStmt <> fStmts <> " }"
      packExpr =
        "|__arr_v: &purust_core::Value| -> std::option::Option<std::vec::Vec<i32>> {\n"
          <> "            let __n = __arr_v.array_len();\n"
          <> "            let mut __out: std::vec::Vec<i32> = std::vec::Vec::with_capacity(__n * " <> show strideWords <> "usize);\n"
          <> "            for __el in __arr_v.array_iter() {\n"
          <> "                let __adt = __el.try_unwrap_class::<" <> enumPath <> ">()?;\n"
          <> "                let mut __w = [0i32; " <> show strideWords <> "];\n"
          <> "                match __adt {\n"
          <> String.joinWith "\n" (map (\c -> "                    " <> packArm c) ctors) <> "\n"
          <> "                }\n"
          <> "                __out.extend_from_slice(&__w);\n"
          <> "            }\n"
          <> "            std::option::Option::Some(__out)\n"
          <> "        }"
      unpackFieldExpr = case _ of
        FAdtInt { rustTy, wordIdx } ->
          if rustTy == "i64" then "(__chunk[" <> show wordIdx <> "] as i64)"
          else "purust_core::mk_int(__chunk[" <> show wordIdx <> "] as i64)"
        FAdtBool { rustTy, wordIdx } ->
          if rustTy == "bool" then "(__chunk[" <> show wordIdx <> "] != 0)"
          else "purust_core::mk_bool(__chunk[" <> show wordIdx <> "] != 0)"
      buildCtor ctor =
        let ctorVal =
              if Array.null ctor.fields then enumPath <> "::" <> ctor.ctorName
              else enumPath <> "::" <> ctor.ctorName <> "(" <> String.joinWith ", " (map unpackFieldExpr ctor.fields) <> ")"
        in "purust_core::Value::box_shared(std::rc::Rc::new(" <> ctorVal <> "))"
      unpackBody = case ctors of
        [ single ] | not isSum -> buildCtor single
        _ ->
          let
            arms = map (\c -> show c.tag <> "i32 => " <> buildCtor c <> ",") ctors
            fallbackCtor = fromMaybe (buildCtor (fromMaybe { ctorName: "", tag: 0, fields: [] } (Array.head ctors))) (map buildCtor (Array.head ctors))
          in "match __chunk[0] { " <> String.joinWith " " arms <> " _ => " <> fallbackCtor <> " }"
      unpackFnDef =
        "fn " <> unpackFnName <> "(__ws: &[i32]) -> std::vec::Vec<purust_core::Value> {\n"
          <> "            __ws.chunks_exact(" <> show strideWords <> "usize).map(|__chunk| " <> unpackBody <> ").collect()\n"
          <> "        }"
    Just { strideWords, layoutHashLit: hashLit, packExpr, unpackFnDef, unpackFnName }

-- | Try to emit GPU-resident `GpuResidentWords` 3-tier routing for `map`/`mapWithIndex`
-- | on flat bit-exact `Array Record` / `Array (Tuple Int Int)` / `Array Adt`.
-- | Covers: `Int -> FlatWord`, `FlatWord -> FlatWord`, and `FlatWord -> Int`.
tryEmitFlatWordsMap
  :: { renames :: Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , baseCtx :: ReuseContext
     , aritiesMap :: Map String ExprType
     , bound :: Map String ExprType
     , parPlanMb :: Maybe ParPlan
     , withIndex :: Boolean
     , idxParam :: String
     , elParam :: String
     , elTy :: ExprType
     , outBodyTy :: ExprType
     , body :: NeutralExpr
     , arrCode :: String
     , fallbackCode :: String
     }
  -> Maybe String
tryEmitFlatWordsMap c
  | not c.baseCtx.autoPar || isNothing c.baseCtx.gpuCtx = Nothing
  | isJust c.baseCtx.activeArena || isJust c.baseCtx.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- c.baseCtx.gpuCtx
      let
        uIn = unwrapType c.elTy
        uOut = unwrapType c.outBodyTy
        inIsInt = uIn == Int
        outIsInt = uOut == Int
        inIsFlat = isFlatRecordCandidate c.elTy || isFlatAdtCandidate c.valueEnums c.currentMod c.baseCtx c.elTy
        outIsFlat = isFlatRecordCandidate c.outBodyTy || isFlatAdtCandidate c.valueEnums c.currentMod c.baseCtx c.outBodyTy
        validDir = (inIsInt && outIsFlat) || (inIsFlat && outIsFlat) || (inIsFlat && outIsInt)
      if not validDir then Nothing
      else if hasLargeConstIntMulAcross c.currentMod c.baseCtx.extGpuMods backendMod c.body then Nothing
      else do
        let localParams = if c.withIndex then [ c.idxParam, c.elParam ] else [ c.elParam ]
        cap <- prepareCaptures c.baseCtx c.bound localParams c.body
        let
          freeLocals = collectFreeLocals c.body
          idxBinders = if c.withIndex then [ lookupBinder freeLocals c.idxParam (-92) ] else []
          elBinder = lookupBinder freeLocals c.elParam (-91)
          bindersArr = cap.capBinders <> idxBinders <> [ elBinder ]
          argTypes = cap.capTypes <> (if c.withIndex then [ Int ] else []) <> [ c.elTy ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let
          entryTy = Func argTypes c.outBodyTy
          entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody c.body))))
          entryIdent = Ident "__purust_gpu_words_map"
        ctx <- buildClosureModulesAndTypes c.currentMod c.aritiesMap c.baseCtx.extGpuMods backendMod entryIdent entryTy entryExpr
        let
          spec =
            { mainModule: backendMod.name
            , targetFn: ctx.entryQual
            , withIndex: c.withIndex
            , hasParams: cap.hasParams
            }
        case Kernel.tryCompileMapKernel Kernel.defaultKernelOptions spec ctx.rawTypes ctx.newtypeInfo ctx.modules of
          Left _ -> Nothing
          Right art ->
            if not (verifyParamsStructLayout cap art) then Nothing
            else do
              let
                est = estimateExprCost c.currentMod c.baseCtx.localPureFns Set.empty c.body
                heavyEnough = est.hasLoop || est.ops >= 32 || maybe false gpuWorthTrying c.parPlanMb
                kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                minLen = gpuMinLenForCost est.ops art.cost.estimatedOps
              if inIsInt && outIsFlat && heavyEnough then do
                outSpec <- buildFlatWordSpec c.valueEnums c.currentMod c.renames c.baseCtx "__gpu_unpack_words" c.outBodyTy art.outElemType art
                let
                  guard = "__gw_n >= purust_gpu::effective_gpu_min_len(" <> show minLen <> "usize, true) || (__gw_n >= 1024usize && purust_gpu::is_gpu_resident_i32(&__map_arr))"
                Just $
                  "{\n    let mut __map_arr = " <> c.arrCode <> ";\n"
                    <> "    let __gw_n = __map_arr.array_len();\n"
                    <> "    let __gpu_w: std::option::Option<crate::UnknownType> = if " <> guard <> " {\n"
                    <> "        const __GPU_WGSL: &str = " <> rustRawWgsl art.wgsl <> ";\n"
                    <> "        " <> cap.paramsSetup
                    <> "        " <> outSpec.unpackFnDef <> "\n"
                    <> "        purust_gpu::try_map_i32_to_words_resident(" <> show kernelId <> ", __GPU_WGSL, " <> show art.workgroupSize <> "u32, &__map_arr, " <> cap.paramsOpt <> ", " <> show outSpec.strideWords <> "usize, " <> outSpec.layoutHashLit <> ", " <> outSpec.unpackFnName <> ")\n"
                    <> "    } else { std::option::Option::None };\n"
                    <> "    if let std::option::Option::Some(__gv) = __gpu_w { __gv } else {\n"
                    <> c.fallbackCode <> "\n    }\n}"
              else if inIsFlat && outIsFlat then do
                inSpec <- buildFlatWordSpec c.valueEnums c.currentMod c.renames c.baseCtx "__gpu_unused_in" c.elTy art.inElemType art
                outSpec <- buildFlatWordSpec c.valueEnums c.currentMod c.renames c.baseCtx "__gpu_unpack_words" c.outBodyTy art.outElemType art
                let
                  guard =
                    if heavyEnough then
                      "__gw_n >= purust_gpu::effective_gpu_min_len(" <> show minLen <> "usize, true) || (__gw_n >= 1024usize && purust_gpu::is_gpu_resident_words(&__map_arr, " <> inSpec.layoutHashLit <> "))"
                    else
                      "__gw_n >= 1024usize && purust_gpu::is_gpu_resident_words(&__map_arr, " <> inSpec.layoutHashLit <> ")"
                Just $
                  "{\n    let mut __map_arr = " <> c.arrCode <> ";\n"
                    <> "    let __gw_n = __map_arr.array_len();\n"
                    <> "    let __gpu_w: std::option::Option<crate::UnknownType> = if " <> guard <> " {\n"
                    <> "        const __GPU_WGSL: &str = " <> rustRawWgsl art.wgsl <> ";\n"
                    <> "        " <> cap.paramsSetup
                    <> "        " <> outSpec.unpackFnDef <> "\n"
                    <> "        purust_gpu::try_map_words_to_words_resident(" <> show kernelId <> ", __GPU_WGSL, " <> show art.workgroupSize <> "u32, &__map_arr, " <> cap.paramsOpt <> ", " <> show inSpec.strideWords <> "usize, " <> inSpec.layoutHashLit <> ", " <> show outSpec.strideWords <> "usize, " <> outSpec.layoutHashLit <> ", " <> inSpec.packExpr <> ", " <> outSpec.unpackFnName <> ")\n"
                    <> "    } else { std::option::Option::None };\n"
                    <> "    if let std::option::Option::Some(__gv) = __gpu_w { __gv } else {\n"
                    <> c.fallbackCode <> "\n    }\n}"
              else do
                inSpec <- buildFlatWordSpec c.valueEnums c.currentMod c.renames c.baseCtx "__gpu_unused_in" c.elTy art.inElemType art
                let
                  guard =
                    if heavyEnough then
                      "__gw_n >= purust_gpu::effective_gpu_min_len(" <> show minLen <> "usize, true) || (__gw_n >= 1024usize && purust_gpu::is_gpu_resident_words(&__map_arr, " <> inSpec.layoutHashLit <> "))"
                    else
                      "__gw_n >= 1024usize && purust_gpu::is_gpu_resident_words(&__map_arr, " <> inSpec.layoutHashLit <> ")"
                Just $
                  "{\n    let mut __map_arr = " <> c.arrCode <> ";\n"
                    <> "    let __gw_n = __map_arr.array_len();\n"
                    <> "    let __gpu_w: std::option::Option<crate::UnknownType> = if " <> guard <> " {\n"
                    <> "        const __GPU_WGSL: &str = " <> rustRawWgsl art.wgsl <> ";\n"
                    <> "        " <> cap.paramsSetup
                    <> "        purust_gpu::try_map_words_to_i32_resident(" <> show kernelId <> ", __GPU_WGSL, " <> show art.workgroupSize <> "u32, &__map_arr, " <> cap.paramsOpt <> ", " <> show inSpec.strideWords <> "usize, " <> inSpec.layoutHashLit <> ", " <> inSpec.packExpr <> ")\n"
                    <> "    } else { std::option::Option::None };\n"
                    <> "    if let std::option::Option::Some(__gv) = __gpu_w { __gv } else {\n"
                    <> c.fallbackCode <> "\n    }\n}"

-- | Try to plan a zero-upload `map f (range lo hi)` returning a GPU-resident
-- | `GpuResidentWords` (`Array Record` / `Array (Tuple Int Int)` / `Array Adt`).
tryPlanRangeMapWords
  :: ValueEnums
  -> String
  -> Map String String
  -> Map String ExprType
  -> ReuseContext
  -> Map String ExprType
  -> Boolean
  -> String
  -> String
  -> ExprType
  -> NeutralExpr
  -> Maybe { kernelId :: String, wgsl :: String, wgSize :: Int, minLen :: Int, paramsSetup :: String, paramsOpt :: String, outSpec :: FlatWordSpec }
tryPlanRangeMapWords valueEnums currentMod renames aritiesMap ctx bound withIndex idxParam elParam outBodyTy body
  | not ctx.autoPar || isNothing ctx.gpuCtx = Nothing
  | isJust ctx.activeArena || isJust ctx.activeScopedEnv = Nothing
  | otherwise = do
      backendMod <- ctx.gpuCtx
      let outIsFlat = isFlatRecordCandidate outBodyTy || isFlatAdtCandidate valueEnums currentMod ctx outBodyTy
      if not outIsFlat then Nothing
      else if hasLargeConstIntMulAcross currentMod ctx.extGpuMods backendMod body then Nothing
      else do
        let localParams = if withIndex then [ idxParam, elParam ] else [ elParam ]
        cap <- prepareCaptures ctx bound localParams body
        let
          freeLocals = collectFreeLocals body
          idxBinders = if withIndex then [ lookupBinder freeLocals idxParam (-92) ] else []
          elBinder = lookupBinder freeLocals elParam (-91)
          bindersArr = cap.capBinders <> idxBinders <> [ elBinder ]
          argTypes = cap.capTypes <> (if withIndex then [ Int ] else []) <> [ Int ]
        bindersNe <- NonEmptyArray.fromArray bindersArr
        let
          entryTy = Func argTypes outBodyTy
          entryExpr = NeutralExpr (Typed entryTy (NeutralExpr (Abs bindersNe (cap.wrapBody body))))
          entryIdent = Ident "__purust_gpu_range_words"
        cl <- buildClosureModulesAndTypes currentMod aritiesMap ctx.extGpuMods backendMod entryIdent entryTy entryExpr
        let
          spec =
            { mainModule: backendMod.name
            , targetFn: cl.entryQual
            , withIndex
            , hasParams: cap.hasParams
            , arrayCapCount: 0
            }
        case Kernel.tryCompileRangeMapKernel Kernel.defaultKernelOptions spec cl.rawTypes cl.newtypeInfo cl.modules of
          Left _ -> Nothing
          Right art ->
            if not (verifyParamsStructLayout cap art) then Nothing
            else do
              outSpec <- buildFlatWordSpec valueEnums currentMod renames ctx "__gpu_unpack_words" outBodyTy art.outElemType art
              let
                est = estimateExprCost currentMod ctx.localPureFns Set.empty body
                kernelId = "gpu_" <> String.take 16 (Bin.sha256Utf8 art.wgsl)
                minLen = if est.hasLoop || est.ops >= 32 then gpuMinLenForCost est.ops art.cost.estimatedOps else 131072
              Just
                { kernelId
                , wgsl: art.wgsl
                , wgSize: art.workgroupSize
                , minLen
                , paramsSetup: cap.paramsSetup
                , paramsOpt: cap.paramsOpt
                , outSpec
                }
