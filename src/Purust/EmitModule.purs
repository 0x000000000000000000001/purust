-- | Shared per-module Rust code generation, FFI adaptation, and PBO directive setup.
module Purust.EmitModule
  ( ModuleInput
  , EmitEnv
  , EmittedModuleResult
  , CrossModState
  , emptyCrossModState
  , mergeCrossModState
  , directEffMapToCached
  , cachedToDirectEffMap
  , computeModuleCross
  , loadStandardDirectives
  , hashDirectives
  , readModuleInput
  , findFfiWithOverride
  , generateModuleRust
  , needsForeignFile
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (for_)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Console as Console
import Effect.Exception as Exception
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import PureScript.Backend.Optimizer.App (loadDirectives)
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType, Ident(..), Module(..), ModuleName(..), Qualified(..))
import PureScript.Backend.Optimizer.FfiSupport (findFfiFile)
import PureScript.Backend.Optimizer.Semantics (EvalRef(..), InlineAccessor(..), InlineDirective(..), InlineDirectiveMap, insertDirective)
import Purust.Analysis.ASTCollector as Purust.ASTCollector
import Purust.Analysis.RecordLayouts (TypedRecordLayouts)
import Purust.Cache.Bin as Bin
import Purust.Cache.RoutingWire (insertMaybeGpuExport)
import Purust.Cache.Wire (CachedFfiDirectEff)
import Purust.Cargo.Deps (checkLegacyCargoSidecar, encodeCrateList, scanRustExternalCrates)
import Purust.CodeGen (codegenModuleWithFullCrossPruned, codegenExprTypeWithValueEnums, computeModuleRcPborrowFns, computeModuleStrBorrowFns, computeModuleUnboxedRetFns, extractAllArgTypes, extractFinalRetType, sanitizeIdent)
import Purust.CodeGen.Array.AutoPar (computeForeignPureFns, computeModuleRoutingExports)
import Purust.CodeGen.Array.EmitConstTraverse (computeModulePhantomFunctors)
import Purust.CodeGen.Array.ExplainRouting (extractAndStripRoutingLines)
import Purust.CodeGen.Array.RoutingTypes (GpuExportMod, PureFnInfo, STWorkerSpec, StrBuilderWorkerSpec, StringIntoSpec)
import Purust.CodeGen.Array.STWorkerCross (computeModuleExportedSTWorkers)
import Purust.Opt.STStringBuilderCross (computeModuleExportedSTStringBuilderWorkers)
import Purust.Opt.StringIntoOpt (computeModuleExportedStringInto)
import Purust.CodeGen.Loop.Analysis (computeModuleDirectEffFns)
import Purust.CodeGen.Loop.ValBorrowFns (computeModuleExportedValBorrowFns)
import Purust.CodeGen.Prelude.ExternalFfiUpgrade (stBufByteCompatMethods, stBufCompatMethods, upgradeExternalFfi)
import Purust.CodeGen.Types (DirectEffFnInfo, UnboxedRetKind)
import Purust.DataLayout (ValueEnums)
import Purust.ForeignTypes (foreignTypeForwards, foreignUnboundTypes)
import Purust.IdiomaticFfi (adaptFfi)
import Purust.Metrics as Metrics
import Purust.ModuleValues (eligibleValues)
import Purust.Opt.DecoderSchemas (decoderSchemaDirectives)
import Purust.Threading (pruneFfiForSingleThreadedKeeping, rustModules, threadedRuntimeModKeys)
import Purust.Workspace (GeneratedModule)

type ModuleInput =
  { source :: String
  , ffiPath :: Maybe String
  , ffiContent :: String
  }

type EmitEnv =
  { devMode :: Boolean
  , threaded :: Boolean
  , tracePhases :: Boolean
  , profileBuild :: Boolean
  , jsonSchemas :: Boolean
  , jsonLayouts :: Boolean
  , jsonArrays :: Boolean
  , autoPar :: Boolean
  , autoGpu :: Boolean
  , explainRouting :: Boolean
  , fieldRenameMap :: Map.Map String String
  , activeKnownRecordShapes :: Set.Set String
  , typedRecordLayouts :: TypedRecordLayouts
  , globalValueEnums :: ValueEnums
  , globalArities :: Map.Map String ExprType
  , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
  , globalUncurriedFns :: Set.Set String
  , ffiDirectEffFns :: Map.Map String DirectEffFnInfo
  , ffiPborrowFns :: Map.Map String (Set.Set Int)
  , keepSingleThreadedFfiByMod :: Map.Map String (Array String)
  , logProgress :: String -> Effect Unit
  }

type EmittedModuleResult =
  { modKey :: String
  , dotted :: String
  , generated :: GeneratedModule
  , shapes :: Array Purust.ASTCollector.ShapeOccurrence
  , elapsed :: Int
  , hasFfi :: Boolean
  }

type CrossModState =
  { strBorrow :: Map.Map String (Set.Set Int)
  , rcPborrow :: Map.Map String (Set.Set Int)
  , unboxedRet :: Map.Map String UnboxedRetKind
  , phantom :: Set.Set String
  , directEffs :: Map.Map String DirectEffFnInfo
  , pureFns :: Map.Map String PureFnInfo
  , gpuMods :: Map.Map String GpuExportMod
  , gpuExport :: Maybe GpuExportMod
  , stWorkers :: Map.Map String STWorkerSpec
  , stringInto :: Map.Map String StringIntoSpec
  , strBuilderWorkers :: Map.Map String StrBuilderWorkerSpec
  , valBorrow :: Map.Map String (Set.Set Int)
  }

emptyCrossModState :: CrossModState
emptyCrossModState =
  { strBorrow: Map.empty
  , rcPborrow: Map.empty
  , unboxedRet: Map.empty
  , phantom: Set.empty
  , directEffs: Map.empty
  , pureFns: Map.empty
  , gpuMods: Map.empty
  , gpuExport: Nothing
  , stWorkers: Map.empty
  , stringInto: Map.empty
  , strBuilderWorkers: Map.empty
  , valBorrow: Map.empty
  }

mergeCrossModState :: CrossModState -> CrossModState -> CrossModState
mergeCrossModState a b =
  { strBorrow: Map.union a.strBorrow b.strBorrow
  , rcPborrow: Map.union a.rcPborrow b.rcPborrow
  , unboxedRet: Map.union a.unboxedRet b.unboxedRet
  , phantom: Set.union a.phantom b.phantom
  , directEffs: Map.union a.directEffs b.directEffs
  , pureFns: Map.union a.pureFns b.pureFns
  , gpuMods: insertMaybeGpuExport a.gpuExport (Map.union a.gpuMods b.gpuMods)
  , gpuExport: Nothing
  , stWorkers: Map.union a.stWorkers b.stWorkers
  , stringInto: Map.union a.stringInto b.stringInto
  , strBuilderWorkers: Map.union a.strBuilderWorkers b.strBuilderWorkers
  , valBorrow: Map.union a.valBorrow b.valBorrow
  }

directEffMapToCached :: Map.Map String DirectEffFnInfo -> Array CachedFfiDirectEff
directEffMapToCached m =
  map (\(Tuple name info) -> { name, effName: info.effName, argTypes: info.argTypes, isST: info.isST, borrowedRefParams: info.borrowedRefParams })
    (Map.toUnfoldable m :: Array (Tuple String DirectEffFnInfo))

cachedToDirectEffMap :: Array CachedFfiDirectEff -> Map.Map String DirectEffFnInfo
cachedToDirectEffMap arr =
  Map.fromFoldable $ map (\d -> Tuple d.name
    { effName: d.effName
    , argTypes: d.argTypes
    , isST: d.isST
    , inlineSpec: Nothing
    , tailRecSpec: Nothing
    , intRefParam: Nothing
    , borrowedRefParams: d.borrowedRefParams
    }) arr

computeModuleCross :: EmitEnv -> CrossModState -> Module Ann -> BackendModule -> CrossModState
computeModuleCross env cur coreFnMod backendMod =
  let modBor = computeModuleStrBorrowFns env.globalArities env.globalClassFields cur.strBorrow coreFnMod backendMod
      extBorrows = Map.union cur.valBorrow (Map.union env.ffiPborrowFns cur.rcPborrow)
      modRcPbor = computeModuleRcPborrowFns env.globalValueEnums env.globalArities env.globalClassFields extBorrows cur.strBorrow coreFnMod backendMod
      modUnb = computeModuleUnboxedRetFns env.fieldRenameMap env.globalValueEnums env.globalArities env.globalClassFields modRcPbor cur.unboxedRet coreFnMod backendMod
      modPhan = computeModulePhantomFunctors backendMod
      extEffs = Map.union env.ffiDirectEffFns cur.directEffs
      modEff = computeModuleDirectEffFns env.globalValueEnums env.globalArities env.globalClassFields extEffs coreFnMod backendMod
      modRout = computeModuleRoutingExports env.globalValueEnums env.globalArities cur.pureFns coreFnMod backendMod
      modStW = computeModuleExportedSTWorkers env.globalValueEnums env.globalArities env.globalClassFields extEffs cur.stWorkers modBor modRcPbor modUnb modEff coreFnMod backendMod
      modStrInto = computeModuleExportedStringInto env.globalValueEnums env.globalArities modBor modRcPbor coreFnMod backendMod
      modSbW = computeModuleExportedSTStringBuilderWorkers env.globalValueEnums env.globalArities env.globalClassFields extEffs cur.stWorkers cur.strBuilderWorkers modBor modRcPbor modUnb modEff coreFnMod backendMod
      modValBor = computeModuleExportedValBorrowFns env.globalValueEnums env.globalArities extBorrows (Set.unions [ Map.keys modBor, Map.keys modRcPbor, Map.keys modUnb, Map.keys modEff, Map.keys modStrInto ]) coreFnMod backendMod
  in { strBorrow: modBor, rcPborrow: modRcPbor, unboxedRet: modUnb, phantom: modPhan, directEffs: modEff, pureFns: modRout.pureFns, gpuMods: insertMaybeGpuExport modRout.gpuExport Map.empty, gpuExport: modRout.gpuExport, stWorkers: modStW, stringInto: modStrInto, strBuilderWorkers: modSbW, valBorrow: modValBor }

needsForeignFile :: Map.Map Ident (Maybe ExprType) -> String -> Boolean
needsForeignFile values source =
  not (Map.isEmpty values) || not (Array.null (foreignUnboundTypes source ""))

findFfiWithOverride :: Maybe String -> String -> Maybe String -> Effect (Maybe String)
findFfiWithOverride ffiDir dotted mbModPath = do
  override <- case ffiDir of
    Nothing -> pure Nothing
    Just dir -> do
      let rel = String.replaceAll (Pattern ".") (Replacement "/") dotted <> ".rs"
          p1 = dir <> "/" <> rel
          p2 = dir <> "/src/" <> rel
      e1 <- FS.exists p1
      if e1 then pure (Just p1)
      else do
        e2 <- FS.exists p2
        pure (if e2 then Just p2 else Nothing)
  case override of
    Just p -> pure (Just p)
    Nothing -> findFfiFile ".rs" [] ffiDir dotted mbModPath

readModuleInput :: Maybe String -> Module Ann -> Effect (Tuple String ModuleInput)
readModuleInput ffiDir (Module m) = do
  let dotted = unwrap m.name
  sourceExists <- FS.exists m.path
  source <- if sourceExists then FS.readTextFile UTF8 m.path else pure ""
  ffiPathMb <- if needsForeignFile m.foreign source
    then findFfiWithOverride ffiDir dotted (Just m.path)
    else pure Nothing
  ffiContent <- case ffiPathMb of
    Just ffiPath -> do
      exists <- FS.exists ffiPath
      if exists then FS.readTextFile UTF8 ffiPath else pure ""
    Nothing -> pure ""
  pure $ Tuple dotted { source, ffiPath: ffiPathMb, ffiContent }

loadStandardDirectives :: Boolean -> Map.Map String ExprType -> Aff InlineDirectiveMap
loadStandardDirectives jsonSchemas globalArities = do
  defaultDirectives <- loadDirectives
  let
    preserveMonadRec current (Tuple mn nm) =
      let ref = EvalExtern (Qualified (Just (ModuleName mn)) (Ident nm))
      in case Map.lookup ref current >>= Map.lookup InlineRef of
        Just _ -> current
        Nothing -> insertDirective ref InlineRef InlineNever current
    preserveRefOnly current (Tuple mn nm) =
      let ref = EvalExtern (Qualified (Just (ModuleName mn)) (Ident nm))
          base = case Map.lookup ref current >>= Map.lookup InlineRef of
            Just _ -> current
            Nothing -> insertDirective ref InlineRef InlineNever current
      in insertDirective ref (InlineSpineProp "Apply0") InlineAlways
           (insertDirective ref (InlineProp "Apply0") InlineAlways
             (insertDirective ref (InlineProp "pure") InlineAlways base))
    tailRecDirectives0 = Array.foldl preserveRefOnly defaultDirectives
      [ Tuple "Data.Maybe" "applicativeMaybe"
      , Tuple "Data.Either" "applicativeEither"
      , Tuple "Data.Identity" "applicativeIdentity"
      , Tuple "Effect" "applicativeEffect"
      ]
    tailRecDirectives = Array.foldl preserveMonadRec tailRecDirectives0
      [ Tuple "Control.Monad.Rec.Class" "monadRecEffect"
      , Tuple "Control.Monad.ST.Internal" "monadRecST"
      , Tuple "Control.Monad.Rec.Class" "monadRecEither"
      , Tuple "Control.Monad.Rec.Class" "monadRecMaybe"
      , Tuple "Effect.Ref" "modify_"
      , Tuple "Control.Monad.ST.Internal" "modify_"
      , Tuple "Data.Traversable" "traversableArray"
      , Tuple "Data.Traversable" "scanl"
      , Tuple "Data.TraversableWithIndex" "traversableWithIndexArray"
      , Tuple "Data.Foldable" "foldM"
      , Tuple "Data.Foldable" "foldMap"
      , Tuple "Data.FoldableWithIndex" "foldableWithIndexArray"
      , Tuple "Data.Enum" "enumFromTo"
      , Tuple "Data.Array" "mapMaybe"
      , Tuple "Data.Array" "fromFoldable"
      , Tuple "Data.Array" "unzip"
      , Tuple "Data.Array" "sort"
      , Tuple "Data.Array" "sortBy"
      , Tuple "Data.Array" "sortWith"
      , Tuple "Data.Array.ST" "sort"
      , Tuple "Data.Array.ST" "sortBy"
      , Tuple "Data.Array.ST" "sortWith"
      , Tuple "Data.Map.Internal" "lookup"
      , Tuple "Data.Map.Internal" "lookupGE"
      , Tuple "Data.Map.Internal" "lookupGT"
      , Tuple "Data.Map.Internal" "lookupLE"
      , Tuple "Data.Map.Internal" "lookupLT"
      , Tuple "Data.Map.Internal" "findMin"
      , Tuple "Data.Map.Internal" "findMax"
      , Tuple "Data.Map.Internal" "member"
      , Tuple "Data.Map.Internal" "insert"
      , Tuple "Data.Map.Internal" "insertWith"
      , Tuple "Data.Map.Internal" "delete"
      , Tuple "Data.Map.Internal" "alter"
      , Tuple "Data.Map.Internal" "update"
      , Tuple "Data.Map.Internal" "union"
      , Tuple "Data.Map.Internal" "unionWith"
      , Tuple "Data.Map.Internal" "intersection"
      , Tuple "Data.Map.Internal" "intersectionWith"
      , Tuple "Data.Map.Internal" "difference"
      , Tuple "Data.Map.Internal" "filterWithKey"
      , Tuple "Data.Map.Internal" "filterKeys"
      , Tuple "Data.Map.Internal" "mapMaybeWithKey"
      , Tuple "Data.Map.Internal" "fromFoldable"
      , Tuple "Data.Map.Internal" "fromFoldableWith"
      , Tuple "Data.Map.Internal" "toUnfoldable"
      , Tuple "Data.Map.Internal" "toUnfoldableUnordered"
      , Tuple "Data.Map.Internal" "eqMap"
      , Tuple "Data.Map.Internal" "functorMap"
      , Tuple "Data.Map.Internal" "functorWithIndexMap"
      , Tuple "Data.Map.Internal" "foldableMap"
      , Tuple "Data.Map.Internal" "foldableWithIndexMap"
      , Tuple "Data.Map" "keys"
      , Tuple "Data.Set" "fromFoldable"
      , Tuple "Data.Set" "foldableSet"
      , Tuple "Data.List" "length"
      , Tuple "Data.List" "reverse"
      , Tuple "Data.List" "filter"
      , Tuple "Data.List" "sortBy"
      , Tuple "Data.List" "groupBy"
      , Tuple "Data.List" "zipWith"
      ]
  pure (decoderSchemaDirectives jsonSchemas globalArities tailRecDirectives)

hashDirectives :: InlineDirectiveMap -> String
hashDirectives dirs =
  Bin.sha256Utf8 $ String.joinWith "\n" $
    map (\(Tuple ref m) -> fmtRef ref <> ":" <> fmtMap m) (Map.toUnfoldable dirs :: Array _)
  where
  fmtRef = case _ of
    EvalExtern (Qualified mbMod (Ident id_)) -> maybe "" (\(ModuleName mn) -> mn <> ".") mbMod <> id_
    EvalLocal mbId lvl -> maybe "_" (\(Ident id_) -> id_) mbId <> "@" <> show (unwrap lvl)
  fmtAcc = case _ of
    InlineProp s -> "P:" <> s
    InlineSpineProp s -> "S:" <> s
    InlineRef -> "R"
  fmtDir = case _ of
    InlineDefault -> "D"
    InlineNever -> "N"
    InlineAlways -> "A"
    InlineArity n -> "K" <> show n
  fmtMap m = String.joinWith "," $ map (\(Tuple k v) -> fmtAcc k <> "=" <> fmtDir v) (Map.toUnfoldable m :: Array _)

generateModuleRust
  :: EmitEnv
  -> ModuleInput
  -> Module Ann
  -> BackendModule
  -> CrossModState
  -> Effect EmittedModuleResult
generateModuleRust env input (Module coreFnMod) backendMod cross = do
  tModStart <- if env.profileBuild then Metrics.now else pure 0.0
  let dotted = unwrap backendMod.name
  when env.tracePhases $ env.logProgress ("[purust] codegen " <> dotted)
  let localForeignPure = computeForeignPureFns env.globalValueEnums (String.replaceAll (Pattern ".") (Replacement "_") dotted) env.globalArities (Array.fromFoldable (Map.keys coreFnMod.foreign))
      crossRouting = { externalPureFns: Map.union localForeignPure cross.pureFns, externalGpuMods: cross.gpuMods, externalStringInto: cross.stringInto, externalStrBuilderWorkers: cross.strBuilderWorkers, externalValBorrow: cross.valBorrow, explainRouting: env.explainRouting }
      rsFileRaw = codegenModuleWithFullCrossPruned crossRouting env.devMode env.autoPar env.autoGpu true cross.phantom (Map.union env.ffiDirectEffFns cross.directEffs) (Map.union env.ffiPborrowFns cross.rcPborrow) cross.unboxedRet cross.stWorkers env.typedRecordLayouts
        { threaded: env.threaded
        , moduleValues: eligibleValues (Module coreFnMod)
        , moduleExports: Set.fromFoldable coreFnMod.exports
        , fieldRenames: env.fieldRenameMap
        , knownRecordShapes: env.activeKnownRecordShapes
        , jsonSchemas: env.jsonSchemas
        , jsonLayouts: env.jsonLayouts
        , jsonArrays: env.jsonArrays
        , uncurriedFns: env.globalUncurriedFns
        , externalStrBorrowFns: cross.strBorrow
        }
        env.globalValueEnums env.globalArities env.globalClassFields (Module coreFnMod) backendMod
  rsFile <- if env.explainRouting then do
      let extracted = extractAndStripRoutingLines rsFileRaw
      for_ extracted.lines \line -> Console.error ("[purust-routing] " <> line)
      pure extracted.code
    else pure rsFileRaw
  elapsed <- if env.profileBuild then do
      tModEnd <- Metrics.now
      pure (Int.round (tModEnd - tModStart))
    else pure 0
  when env.tracePhases $ env.logProgress ("[purust] generated " <> dotted)
  let foreignArr = coreFnMod.foreign
      modName = String.replaceAll (Pattern ".") (Replacement "_") dotted
      modPrefix = modName <> "_"
      source = input.source
      ffiPathMb = input.ffiPath
  case ffiPathMb of
    Just ffiPath -> do
      legacyCheck <- checkLegacyCargoSidecar ffiPath
      case legacyCheck of
        Left err -> Exception.throw err
        Right _ -> pure unit
    Nothing -> pure unit
  let
    genFallback name ty =
      let argTypes = extractAllArgTypes ty
          parameters = Array.mapWithIndex (\i argTy -> "mut a" <> show i <> ": " <> codegenExprTypeWithValueEnums env.globalValueEnums modName true argTy) argTypes
          retTyStr = codegenExprTypeWithValueEnums env.globalValueEnums modName true (extractFinalRetType ty)
          defaultRet = case retTyStr of
            "i64" -> "0"
            "f64" -> "0.0"
            "bool" -> "false"
            "char" -> "'\\0'"
            "String" -> "String::new()"
            "purust_core::PursString" -> "purust_core::PursString::new()"
            "std::rc::Rc<Vec<u8>>" -> "purust_core::mk_bytes_shared(Vec::new())"
            _ -> "unimplemented!()"
      in "pub fn " <> modPrefix <> sanitizeIdent (unwrap name) <> "(" <> String.joinWith ", " parameters <> ") -> " <> retTyStr <> " { " <> defaultRet <> " }\n"
  ffiContentRaw <- case ffiPathMb of
    Just _ -> do
      let keepExports = maybe [] identity (Map.lookup dotted env.keepSingleThreadedFfiByMod)
          prunedRes =
            if env.threaded then { pruned: false, code: input.ffiContent, omittedExports: [] }
            else pruneFfiForSingleThreadedKeeping modPrefix input.ffiContent threadedRuntimeModKeys keepExports
          omittedSet = Set.fromFoldable prunedRes.omittedExports
          effectiveForeignArr =
            if prunedRes.pruned && not (Set.isEmpty omittedSet) then
              Map.filterKeys (\(Ident k) -> not (Set.member k omittedSet) && not (Set.member (sanitizeIdent k) omittedSet)) foreignArr
            else foreignArr
          adapted = adaptFfi
            { modName
            , modPrefix
            , threaded: env.threaded
            , valueEnums: env.globalValueEnums
            , fieldRenames: env.fieldRenameMap
            , knownRecordShapes: env.activeKnownRecordShapes
            , foreignDataNames: foreignUnboundTypes source ""
            }
            effectiveForeignArr
            prunedRes.code
          content =
            if String.contains (Pattern "\nmod __purust_ffi {\n") ("\n" <> adapted.code) then adapted.code
            else "// __PURUST_FFI_BEGIN__\n" <> adapted.code <> "\n// __PURUST_FFI_END__"
          missingStubs = Array.foldMap (\tup -> case tup of
            Tuple name (Just ty) ->
              if Set.member (unwrap name) adapted.handledForeigns
                || String.contains (Pattern ("fn " <> modPrefix <> sanitizeIdent (unwrap name))) content then ""
              else genFallback name ty
            Tuple _ Nothing -> ""
          ) (Map.toUnfoldable effectiveForeignArr)
      pure $ content <> "\n\n" <> missingStubs
    Nothing -> pure $ Array.foldMap (\tup -> case tup of
        Tuple name (Just ty) -> genFallback name ty
        Tuple _ Nothing -> ""
      ) (Map.toUnfoldable foreignArr)
  let ffiUpgraded = upgradeExternalFfi modName ffiContentRaw
      ffiContent = ffiUpgraded <> stdlibNowHelpers modName ffiUpgraded
      ffiCrates = case ffiPathMb of
        Just _ -> scanRustExternalCrates ffiContent
        Nothing -> []
      gpuCrates =
        if String.contains (Pattern "purust_gpu::") rsFile
          && Array.elem "purust_gpu" (scanRustExternalCrates rsFile) then [ "purust_gpu" ]
        else []
      cargo = encodeCrateList (ffiCrates <> gpuCrates)
      combinedRust = rsFile <> "\n" <> ffiContent
      opaqueTypes = foreignTypeForwards source combinedRust
      rawModules = Set.toUnfoldable (Purust.ASTCollector.collectModulesModule (Module coreFnMod)) :: Array String
      extractedModules = rustModules combinedRust
      allModules = Array.concat [ rawModules, extractedModules ]
      coreImports = Array.nub (Array.mapMaybe (\n ->
        let nStr = String.replaceAll (Pattern ".") (Replacement "_") n
        in if n == "Prim" || String.indexOf (Pattern "Prim.") n == Just 0 || nStr == modName then Nothing else Just nStr
      ) allModules)
      importsRust = String.joinWith "\n" (map (\i -> "use Purs_" <> i <> "::*;") coreImports)
      rustCode = "#![allow(warnings)]\n#![recursion_limit = \"512\"]\nuse perceus_ptr::PerceusPtr;\nuse purust_core::*;\n" <> importsRust <> "\n\n" <> rsFile <> "\n\n" <> ffiContent <> "\n\n" <> opaqueTypes
      backendShapes = if env.devMode then [] else Purust.ASTCollector.collectRecordShapesBackendModule backendMod
  pure
    { modKey: modName
    , dotted
    , generated: { code: rustCode, imports: coreImports, cargo }
    , shapes: backendShapes
    , elapsed
    , hasFfi: isJust ffiPathMb
    }

stdlibNowHelpers :: String -> String -> String
stdlibNowHelpers modName ffiContentRaw =
  if modName == "Effect_Ref" then
    (if String.contains (Pattern "Effect_Ref_modifyImpl_sv") ffiContentRaw then "" else
      (if String.contains (Pattern "Effect_Ref_read_now") ffiContentRaw then "" else
        "\n#[inline] pub fn Effect_Ref__new_now(v: crate::UnknownType) -> crate::UnknownType { Effect_Ref__new(v).unwrap_func1()(crate::Value::Unit) }\n" <>
        "#[inline] pub fn Effect_Ref_read_now(r: crate::UnknownType) -> crate::UnknownType { Effect_Ref_read(r).unwrap_func1()(crate::Value::Unit) }\n" <>
        "#[inline] pub fn Effect_Ref_write_now(v: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType { Effect_Ref_write(v, r).unwrap_func1()(crate::Value::Unit) }\n" <>
        "#[inline] pub fn Effect_Ref_modifyImpl_now(f: purust_core::Func1<crate::UnknownType, crate::UnknownType>, r: crate::UnknownType) -> crate::UnknownType { Effect_Ref_modifyImpl(f, r).unwrap_func1()(crate::Value::Unit) }\n") <>
      "#[inline] pub fn Effect_Ref_modifyImpl_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: crate::UnknownType) -> crate::UnknownType { let cur = Effect_Ref_read_now(r.clone()); let res = f(cur); let state = res.get_state(); let val = res.get_value(); drop(Effect_Ref_write_now(state, r)); val }\n" <>
      "#[inline] pub fn Effect_Ref_modifyImpl_sv<F: FnOnce(crate::UnknownType) -> (crate::UnknownType, crate::UnknownType)>(f: F, r: crate::UnknownType) -> crate::UnknownType { let cur = Effect_Ref_read_now(r.clone()); let (state, val) = f(cur); drop(Effect_Ref_write_now(state, r)); val }\n" <>
      "#[inline] pub fn Effect_Ref_modify_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: crate::UnknownType) -> crate::UnknownType { let cur = Effect_Ref_read_now(r.clone()); let next = f(cur); drop(Effect_Ref_write_now(next.clone(), r)); next }\n" <>
      "#[inline] pub fn Effect_Ref_modify__inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: crate::UnknownType) -> crate::UnknownType { let cur = Effect_Ref_read_now(r.clone()); let next = f(cur); drop(Effect_Ref_write_now(next, r)); crate::Value::Unit }\n") <>
    (if String.contains (Pattern "Effect_Ref_unwrap_cell") ffiContentRaw then "" else
      "\npub struct __PurustRefFallback(crate::UnknownType);\n" <>
      "#[inline] pub fn Effect_Ref_unwrap_cell(r: &crate::UnknownType) -> __PurustRefFallback { __PurustRefFallback(r.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType { Effect_Ref_read_now(r.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_read_cell_now(c: &__PurustRefFallback) -> crate::UnknownType { Effect_Ref_read_now(c.0.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_write_ref_now(v: crate::UnknownType, r: &crate::UnknownType) -> crate::UnknownType { Effect_Ref_write_now(v, r.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_write_cell_now(v: crate::UnknownType, c: &__PurustRefFallback) -> crate::UnknownType { Effect_Ref_write_now(v, c.0.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_modifyImpl_ref_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: &crate::UnknownType) -> crate::UnknownType { Effect_Ref_modifyImpl_inline(f, r.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_modifyImpl_cell_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, c: &__PurustRefFallback) -> crate::UnknownType { Effect_Ref_modifyImpl_inline(f, c.0.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_modifyImpl_ref_sv<F: FnOnce(crate::UnknownType) -> (crate::UnknownType, crate::UnknownType)>(f: F, r: &crate::UnknownType) -> crate::UnknownType { Effect_Ref_modifyImpl_sv(f, r.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_modifyImpl_cell_sv<F: FnOnce(crate::UnknownType) -> (crate::UnknownType, crate::UnknownType)>(f: F, c: &__PurustRefFallback) -> crate::UnknownType { Effect_Ref_modifyImpl_sv(f, c.0.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_modify_ref_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: &crate::UnknownType) -> crate::UnknownType { Effect_Ref_modify_inline(f, r.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_modify_cell_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, c: &__PurustRefFallback) -> crate::UnknownType { Effect_Ref_modify_inline(f, c.0.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_modify__ref_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: &crate::UnknownType) -> crate::UnknownType { Effect_Ref_modify__inline(f, r.clone()) }\n" <>
      "#[inline] pub fn Effect_Ref_modify__cell_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, c: &__PurustRefFallback) -> crate::UnknownType { Effect_Ref_modify__inline(f, c.0.clone()) }\n") <>
    (if String.contains (Pattern "Effect_Ref_read_int_ref_now") ffiContentRaw then ""
     else if String.contains (Pattern "struct PurustRef") ffiContentRaw then
      "\n#[inline(always)] pub fn Effect_Ref_read_int_cell_now(c: &PurustRef) -> i64 { match &*c.lock() { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int() } }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_number_cell_now(c: &PurustRef) -> f64 { match &*c.lock() { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() } }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_bool_cell_now(c: &PurustRef) -> bool { match &*c.lock() { purust_core::Value::Bool(__b) => *__b, __v => __v.unwrap_bool() } }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_char_cell_now(c: &PurustRef) -> char { match &*c.lock() { purust_core::Value::Char(__c) => *__c, __v => __v.unwrap_char() } }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_int_ref_now(r: &crate::UnknownType) -> i64 { Effect_Ref_read_int_cell_now(&r.unwrap_class::<PurustRef>()) }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_number_ref_now(r: &crate::UnknownType) -> f64 { Effect_Ref_read_number_cell_now(&r.unwrap_class::<PurustRef>()) }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_bool_ref_now(r: &crate::UnknownType) -> bool { Effect_Ref_read_bool_cell_now(&r.unwrap_class::<PurustRef>()) }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_char_ref_now(r: &crate::UnknownType) -> char { Effect_Ref_read_char_cell_now(&r.unwrap_class::<PurustRef>()) }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_int_cell_unit(v: i64, c: &PurustRef) { let mut __g = c.lock(); if let purust_core::Value::Int(ref mut __s) = *__g { *__s = v; } else { *__g = crate::mk_int(v); } }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_number_cell_unit(v: f64, c: &PurustRef) { let mut __g = c.lock(); if let purust_core::Value::Number(ref mut __s) = *__g { *__s = v; } else { *__g = crate::mk_number(v); } }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_bool_cell_unit(v: bool, c: &PurustRef) { let mut __g = c.lock(); if let purust_core::Value::Bool(ref mut __s) = *__g { *__s = v; } else { *__g = crate::mk_bool(v); } }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_char_cell_unit(v: char, c: &PurustRef) { let mut __g = c.lock(); if let purust_core::Value::Char(ref mut __s) = *__g { *__s = v; } else { *__g = crate::mk_char(v); } }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_int_ref_unit(v: i64, r: &crate::UnknownType) { Effect_Ref_write_int_cell_unit(v, &r.unwrap_class::<PurustRef>()); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_number_ref_unit(v: f64, r: &crate::UnknownType) { Effect_Ref_write_number_cell_unit(v, &r.unwrap_class::<PurustRef>()); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_bool_ref_unit(v: bool, r: &crate::UnknownType) { Effect_Ref_write_bool_cell_unit(v, &r.unwrap_class::<PurustRef>()); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_char_ref_unit(v: char, r: &crate::UnknownType) { Effect_Ref_write_char_cell_unit(v, &r.unwrap_class::<PurustRef>()); }\n"
     else if String.contains (Pattern "Effect_Ref_unwrap_cell") ffiContentRaw then ""
     else
      "\n#[inline(always)] pub fn Effect_Ref_read_int_cell_now(c: &__PurustRefFallback) -> i64 { Effect_Ref_read_cell_now(c).into_int() }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_number_cell_now(c: &__PurustRefFallback) -> f64 { Effect_Ref_read_cell_now(c).into_number() }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_bool_cell_now(c: &__PurustRefFallback) -> bool { Effect_Ref_read_cell_now(c).into_bool() }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_char_cell_now(c: &__PurustRefFallback) -> char { Effect_Ref_read_cell_now(c).into_char() }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_int_ref_now(r: &crate::UnknownType) -> i64 { Effect_Ref_read_ref_now(r).into_int() }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_number_ref_now(r: &crate::UnknownType) -> f64 { Effect_Ref_read_ref_now(r).into_number() }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_bool_ref_now(r: &crate::UnknownType) -> bool { Effect_Ref_read_ref_now(r).into_bool() }\n" <>
      "#[inline(always)] pub fn Effect_Ref_read_char_ref_now(r: &crate::UnknownType) -> char { Effect_Ref_read_ref_now(r).into_char() }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_int_cell_unit(v: i64, c: &__PurustRefFallback) { Effect_Ref_write_cell_now(crate::mk_int(v), c).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_number_cell_unit(v: f64, c: &__PurustRefFallback) { Effect_Ref_write_cell_now(crate::mk_number(v), c).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_bool_cell_unit(v: bool, c: &__PurustRefFallback) { Effect_Ref_write_cell_now(crate::mk_bool(v), c).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_char_cell_unit(v: char, c: &__PurustRefFallback) { Effect_Ref_write_cell_now(crate::mk_char(v), c).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_int_ref_unit(v: i64, r: &crate::UnknownType) { Effect_Ref_write_ref_now(crate::mk_int(v), r).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_number_ref_unit(v: f64, r: &crate::UnknownType) { Effect_Ref_write_ref_now(crate::mk_number(v), r).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_bool_ref_unit(v: bool, r: &crate::UnknownType) { Effect_Ref_write_ref_now(crate::mk_bool(v), r).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Effect_Ref_write_char_ref_unit(v: char, r: &crate::UnknownType) { Effect_Ref_write_ref_now(crate::mk_char(v), r).drop_fast(); }\n")
  else if modName == "Control_Monad_ST_Internal" then
    (if String.contains (Pattern "Control_Monad_ST_Internal_modifyImpl_sv") ffiContentRaw then "" else
      (if String.contains (Pattern "Control_Monad_ST_Internal_read_now") ffiContentRaw then "" else
        "\n#[inline] pub fn Control_Monad_ST_Internal_new_now(v: crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_new(v).unwrap_func1()(crate::Value::Unit) }\n" <>
        "#[inline] pub fn Control_Monad_ST_Internal_read_now(r: crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_read(r).unwrap_func1()(crate::Value::Unit) }\n" <>
        "#[inline] pub fn Control_Monad_ST_Internal_write_now(v: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_write(v, r).unwrap_func1()(crate::Value::Unit) }\n" <>
        "#[inline] pub fn Control_Monad_ST_Internal_modifyImpl_now(f: purust_core::Func1<crate::UnknownType, crate::UnknownType>, r: crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_modifyImpl(f, r).unwrap_func1()(crate::Value::Unit) }\n") <>
      "#[inline] pub fn Control_Monad_ST_Internal_modifyImpl_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: crate::UnknownType) -> crate::UnknownType { let cur = Control_Monad_ST_Internal_read_now(r.clone()); let res = f(cur); let state = res.get_state(); let val = res.get_value(); drop(Control_Monad_ST_Internal_write_now(state, r)); val }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modifyImpl_sv<F: FnOnce(crate::UnknownType) -> (crate::UnknownType, crate::UnknownType)>(f: F, r: crate::UnknownType) -> crate::UnknownType { let cur = Control_Monad_ST_Internal_read_now(r.clone()); let (state, val) = f(cur); drop(Control_Monad_ST_Internal_write_now(state, r)); val }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modify_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: crate::UnknownType) -> crate::UnknownType { let cur = Control_Monad_ST_Internal_read_now(r.clone()); let next = f(cur); drop(Control_Monad_ST_Internal_write_now(next.clone(), r)); next }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modify__inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: crate::UnknownType) -> crate::UnknownType { let cur = Control_Monad_ST_Internal_read_now(r.clone()); let next = f(cur); drop(Control_Monad_ST_Internal_write_now(next, r)); crate::Value::Unit }\n") <>
    (if String.contains (Pattern "Control_Monad_ST_Internal_unwrap_cell") ffiContentRaw then "" else
      "\npub struct __PurustSTRefFallback(crate::UnknownType);\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_unwrap_cell(r: &crate::UnknownType) -> __PurustSTRefFallback { __PurustSTRefFallback(r.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_read_ref_now(r: &crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_read_now(r.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_read_cell_now(c: &__PurustSTRefFallback) -> crate::UnknownType { Control_Monad_ST_Internal_read_now(c.0.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_write_ref_now(v: crate::UnknownType, r: &crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_write_now(v, r.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_write_cell_now(v: crate::UnknownType, c: &__PurustSTRefFallback) -> crate::UnknownType { Control_Monad_ST_Internal_write_now(v, c.0.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modifyImpl_ref_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: &crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_modifyImpl_inline(f, r.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modifyImpl_cell_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, c: &__PurustSTRefFallback) -> crate::UnknownType { Control_Monad_ST_Internal_modifyImpl_inline(f, c.0.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modifyImpl_ref_sv<F: FnOnce(crate::UnknownType) -> (crate::UnknownType, crate::UnknownType)>(f: F, r: &crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_modifyImpl_sv(f, r.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modifyImpl_cell_sv<F: FnOnce(crate::UnknownType) -> (crate::UnknownType, crate::UnknownType)>(f: F, c: &__PurustSTRefFallback) -> crate::UnknownType { Control_Monad_ST_Internal_modifyImpl_sv(f, c.0.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modify_ref_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: &crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_modify_inline(f, r.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modify_cell_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, c: &__PurustSTRefFallback) -> crate::UnknownType { Control_Monad_ST_Internal_modify_inline(f, c.0.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modify__ref_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, r: &crate::UnknownType) -> crate::UnknownType { Control_Monad_ST_Internal_modify__inline(f, r.clone()) }\n" <>
      "#[inline] pub fn Control_Monad_ST_Internal_modify__cell_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, c: &__PurustSTRefFallback) -> crate::UnknownType { Control_Monad_ST_Internal_modify__inline(f, c.0.clone()) }\n") <>
    (if String.contains (Pattern "Control_Monad_ST_Internal_read_int_ref_now") ffiContentRaw then ""
     else if String.contains (Pattern "struct PurustSTRef") ffiContentRaw then
      "\n#[inline(always)] pub fn Control_Monad_ST_Internal_read_int_cell_now(c: &PurustSTRef) -> i64 { match &*c.lock() { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int() } }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_number_cell_now(c: &PurustSTRef) -> f64 { match &*c.lock() { purust_core::Value::Number(__n) => *__n, __v => __v.unwrap_number() } }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_bool_cell_now(c: &PurustSTRef) -> bool { match &*c.lock() { purust_core::Value::Bool(__b) => *__b, __v => __v.unwrap_bool() } }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_char_cell_now(c: &PurustSTRef) -> char { match &*c.lock() { purust_core::Value::Char(__c) => *__c, __v => __v.unwrap_char() } }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_int_ref_now(r: &crate::UnknownType) -> i64 { Control_Monad_ST_Internal_read_int_cell_now(&r.unwrap_class::<PurustSTRef>()) }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_number_ref_now(r: &crate::UnknownType) -> f64 { Control_Monad_ST_Internal_read_number_cell_now(&r.unwrap_class::<PurustSTRef>()) }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_bool_ref_now(r: &crate::UnknownType) -> bool { Control_Monad_ST_Internal_read_bool_cell_now(&r.unwrap_class::<PurustSTRef>()) }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_char_ref_now(r: &crate::UnknownType) -> char { Control_Monad_ST_Internal_read_char_cell_now(&r.unwrap_class::<PurustSTRef>()) }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_int_cell_unit(v: i64, c: &PurustSTRef) { let mut __g = c.lock(); if let purust_core::Value::Int(ref mut __s) = *__g { *__s = v; } else { *__g = crate::mk_int(v); } }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_number_cell_unit(v: f64, c: &PurustSTRef) { let mut __g = c.lock(); if let purust_core::Value::Number(ref mut __s) = *__g { *__s = v; } else { *__g = crate::mk_number(v); } }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_bool_cell_unit(v: bool, c: &PurustSTRef) { let mut __g = c.lock(); if let purust_core::Value::Bool(ref mut __s) = *__g { *__s = v; } else { *__g = crate::mk_bool(v); } }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_char_cell_unit(v: char, c: &PurustSTRef) { let mut __g = c.lock(); if let purust_core::Value::Char(ref mut __s) = *__g { *__s = v; } else { *__g = crate::mk_char(v); } }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_int_ref_unit(v: i64, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_int_cell_unit(v, &r.unwrap_class::<PurustSTRef>()); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_number_ref_unit(v: f64, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_number_cell_unit(v, &r.unwrap_class::<PurustSTRef>()); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_bool_ref_unit(v: bool, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_bool_cell_unit(v, &r.unwrap_class::<PurustSTRef>()); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_char_ref_unit(v: char, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_char_cell_unit(v, &r.unwrap_class::<PurustSTRef>()); }\n"
     else if String.contains (Pattern "Control_Monad_ST_Internal_unwrap_cell") ffiContentRaw then ""
     else
      "\n#[inline(always)] pub fn Control_Monad_ST_Internal_read_int_cell_now(c: &__PurustSTRefFallback) -> i64 { Control_Monad_ST_Internal_read_cell_now(c).into_int() }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_number_cell_now(c: &__PurustSTRefFallback) -> f64 { Control_Monad_ST_Internal_read_cell_now(c).into_number() }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_bool_cell_now(c: &__PurustSTRefFallback) -> bool { Control_Monad_ST_Internal_read_cell_now(c).into_bool() }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_char_cell_now(c: &__PurustSTRefFallback) -> char { Control_Monad_ST_Internal_read_cell_now(c).into_char() }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_int_ref_now(r: &crate::UnknownType) -> i64 { Control_Monad_ST_Internal_read_ref_now(r).into_int() }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_number_ref_now(r: &crate::UnknownType) -> f64 { Control_Monad_ST_Internal_read_ref_now(r).into_number() }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_bool_ref_now(r: &crate::UnknownType) -> bool { Control_Monad_ST_Internal_read_ref_now(r).into_bool() }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_read_char_ref_now(r: &crate::UnknownType) -> char { Control_Monad_ST_Internal_read_ref_now(r).into_char() }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_int_cell_unit(v: i64, c: &__PurustSTRefFallback) { Control_Monad_ST_Internal_write_cell_now(crate::mk_int(v), c).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_number_cell_unit(v: f64, c: &__PurustSTRefFallback) { Control_Monad_ST_Internal_write_cell_now(crate::mk_number(v), c).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_bool_cell_unit(v: bool, c: &__PurustSTRefFallback) { Control_Monad_ST_Internal_write_cell_now(crate::mk_bool(v), c).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_char_cell_unit(v: char, c: &__PurustSTRefFallback) { Control_Monad_ST_Internal_write_cell_now(crate::mk_char(v), c).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_int_ref_unit(v: i64, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_int(v), r).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_number_ref_unit(v: f64, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_number(v), r).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_bool_ref_unit(v: bool, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_bool(v), r).drop_fast(); }\n" <>
      "#[inline(always)] pub fn Control_Monad_ST_Internal_write_char_ref_unit(v: char, r: &crate::UnknownType) { Control_Monad_ST_Internal_write_ref_now(crate::mk_char(v), r).drop_fast(); }\n")
  else if modName == "Data_Array_ST" then
    (if String.contains (Pattern "Data_Array_ST_peek_now") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_Array_ST_new_now() -> crate::UnknownType { Data_Array_ST_new().unwrap_func1()(crate::Value::Unit) }\n" <>
      "#[inline] pub fn Data_Array_ST_unsafeFreeze_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_unsafeFreezeImpl().unwrap_func1()(a) }\n" <>
      "#[inline] pub fn Data_Array_ST_unsafeThaw_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_unsafeThawImpl().unwrap_func1()(a) }\n" <>
      "#[inline] pub fn Data_Array_ST_freeze_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_freezeImpl().unwrap_func1()(a) }\n" <>
      "#[inline] pub fn Data_Array_ST_thaw_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_thawImpl().unwrap_func1()(a) }\n" <>
      "#[inline] pub fn Data_Array_ST_clone_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_cloneImpl().unwrap_func1()(a) }\n" <>
      "#[inline] pub fn Data_Array_ST_length_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_lengthImpl().unwrap_func1()(a) }\n" <>
      "#[inline] pub fn Data_Array_ST_peek_now(i: i64, a: &crate::UnknownType) -> std::option::Option<crate::UnknownType> { struct __PurustPeekHit(crate::UnknownType); let r = Data_Array_ST_peekImpl().unwrap_func4()(purust_core::Value::Func1(purust_core::Func1::Static(|v| purust_core::Value::Class(std::rc::Rc::new(__PurustPeekHit(v))))), purust_core::Value::Unit, crate::mk_int(i), a.clone()); if let purust_core::Value::Class(ref c) = r { c.downcast_ref::<__PurustPeekHit>().map(|h| h.0.clone()) } else { std::option::Option::None } }\n" <>
      "#[inline] pub fn Data_Array_ST_poke_now(i: i64, v: crate::UnknownType, a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_pokeImpl().unwrap_func3()(crate::mk_int(i), v, a) }\n" <>
      "#[inline] pub fn Data_Array_ST_push_now(v: crate::UnknownType, a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_pushImpl().unwrap_func2()(v, a) }\n" <>
      "#[inline] pub fn Data_Array_ST_pushAll_now(v: crate::UnknownType, a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_pushAllImpl().unwrap_func2()(v, a) }\n" <>
      "#[inline] pub fn Data_Array_ST_splice_now(i: i64, c: i64, v: crate::UnknownType, a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_spliceImpl().unwrap_func4()(crate::mk_int(i), crate::mk_int(c), v, a) }\n") <>
    (if String.contains (Pattern "Data_Array_ST_peek_int_now") ffiContentRaw then ""
     else if String.contains (Pattern "SharedBytes") ffiContentRaw && String.contains (Pattern "fn purust_st_array") ffiContentRaw then
      "\n#[inline(always)] pub fn Data_Array_ST_peek_int_now(i: i64, a: &crate::UnknownType) -> std::option::Option<i64> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Bytes(v) => v.get(__idx).map(|&x| x as i64), PurustSTBuf::SharedBytes(v) => v.get(__idx).map(|&x| x as i64), PurustSTBuf::Int32s(v) => v.get(__idx).map(|&x| x as i64), PurustSTBuf::SharedInt32s(v) => v.get(__idx).map(|&x| x as i64), PurustSTBuf::Ints(v) => v.get(__idx).copied(), PurustSTBuf::SharedInts(v) => v.get(__idx).copied(), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_int()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_number_now(i: i64, a: &crate::UnknownType) -> std::option::Option<f64> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Numbers(v) => v.get(__idx).copied(), PurustSTBuf::SharedNumbers(v) => v.get(__idx).copied(), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_number()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_bool_now(i: i64, a: &crate::UnknownType) -> std::option::Option<bool> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Bools(v) => v.get(__idx).copied(), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_bool()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_str_now(i: i64, a: &crate::UnknownType) -> std::option::Option<purust_core::PursString> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Boxed(v) => v.get(__idx).map(|v| v.unwrap_purs_string()), PurustSTBuf::SharedBoxed(v) => v.get(__idx).map(|v| v.unwrap_purs_string()), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_purs_string()) } }\n"
     else if String.contains (Pattern "SharedInt32s") ffiContentRaw && String.contains (Pattern "fn purust_st_array") ffiContentRaw then
      "\n#[inline(always)] pub fn Data_Array_ST_peek_int_now(i: i64, a: &crate::UnknownType) -> std::option::Option<i64> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Int32s(v) => v.get(__idx).map(|&x| x as i64), PurustSTBuf::SharedInt32s(v) => v.get(__idx).map(|&x| x as i64), PurustSTBuf::Ints(v) => v.get(__idx).copied(), PurustSTBuf::SharedInts(v) => v.get(__idx).copied(), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_int()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_number_now(i: i64, a: &crate::UnknownType) -> std::option::Option<f64> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Numbers(v) => v.get(__idx).copied(), PurustSTBuf::SharedNumbers(v) => v.get(__idx).copied(), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_number()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_bool_now(i: i64, a: &crate::UnknownType) -> std::option::Option<bool> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Bools(v) => v.get(__idx).copied(), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_bool()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_str_now(i: i64, a: &crate::UnknownType) -> std::option::Option<purust_core::PursString> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Boxed(v) => v.get(__idx).map(|v| v.unwrap_purs_string()), PurustSTBuf::SharedBoxed(v) => v.get(__idx).map(|v| v.unwrap_purs_string()), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_purs_string()) } }\n"
     else if String.contains (Pattern "enum PurustSTBuf") ffiContentRaw && String.contains (Pattern "fn get(&self") ffiContentRaw && String.contains (Pattern "fn purust_st_array") ffiContentRaw then
      "\n#[inline(always)] pub fn Data_Array_ST_peek_int_now(i: i64, a: &crate::UnknownType) -> std::option::Option<i64> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Int32s(v) => v.get(__idx).map(|&x| x as i64), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_int()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_number_now(i: i64, a: &crate::UnknownType) -> std::option::Option<f64> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Numbers(v) => v.get(__idx).copied(), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_number()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_bool_now(i: i64, a: &crate::UnknownType) -> std::option::Option<bool> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Bools(v) => v.get(__idx).copied(), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_bool()) } }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_str_now(i: i64, a: &crate::UnknownType) -> std::option::Option<purust_core::PursString> { let __idx = usize::try_from(i).ok()?; match &*purust_st_array(a).lock() { PurustSTBuf::Boxed(v) => v.get(__idx).map(|v| v.unwrap_purs_string()), PurustSTBuf::Empty => std::option::Option::None, other => other.get(__idx).map(|v| v.into_purs_string()) } }\n"
     else if String.contains (Pattern "fn Data_Array_ST_peek_now") ffiContentRaw || not (String.contains (Pattern "Data_Array_ST_peek_now") ffiContentRaw) then
      "\n#[inline(always)] pub fn Data_Array_ST_peek_int_now(i: i64, a: &crate::UnknownType) -> std::option::Option<i64> { Data_Array_ST_peek_now(i, a).map(|v| v.into_int()) }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_number_now(i: i64, a: &crate::UnknownType) -> std::option::Option<f64> { Data_Array_ST_peek_now(i, a).map(|v| v.into_number()) }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_bool_now(i: i64, a: &crate::UnknownType) -> std::option::Option<bool> { Data_Array_ST_peek_now(i, a).map(|v| v.into_bool()) }\n" <>
      "#[inline(always)] pub fn Data_Array_ST_peek_str_now(i: i64, a: &crate::UnknownType) -> std::option::Option<purust_core::PursString> { Data_Array_ST_peek_now(i, a).map(|v| v.into_purs_string()) }\n"
     else "") <>
    (if String.contains (Pattern "Data_Array_ST_poke_ref_now") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_Array_ST_poke_ref_now(i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_poke_now(i, v, a.clone()) }\n" <>
      "#[inline] pub fn Data_Array_ST_push_ref_now(v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_push_now(v, a.clone()) }\n" <>
      "#[inline] pub fn Data_Array_ST_sort_ints_asc_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_sort_by_inline(|l, r| l.unwrap_int().cmp(&r.unwrap_int()), a) }\n" <>
      "#[inline] pub fn Data_Array_ST_sort_ints_desc_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_sort_by_inline(|l, r| r.unwrap_int().cmp(&l.unwrap_int()), a) }\n") <>
    (if String.contains (Pattern "Data_Array_ST_length_ref_now") ffiContentRaw then ""
     else if String.contains (Pattern "Data_Array_ST_length_now") ffiContentRaw then
      "\n#[inline] pub fn Data_Array_ST_length_ref_now(a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_length_now(a.clone()) }\n"
     else "") <>
    (if String.contains (Pattern "Data_Array_ST_push_int_ref_now") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_Array_ST_push_int_ref_now(n: i64, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_push_ref_now(crate::mk_int(n), a) }\n") <>
    (if String.contains (Pattern "Data_Array_ST_sort_by_inline") ffiContentRaw then ""
     else if String.contains (Pattern "fn purust_st_array") ffiContentRaw then
      "\n#[inline] pub fn Data_Array_ST_sort_by_inline<F: FnMut(&crate::UnknownType, &crate::UnknownType) -> std::cmp::Ordering>(mut cmp: F, a: crate::UnknownType) -> crate::UnknownType { let cell = purust_st_array(&a); { let mut values = cell.lock(); std::rc::Rc::make_mut(&mut values).sort_by(|l, r| cmp(l, r)); } a }\n" <>
      "#[inline] pub fn Data_Array_ST_sort_with_inline<K, KF: FnMut(&crate::UnknownType) -> K, CF: FnMut(&K, &K) -> std::cmp::Ordering>(mut key_fn: KF, mut cmp: CF, a: crate::UnknownType) -> crate::UnknownType { let cell = purust_st_array(&a); { let mut values = cell.lock(); let slice = values.as_slice(); let len = slice.len(); let mut pairs: Vec<(K, usize)> = Vec::with_capacity(len); for (i, el) in slice.iter().enumerate() { pairs.push((key_fn(el), i)); } pairs.sort_unstable_by(|x, y| cmp(&x.0, &y.0).then_with(|| x.1.cmp(&y.1))); let mut out = Vec::with_capacity(len); for (_, i) in pairs { out.push(slice[i].clone()); } *values = std::rc::Rc::new(out); } a }\n"
     else
      "\n#[inline] pub fn Data_Array_ST_sort_by_inline<F: FnMut(&crate::UnknownType, &crate::UnknownType) -> std::cmp::Ordering>(mut cmp: F, a: crate::UnknownType) -> crate::UnknownType { let mut v = Data_Array_ST_freeze_now(a.clone()).unwrap_array().as_ref().clone(); v.sort_by(|l, r| cmp(l, r)); let len = v.len() as i64; drop(Data_Array_ST_splice_now(0, len, crate::mk_array(v), a.clone())); a }\n" <>
      "#[inline] pub fn Data_Array_ST_sort_with_inline<K, KF: FnMut(&crate::UnknownType) -> K, CF: FnMut(&K, &K) -> std::cmp::Ordering>(mut key_fn: KF, mut cmp: CF, a: crate::UnknownType) -> crate::UnknownType { let v = Data_Array_ST_freeze_now(a.clone()).unwrap_array(); let len = v.len(); let mut pairs: Vec<(K, usize)> = Vec::with_capacity(len); for (i, el) in v.iter().enumerate() { pairs.push((key_fn(el), i)); } pairs.sort_unstable_by(|x, y| cmp(&x.0, &y.0).then_with(|| x.1.cmp(&y.1))); let mut out = Vec::with_capacity(len); for (_, i) in pairs { out.push(v[i].clone()); } drop(Data_Array_ST_splice_now(0, len as i64, crate::mk_array(out), a.clone())); a }\n") <>
    (if String.contains (Pattern "enum PurustSTBuf") ffiContentRaw || String.contains (Pattern "fn purust_st_array") ffiContentRaw then
      (if String.contains (Pattern "enum PurustSTBuf") ffiContentRaw then
        (if not (String.contains (Pattern "fn ensure_mut_int32s") ffiContentRaw) then stBufCompatMethods else stBufByteCompatMethods ffiContentRaw)
       else "")
     else
      "\n#[allow(dead_code)] pub enum PurustSTBuf { Empty, Int32s(std::vec::Vec<i32>), Numbers(std::vec::Vec<f64>), Bools(std::vec::Vec<bool>), Boxed(std::vec::Vec<crate::UnknownType>), Unsupported }\n" <>
      stBufCompatMethods <>
      "pub struct __PurustSTArrayFallback(perceus_ptr::STCell<PurustSTBuf>);\n" <>
      "impl __PurustSTArrayFallback { #[inline(always)] pub fn lock(&self) -> perceus_ptr::STCellGuard<'_, PurustSTBuf> { self.0.lock() } }\n" <>
      "#[inline(always)] pub fn purust_st_array(_a: &crate::UnknownType) -> std::rc::Rc<__PurustSTArrayFallback> { std::rc::Rc::new(__PurustSTArrayFallback(perceus_ptr::STCell::new(PurustSTBuf::Unsupported))) }\n")
  else if modName == "Data_Array_ST_Partial" then
    if String.contains (Pattern "Data_Array_ST_Partial_peek_ref_now") ffiContentRaw then ""
    else if String.contains (Pattern "purust_st_array") ffiContentRaw then
      "\n#[inline] pub fn Data_Array_ST_Partial_peek_ref_now(i: i64, a: &crate::UnknownType) -> crate::UnknownType { let __i = usize::try_from(i).expect(\"Partial STArray.peek: negative index\"); Purs_Data_Array_ST::purust_st_array(a).lock().get(__i).expect(\"Partial STArray.peek: index out of bounds\") }\n" <>
      "#[inline] pub fn Data_Array_ST_Partial_peek_dict_ref_now(_d: crate::UnknownType, i: i64, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_Partial_peek_ref_now(i, a) }\n" <>
      "#[inline] pub fn Data_Array_ST_Partial_poke_ref_now(i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { let __i = usize::try_from(i).expect(\"Partial STArray.poke: negative index\"); if !Purs_Data_Array_ST::purust_st_array(a).lock().set(__i, v) { panic!(\"Partial STArray.poke: index out of bounds\"); } crate::Value::Unit }\n" <>
      "#[inline] pub fn Data_Array_ST_Partial_poke_dict_ref_now(_d: crate::UnknownType, i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_Partial_poke_ref_now(i, v, a) }\n"
    else
      "\n#[inline] pub fn Data_Array_ST_Partial_peek_ref_now(i: i64, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_Partial_peekImpl().unwrap_func2()(crate::mk_int(i), a.clone()) }\n" <>
      "#[inline] pub fn Data_Array_ST_Partial_peek_dict_ref_now(_d: crate::UnknownType, i: i64, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_Partial_peek_ref_now(i, a) }\n" <>
      "#[inline] pub fn Data_Array_ST_Partial_poke_ref_now(i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_Partial_pokeImpl().unwrap_func3()(crate::mk_int(i), v, a.clone()) }\n" <>
      "#[inline] pub fn Data_Array_ST_Partial_poke_dict_ref_now(_d: crate::UnknownType, i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_Partial_poke_ref_now(i, v, a) }\n"
  else if modName == "Effect_Exception" && not (String.contains (Pattern "purust_exception_try_fast") ffiContentRaw) then
    (if String.contains (Pattern "fn purust_exception_try(") ffiContentRaw
     then "\n#[inline] pub fn purust_exception_try_fast(action: impl FnOnce() -> crate::UnknownType) -> std::result::Result<crate::UnknownType, crate::UnknownType> { purust_exception_try(action) }\n"
     else if String.contains (Pattern "fn Effect_Exception_catchException(") ffiContentRaw
     then "\n#[inline] pub fn purust_exception_try_fast(_action: impl FnOnce() -> crate::UnknownType) -> std::result::Result<crate::UnknownType, crate::UnknownType> { unimplemented!() }\n"
     else "") <>
    (if String.contains (Pattern "fn Effect_Exception_throwException(") ffiContentRaw
     then "#[inline] pub fn Effect_Exception_throwException_now(err: crate::UnknownType) -> crate::UnknownType { Effect_Exception_throwException(err).unwrap_func1()(crate::Value::Unit) }\n"
     else "") <>
    (if String.contains (Pattern "fn Effect_Exception_catchException(") ffiContentRaw
     then "#[inline] pub fn Effect_Exception_catchException_now(h: purust_core::Func1<crate::UnknownType, crate::UnknownType>, a: crate::UnknownType) -> crate::UnknownType { Effect_Exception_catchException(h, a).unwrap_func1()(crate::Value::Unit) }\n"
     else "")
  else if modName == "Foreign_Object" && not (String.contains (Pattern "Foreign_Object_union_fast") ffiContentRaw) then
    "\n#[inline] pub fn Foreign_Object__copyST_now(v: crate::UnknownType) -> crate::UnknownType { Foreign_Object__copyST(v).unwrap_func1()(crate::Value::Unit) }\n" <>
    "#[inline] pub fn Foreign_Object_insert_fast(k: purust_core::PursString, v: crate::UnknownType, mut obj: std::rc::Rc<Object>) -> std::rc::Rc<Object> { let k = k.into_std_string(); if let Some(u) = std::rc::Rc::get_mut(&mut obj) { u.insert(k, v); return obj; } let mut f = obj.snapshot_fields(); f.insert(k, v); std::rc::Rc::new(Object::from_fields(f)) }\n" <>
    "#[inline] pub fn Foreign_Object_delete_fast(k: purust_core::PursString, mut obj: std::rc::Rc<Object>) -> std::rc::Rc<Object> { if let Some(u) = std::rc::Rc::get_mut(&mut obj) { u.remove(k.as_str()); return obj; } let mut f = obj.snapshot_fields(); f.remove(k.as_str()); std::rc::Rc::new(Object::from_fields(f)) }\n" <>
    "#[inline] pub fn Foreign_Object_lookup_opt(k: purust_core::PursString, obj: std::rc::Rc<Object>) -> std::option::Option<crate::UnknownType> { obj.get(k.as_str()) }\n" <>
    "#[inline] pub fn Foreign_Object_member_fast(k: purust_core::PursString, obj: std::rc::Rc<Object>) -> bool { obj.get(k.as_str()).is_some() }\n" <>
    "#[inline] pub fn Foreign_Object_union_fast(l: std::rc::Rc<Object>, r: std::rc::Rc<Object>) -> std::rc::Rc<Object> { std::rc::Rc::new(l.union_with(&r)) }\n" <>
    "#[inline] pub fn Foreign_Object_unionWith_fast(c: purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, l: std::rc::Rc<Object>, r: std::rc::Rc<Object>) -> std::rc::Rc<Object> { let mut f = r.snapshot_fields(); for (k, v1) in l.entries_shared() { let v = match r.get(&k) { Some(v2) => c(v1, v2), None => v1 }; f.insert_shared(k, v); } std::rc::Rc::new(Object::from_fields(f)) }\n" <>
    "#[inline] pub fn Foreign_Object_filterWithKey_fast(p: purust_core::Func2<purust_core::PursString, crate::UnknownType, bool>, obj: std::rc::Rc<Object>) -> std::rc::Rc<Object> { let ha = obj.has_array_index(); let es = obj.entries_shared(); let mut kept = Vec::with_capacity(es.len()); for (k, v) in es { if p(purust_core::PursString::from_str_slice(&k), v.clone()) { kept.push((k, v)); } } std::rc::Rc::new(Object::from_fields(purust_core::RecordFields::from_unique_shared(kept, ha))) }\n" <>
    "#[inline] pub fn Foreign_Object_filter_fast(p: purust_core::Func1<crate::UnknownType, bool>, obj: std::rc::Rc<Object>) -> std::rc::Rc<Object> { let ha = obj.has_array_index(); let es = obj.entries_shared(); let mut kept = Vec::with_capacity(es.len()); for (k, v) in es { if p(v.clone()) { kept.push((k, v)); } } std::rc::Rc::new(Object::from_fields(purust_core::RecordFields::from_unique_shared(kept, ha))) }\n" <>
    "#[inline] pub fn Foreign_Object_fold_fast(cb: purust_core::Func3<crate::UnknownType, purust_core::PursString, crate::UnknownType, crate::UnknownType>, init: crate::UnknownType, obj: std::rc::Rc<Object>) -> crate::UnknownType { let mut acc = init; for (k, v) in obj.entries_shared() { acc = cb(acc, purust_core::PursString::from_str_slice(&k), v); } acc }\n"
  else if modName == "Foreign_Object_ST" && not (String.contains (Pattern "Foreign_Object_ST_poke_now") ffiContentRaw) then
    "\n#[inline] pub fn Foreign_Object_ST_new_now() -> crate::UnknownType { Foreign_Object_ST_new().unwrap_func1()(crate::Value::Unit) }\n" <>
    "#[inline] pub fn Foreign_Object_ST_poke_now(k: purust_core::PursString, v: crate::UnknownType, o: std::rc::Rc<STObject>) -> crate::UnknownType { Foreign_Object_ST_poke(k, v, o).unwrap_func1()(crate::Value::Unit) }\n" <>
    "#[inline] pub fn Foreign_Object_ST_delete_now(k: purust_core::PursString, o: std::rc::Rc<STObject>) -> crate::UnknownType { Foreign_Object_ST_delete(k, o).unwrap_func1()(crate::Value::Unit) }\n" <>
    "#[inline] pub fn Foreign_Object_ST_peekImpl_now(j: purust_core::Func1<crate::UnknownType, crate::UnknownType>, n: crate::UnknownType, k: purust_core::PursString, o: std::rc::Rc<STObject>) -> crate::UnknownType { Foreign_Object_ST_peekImpl(j, n, k, o).unwrap_func1()(crate::Value::Unit) }\n"
  else if modName == "Record_Builder" && not (String.contains (Pattern "Record_Builder_unsafeInsert_str") ffiContentRaw) then
    "\n#[inline] pub fn Record_Builder_unsafeInsert_str(k: &'static str, v: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType { Record_Builder_unsafeInsert(purust_core::PursString::from_static(k), v, r) }\n" <>
    "#[inline] pub fn Record_Builder_unsafeDelete_str(k: &str, r: crate::UnknownType) -> crate::UnknownType { Record_Builder_unsafeDelete(purust_core::PursString::from_str_slice(k), r) }\n" <>
    "#[inline] pub fn Record_Builder_unsafeRename_str(f: &str, t: &'static str, r: crate::UnknownType) -> crate::UnknownType { Record_Builder_unsafeRename(purust_core::PursString::from_str_slice(f), purust_core::PursString::from_static(t), r) }\n" <>
    "#[inline] pub fn Record_Builder_unsafeModify_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(k: &'static str, u: F, mut r: crate::UnknownType) -> crate::UnknownType { if matches!(r, crate::Value::Thunk(_)) { r = r.resolve().clone(); } if let crate::Value::DynamicRecord(ref mut ptr) = r { if !perceus_ptr::PerceusPtr::make_mut(ptr).modify_in_place(k, u) { panic!(\"Record.Builder.unsafeModify: missing field\"); } return r; } let mut f = r.__purust_record_fields().expect(\"expected record\"); if !f.modify_in_place(k, u) { panic!(\"Record.Builder.unsafeModify: missing field\"); } crate::Value::DynamicRecord(perceus_ptr::PerceusPtr::new(f)) }\n"
  else if modName == "Record_Unsafe_Union" && not (String.contains (Pattern "Record_Unsafe_Union_merge_now") ffiContentRaw) then
    "\n#[inline] pub fn Record_Unsafe_Union_merge_now(a: crate::UnknownType, b: crate::UnknownType) -> crate::UnknownType { Record_Unsafe_Union_unsafeUnionFn().unwrap_func2()(a, b) }\n"
  else if modName == "Data_Number" && not (String.contains (Pattern "Data_Number_fromString_fast") ffiContentRaw) then
    "\n#[inline] pub fn Data_Number_fromString_fast(s: &str) -> std::option::Option<f64> { match s.parse::<f64>() { Ok(n) if n.is_finite() => std::option::Option::Some(n), _ => std::option::Option::None } }\n"
  else if modName == "Data_String_CodeUnits" then
    (if String.contains (Pattern "Data_String_CodeUnits__charAt_fast") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_String_CodeUnits__charAt_fast(index: i64, s: &str) -> std::option::Option<char> { let b = s.as_bytes(); if (index as u64) >= (b.len() as u64) { return std::option::Option::None; } let idx = index as usize; if b[..=idx].is_ascii() { return std::option::Option::Some(unsafe { *b.get_unchecked(idx) } as char); } s.chars().nth(idx) }\n") <>
    (if String.contains (Pattern "Data_String_CodeUnits__charAt_fast_ascii") ffiContentRaw then "" else
      "\n#[inline(always)] pub fn Data_String_CodeUnits__charAt_fast_ascii(index: i64, s: &str, is_ascii: bool) -> std::option::Option<char> { let b = s.as_bytes(); if is_ascii { return if (index as u64) < (b.len() as u64) { std::option::Option::Some(unsafe { *b.get_unchecked(index as usize) } as char) } else { std::option::Option::None }; } if (index as u64) >= (b.len() as u64) { return std::option::Option::None; } s.chars().nth(index as usize) }\n") <>
    (if String.contains (Pattern "Data_String_CodeUnits_countPrefix_ref") ffiContentRaw || not (String.contains (Pattern "fn Data_String_CodeUnits_countPrefix(") ffiContentRaw) then "" else
      "\n#[inline] pub fn Data_String_CodeUnits_countPrefix_ref(predicate: purust_core::Func1<char, bool>, s: &str) -> i64 { let bytes = s.as_bytes(); let mut i = 0usize; while i < bytes.len() { let b = bytes[i]; if b < 0x80 { if !predicate(b as char) { return i as i64; } i += 1; } else { return i as i64 + s[i..].chars().take_while(|c| predicate(*c)).count() as i64; } } i as i64 }\n") <>
    (if String.contains (Pattern "Data_String_CodeUnits_slice_ref_ascii") ffiContentRaw || not (String.contains (Pattern "fn Data_String_CodeUnits_slice_ref(") ffiContentRaw) then "" else
      "\n#[inline] pub fn Data_String_CodeUnits_slice_ref_ascii(begin: i64, end: i64, s: &str, is_ascii: bool) -> String { if is_ascii { let length = s.len() as i64; let start = if begin < 0 { (length + begin).max(0) } else { begin.min(length) } as usize; let stop = if end < 0 { (length + end).max(0) } else { end.min(length) } as usize; if stop <= start { return String::new(); } return s[start..stop].to_owned(); } Data_String_CodeUnits_slice_ref(begin, end, s) }\n") <>
    (if String.contains (Pattern "Data_String_CodeUnits_slice_cow_ascii") ffiContentRaw || not (String.contains (Pattern "fn Data_String_CodeUnits_slice_ref(") ffiContentRaw) then "" else
      "\n#[inline] pub fn Data_String_CodeUnits_slice_cow_ascii<'a>(begin: i64, end: i64, s: &'a str, is_ascii: bool) -> std::borrow::Cow<'a, str> { if is_ascii { let length = s.len() as i64; let start = if begin < 0 { (length + begin).max(0) } else { begin.min(length) } as usize; let stop = if end < 0 { (length + end).max(0) } else { end.min(length) } as usize; if stop <= start { return std::borrow::Cow::Borrowed(\"\"); } return std::borrow::Cow::Borrowed(&s[start..stop]); } std::borrow::Cow::Owned(Data_String_CodeUnits_slice_ref(begin, end, s)) }\n") <>
    (if String.contains (Pattern "Data_String_CodeUnits_slice_eq_ascii") ffiContentRaw || not (String.contains (Pattern "fn Data_String_CodeUnits_slice_eq(") ffiContentRaw) then "" else
      "\n#[inline] pub fn Data_String_CodeUnits_slice_eq_ascii(begin: i64, end: i64, s: &str, needle: &str, is_ascii: bool) -> bool { if is_ascii { let length = s.len() as i64; let start = if begin < 0 { (length + begin).max(0) } else { begin.min(length) } as usize; let stop = if end < 0 { (length + end).max(0) } else { end.min(length) } as usize; if stop <= start { return needle.is_empty(); } return &s[start..stop] == needle; } Data_String_CodeUnits_slice_eq(begin, end, s, needle) }\n")
  else if modName == "Data_Lazy" && String.contains (Pattern "struct Lazy") ffiContentRaw then
    (if String.contains (Pattern "Data_Lazy_force_ref") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_Lazy_force_ref(lazy: &Lazy) -> crate::UnknownType { lazy.0.force(|cb| cb(())) }\n") <>
    (if String.contains (Pattern "Data_Lazy_defer_fn") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_Lazy_defer_fn<F: Fn() -> crate::UnknownType + 'static>(callback: F) -> std::rc::Rc<Lazy> { Data_Lazy_defer(purust_core::Func1::Shared(std::rc::Rc::new(move |_u: ()| callback()))) }\n")
  else if modName == "Data_String_Regex" && String.contains (Pattern "struct Regex") ffiContentRaw then
    (if String.contains (Pattern "Data_String_Regex_test_ref") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_String_Regex_test_ref(r: &Regex, t: &str) -> bool { Data_String_Regex_test(std::rc::Rc::new(r.clone()), t.to_owned()) }\n" <>
      "#[inline] pub fn Data_String_Regex_replace_ref(r: &Regex, rep: &str, t: &str) -> String { Data_String_Regex_replace(std::rc::Rc::new(r.clone()), rep.to_owned(), t.to_owned()) }\n" <>
      "#[inline] pub fn Data_String_Regex__match_ref(j: purust_core::Func1<crate::UnknownType, std::rc::Rc<Purs_Data_Maybe::Maybe>>, n: std::rc::Rc<Purs_Data_Maybe::Maybe>, r: &Regex, t: &str) -> std::rc::Rc<Purs_Data_Maybe::Maybe> { Data_String_Regex__match(j, n, std::rc::Rc::new(r.clone()), t.to_owned()) }\n" <>
      "#[inline] pub fn Data_String_Regex__replaceBy_ref(j: purust_core::Func1<crate::UnknownType, std::rc::Rc<Purs_Data_Maybe::Maybe>>, n: std::rc::Rc<Purs_Data_Maybe::Maybe>, r: &Regex, rep: purust_core::Func2<String, crate::UnknownType, String>, t: &str) -> String { Data_String_Regex__replaceBy(j, n, std::rc::Rc::new(r.clone()), rep, t.to_owned()) }\n") <>
    (if String.contains (Pattern "Data_String_Regex_match_first_len") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_String_Regex_match_first_len(r: &Regex, t: &str) -> std::option::Option<i64> { let m = Data_String_Regex__match_ref(purust_core::Func1::Static(Purs_Data_Maybe::Data_Maybe_Just), Purs_Data_Maybe::Maybe::__purust_ctor_Nothing(), r, t); match m.as_ref() { Purs_Data_Maybe::Maybe::Just(arr) => arr.array_get_opt(0).and_then(|v| match v.unwrap_class::<Purs_Data_Maybe::Maybe>().as_ref() { Purs_Data_Maybe::Maybe::Just(s) => std::option::Option::Some(purust_core::str_cu_length(s.unwrap_string_ref())), _ => std::option::Option::None }), _ => std::option::Option::None } }\n") <>
    (if String.contains (Pattern "Data_String_Regex_match_first_str_ref") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_String_Regex_match_first_str_ref(r: &Regex, t: &str) -> std::option::Option<purust_core::PursString> { let m = Data_String_Regex__match_ref(purust_core::Func1::Static(Purs_Data_Maybe::Data_Maybe_Just), Purs_Data_Maybe::Maybe::__purust_ctor_Nothing(), r, t); match m.as_ref() { Purs_Data_Maybe::Maybe::Just(arr) => arr.array_get_opt(0).and_then(|v| match v.unwrap_class::<Purs_Data_Maybe::Maybe>().as_ref() { Purs_Data_Maybe::Maybe::Just(s) => std::option::Option::Some(s.unwrap_purs_string()), _ => std::option::Option::None }), _ => std::option::Option::None } }\n") <>
    (if String.contains (Pattern "Data_String_Regex_test_purs") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_String_Regex_test_purs(r: &Regex, t: &purust_core::PursString) -> bool { Data_String_Regex_test_ref(r, t.as_str()) }\n" <>
      "#[inline] pub fn Data_String_Regex_match_first_len_purs(r: &Regex, t: &purust_core::PursString) -> std::option::Option<i64> { Data_String_Regex_match_first_len(r, t.as_str()) }\n" <>
      "#[inline] pub fn Data_String_Regex_match_first_str_purs(r: &Regex, t: &purust_core::PursString) -> std::option::Option<purust_core::PursString> { Data_String_Regex_match_first_str_ref(r, t.as_str()) }\n") <>
    (if String.contains (Pattern "Data_String_Regex_replaceBy_slices_ref") ffiContentRaw then "" else
      "\n#[inline] pub fn Data_String_Regex_replaceBy_slices_ref<F: FnMut(&str, &[std::option::Option<&str>], &mut String)>(r: &Regex, t: &str, mut write_rep: F) -> String { let mut out = String::new(); let _ = (r, t, &mut write_rep, &mut out); unimplemented!(\"Data_String_Regex_replaceBy_slices_ref requires purust-strings FFI\") }\n")
  else ""
