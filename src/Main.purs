module Main where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, runAff_, throwError)
import Effect.Class (liftEffect)
import Effect.Console (error)
import Effect.Exception as Exception
import Effect.Ref as Ref
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import PureScript.Backend.Optimizer.App (coreFnModulesFromOutput, loadDirectives)
import PureScript.Backend.Optimizer.CoreFn (Module(..), ModuleName(..), Ident(..), Qualified(..), ExprType, Ann)
import PureScript.Backend.Optimizer.FfiSupport (findFfiFile)
import PureScript.Backend.Optimizer.Semantics (EvalRef(..), InlineAccessor(..), InlineDirective(..), insertDirective)
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)
import Purust.ASTCollector as Purust.ASTCollector
import Purust.Build (buildModulesInScope, buildConcurrency)
import Purust.CLI (collectOptionValues, firstOptionValue, firstOptionValueOf, usageText)
import Purust.ClassFields (superclassFields)
import Purust.CodeGen (codegenModuleWithOptions, computeModuleStrBorrowFns, fieldRenames, sanitizeIdent, extractAllArgTypes, extractFinalRetType, codegenExprTypeWithValueEnums)
import Purust.DataLayout (opaqueEmptyTypesForModules, opaqueForeignTypeKey, opaqueTypeSynonymsForSource, foreignHandleKey, valueEnumsForModules)
import Purust.DecoderSchemas (decoderSchemaDirectives)
import Purust.Emission (withEmitter)
import Purust.FfiCargo (loadFfiCargo)
import Purust.ForeignTypes (foreignTypeForwards, foreignUnboundTypes)
import Purust.Frontend.Compile (runMuFrontend)
import Purust.Frontend.MuHost as MuHost
import Purust.Frontend.Watch as Watch
import Purust.Host.Cargo as Cargo
import Purust.IdiomaticFfi (adaptFfi)
import Purust.Metrics as Metrics
import Purust.ModuleMetadata (buildGlobalArities, buildGlobalClassFields, buildGlobalUncurriedFns, chooseRecordShapes)
import Purust.ModuleValues (eligibleValues)
import Purust.Monomorphization (buildGlobalTypes, monomorphizeLocalConstrained, monomorphizeModules)
import Purust.Threading (rustModules)
import Purust.Version (purustVersion)
import Purust.Workspace (GeneratedModule, emitWorkspace)

foreign import cliArgs :: Effect (Array String)
foreign import exitFailure :: Effect Unit

main :: Effect Unit
main = do
  args <- cliArgs
  if Array.elem "--help" args || Array.elem "-h" args then
    MuHost.printLine (usageText purustVersion)
  else if Array.elem "--version" args || Array.elem "-V" args || Array.elem "-v" args then
    MuHost.printLine ("purust " <> purustVersion)
  else case Array.uncons args of
    Just { head: "init", tail } ->
      runInit tail
    _ ->
      runAff_ onComplete $ runCli args
  where
  onComplete = case _ of
    Right _ -> pure unit
    Left err -> do
      error ("[purust] error: " <> Exception.message err)
      exitFailure

runCli :: Array String -> Aff Unit
runCli args = do
  let devFlag = Array.elem "--dev" args
  let releaseFlag = Array.elem "--release" args
  when (devFlag && releaseFlag) $
    throwError (Exception.error "--dev and --release cannot be used together")

  let quietFlag = Array.elem "--quiet" args || Array.elem "-q" args
  let verboseFlag = Array.elem "--verbose" args
  when (quietFlag && verboseFlag) $
    throwError (Exception.error "--quiet and --verbose cannot be used together")

  envQuiet <- liftEffect $ Process.lookupEnv "PURUST_QUIET"
  envVerbose <- liftEffect $ Process.lookupEnv "PURUST_VERBOSE"
  let quiet = quietFlag || (not verboseFlag && envQuiet == Just "1")
  let verbose = verboseFlag || (not quietFlag && envVerbose == Just "1")
  liftEffect $ Metrics.setVerbosity quiet verbose

  rewriteLimit <- case firstOptionValue "--rewrite-limit" args of
    Nothing -> pure 10000
    Just raw -> case parsePositiveInt raw of
      Just n -> pure n
      Nothing -> throwError (Exception.error ("--rewrite-limit must be a positive integer, got: " <> raw))

  let watchMode = Array.elem "--watch" args
  let sources = collectOptionValues "--sources" args
  let watchMainArg = firstOptionValue "--main" args
  let explicitSpagoTest = Array.elem "--spago-test" args
  let spagoTest = explicitSpagoTest || (case watchMainArg of
        Just m -> m == "Test" || String.indexOf (Pattern "Test.") m == Just 0
        Nothing -> false)
  let explicitSpago = Array.elem "--spago" args || explicitSpagoTest
  let spagoPackage = firstOptionValue "--spago-package" args
  let ffiDir = case firstOptionValueOf [ "--ffi-dir", "--ffi" ] args of
        Just d -> Just d
        Nothing -> Just "../"

  if watchMode then
    Watch.run
      { spagoMode: explicitSpago || Array.null sources
      , spagoTest
      , spagoPackage
      , sources
      , ffiDirectory: ffiDir
      }
      (Metrics.measure "backend total" \_ -> runMain args devFlag quiet rewriteLimit)
  else
    Metrics.measure "backend total" \_ -> runMain args devFlag quiet rewriteLimit

runMain :: Array String -> Boolean -> Boolean -> Int -> Aff Unit
runMain args devMode quiet rewriteLimit = do
  let threaded = Array.elem "--threaded" args
  let monomorphize = not devMode && Array.elem "--monomorphize" args
  let tracePhases = Array.elem "--trace-phases" args
  let jsonSchemas = not (Array.elem "--no-json-schemas" args)
  let ffiDir = case firstOptionValueOf [ "--ffi-dir", "--ffi" ] args of
        Just d -> Just d
        Nothing -> Just "../"
  let explicitMainArg = firstOptionValue "--main" args
  let explicitMain = isJust explicitMainArg
  let mainModule = fromMaybe "Main" explicitMainArg
  let jsonErrors = Array.elem "--json-errors" args
  let logProgress msg = unless (quiet || jsonErrors) $ Metrics.logSummary msg
  liftEffect $ logProgress ("[purust] compiling " <> mainModule <> (if devMode then " [dev]" else ""))

  let sourceDir = case firstOptionValue "--output" args of
        Just d -> d
        Nothing -> fromMaybe "output" (firstOptionValue "--source" args)
  let outDir = fromMaybe (sourceDir <> "/purust_output") (firstOptionValue "--out" args)
  let buildBinary = case firstOptionValueOf [ "-o", "--bin" ] args of
        Just p -> Just p
        Nothing -> if Array.elem "--build" args then Just (sourceDir <> "/app") else Nothing
  let sources = collectOptionValues "--sources" args
  let explicitSpagoTest = Array.elem "--spago-test" args
  let spagoTest = explicitSpagoTest || (explicitMain && (mainModule == "Test" || String.indexOf (Pattern "Test.") mainModule == Just 0))
  let explicitSpago = Array.elem "--spago" args || explicitSpagoTest
  let fromCorefn = Array.elem "--from-corefn" args
  let spagoPackage = firstOptionValue "--spago-package" args
  let emitTcorefn = Array.elem "--emit-tcorefn" args
  let forceBuild = Array.elem "--force" args
  let strictWarnings = Array.elem "--strict" args
  let censorCodes =
        Array.concatMap
          (\v -> Array.filter (_ /= "") (map String.trim (String.split (Pattern ",") v)))
          (collectOptionValues "--censor-codes" args)
  noPruneEnv <- liftEffect $ Process.lookupEnv "PURUST_NO_PRUNE"
  let pruneToMain = explicitMain && noPruneEnv /= Just "1"

  useMu <- liftEffect $
    if explicitSpago || not (Array.null sources) then pure true
    else if fromCorefn then pure false
    else do
      hasYaml <- MuHost.fileExists "spago.yaml"
      if not hasYaml then pure false
      else do
        hasCorefn <- MuHost.hasCorefnOutput sourceDir
        pure (not hasCorefn)

  loadedModules <-
    if useMu then Metrics.measureVerbose "mu frontend" \_ -> do
      let spagoMode = explicitSpago || Array.null sources
      res <- runMuFrontend
        { workspaceDir: "."
        , spagoMode
        , spagoTest
        , spagoPackage
        , sources
        , outputDir: sourceDir
        , emitTcorefn
        , forceBuild
        , jsonErrors
        , censorCodes
        , strictWarnings
        , mainModule: if explicitMain then Just mainModule else Nothing
        , pruneToMain
        , quiet: quiet || jsonErrors
        }
      pure res.modules
    else do
      dirExists <- liftEffect $ FS.exists sourceDir
      when (not dirExists) $
        throwError (Exception.error
          ("no spago.yaml, --sources, or prebuilt '" <> sourceDir <> "/' directory found. Run 'purust init' to create a starter project or 'purust --help' for usage."))
      Metrics.measureVerbose "load TAST + sort" \_ -> coreFnModulesFromOutput sourceDir

  let finalModules = if monomorphize
        then monomorphizeModules (buildGlobalTypes (Array.fromFoldable loadedModules)) loadedModules
        else if not devMode
          then monomorphizeLocalConstrained (buildGlobalTypes (Array.fromFoldable loadedModules)) loadedModules
          else loadedModules

  -- Field spellings are resolved once for the whole compilation: record rows
  -- and class dictionaries must agree everywhere, including purust_core.
  let shapeOccurrences = Array.concatMap (\mod -> Purust.ASTCollector.collectRecordShapesModule mod)
        (List.toUnfoldable finalModules :: Array (Module Ann))
  -- Class dictionaries are records too: their label sets need native carriers
  -- so a dynamically typed dictionary can be boxed, read and unboxed.
  let classShapeOccurrences = Array.concatMap (\(Module mod) -> Array.concatMap (\classDecl ->
        let labels = map (\(Tuple n _) -> n) (Array.concat [ superclassFields classDecl, classDecl.methods ])
        in if Array.null labels then [] else [ { literal: false, shape: String.joinWith "," labels } ])
        mod.classDecls) (List.toUnfoldable finalModules :: Array (Module Ann))
  let allShapes = chooseRecordShapes (shapeOccurrences <> classShapeOccurrences)
  let shapeLabels = Set.fromFoldable (Array.filter (not <<< String.null)
        (Array.concatMap (\shape -> String.split (Pattern ",") shape) allShapes))
  let classLabels = foldl (\acc (Module mod) -> foldl (\a classDecl ->
        Set.union a (Set.fromFoldable (map (\(Tuple n _) -> n)
          (Array.concat [ superclassFields classDecl, classDecl.methods ])))) acc mod.classDecls) Set.empty finalModules
  let fieldRenameMap = fieldRenames (Set.union shapeLabels classLabels)
  let knownRecordShapes = Set.fromFoldable $ map (\shape ->
        String.joinWith "," (Array.nub (Array.sortBy compare (Array.filter (not <<< String.null) (String.split (Pattern ",") shape))))
      ) allShapes

  prepared <- Metrics.measureVerbose "prepare" \_ -> do
    let globalArities = buildGlobalArities finalModules
    let globalClassFields = buildGlobalClassFields finalModules

    -- A foreign import data type with no native Rust declaration carries
    -- arbitrary coerced values (freeap's Val). Its layout is the boxed runtime
    -- Value, so generated code must not wrap or downcast it. The declaration
    -- scan needs only the module source and its FFI file, so it runs before
    -- code generation and joins the shared layout-fact set.
    let
      readModuleInputs (Module m) = do
        let dotted = unwrap m.name
        sourceExists <- FS.exists m.path
        source <- if sourceExists then FS.readTextFile UTF8 m.path else pure ""
        ffiPathMb <- if needsForeignFile m.foreign source
          then findFfiFile ".rs" [] ffiDir dotted (Just m.path)
          else pure Nothing
        ffiContent <- case ffiPathMb of
          Just ffiPath -> do
            exists <- FS.exists ffiPath
            if exists then FS.readTextFile UTF8 ffiPath else pure ""
          Nothing -> pure ""
        pure $ Tuple dotted { source, ffiPath: ffiPathMb, ffiContent }
    inputs <- liftEffect $ traverse readModuleInputs (List.toUnfoldable finalModules :: Array (Module Ann))
    let moduleInputs = Map.fromFoldable inputs
    let opaqueForeignTypes = Set.fromFoldable $ Array.concatMap
          (\(Tuple dotted input) ->
            let modName = String.replaceAll (Pattern ".") (Replacement "_") dotted
            in map (opaqueForeignTypeKey modName) (foreignUnboundTypes input.source input.ffiContent))
          inputs
    let definedTypesByMod = Map.fromFoldable $ map (\(Module m) ->
          Tuple (unwrap m.name) (Set.fromFoldable (map _.name m.dataDecls <> map _.name m.classDecls))
        ) (List.toUnfoldable finalModules :: Array (Module Ann))
    let opaqueTypeSynonyms = Set.fromFoldable $ Array.concatMap
          (\(Tuple dotted input) ->
            let modName = String.replaceAll (Pattern ".") (Replacement "_") dotted
                defined = fromMaybe Set.empty (Map.lookup dotted definedTypesByMod)
            in Array.fromFoldable (opaqueTypeSynonymsForSource modName defined input.source))
          inputs
    let globalValueEnums = Set.unions
          [ valueEnumsForModules finalModules
          , opaqueForeignTypes
          , opaqueTypeSynonyms
          , Set.fromFoldable $ Array.concatMap
              (\(Tuple dotted input) -> map (foreignHandleKey dotted) (foreignUnboundTypes input.source ""))
              inputs
          , opaqueEmptyTypesForModules finalModules
          ]

    defaultDirectives <- loadDirectives
    let preserveMonadRec current (Tuple mn nm) =
          let ref = EvalExtern (Qualified (Just (ModuleName mn)) (Ident nm))
          in case Map.lookup ref current >>= Map.lookup InlineRef of
            Just _ -> current
            Nothing -> insertDirective ref InlineRef InlineNever current
    let tailRecDirectives = Array.foldl preserveMonadRec defaultDirectives
          [ Tuple "Control.Monad.Rec.Class" "monadRecEffect"
          , Tuple "Control.Monad.ST.Internal" "monadRecST"
          , Tuple "Control.Monad.Rec.Class" "monadRecEither"
          , Tuple "Control.Monad.Rec.Class" "monadRecMaybe"
          , Tuple "Data.Traversable" "traversableArray"
          , Tuple "Data.TraversableWithIndex" "traversableWithIndexArray"
          , Tuple "Data.Maybe" "applicativeMaybe"
          , Tuple "Data.Either" "applicativeEither"
          , Tuple "Effect" "applicativeEffect"
          , Tuple "Data.Foldable" "foldM"
          , Tuple "Data.FoldableWithIndex" "foldableWithIndexArray"
          , Tuple "Data.Enum" "enumFromTo"
          , Tuple "Data.Array" "unzip"
          , Tuple "Data.Array" "sort"
          , Tuple "Data.Array" "sortBy"
          , Tuple "Data.Array" "sortWith"
          , Tuple "Data.Array.ST" "sort"
          , Tuple "Data.Array.ST" "sortBy"
          , Tuple "Data.Array.ST" "sortWith"
          , Tuple "Data.Map.Internal" "lookup"
          , Tuple "Data.Map.Internal" "member"
          , Tuple "Data.Map.Internal" "insert"
          , Tuple "Data.Map.Internal" "insertWith"
          , Tuple "Data.Map.Internal" "delete"
          , Tuple "Data.Map.Internal" "alter"
          , Tuple "Data.Map.Internal" "union"
          , Tuple "Data.Map.Internal" "unionWith"
          , Tuple "Data.Map.Internal" "intersection"
          , Tuple "Data.Map.Internal" "intersectionWith"
          , Tuple "Data.Map.Internal" "difference"
          , Tuple "Data.Map.Internal" "filterWithKey"
          , Tuple "Data.Map.Internal" "fromFoldable"
          , Tuple "Data.Map.Internal" "fromFoldableWith"
          , Tuple "Data.Map.Internal" "toUnfoldable"
          , Tuple "Data.Map.Internal" "toUnfoldableUnordered"
          , Tuple "Data.Map.Internal" "eqMap"
          , Tuple "Data.Set" "fromFoldable"
          , Tuple "Data.List" "length"
          , Tuple "Data.List" "reverse"
          , Tuple "Data.List" "filter"
          , Tuple "Data.List" "sortBy"
          , Tuple "Data.List" "groupBy"
          , Tuple "Data.List" "zipWith"
          ]
    let directives = decoderSchemaDirectives jsonSchemas globalArities tailRecDirectives

    let globalUncurriedFns = buildGlobalUncurriedFns finalModules
    modulesRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String GeneratedModule)
    extraShapesRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String (Array Purust.ASTCollector.ShapeOccurrence))
    strBorrowFnsRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String (Set.Set Int))
    pure { globalArities, globalClassFields, globalValueEnums, globalUncurriedFns, directives, modulesRef, extraShapesRef, strBorrowFnsRef, moduleInputs }

  let { globalArities, globalClassFields, globalValueEnums, globalUncurriedFns, directives, modulesRef, extraShapesRef, strBorrowFnsRef, moduleInputs } = prepared

  Metrics.measureVerbose "optimize + generate" \_ -> do
    let
      generate { coreFnMod: Module coreFnMod, backendMod, externalStrBorrowFns } = do
        let modNameStr = unwrap backendMod.name
        input <- case Map.lookup (unwrap coreFnMod.name) moduleInputs of
          Just value -> pure value
          Nothing -> liftEffect $ Exception.throw ("Missing prepared module inputs: " <> unwrap coreFnMod.name)
        when tracePhases $ liftEffect $ logProgress ("[purust] codegen " <> modNameStr)
        let rsFile = codegenModuleWithOptions { threaded, moduleValues: eligibleValues (Module coreFnMod), moduleExports: Set.fromFoldable coreFnMod.exports, fieldRenames: fieldRenameMap, knownRecordShapes, jsonSchemas, jsonLayouts: not (Array.elem "--no-json-layouts" args), jsonArrays: not (Array.elem "--no-json-arrays" args), uncurriedFns: globalUncurriedFns, externalStrBorrowFns } globalValueEnums globalArities globalClassFields (Module coreFnMod) backendMod

        liftEffect do
          when tracePhases $ logProgress ("[purust] generated " <> modNameStr)
          let foreignArr = coreFnMod.foreign
          let modName = String.replaceAll (Pattern ".") (Replacement "_") (unwrap coreFnMod.name)
          let modPrefix = modName <> "_"

          let source = input.source
          let ffiPathMb = input.ffiPath
          cargo <- case ffiPathMb of
            Just ffiPath -> loadFfiCargo ffiPath
            Nothing -> pure ""
          let
            genFallback name ty =
              let argTypes = extractAllArgTypes ty
                  parameters = Array.mapWithIndex (\i argTy -> "mut a" <> show i <> ": " <> codegenExprTypeWithValueEnums globalValueEnums modName true argTy) argTypes
                  retTyStr = codegenExprTypeWithValueEnums globalValueEnums modName true (extractFinalRetType ty)
                  defaultRet = case retTyStr of
                        "i64" -> "0"
                        "f64" -> "0.0"
                        "bool" -> "false"
                        "char" -> "'\\0'"
                        "String" -> "String::new()"
                        _ -> "unimplemented!()"
              in "pub fn " <> modPrefix <> sanitizeIdent (unwrap name) <> "(" <> String.joinWith ", " parameters <> ") -> " <> retTyStr <> " { " <> defaultRet <> " }\n"

          ffiContentRaw <- case ffiPathMb of
            Just _ -> do
              let adapted = adaptFfi
                    { modName
                    , modPrefix
                    , threaded
                    , valueEnums: globalValueEnums
                    , fieldRenames: fieldRenameMap
                    , knownRecordShapes
                    , foreignDataNames: foreignUnboundTypes source ""
                    }
                    foreignArr
                    input.ffiContent
              let content = adapted.code
              let missingStubs = Array.foldMap (\tup -> case tup of
                    Tuple name (Just ty) ->
                      if Set.member (unwrap name) adapted.handledForeigns
                        || String.contains (Pattern ("fn " <> modPrefix <> sanitizeIdent (unwrap name))) content then
                        ""
                      else
                        genFallback name ty
                    Tuple _ Nothing -> ""
                  ) (Map.toUnfoldable foreignArr)
              pure $ content <> "\n\n" <> missingStubs
            Nothing -> pure $ Array.foldMap (\tup -> case tup of
                Tuple name (Just ty) -> genFallback name ty
                Tuple _ Nothing -> ""
              ) (Map.toUnfoldable foreignArr)
          let
            nowHelpers =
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
                  "#[inline] pub fn Effect_Ref_modify__cell_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, c: &__PurustRefFallback) -> crate::UnknownType { Effect_Ref_modify__inline(f, c.0.clone()) }\n")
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
                  "#[inline] pub fn Control_Monad_ST_Internal_modify__cell_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(f: F, c: &__PurustSTRefFallback) -> crate::UnknownType { Control_Monad_ST_Internal_modify__inline(f, c.0.clone()) }\n")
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
                (if String.contains (Pattern "Data_Array_ST_poke_ref_now") ffiContentRaw then "" else
                  "\n#[inline] pub fn Data_Array_ST_poke_ref_now(i: i64, v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_poke_now(i, v, a.clone()) }\n" <>
                  "#[inline] pub fn Data_Array_ST_push_ref_now(v: crate::UnknownType, a: &crate::UnknownType) -> crate::UnknownType { Data_Array_ST_push_now(v, a.clone()) }\n" <>
                  "#[inline] pub fn Data_Array_ST_sort_ints_asc_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_sort_by_inline(|l, r| l.unwrap_int().cmp(&r.unwrap_int()), a) }\n" <>
                  "#[inline] pub fn Data_Array_ST_sort_ints_desc_now(a: crate::UnknownType) -> crate::UnknownType { Data_Array_ST_sort_by_inline(|l, r| r.unwrap_int().cmp(&l.unwrap_int()), a) }\n") <>
                (if String.contains (Pattern "Data_Array_ST_sort_by_inline") ffiContentRaw then ""
                 else if String.contains (Pattern "fn purust_st_array") ffiContentRaw then
                  "\n#[inline] pub fn Data_Array_ST_sort_by_inline<F: FnMut(&crate::UnknownType, &crate::UnknownType) -> std::cmp::Ordering>(mut cmp: F, a: crate::UnknownType) -> crate::UnknownType { let cell = purust_st_array(&a); { let mut values = cell.lock(); std::rc::Rc::make_mut(&mut values).sort_by(|l, r| cmp(l, r)); } a }\n" <>
                  "#[inline] pub fn Data_Array_ST_sort_with_inline<K, KF: FnMut(&crate::UnknownType) -> K, CF: FnMut(&K, &K) -> std::cmp::Ordering>(mut key_fn: KF, mut cmp: CF, a: crate::UnknownType) -> crate::UnknownType { let cell = purust_st_array(&a); { let mut values = cell.lock(); let slice = values.as_slice(); let len = slice.len(); let mut pairs: Vec<(K, usize)> = Vec::with_capacity(len); for (i, el) in slice.iter().enumerate() { pairs.push((key_fn(el), i)); } pairs.sort_unstable_by(|x, y| cmp(&x.0, &y.0).then_with(|| x.1.cmp(&y.1))); let mut out = Vec::with_capacity(len); for (_, i) in pairs { out.push(slice[i].clone()); } *values = std::rc::Rc::new(out); } a }\n"
                 else
                  "\n#[inline] pub fn Data_Array_ST_sort_by_inline<F: FnMut(&crate::UnknownType, &crate::UnknownType) -> std::cmp::Ordering>(mut cmp: F, a: crate::UnknownType) -> crate::UnknownType { let mut v = Data_Array_ST_freeze_now(a.clone()).unwrap_array().as_ref().clone(); v.sort_by(|l, r| cmp(l, r)); let len = v.len() as i64; drop(Data_Array_ST_splice_now(0, len, crate::mk_array(v), a.clone())); a }\n" <>
                  "#[inline] pub fn Data_Array_ST_sort_with_inline<K, KF: FnMut(&crate::UnknownType) -> K, CF: FnMut(&K, &K) -> std::cmp::Ordering>(mut key_fn: KF, mut cmp: CF, a: crate::UnknownType) -> crate::UnknownType { let v = Data_Array_ST_freeze_now(a.clone()).unwrap_array(); let len = v.len(); let mut pairs: Vec<(K, usize)> = Vec::with_capacity(len); for (i, el) in v.iter().enumerate() { pairs.push((key_fn(el), i)); } pairs.sort_unstable_by(|x, y| cmp(&x.0, &y.0).then_with(|| x.1.cmp(&y.1))); let mut out = Vec::with_capacity(len); for (_, i) in pairs { out.push(v[i].clone()); } drop(Data_Array_ST_splice_now(0, len as i64, crate::mk_array(out), a.clone())); a }\n")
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
                "#[inline] pub fn Foreign_Object_insert_fast(k: String, v: crate::UnknownType, mut obj: std::rc::Rc<Object>) -> std::rc::Rc<Object> { if let Some(u) = std::rc::Rc::get_mut(&mut obj) { u.insert(k, v); return obj; } let mut f = obj.snapshot_fields(); f.insert(k, v); std::rc::Rc::new(Object::from_fields(f)) }\n" <>
                "#[inline] pub fn Foreign_Object_delete_fast(k: String, mut obj: std::rc::Rc<Object>) -> std::rc::Rc<Object> { if let Some(u) = std::rc::Rc::get_mut(&mut obj) { u.remove(&k); return obj; } let mut f = obj.snapshot_fields(); f.remove(&k); std::rc::Rc::new(Object::from_fields(f)) }\n" <>
                "#[inline] pub fn Foreign_Object_lookup_opt(k: String, obj: std::rc::Rc<Object>) -> std::option::Option<crate::UnknownType> { obj.get(&k) }\n" <>
                "#[inline] pub fn Foreign_Object_member_fast(k: String, obj: std::rc::Rc<Object>) -> bool { obj.get(&k).is_some() }\n" <>
                "#[inline] pub fn Foreign_Object_union_fast(l: std::rc::Rc<Object>, r: std::rc::Rc<Object>) -> std::rc::Rc<Object> { std::rc::Rc::new(l.union_with(&r)) }\n" <>
                "#[inline] pub fn Foreign_Object_unionWith_fast(c: purust_core::Func2<crate::UnknownType, crate::UnknownType, crate::UnknownType>, l: std::rc::Rc<Object>, r: std::rc::Rc<Object>) -> std::rc::Rc<Object> { let mut f = r.snapshot_fields(); for (k, v1) in l.entries_shared() { let v = match r.get(&k) { Some(v2) => c(v1, v2), None => v1 }; f.insert_shared(k, v); } std::rc::Rc::new(Object::from_fields(f)) }\n" <>
                "#[inline] pub fn Foreign_Object_filterWithKey_fast(p: purust_core::Func2<String, crate::UnknownType, bool>, obj: std::rc::Rc<Object>) -> std::rc::Rc<Object> { let ha = obj.has_array_index(); let es = obj.entries_shared(); let mut kept = Vec::with_capacity(es.len()); for (k, v) in es { if p(k.to_string(), v.clone()) { kept.push((k, v)); } } std::rc::Rc::new(Object::from_fields(purust_core::RecordFields::from_unique_shared(kept, ha))) }\n" <>
                "#[inline] pub fn Foreign_Object_filter_fast(p: purust_core::Func1<crate::UnknownType, bool>, obj: std::rc::Rc<Object>) -> std::rc::Rc<Object> { let ha = obj.has_array_index(); let es = obj.entries_shared(); let mut kept = Vec::with_capacity(es.len()); for (k, v) in es { if p(v.clone()) { kept.push((k, v)); } } std::rc::Rc::new(Object::from_fields(purust_core::RecordFields::from_unique_shared(kept, ha))) }\n" <>
                "#[inline] pub fn Foreign_Object_fold_fast(cb: purust_core::Func3<crate::UnknownType, String, crate::UnknownType, crate::UnknownType>, init: crate::UnknownType, obj: std::rc::Rc<Object>) -> crate::UnknownType { let mut acc = init; for (k, v) in obj.entries_shared() { acc = cb(acc, k.to_string(), v); } acc }\n"
              else if modName == "Foreign_Object_ST" && not (String.contains (Pattern "Foreign_Object_ST_poke_now") ffiContentRaw) then
                "\n#[inline] pub fn Foreign_Object_ST_new_now() -> crate::UnknownType { Foreign_Object_ST_new().unwrap_func1()(crate::Value::Unit) }\n" <>
                "#[inline] pub fn Foreign_Object_ST_poke_now(k: String, v: crate::UnknownType, o: std::rc::Rc<STObject>) -> crate::UnknownType { Foreign_Object_ST_poke(k, v, o).unwrap_func1()(crate::Value::Unit) }\n" <>
                "#[inline] pub fn Foreign_Object_ST_delete_now(k: String, o: std::rc::Rc<STObject>) -> crate::UnknownType { Foreign_Object_ST_delete(k, o).unwrap_func1()(crate::Value::Unit) }\n" <>
                "#[inline] pub fn Foreign_Object_ST_peekImpl_now(j: purust_core::Func1<crate::UnknownType, crate::UnknownType>, n: crate::UnknownType, k: String, o: std::rc::Rc<STObject>) -> crate::UnknownType { Foreign_Object_ST_peekImpl(j, n, k, o).unwrap_func1()(crate::Value::Unit) }\n"
              else if modName == "Record_Builder" && not (String.contains (Pattern "Record_Builder_unsafeInsert_str") ffiContentRaw) then
                "\n#[inline] pub fn Record_Builder_unsafeInsert_str(k: &'static str, v: crate::UnknownType, r: crate::UnknownType) -> crate::UnknownType { Record_Builder_unsafeInsert(k.to_owned(), v, r) }\n" <>
                "#[inline] pub fn Record_Builder_unsafeDelete_str(k: &str, r: crate::UnknownType) -> crate::UnknownType { Record_Builder_unsafeDelete(k.to_owned(), r) }\n" <>
                "#[inline] pub fn Record_Builder_unsafeRename_str(f: &str, t: &'static str, r: crate::UnknownType) -> crate::UnknownType { Record_Builder_unsafeRename(f.to_owned(), t.to_owned(), r) }\n" <>
                "#[inline] pub fn Record_Builder_unsafeModify_inline<F: FnOnce(crate::UnknownType) -> crate::UnknownType>(k: &'static str, u: F, mut r: crate::UnknownType) -> crate::UnknownType { if matches!(r, crate::Value::Thunk(_)) { r = r.resolve().clone(); } if let crate::Value::DynamicRecord(ref mut ptr) = r { if !perceus_ptr::PerceusPtr::make_mut(ptr).modify_in_place(k, u) { panic!(\"Record.Builder.unsafeModify: missing field\"); } return r; } let mut f = r.__purust_record_fields().expect(\"expected record\"); if !f.modify_in_place(k, u) { panic!(\"Record.Builder.unsafeModify: missing field\"); } crate::Value::DynamicRecord(perceus_ptr::PerceusPtr::new(f)) }\n"
              else if modName == "Record_Unsafe_Union" && not (String.contains (Pattern "Record_Unsafe_Union_merge_now") ffiContentRaw) then
                "\n#[inline] pub fn Record_Unsafe_Union_merge_now(a: crate::UnknownType, b: crate::UnknownType) -> crate::UnknownType { Record_Unsafe_Union_unsafeUnionFn().unwrap_func2()(a, b) }\n"
              else if modName == "Data_Number" && not (String.contains (Pattern "Data_Number_fromString_fast") ffiContentRaw) then
                "\n#[inline] pub fn Data_Number_fromString_fast(s: &str) -> std::option::Option<f64> { match s.parse::<f64>() { Ok(n) if n.is_finite() => std::option::Option::Some(n), _ => std::option::Option::None } }\n"
              else if modName == "Data_String_CodeUnits" then
                (if String.contains (Pattern "Data_String_CodeUnits__charAt_fast") ffiContentRaw then "" else
                  "\n#[inline] pub fn Data_String_CodeUnits__charAt_fast(index: i64, s: &str) -> std::option::Option<char> { if index < 0 { return std::option::Option::None; } let idx = index as usize; let b = s.as_bytes(); if idx >= b.len() { return std::option::Option::None; } if b[..=idx].is_ascii() { return std::option::Option::Some(b[idx] as char); } s.chars().nth(idx) }\n") <>
                (if String.contains (Pattern "Data_String_CodeUnits__charAt_fast_ascii") ffiContentRaw then "" else
                  "\n#[inline(always)] pub fn Data_String_CodeUnits__charAt_fast_ascii(index: i64, s: &str, is_ascii: bool) -> std::option::Option<char> { if index < 0 { return std::option::Option::None; } let idx = index as usize; let b = s.as_bytes(); if idx >= b.len() { return std::option::Option::None; } if is_ascii { return std::option::Option::Some(b[idx] as char); } s.chars().nth(idx) }\n") <>
                (if String.contains (Pattern "Data_String_CodeUnits_countPrefix_ref") ffiContentRaw || not (String.contains (Pattern "fn Data_String_CodeUnits_countPrefix(") ffiContentRaw) then "" else
                  "\n#[inline] pub fn Data_String_CodeUnits_countPrefix_ref(predicate: purust_core::Func1<char, bool>, s: &str) -> i64 { let bytes = s.as_bytes(); let mut i = 0usize; while i < bytes.len() { let b = bytes[i]; if b < 0x80 { if !predicate(b as char) { return i as i64; } i += 1; } else { return i as i64 + s[i..].chars().take_while(|c| predicate(*c)).count() as i64; } } i as i64 }\n") <>
                (if String.contains (Pattern "Data_String_CodeUnits_slice_ref_ascii") ffiContentRaw || not (String.contains (Pattern "fn Data_String_CodeUnits_slice_ref(") ffiContentRaw) then "" else
                  "\n#[inline] pub fn Data_String_CodeUnits_slice_ref_ascii(begin: i64, end: i64, s: &str, is_ascii: bool) -> String { if is_ascii { let length = s.len() as i64; let start = if begin < 0 { (length + begin).max(0) } else { begin.min(length) } as usize; let stop = if end < 0 { (length + end).max(0) } else { end.min(length) } as usize; if stop <= start { return String::new(); } return s[start..stop].to_owned(); } Data_String_CodeUnits_slice_ref(begin, end, s) }\n") <>
                (if String.contains (Pattern "Data_String_CodeUnits_slice_eq_ascii") ffiContentRaw || not (String.contains (Pattern "fn Data_String_CodeUnits_slice_eq(") ffiContentRaw) then "" else
                  "\n#[inline] pub fn Data_String_CodeUnits_slice_eq_ascii(begin: i64, end: i64, s: &str, needle: &str, is_ascii: bool) -> bool { if is_ascii { let length = s.len() as i64; let start = if begin < 0 { (length + begin).max(0) } else { begin.min(length) } as usize; let stop = if end < 0 { (length + end).max(0) } else { end.min(length) } as usize; if stop <= start { return needle.is_empty(); } return &s[start..stop] == needle; } Data_String_CodeUnits_slice_eq(begin, end, s, needle) }\n")
              else if modName == "Data_Lazy" && not (String.contains (Pattern "Data_Lazy_force_ref") ffiContentRaw) && String.contains (Pattern "struct Lazy") ffiContentRaw then
                "\n#[inline] pub fn Data_Lazy_force_ref(lazy: &Lazy) -> crate::UnknownType { lazy.0.force(|cb| cb(())) }\n"
              else if modName == "Data_String_Regex" && String.contains (Pattern "struct Regex") ffiContentRaw then
                (if String.contains (Pattern "Data_String_Regex_test_ref") ffiContentRaw then "" else
                  "\n#[inline] pub fn Data_String_Regex_test_ref(r: &Regex, t: &str) -> bool { Data_String_Regex_test(std::rc::Rc::new(r.clone()), t.to_owned()) }\n" <>
                  "#[inline] pub fn Data_String_Regex_replace_ref(r: &Regex, rep: &str, t: &str) -> String { Data_String_Regex_replace(std::rc::Rc::new(r.clone()), rep.to_owned(), t.to_owned()) }\n" <>
                  "#[inline] pub fn Data_String_Regex__match_ref(j: purust_core::Func1<crate::UnknownType, std::rc::Rc<Purs_Data_Maybe::Maybe>>, n: std::rc::Rc<Purs_Data_Maybe::Maybe>, r: &Regex, t: &str) -> std::rc::Rc<Purs_Data_Maybe::Maybe> { Data_String_Regex__match(j, n, std::rc::Rc::new(r.clone()), t.to_owned()) }\n" <>
                  "#[inline] pub fn Data_String_Regex__replaceBy_ref(j: purust_core::Func1<crate::UnknownType, std::rc::Rc<Purs_Data_Maybe::Maybe>>, n: std::rc::Rc<Purs_Data_Maybe::Maybe>, r: &Regex, rep: purust_core::Func2<String, crate::UnknownType, String>, t: &str) -> String { Data_String_Regex__replaceBy(j, n, std::rc::Rc::new(r.clone()), rep, t.to_owned()) }\n") <>
                (if String.contains (Pattern "Data_String_Regex_match_first_len") ffiContentRaw then "" else
                  "\n#[inline] pub fn Data_String_Regex_match_first_len(r: &Regex, t: &str) -> std::option::Option<i64> { let m = Data_String_Regex__match_ref(purust_core::Func1::Static(Purs_Data_Maybe::Data_Maybe_Just), std::rc::Rc::new(Purs_Data_Maybe::Maybe::Nothing), r, t); match m.as_ref() { Purs_Data_Maybe::Maybe::Just(arr) => arr.array_get_opt(0).and_then(|v| match v.unwrap_class::<Purs_Data_Maybe::Maybe>().as_ref() { Purs_Data_Maybe::Maybe::Just(s) => std::option::Option::Some(purust_core::str_cu_length(s.unwrap_string_ref())), _ => std::option::Option::None }), _ => std::option::Option::None } }\n") <>
                (if String.contains (Pattern "Data_String_Regex_replaceBy_slices_ref") ffiContentRaw then "" else
                  "\n#[inline] pub fn Data_String_Regex_replaceBy_slices_ref<F: FnMut(&str, &[std::option::Option<&str>], &mut String)>(r: &Regex, t: &str, mut write_rep: F) -> String { let mut out = String::new(); let _ = (r, t, &mut write_rep, &mut out); unimplemented!(\"Data_String_Regex_replaceBy_slices_ref requires purust-strings FFI\") }\n")
              else ""
            ffiContent = ffiContentRaw <> nowHelpers

          let combinedRust = rsFile <> "\n" <> ffiContent
          let opaqueTypes = foreignTypeForwards source combinedRust
          let rawModules = Set.toUnfoldable (Purust.ASTCollector.collectModulesModule (Module coreFnMod)) :: Array String
          let extractedModules = rustModules combinedRust
          let allModules = Array.concat [rawModules, extractedModules]

          let coreImports = Array.nub (Array.mapMaybe (\n ->
                let nStr = String.replaceAll (Pattern ".") (Replacement "_") n
                    isSelf = nStr == modName
                in if n == "Prim" || String.indexOf (Pattern "Prim.") n == Just 0 || isSelf then Nothing else Just nStr
              ) allModules)
          let importsRust = String.joinWith "\n" (map (\i -> "use Purs_" <> i <> "::*;") coreImports)
          let rustCode = "#![allow(warnings)]\n#![recursion_limit = \"512\"]\nuse perceus_ptr::PerceusPtr;\nuse purust_core::*;\n" <> importsRust <> "\n\n" <> rsFile <> "\n\n" <> ffiContent <> "\n\n" <> opaqueTypes
          let backendShapes = Purust.ASTCollector.collectRecordShapesBackendModule backendMod
          pure $ Tuple modName { generated: { code: rustCode, imports: coreImports, cargo }, shapes: backendShapes }
      publish (Tuple name item) = liftEffect do
        Ref.modify_ (Map.insert name item.generated) modulesRef
        when (not (Array.null item.shapes)) $
          Ref.modify_ (Map.insert name item.shapes) extraShapesRef
    concurrency <- liftEffect buildConcurrency
    withEmitter concurrency.codegen generate publish \enqueue ->
      buildModulesInScope
        { directives
        , rewriteLimit
        , analyzeCustom: \_ _ -> Nothing
        , foreignSemantics: coreForeignSemantics
        , traceIdents: Set.empty
        , onPrepareModule: \_ mod@(Module m) -> do
            when tracePhases $ liftEffect $ logProgress ("[purust] optimize " <> unwrap m.name)
            pure mod
        , onSkipModule: \_ _ -> pure Nothing
        , onCodegenModule: \_ coreFnMod backendMod _ -> do
            curBorrowFns <- liftEffect $ Ref.read strBorrowFnsRef
            let modBorrowFns = computeModuleStrBorrowFns globalArities globalClassFields curBorrowFns coreFnMod backendMod
            when (not (Map.isEmpty modBorrowFns)) $
              liftEffect $ Ref.modify_ (Map.union modBorrowFns) strBorrowFnsRef
            enqueue { coreFnMod, backendMod, externalStrBorrowFns: curBorrowFns }
        }
        finalModules

  Metrics.measureVerbose "finalize + emit" \_ -> liftEffect do
    allModules <- Ref.read modulesRef
    extraShapesMap <- Ref.read extraShapesRef
    let postPboShapes = Array.concat (Array.fromFoldable (Map.values extraShapesMap))
    let canonicalShapeKey s =
          String.joinWith "," (Array.sortBy compare (Array.nub (Array.filter (not <<< String.null) (String.split (Pattern ",") s))))
    let existingShapeKeys = Set.fromFoldable (map canonicalShapeKey allShapes)
    let missingPostPbo = Array.filter (\occ -> not (Set.member (canonicalShapeKey occ.shape) existingShapeKeys)) postPboShapes
    let finalShapes =
          if Array.null missingPostPbo then allShapes
          else allShapes <> chooseRecordShapes missingPostPbo
    emitWorkspace
      { outDir
      , threaded
      , mainModule
      , fieldRenameMap
      , allShapes: finalShapes
      , globalArities
      , finalModules
      , allModules
      }

  case buildBinary of
    Just binPath -> do
      Metrics.measure "cargo build" \_ -> do
        errMsg <- liftEffect $ Cargo.buildCargoBinary outDir "purust_output" (not devMode) binPath (quiet || jsonErrors)
        when (errMsg /= "") $
          throwError (Exception.error errMsg)
      liftEffect $ logProgress ("[purust] built executable: " <> binPath)
    Nothing ->
      liftEffect $ logProgress ("[purust] generated Rust workspace: " <> outDir)

-- Only declared foreign values/types opt a module into FFI. An adjacent Rust
-- source can be unrelated (notably on case-insensitive filesystems).
needsForeignFile :: Map.Map Ident (Maybe ExprType) -> String -> Boolean
needsForeignFile values source =
  not (Map.isEmpty values) || not (Array.null (foreignUnboundTypes source ""))

parsePositiveInt :: String -> Maybe Int
parsePositiveInt raw =
  let chars = SCU.toCharArray raw
  in if Array.null chars then Nothing
     else case go 0 0 chars of
       Just n | n > 0 -> Just n
       _ -> Nothing
  where
  go acc idx chars = case Array.index chars idx of
    Nothing -> Just acc
    Just c ->
      let code = toCharCode c
      in if code >= 48 && code <= 57 then
           go (acc * 10 + (code - 48)) (idx + 1) chars
         else
           Nothing

runInit :: Array String -> Effect Unit
runInit initArgs = do
  let
    force = Array.elem "--force" initArgs
    unknownFlags = Array.filter (\a -> a /= "--force" && SCU.take 1 a == "-") initArgs
    positionals = Array.filter (\a -> SCU.take 1 a /= "-") initArgs
  case Array.head unknownFlags of
    Just bad -> do
      error ("[purust] error: unknown option for init: " <> bad <> " (expected: purust init [dir] [--force])")
      exitFailure
    Nothing ->
      if Array.length positionals > 1 then do
        error "[purust] error: purust init accepts at most one directory argument"
        exitFailure
      else do
        cwd <- Process.cwd
        let
          rawDir = fromMaybe "." (Array.head positionals)
          dir = trimTrailingSlashes rawDir
          inCurrent = dir == "" || dir == "."
          joinDir rel = if inCurrent then rel else dir <> "/" <> rel
          pkgName = sanitizePackageName (baseName (if inCurrent then cwd else dir))
          srcDir = joinDir "src"
          files =
            [ { path: joinDir "spago.yaml", content: starterSpagoYaml pkgName }
            , { path: joinDir "src/Main.purs", content: starterMainPurs }
            , { path: joinDir "src/Main.rs", content: starterMainRs }
            , { path: joinDir ".gitignore", content: starterGitignore pkgName }
            ]
        conflict <-
          if force then pure Nothing
          else findFirstExisting (map _.path files)
        case conflict of
          Just existing -> do
            error ("[purust] error: " <> existing <> " already exists (pass --force to overwrite)")
            exitFailure
          Nothing -> do
            mkRes <- MuHost.mkdirAll srcDir
            if not mkRes.ok then do
              error ("[purust] error: failed to create " <> srcDir <> ": " <> mkRes.error)
              exitFailure
            else do
              writeErr <- writeAllFiles files
              case writeErr of
                Just err -> do
                  error ("[purust] error: " <> err)
                  exitFailure
                Nothing -> do
                  let
                    locLabel = if inCurrent then "current directory" else dir <> "/"
                    cdStep = if inCurrent then [] else [ "  cd " <> dir ]
                  MuHost.printLine $ String.joinWith "\n" $
                    [ "Initialized purust project in " <> locLabel
                    , "  " <> joinDir "spago.yaml"
                    , "  " <> joinDir "src/Main.purs"
                    , "  " <> joinDir "src/Main.rs"
                    , "  " <> joinDir ".gitignore"
                    , ""
                    , "Next steps:"
                    ] <> cdStep <>
                    [ "  purust --main Main -o " <> pkgName
                    , "  ./" <> pkgName
                    , ""
                    , "Fast dev loop:"
                    , "  purust --dev --watch --main Main -o " <> pkgName
                    ]

findFirstExisting :: Array String -> Effect (Maybe String)
findFirstExisting paths = go 0
  where
  go i = case Array.index paths i of
    Nothing -> pure Nothing
    Just p -> do
      ex <- MuHost.fileExists p
      if ex then pure (Just p) else go (i + 1)

writeAllFiles :: Array { path :: String, content :: String } -> Effect (Maybe String)
writeAllFiles files = go 0
  where
  go i = case Array.index files i of
    Nothing -> pure Nothing
    Just f -> do
      res <- MuHost.writeTextFile f.path f.content
      if not res.ok then pure (Just ("failed to write " <> f.path <> ": " <> res.error))
      else go (i + 1)

trimTrailingSlashes :: String -> String
trimTrailingSlashes s =
  if SCU.length s > 1 && SCU.takeRight 1 s == "/" then
    trimTrailingSlashes (SCU.dropRight 1 s)
  else s

baseName :: String -> String
baseName p =
  let parts = Array.filter (_ /= "") (String.split (Pattern "/") p)
  in fromMaybe "hello" (Array.last parts)

sanitizePackageName :: String -> String
sanitizePackageName raw =
  let
    lower = String.toLower raw
    chars = SCU.toCharArray lower
    keep c =
      (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-'
    cleaned = SCU.fromCharArray (map (\c -> if keep c then c else '-') chars)
    trimmed = trimHyphens cleaned
  in
    if trimmed == "" then "hello" else trimmed
  where
  trimHyphens s =
    let
      s1 = if SCU.take 1 s == "-" then trimHyphens (SCU.drop 1 s) else s
    in
      if SCU.takeRight 1 s1 == "-" then trimHyphens (SCU.dropRight 1 s1) else s1

starterSpagoYaml :: String -> String
starterSpagoYaml name = String.joinWith "\n"
  [ "package:"
  , "  name: " <> name
  , "  dependencies: []"
  , ""
  ]

starterMainPurs :: String
starterMainPurs = String.joinWith "\n"
  [ "module Main where"
  , ""
  , "foreign import data Effect :: Type -> Type"
  , "data Unit = Unit"
  , ""
  , "-- Pure PureScript ADT and tail-recursive loop (compiled to native Rust)"
  , "data Greeting = Hello String"
  , ""
  , "message :: Greeting -> String"
  , "message (Hello target) = target"
  , ""
  , "fib :: Int -> Int"
  , "fib n = go n 0 1"
  , "  where"
  , "  go 0 a _ = a"
  , "  go k a b = go (subInt k 1) b (addInt a b)"
  , ""
  , "-- Native Rust FFI implemented in src/Main.rs"
  , "foreign import addInt :: Int -> Int -> Int"
  , "foreign import subInt :: Int -> Int -> Int"
  , "foreign import printReport :: String -> Int -> Effect Unit"
  , ""
  , "main :: Effect Unit"
  , "main = printReport (message (Hello \"PureScript\")) (fib 10)"
  , ""
  ]

starterMainRs :: String
starterMainRs = String.joinWith "\n"
  [ "pub fn Main_addInt(a: i64, b: i64) -> i64 {"
  , "    ((a as i32).wrapping_add(b as i32)) as i64"
  , "}"
  , ""
  , "pub fn Main_subInt(a: i64, b: i64) -> i64 {"
  , "    ((a as i32).wrapping_sub(b as i32)) as i64"
  , "}"
  , ""
  , "pub fn Main_printReport(greeting: String, fib10: i64) -> crate::UnknownType {"
  , "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |_| {"
  , "        println!(\"Hello from purust, {}! fib(10) = {}\", greeting, fib10);"
  , "        purust_core::Value::Unit"
  , "    })))"
  , "}"
  , ""
  ]

starterGitignore :: String -> String
starterGitignore binName = String.joinWith "\n"
  [ "output/"
  , ".spago/"
  , binName
  , ""
  ]
