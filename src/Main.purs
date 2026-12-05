module Main where

import Prelude
import Effect (Effect)
import Effect.Console (log, error)
import Effect.Aff (Aff, runAff_)
import Node.FS.Sync as FS
import Node.Encoding (Encoding(..))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Newtype (unwrap)
import Purust.Build (buildModulesInScope, buildConcurrency)
import Purust.Emission (withEmitter)
import Purust.Frontend.Compile (runMuFrontend)
import Purust.Frontend.MuHost as MuHost
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)
import PureScript.Backend.Optimizer.App (coreFnModulesFromOutput, loadDirectives)
import Purust.CodeGen (codegenModuleWithOptions, fieldRenames, sanitizeIdent, extractAllArgTypes, extractFinalRetType, codegenExprTypeWithValueEnums)
import Purust.DecoderSchemas (decoderSchemaDirectives)
import Purust.ModuleValues (eligibleValues)
import Purust.Metrics as Metrics
import Purust.DataLayout (opaqueEmptyTypesForModules, opaqueForeignTypeKey, foreignHandleKey, valueEnumsForModules)
import Purust.ClassFields (superclassFields)
import Purust.Monomorphization (buildGlobalTypes, monomorphizeModules)
import Purust.Threading (rustModules)
import Purust.CLI (collectOptionValues, firstOptionValue, usageText)
import Purust.ModuleMetadata (buildGlobalArities, buildGlobalClassFields, chooseRecordShapes)
import Purust.Workspace (GeneratedModule, emitWorkspace)
import Purust.FfiCargo (loadFfiCargo)
import Purust.ForeignTypes (foreignTypeForwards, foreignUnboundTypes)
import Purust.ASTCollector as Purust.ASTCollector
import PureScript.Backend.Optimizer.CoreFn (Module(..), Ident, ExprType, Ann)
import Data.Map as Map
import Data.List as List
import Data.String as String
import Data.Foldable (foldl)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Data.String.Pattern (Pattern(..), Replacement(..))
import PureScript.Backend.Optimizer.FfiSupport (findFfiFile)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Effect.Exception as Exception

foreign import cliArgs :: Effect (Array String)
foreign import exitFailure :: Effect Unit

main :: Effect Unit
main = do
  args <- cliArgs
  if Array.elem "--help" args || Array.elem "-h" args then
    log usageText
  else
    runAff_ onComplete $ Metrics.measure "backend total" \_ -> runMain args
  where
  onComplete = case _ of
    Right _ -> pure unit
    Left err -> do
      error ("[purust] error: " <> Exception.message err)
      exitFailure

runMain :: Array String -> Aff Unit
runMain args = do
  let threaded = Array.elem "--threaded" args
  let monomorphize = Array.elem "--monomorphize" args
  let tracePhases = Array.elem "--trace-phases" args
  let jsonSchemas = not (Array.elem "--no-json-schemas" args)
  let ffiDir = case Array.findIndex (_ == "--ffi-dir") args of
        Just idx -> Array.index args (idx + 1)
        Nothing -> Just "../"
  let mainModule = case Array.findIndex (_ == "--main") args of
                     Just idx -> case Array.index args (idx + 1) of
                                   Just m -> m
                                   Nothing -> "Main"
                     Nothing -> "Main"
  let jsonErrors = Array.elem "--json-errors" args
  let logProgress = if jsonErrors then error else log
  liftEffect $ logProgress $ "Generating Rust code for " <> mainModule

  let sourceDir = case firstOptionValue "--output" args of
        Just d -> d
        Nothing -> fromMaybe "output" (firstOptionValue "--source" args)
  let sources = collectOptionValues "--sources" args
  let spagoTest = Array.elem "--spago-test" args
  let explicitSpago = Array.elem "--spago" args || spagoTest
  let fromCorefn = Array.elem "--from-corefn" args
  let spagoPackage = firstOptionValue "--spago-package" args
  let emitTcorefn = Array.elem "--emit-tcorefn" args
  let forceBuild = Array.elem "--force" args
  let strictWarnings = Array.elem "--strict" args
  let censorCodes =
        Array.concatMap
          (\v -> Array.filter (_ /= "") (map String.trim (String.split (Pattern ",") v)))
          (collectOptionValues "--censor-codes" args)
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
    if useMu then Metrics.measure "mu frontend" \_ -> do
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
        , mainModule: Nothing
        , pruneToMain: false
        , quiet: false
        }
      pure res.modules
    else
      Metrics.measure "load TAST + sort" \_ -> coreFnModulesFromOutput sourceDir
  let finalModules = if monomorphize
        then monomorphizeModules (buildGlobalTypes (Array.fromFoldable loadedModules)) loadedModules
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

  prepared <- Metrics.measure "prepare" \_ -> do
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
    let globalValueEnums = Set.unions
          [ valueEnumsForModules finalModules
          , opaqueForeignTypes
          , Set.fromFoldable $ Array.concatMap
              (\(Tuple dotted input) -> map (foreignHandleKey dotted) (foreignUnboundTypes input.source ""))
              inputs
          , opaqueEmptyTypesForModules finalModules
          ]

    defaultDirectives <- loadDirectives
    let directives = decoderSchemaDirectives jsonSchemas globalArities defaultDirectives

    modulesRef <- liftEffect $ Ref.new (Map.empty :: Map.Map String GeneratedModule)
    pure { globalArities, globalClassFields, globalValueEnums, directives, modulesRef, moduleInputs }

  let { globalArities, globalClassFields, globalValueEnums, directives, modulesRef, moduleInputs } = prepared

  Metrics.measure "optimize + generate" \_ -> do
    let
      generate (Tuple (Module coreFnMod) backendMod) = do
        let modNameStr = unwrap backendMod.name
        input <- case Map.lookup (unwrap coreFnMod.name) moduleInputs of
          Just value -> pure value
          Nothing -> liftEffect $ Exception.throw ("Missing prepared module inputs: " <> unwrap coreFnMod.name)
        when tracePhases $ liftEffect $ logProgress ("[purust] codegen " <> modNameStr)
        let rsFile = codegenModuleWithOptions { threaded, moduleValues: eligibleValues (Module coreFnMod), fieldRenames: fieldRenameMap, jsonSchemas, jsonLayouts: not (Array.elem "--no-json-layouts" args), jsonArrays: not (Array.elem "--no-json-arrays" args) } globalValueEnums globalArities globalClassFields (Module coreFnMod) backendMod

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

          ffiContent <- case ffiPathMb of
            Just _ -> do
              let content = input.ffiContent
              let missingStubs = Array.foldMap (\tup -> case tup of
                    Tuple name (Just ty) ->
                      if String.contains (Pattern ("fn " <> modPrefix <> sanitizeIdent (unwrap name))) content then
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
          pure $ Tuple modName { code: rustCode, imports: coreImports, cargo }
      publish (Tuple name generated) = liftEffect $ Ref.modify_ (Map.insert name generated) modulesRef
    concurrency <- liftEffect buildConcurrency
    withEmitter concurrency.codegen generate publish \enqueue ->
      buildModulesInScope
        { directives
        , rewriteLimit: 10000
        , analyzeCustom: \_ _ -> Nothing
        , foreignSemantics: coreForeignSemantics
        , traceIdents: Set.empty
        , onPrepareModule: \_ mod@(Module m) -> do
            when tracePhases $ liftEffect $ logProgress ("[purust] optimize " <> unwrap m.name)
            pure mod
        , onSkipModule: \_ _ -> pure Nothing
        , onCodegenModule: \_ coreFnMod backendMod _ -> enqueue (Tuple coreFnMod backendMod)
        }
        finalModules

  Metrics.measure "finalize + emit" \_ -> liftEffect do
    allModules <- Ref.read modulesRef
    emitWorkspace
      { outDir: fromMaybe (sourceDir <> "/purust_output") (firstOptionValue "--out" args)
      , threaded
      , mainModule
      , fieldRenameMap
      , allShapes
      , globalArities
      , finalModules
      , allModules
      }
    logProgress "Successfully generated Rust code."

-- Only declared foreign values/types opt a module into FFI. An adjacent Rust
-- source can be unrelated (notably on case-insensitive filesystems).
needsForeignFile :: Map.Map Ident (Maybe ExprType) -> String -> Boolean
needsForeignFile values source =
  not (Map.isEmpty values) || not (Array.null (foreignUnboundTypes source ""))
