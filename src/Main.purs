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
import Purust.Dependencies as Dependencies
import Purust.Frontend.Compile (runMuFrontend)
import Purust.Frontend.MuHost as MuHost
import PureScript.Backend.Optimizer.Semantics.Foreign (coreForeignSemantics)
import PureScript.Backend.Optimizer.App (coreFnModulesFromOutput, loadDirectives)
import Purust.CodeGen (codegenModuleWithOptions, codegenPreludeWithRenames, fieldRenames, sanitizeIdent, extractAllArgTypes, extractFinalRetType, codegenExprTypeWithValueEnums)
import Purust.ModuleValues (eligibleValues)
import Purust.Metrics as Metrics
import Purust.DataLayout (opaqueEmptyTypesForModules, opaqueForeignTypeKey, foreignHandleKey, valueEnumsForModules)
import Purust.ClassFields (superclassFields)
import Purust.Monomorphization (buildGlobalTypes, monomorphizeModules)
import Purust.Threading (threadedRust, threadedPrelude, rustModules)
import Purust.Runtime (writeRuntime, runtimeDependency, microtasksSource)
import Purust.FfiCargo (loadFfiCargo)
import Purust.ForeignTypes (foreignTypeForwards, foreignUnboundTypes)
import Purust.ASTCollector as Purust.ASTCollector
import PureScript.Backend.Optimizer.CoreFn (Module(..), Bind(..), Binding(..), Expr(..), Ident(..), ExprType(..), Ann(..))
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

cacheVersion :: String
cacheVersion = "1.0.0"

type GeneratedModule = { code :: String, imports :: Array String, cargo :: String }

foreign import cliArgs :: Effect (Array String)
foreign import exitFailure :: Effect Unit

collectOptionValues :: String -> Array String -> Array String
collectOptionValues flag args = go 0 []
  where
  n = Array.length args
  go i acc
    | i >= n = acc
    | otherwise = case Array.index args i of
        Just a | a == flag ->
          case Array.index args (i + 1) of
            Just v -> go (i + 2) (Array.snoc acc v)
            Nothing -> acc
        _ -> go (i + 1) acc

firstOptionValue :: String -> Array String -> Maybe String
firstOptionValue flag args = Array.head (collectOptionValues flag args)

usageText :: String
usageText =
  """purust — Autonomous PureScript-to-Rust compiler (embedded mu + PBO)

Usage:
  purust [options]

Options:
  --main <Module>         Entry module name (default: Main)
  --out <dir>             Rust output crate directory (default: output/purust_output)
  --source <dir>          TAST/cache directory (default: output)
  --ffi-dir <dir>         Additional Rust FFI search directory (default: ../)
  --threaded              Emit multi-threaded Arc/Tokio Rust code
  --monomorphize          Enable PBO monomorphization pass
  --spago                 Compile Spago project directly via embedded mu
  --spago-test            Include test/**/*.purs when compiling a Spago project
  --spago-package <name>  Select a workspace package from spago.lock
  --sources <glob>        Compile explicit .purs file(s)/glob via mu (repeatable)
  --from-corefn           Read pre-generated TAST corefn.json files from --source
  --emit-tcorefn          Also emit corefn.json files when compiling via mu
  --force                 Bypass .mu-cache and recompile all modules
  --strict                Fail on compiler warnings
  --censor-codes <csv>    Comma-separated warning codes to silence
  --json-errors           Emit diagnostics as JSON
  --trace-phases          Print per-module optimize/codegen progress
  -h, --help              Show this help message"""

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
  
  let sourceDir = case Array.findIndex (_ == "--source") args of
                     Just idx -> case Array.index args (idx + 1) of
                                   Just s -> s
                                   Nothing -> "output"
                     Nothing -> "output"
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
  
  let
    buildGlobalArities :: List.List (Module Ann) -> Map.Map String ExprType
    buildGlobalArities modules = foldl processModule Map.empty modules
      where
      processModule acc (Module mod) =
        let 
          modPrefix = String.replaceAll (Pattern ".") (Replacement "_") (unwrap mod.name) <> "_"
          
          getTy (Ann ann) = ann.type
          
          extractAnn = case _ of
            ExprVar ann _ -> ann
            ExprLit ann _ -> ann
            ExprAbs ann _ _ -> ann
            ExprApp ann _ _ -> ann
            ExprTypeApp ann _ _ -> ann
            ExprLet ann _ _ -> ann
            ExprCase ann _ _ -> ann
            ExprConstructor ann _ _ _ -> ann
            ExprAccessor ann _ _ -> ann
            ExprUpdate ann _ _ -> ann

          processBind a = case _ of
            NonRec (Binding ann (Ident name) val) ->
              let tyMb = case getTy ann of
                           Just t -> Just t
                           Nothing -> getTy (extractAnn val)
              in case tyMb of
                Just ty -> Map.insert (modPrefix <> sanitizeIdent name) ty a
                Nothing -> a
            Rec binds ->
              foldl (\a' (Binding ann (Ident name) val) ->
                let tyMb = case getTy ann of
                             Just t -> Just t
                             Nothing -> getTy (extractAnn val)
                in case tyMb of
                  Just ty -> Map.insert (modPrefix <> sanitizeIdent name) ty a'
                  Nothing -> a'
              ) a binds

          acc1 = foldl processBind acc mod.decls
          
          acc2 = foldl (\a (Tuple (Ident name) mbTy) -> 
              case mbTy of
                Just ty -> Map.insert (modPrefix <> sanitizeIdent name) ty a
                Nothing -> a
            ) acc1 (Map.toUnfoldable mod.foreign :: Array (Tuple Ident (Maybe ExprType)))
            
          acc3 = foldl (\a decl -> 
              foldl (\a2 ctor -> 
                let modPath = String.split (Pattern ".") (unwrap mod.name)
                    fqn = Array.snoc modPath decl.name
                    retTy = ADT decl.name fqn []
                    ty = if Array.length ctor.fields > 0 then Func ctor.fields retTy else retTy
                in Map.insert (modPrefix <> sanitizeIdent ctor.name) ty a2
              ) a decl.constructors
            ) acc2 mod.dataDecls
            
        in acc3
        
    buildGlobalClassFields :: List.List (Module Ann) -> Map.Map String (Array (Tuple String ExprType))
    buildGlobalClassFields modules = foldl processModule Map.empty modules
      where
      processModule acc (Module mod) =
        let modPrefix = String.replaceAll (Pattern ".") (Replacement "_") (unwrap mod.name) <> "_"
        in foldl (\a classDecl -> 
             let 
               superNames = superclassFields classDecl
               methodNames = map (\(Tuple mName mTy) -> Tuple mName mTy) classDecl.methods
               allFields = Array.concat [superNames, methodNames]
             in Map.insert (modPrefix <> sanitizeIdent classDecl.name) allFields a
           ) acc mod.classDecls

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

    directives <- loadDirectives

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
        let rsFile = codegenModuleWithOptions { threaded, moduleValues: eligibleValues (Module coreFnMod), fieldRenames: fieldRenameMap, jsonSchemas: not (Array.elem "--no-json-schemas" args), jsonLayouts: not (Array.elem "--no-json-layouts" args), jsonArrays: not (Array.elem "--no-json-arrays" args) } globalValueEnums globalArities globalClassFields (Module coreFnMod) backendMod
        
        liftEffect do
          when tracePhases $ logProgress ("[purust] generated " <> modNameStr)
          let foreignArr = coreFnMod.foreign
          let modName = String.replaceAll (Pattern ".") (Replacement "_") (unwrap coreFnMod.name)
          let modPrefix = modName <> "_"
          let allMacroBindings = Set.empty -- Placeholder
          
          let source = input.source
          let ffiPathMb = input.ffiPath
          cargo <- case ffiPathMb of
            Just ffiPath -> loadFfiCargo ffiPath
            Nothing -> pure ""
          let
            genFallback name ty =
              if not (Set.member (modPrefix <> sanitizeIdent (unwrap name)) allMacroBindings) then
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
              else ""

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
    let outDir = case Array.findIndex (_ == "--out") args of
                     Just idx -> case Array.index args (idx + 1) of
                                   Just o -> o
                                   Nothing -> "output/purust_output"
                     Nothing -> "output/purust_output"
    srcExists <- FS.exists (outDir <> "/src")
    when (not srcExists) do
      FS.mkdir outDir
      FS.mkdir (outDir <> "/src")
    writeRuntime outDir
    
    
    allModules <- Ref.read modulesRef
    
    let finalTcMap = Dependencies.transitiveImports
          (map (\generated -> Set.fromFoldable generated.imports) allModules)

    
    let preludeRsContent = (if threaded then threadedPrelude else identity) (codegenPreludeWithRenames fieldRenameMap allShapes)
    
    let mainModuleSanitized = String.replaceAll (Pattern ".") (Replacement "_") mainModule
    -- AOT spec discovery: when the discovery module is part of the program,
    -- every module exporting a nullary `spec` value is registered in the
    -- generated main. The runtime pattern filter keeps the upstream contract
    -- (any module name matching the pattern), so new fixtures are picked up
    -- by rebuilding alone.
    let specModules =
          if Map.member "Test_Spec_Discovery" allModules then
            Array.mapMaybe
              (\(Module mod) ->
                let dotted = unwrap mod.name
                    key = String.replaceAll (Pattern ".") (Replacement "_") dotted
                    hasAccessor = case Map.lookup key allModules of
                      Just generated -> String.contains (Pattern ("pub fn " <> key <> "_spec()")) generated.code
                      Nothing -> false
                in if key /= "Test_Spec_Discovery"
                     && Array.elem (Ident "spec") mod.exports
                     && hasAccessor
                   then Just (Tuple dotted key)
                   else Nothing)
              (List.toUnfoldable finalModules :: Array (Module Ann))
          else []
    let registrationDeps =
          if Array.null specModules then ""
          else "Purs_Test_Spec_Discovery = { path = \"Purs_Test_Spec_Discovery\" }\n"
            <> String.joinWith "" (map (\(Tuple _ key) -> "Purs_" <> key <> " = { path = \"Purs_" <> key <> "\" }\n") specModules)
    let registrations = String.joinWith "" (map (\(Tuple dotted key) ->
          "    Purs_Test_Spec_Discovery::purust_register_spec(" <> show dotted <> ".to_string(), || purust_core::Value::Class(std::rc::Rc::new(Purs_" <> key <> "::" <> key <> "_spec())));\n"
        ) specModules)
    let workspaceMembers = "\"perceus_ptr\", \"purust_core\", " <> String.joinWith ", " (map (\(Tuple k _) -> "\"Purs_" <> k <> "\"") (Map.toUnfoldable allModules :: Array (Tuple String GeneratedModule)))
    let runsAff = threaded && Map.member "Effect_Aff" allModules
    let affDependency = if runsAff then "Purs_Effect_Aff = { path = \"Purs_Effect_Aff\" }\n" else ""
    let rootCargoToml = "[workspace]\nmembers = [\n  " <> workspaceMembers <> "\n]\n\n[package]\nname = \"purust_output\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[profile.release]\ndebug = true\nopt-level = 1\nlto = \"thin\"\n\n[dependencies]\nmimalloc = \"0.1.32\"\nPurs_" <> mainModuleSanitized <> " = { path = \"Purs_" <> mainModuleSanitized <> "\" }\npurust_core = { path = \"purust_core\" }\n" <> registrationDeps <> runtimeDependency threaded "perceus_ptr"
    FS.writeTextFile UTF8 (outDir <> "/Cargo.toml") (configureThreading threaded (rootCargoToml <> affDependency))
    
    -- `main :: Unit -> Unit` (an `Effect Unit` is opaque, but the tests of
    -- `prelude` use `Unit -> Unit` aliases) is generated as a native Rust
    -- function, while `Effect Unit` is a curried value. Pick the matching call.
    let nativeMain = case Map.lookup (mainModuleSanitized <> "_main") globalArities of
          Just (Func [ Unit ] _) -> true
          _ -> false
    let runMain = if nativeMain
          then "Purs_" <> mainModuleSanitized <> "::main(())"
          else "let _effect = Purs_" <> mainModuleSanitized <> "::main();\n    (_effect.unwrap_func1())(purust_core::Value::Unit)"
    let mainBody = if runsAff then "Purs_Effect_Aff::purust_aff_run_main(|| {\n" <> registrations <> "    " <> runMain <> " });"
          else "purust_core::microtasks::run_main(|| {\n" <> registrations <> "    " <> runMain <> " });"
    let mainEntry =
          "#[global_allocator]\nstatic GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;\n\n"
          <> "fn main() {\n"
          <> "    // Deeply recursive PureScript programs (and their drops) need more than\n"
          <> "    // the platform default; run on a thread with a large, configurable stack.\n"
          <> "    let stack_size = std::env::var(\"PURUST_STACK_SIZE\")\n"
          <> "        .ok()\n"
          <> "        .and_then(|value| value.parse::<usize>().ok())\n"
          <> "        .filter(|size| *size > 0)\n"
          <> "        .unwrap_or(1024 * 1024 * 1024);\n"
          <> "    let failed = std::thread::Builder::new()\n"
          <> "        .name(\"purust-main\".to_owned())\n"
          <> "        .stack_size(stack_size)\n"
          <> "        .spawn(move || {\n"
          <> "            purust_core::microtasks::run_program_guarded(|| {\n            " <> mainBody <> "\n            })\n"
          <> "        })\n"
          <> "        .expect(\"failed to start the program thread\")\n"
          <> "        .join()\n"
          <> "        .is_err();\n"
          <> "    if failed {\n"
          <> "        std::process::exit(101);\n"
          <> "    }\n"
          <> "    purust_core::microtasks::finish_process();\n"
          <> "}\n"
    FS.writeTextFile UTF8 (outDir <> "/src/main.rs") (if threaded then threadedRust mainEntry else mainEntry)
    
    let coreDir = outDir <> "/purust_core"
    coreExists <- FS.exists coreDir
    when (not coreExists) do
      FS.mkdir coreDir
      FS.mkdir (coreDir <> "/src")
    FS.writeTextFile UTF8 (coreDir <> "/Cargo.toml") $ configureThreading threaded ("[package]\nname = \"purust_core\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> runtimeDependency threaded "../perceus_ptr" <> "fancy-regex = \"0.13\"\n")
    FS.writeTextFile UTF8 (coreDir <> "/src/lib.rs") (preludeRsContent <> "\npub mod microtasks {\n"
      <> (if threaded then threadedRust microtasksSource else microtasksSource) <> "\n}\n")
    
    _ <- foldl (\eff (Tuple k { code: v, cargo }) -> eff *> do
      let modDir = outDir <> "/Purs_" <> k
      modExists <- FS.exists modDir
      when (not modExists) do
        FS.mkdir modDir
        FS.mkdir (modDir <> "/src")
      -- A crate never depends on itself: specialization can introduce
      -- same-module references that the import collector reports as imports.
      -- A crate never depends on itself: specialization can introduce
      -- same-module references that the import collector reports as imports.
      -- The rest of the collected set stays untouched; glob imports make a
      -- narrower filter unsound, since symbols arrive unqualified.
      let modDepSet = Set.delete k (fromMaybe Set.empty (Map.lookup k finalTcMap))
          modDepList = Set.toUnfoldable modDepSet :: Array String
          modDeps = "purust_core = { path = \"../purust_core\" }\n" <> runtimeDependency threaded "../perceus_ptr" <> "fancy-regex = \"0.13\"\n" <> String.joinWith "\n" (map (\i -> "Purs_" <> i <> " = { path = \"../Purs_" <> i <> "\" }") modDepList)
      let modCargoToml = "[package]\nname = \"Purs_" <> k <> "\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> modDeps
      FS.writeTextFile UTF8 (modDir <> "/Cargo.toml") (configureThreading threaded (modCargoToml <> (if cargo == "" then "" else "\n" <> cargo)))
      let transImps = modDepList
      let newImportsRust = String.joinWith "\n" (map (\i -> "use Purs_" <> i <> "::*;") transImps)
      let finalCode = String.replace (Pattern "use purust_core::*;\n") (Replacement ("use purust_core::*;\n" <> newImportsRust <> "\n")) v
      FS.writeTextFile UTF8 (modDir <> "/src/lib.rs") ((if threaded then threadedRust else identity) finalCode)
    ) (pure unit) (Map.toUnfoldable allModules :: Array (Tuple String GeneratedModule))

    
    logProgress "Successfully generated Rust code."


-- A record shape is shared by every record with the same labels, so its native
-- Rust carrier has a single field order. Preserve the order the source wrote
-- while every occurrence of a label set agrees; fall back to the canonical
-- (sorted) order when the program writes the same set in several orders.
chooseRecordShapes :: Array { literal :: Boolean, shape :: String } -> Array String
chooseRecordShapes occurrences = map choose (Array.fromFoldable (Map.values (foldl insert Map.empty occurrences)))
  where
  insert acc occurrence =
    let labels = Array.filter (not <<< String.null) (String.split (Pattern ",") occurrence.shape)
    in if Array.null labels then acc
       else
         let key = String.joinWith "," (Array.sortBy compare (Array.nub labels))
         in case Map.lookup key acc of
           Nothing -> Map.insert key
             { key
             , literals: if occurrence.literal then [ occurrence.shape ] else []
             , types: if occurrence.literal then [] else [ occurrence.shape ]
             }
             acc
           Just entry -> Map.insert key
             ( if occurrence.literal
                 then entry { literals = Array.snoc entry.literals occurrence.shape }
                 else entry { types = Array.snoc entry.types occurrence.shape }
             )
             acc

  -- Literal orders are what JavaScript enumerates, so they win over annotation
  -- orders; when either source disagrees with itself the canonical (sorted)
  -- order stays in place.
  choose entry = case Array.nub entry.literals of
    [ only ] -> only
    [] -> case Array.nub entry.types of
      [ only ] -> only
      _ -> entry.key
    _ -> entry.key


-- Only declared foreign values/types opt a module into FFI. An adjacent Rust
-- source can be unrelated (notably on case-insensitive filesystems).
needsForeignFile :: Map.Map Ident (Maybe ExprType) -> String -> Boolean
needsForeignFile values source =
  not (Map.isEmpty values) || not (Array.null (foreignUnboundTypes source ""))

configureThreading :: Boolean -> String -> String
configureThreading false = identity
configureThreading true =
  String.replaceAll (Pattern "[dependencies]\n")
    (Replacement "[dependencies]\ntokio = { version = \"1.53.1\", features = [\"rt-multi-thread\", \"time\", \"sync\", \"macros\"] }\n")
