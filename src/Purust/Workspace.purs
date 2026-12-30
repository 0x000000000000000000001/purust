-- | Emits the Cargo workspace manifest, module or DAG-grouped crates, and `src/main.rs` entrypoint.
module Purust.Workspace
  ( GeneratedModule
  , WorkspaceModule(..)
  , WrittenCrateShas
  , emitWorkspace
  , emitWorkspaceIncremental
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.FunctorWithIndex (mapWithIndex)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Exception as Exception
import Node.Encoding (Encoding(..))
import Node.FS.Sync as FS
import Node.Process as Process
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Module(..))
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), RecordRefFieldKind(..), TypedRecordLayouts, copyLayoutsOf, refLayoutsOf, valueEnumFieldsFromLayouts)
import Purust.Cache.Bin as Bin
import Purust.Cargo.Deps (CargoCatalog, decodeCrateList, renderCrateWorkspaceDeps, resolveWorkspaceCargo, syncCargoLock)
import Purust.CodeGen.Prelude.GpuRuntime (gpuRuntimeCrateCargo, gpuRuntimeCrateLib)
import Purust.CodeGen.TypeRepr (codegenPreludeWithRenamesTypedLayoutsAndUsage)
import Purust.CodeGen.TypeRepr.Names (sanitizeIdentPure)
import Purust.Dependencies as Dependencies
import Purust.Parallel as Parallel
import Purust.PerceusLowering as PerceusLowering
import Purust.Runtime (writeRuntime, writeTextFileIfChanged, runtimeDependency, microtasksSource)
import Purust.Threading (CoreUsageFilter, directRustDeps, parseCoreUsageTokens, scanPurustCoreUsageRaw, selectActiveWorkspaceModules, threadedModuleRust, threadedPrelude, threadedRust)
import Purust.Workspace.Grouping as Grouping
import Purust.Workspace.Library as Library

type GeneratedModule = { code :: String, imports :: Array String, cargo :: String }

data WorkspaceModule
  = FreshModule GeneratedModule (Array String) Boolean
  | CachedOnDisk
      { crateImports :: Array String
      , directDeps :: Array String
      , codeSize :: Int
      , cargo :: String
      , coreUsageTokens :: Array String
      , hasSpecAccessor :: Boolean
      , hasFfi :: Boolean
      , exports :: Array String
      , dottedName :: String
      }

type WrittenCrateShas =
  { libRsSha :: String
  , cargoTomlSha :: String
  , directDeps :: Array String
  , codeSize :: Int
  }

type ResolvedMeta =
  { key :: String
  , directDeps :: Array String
  , codeSize :: Int
  , cargo :: String
  , fresh :: Maybe GeneratedModule
  }

emitWorkspace ::
  { outDir :: String
  , devMode :: Boolean
  , threaded :: Boolean
  , libMode :: Boolean
  , libName :: Maybe String
  , mainModule :: String
  , pruneUnreachable :: Boolean
  , cargoCatalog :: CargoCatalog
  , ffiPaths :: Map String String
  , fieldRenameMap :: Map String String
  , typedRecordLayouts :: TypedRecordLayouts
  , allShapes :: Array String
  , globalArities :: Map String ExprType
  , finalModules :: List.List (Module Ann)
  , allModules :: Map String GeneratedModule
  } -> Effect Unit
emitWorkspace { outDir, devMode, threaded, libMode, libName, mainModule, pruneUnreachable, cargoCatalog, ffiPaths, fieldRenameMap, typedRecordLayouts, allShapes, globalArities, finalModules, allModules } = do
  let
    metaByKey = Map.fromFoldable $ map (\(Module mod) ->
      let dotted = unwrap mod.name
          key = String.replaceAll (Pattern ".") (Replacement "_") dotted
      in Tuple key { dotted, exports: map unwrap mod.exports, hasFfi: Map.member key ffiPaths }
    ) (List.toUnfoldable finalModules :: Array (Module Ann))
    wsMods = mapWithIndex (\k gen ->
      let hasFfi = fromMaybe true (map _.hasFfi (Map.lookup k metaByKey))
      in FreshModule gen (scanPurustCoreUsageRaw [ gen.code ]) hasFfi
    ) allModules
  void $ emitWorkspaceIncremental
    { outDir
    , devMode
    , threaded
    , libMode
    , libName
    , mainModule
    , pruneUnreachable
    , cargoCatalog
    , ffiPaths
    , fieldRenameMap
    , typedRecordLayouts
    , allShapes
    , globalArities
    , moduleExports: map (\m -> { dotted: m.dotted, exports: m.exports }) metaByKey
    , allModules: wsMods
    , loadCachedRust: \_ -> pure Nothing
    }

emitWorkspaceIncremental ::
  { outDir :: String
  , devMode :: Boolean
  , threaded :: Boolean
  , libMode :: Boolean
  , libName :: Maybe String
  , mainModule :: String
  , pruneUnreachable :: Boolean
  , cargoCatalog :: CargoCatalog
  , ffiPaths :: Map String String
  , fieldRenameMap :: Map String String
  , typedRecordLayouts :: TypedRecordLayouts
  , allShapes :: Array String
  , globalArities :: Map String ExprType
  , moduleExports :: Map String { dotted :: String, exports :: Array String }
  , allModules :: Map String WorkspaceModule
  , loadCachedRust :: String -> Effect (Maybe GeneratedModule)
  } -> Effect (Map String WrittenCrateShas)
emitWorkspaceIncremental { outDir, devMode, threaded, libMode, libName, mainModule, pruneUnreachable, cargoCatalog, ffiPaths, fieldRenameMap, typedRecordLayouts, allShapes, globalArities, moduleExports, allModules, loadCachedRust } = do
  jobs <- Parallel.defaultJobs
  let
    importsOf = case _ of
      FreshModule g _ _ -> Set.fromFoldable g.imports
      CachedOnDisk c -> Set.fromFoldable c.crateImports
    allModuleEntries = Map.toUnfoldable allModules :: Array (Tuple String WorkspaceModule)
    freshEntries = Array.mapMaybe (\(Tuple k wm) -> case wm of
      FreshModule g _ hasFfi -> Just { key: k, generated: g, hasFfi }
      CachedOnDisk _ -> Nothing
    ) allModuleEntries
    rawGraph = map importsOf allModules
    finalTcMap =
      if Array.null freshEntries then Map.empty
      else if Array.length freshEntries * 8 < Map.size allModules then
        Dependencies.transitiveImportsFor (map _.key freshEntries) rawGraph
      else
        Dependencies.transitiveImports rawGraph
    allCoreTokens = Set.toUnfoldable $ foldl (\acc (Tuple _ wm) -> case wm of
      FreshModule _ toks _ -> foldl (flip Set.insert) acc toks
      CachedOnDisk c -> foldl (flip Set.insert) acc c.coreUsageTokens
    ) Set.empty allModuleEntries :: Array String
    coreUsage = parseCoreUsageTokens allCoreTokens

  -- Resolve direct Rust crate deps and Cargo flags for fresh modules in parallel.
  threshold <- Grouping.readGroupThreshold
  let useGrouped = Map.size allModules > threshold
  freshResolvedArr <- Parallel.parMapEffect jobs (\{ key: k, generated: g, hasFfi } -> do
    let tcDepSet = Set.filter (\d -> Map.member d allModules) (Set.delete k (fromMaybe Set.empty (Map.lookup k finalTcMap)))
        tcDepList = Array.sort (Set.toUnfoldable tcDepSet :: Array String)
        usedDirect = Set.fromFoldable (directRustDeps tcDepList g.code)
        keptRaw = if hasFfi then Set.intersection tcDepSet (Set.fromFoldable g.imports) else Set.empty
        modDepList =
          if useGrouped then Array.sort (Set.toUnfoldable (Set.union usedDirect keptRaw) :: Array String)
          else tcDepList
    pure $ Tuple k
      { key: k
      , directDeps: modDepList
      , codeSize: String.length g.code
      , cargo: g.cargo
      , fresh: Just g
      }
  ) freshEntries
  let
    freshResolvedMap = Map.fromFoldable freshResolvedArr
    resolvedAll = Map.fromFoldable $ map (\(Tuple k wm) -> case Map.lookup k freshResolvedMap of
      Just r -> Tuple k r
      Nothing -> case wm of
        CachedOnDisk c -> Tuple k
          { key: k
          , directDeps: c.directDeps
          , codeSize: c.codeSize
          , cargo: c.cargo
          , fresh: Nothing
          }
        FreshModule g _ _ -> Tuple k
          { key: k
          , directDeps: []
          , codeSize: String.length g.code
          , cargo: g.cargo
          , fresh: Just g
          }
    ) allModuleEntries

  let mainModuleSanitized = String.replaceAll (Pattern ".") (Replacement "_") mainModule
  when (libMode && not (Map.member mainModuleSanitized allModules)) $
    Exception.throw ("Library entry module '" <> mainModule <> "' not found; pass --main <Module>")
  let specModules =
        if Map.member "Test_Spec_Discovery" allModules then
          Array.mapMaybe
            (\(Tuple key wm) ->
              let
                info = case wm of
                  CachedOnDisk c -> Just { dotted: c.dottedName, exports: c.exports, hasAccessor: c.hasSpecAccessor }
                  FreshModule g _ _ -> map (\me ->
                    { dotted: me.dotted
                    , exports: me.exports
                    , hasAccessor: String.contains (Pattern ("pub fn " <> key <> "_spec()")) g.code
                    }) (Map.lookup key moduleExports)
              in case info of
                Just r | key /= "Test_Spec_Discovery" && Array.elem "spec" r.exports && r.hasAccessor ->
                  Just (Tuple r.dotted key)
                _ -> Nothing
            )
            allModuleEntries
        else []
  let runsAff = threaded && Map.member "Effect_Aff" allModules
  let usedValueEnums = valueEnumFieldsFromLayouts typedRecordLayouts

  let extraRootModKeys =
        (if Array.null specModules then [] else [ "Test_Spec_Discovery" ] <> map (\(Tuple _ key) -> key) specModules)
          <> (if runsAff then [ "Effect_Aff" ] else [])
          <> Array.filter (\m -> Map.member m allModules) (map _.modName usedValueEnums)
      allGroupNodes = map (\r -> { deps: r.directDeps, codeSize: r.codeSize }) resolvedAll
      reachableModSet = Grouping.reachableModules (Array.cons mainModuleSanitized extraRootModKeys) allGroupNodes
      activeModKeys = selectActiveWorkspaceModules
        { useGrouped, pruneUnreachable, threaded, reachableModSet, ffiPaths, decodeCrates: decodeCrateList
        , resolvedAll: map (\r -> { directDeps: r.directDeps, cargo: r.cargo, fresh: r.fresh }) resolvedAll
        }
      activeModSet = Set.fromFoldable activeModKeys
      activeCodeSize = foldl (\acc k -> acc + fromMaybe 0 (map _.codeSize (Map.lookup k allGroupNodes))) 0 activeModKeys
  releaseLtoEnv <- Process.lookupEnv "PURUST_RELEASE_LTO"
  let releaseProfileExtra = case releaseLtoEnv of
        Just "thin" -> "lto = \"thin\"\nincremental = false\ncodegen-units = 16\n"
        Just "fat" -> "lto = \"fat\"\nincremental = false\ncodegen-units = 1\n"
        Just "off" -> "incremental = true\ncodegen-units = 64\nlto = \"off\"\n"
        _ ->
          if Array.length activeModKeys <= 512 && activeCodeSize <= 12000000 then "lto = \"thin\"\n"
          else "incremental = true\ncodegen-units = 64\nlto = \"off\"\n"
      rawCrateRefs = Array.mapMaybe (\k ->
        map (\r -> { modKey: k, ffiPath: Map.lookup k ffiPaths, crates: decodeCrateList r.cargo }) (Map.lookup k resolvedAll)
      ) activeModKeys
      usesGpu = Array.any (\r -> Array.elem "purust_gpu" r.crates) rawCrateRefs
      crateRefs = map (\r -> r { crates = Array.filter (_ /= "purust_gpu") r.crates }) rawCrateRefs
  resolvedCargo <- case resolveWorkspaceCargo cargoCatalog threaded crateRefs of
    Left err -> Exception.throw err
    Right rc -> pure rc

  outExists <- FS.exists outDir
  when (not outExists) (FS.mkdir outDir)
  srcExists <- FS.exists (outDir <> "/src")
  when (not srcExists) (FS.mkdir (outDir <> "/src"))
  writeRuntime outDir

  mbGroupPlan <-
    if useGrouped then do
      let activeSet = Set.fromFoldable activeModKeys
          groupNodes = Map.filterKeys (\k -> Set.member k activeSet) allGroupNodes
      Just <$> Grouping.computeOrReuseGroupPlan devMode outDir mainModuleSanitized groupNodes
    else do
      let gpath = Grouping.groupsFilePath outDir
      hasOld <- FS.exists gpath
      when hasOld (FS.unlink gpath)
      pure Nothing

  let
    modToGroup = case mbGroupPlan of
      Just plan -> plan.modToGroup
      Nothing -> Map.empty
    crateNameFor k = fromMaybe ("Purs_" <> k) (Map.lookup k modToGroup)
    modRefFor k = Grouping.crateRefFor modToGroup k
    workspaceMemberNames = case mbGroupPlan of
      Just plan -> plan.groupOrder
      Nothing -> map (\k -> "Purs_" <> k) activeModKeys
    gpuMember = if usesGpu then "\"purust_gpu\", " else ""
    workspaceMembers = "\"perceus_ptr\", \"purust_core\", " <> gpuMember <> String.joinWith ", " (map (\m -> "\"" <> m <> "\"") workspaceMemberNames)
    mainCrateName = crateNameFor mainModuleSanitized
    extraRootCrates = Array.sort <<< Array.nub <<< Array.filter (_ /= mainCrateName) $ map crateNameFor extraRootModKeys
    extraRootDeps = String.joinWith "" (map (\c -> c <> " = { path = \"" <> c <> "\" }\n") extraRootCrates)
    registrations = String.joinWith "" (map (\(Tuple dotted key) ->
      "    " <> modRefFor "Test_Spec_Discovery" <> "::purust_register_spec(" <> show dotted <> ".to_string(), || purust_core::Value::Class(std::rc::Rc::new(" <> modRefFor key <> "::" <> key <> "_spec())));\n"
    ) specModules)
    valueEnumInit =
      if Array.null usedValueEnums then ""
      else
        let boxers = String.joinWith ", " (map (\e -> modRefFor e.modName <> "::" <> sanitizeIdentPure e.enumName <> "::__purust_box_u8") usedValueEnums)
            unboxers = String.joinWith ", " (map (\e -> modRefFor e.modName <> "::" <> sanitizeIdentPure e.enumName <> "::__purust_unbox_u8") usedValueEnums)
        in "    purust_core::__purust_init_value_enums([" <> boxers <> "], [" <> unboxers <> "]);\n"
    rootCargoToml =
      if libMode then
        Library.emitLibraryCargoToml
          { libName
          , workspaceMembers
          , workspaceDepsToml: resolvedCargo.workspaceDepsToml
          , releaseProfileExtra
          , mainCrateName
          , extraRootDeps
          , threaded
          , patchToml: resolvedCargo.patchToml
          }
      else
        "[workspace]\nmembers = [\n  " <> workspaceMembers <> "\n]\n\n"
          <> resolvedCargo.workspaceDepsToml
          <> "[package]\nname = \"purust_output\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n"
          <> "[profile.dev]\ndebug = false\ncodegen-units = 16\n\n"
          <> "[profile.release]\ndebug = false\nopt-level = 3\n" <> releaseProfileExtra <> "\n"
          <> "[dependencies]\n"
          <> mainCrateName <> " = { path = \"" <> mainCrateName <> "\" }\n"
          <> "purust_core = { path = \"purust_core\" }\n"
          <> extraRootDeps
          <> runtimeDependency threaded "perceus_ptr"
          <> "\n[target.'cfg(not(miri))'.dependencies]\nmimalloc = " <> resolvedCargo.mimallocSpec <> "\n"
          <> resolvedCargo.patchToml
  writeTextFileIfChanged (outDir <> "/Cargo.toml") rootCargoToml
  syncCargoLock cargoCatalog outDir

  if libMode then do
    let libEntry = Library.emitLibraryRs
          { mainModule
          , mainCrateName
          , threaded
          , runsAff
          , affModRef: modRefFor "Effect_Aff"
          , valueEnumInit
          , registrations
          }
    writeTextFileIfChanged (outDir <> "/src/lib.rs") (if threaded then threadedRust libEntry else libEntry)
    hasStaleMain <- FS.exists (outDir <> "/src/main.rs")
    when hasStaleMain (FS.unlink (outDir <> "/src/main.rs"))
  else do
    let nativeMain = case Map.lookup (mainModuleSanitized <> "_main") globalArities of
          Just (Func [ Unit ] _) -> true
          _ -> false
        runMain = if nativeMain
          then modRefFor mainModuleSanitized <> "::main(())"
          else "let _effect = " <> modRefFor mainModuleSanitized <> "::main();\n    (_effect.unwrap_func1())(purust_core::Value::Unit)"
        mainBody = if runsAff then modRefFor "Effect_Aff" <> "::purust_aff_run_main(|| {\n" <> registrations <> "    " <> runMain <> " });"
          else "purust_core::microtasks::run_main(|| {\n" <> registrations <> "    " <> runMain <> " });"
        immortalHeapDecls =
          if not threaded then
            "#[cfg(not(miri))]\nextern \"C\" {\n"
            <> "    fn mi_option_set_default(option: std::ffi::c_int, value: std::ffi::c_long);\n"
            <> "}\n"
            <> "#[cfg(not(miri))]\n#[global_allocator]\nstatic GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;\n\n"
          else
            "#[cfg(not(miri))]\nextern \"C\" {\n"
            <> "    fn mi_option_set_default(option: std::ffi::c_int, value: std::ffi::c_long);\n"
            <> "    fn mi_heap_new() -> *mut std::ffi::c_void;\n"
            <> "    fn mi_heap_malloc_aligned(heap: *mut std::ffi::c_void, size: usize, align: usize) -> *mut std::ffi::c_void;\n"
            <> "    fn mi_heap_zalloc_aligned(heap: *mut std::ffi::c_void, size: usize, align: usize) -> *mut std::ffi::c_void;\n"
            <> "    fn mi_heap_realloc_aligned(heap: *mut std::ffi::c_void, p: *mut std::ffi::c_void, newsize: usize, align: usize) -> *mut std::ffi::c_void;\n"
            <> "}\n"
            <> "#[cfg(not(miri))]\nstatic PURUST_IMMORTAL_HEAP: std::sync::OnceLock<usize> = std::sync::OnceLock::new();\n"
            <> "#[cfg(not(miri))]\nstatic PURUST_IMMORTAL_ACTIVE: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);\n"
            <> "#[cfg(not(miri))]\nstd::thread_local! {\n"
            <> "    static PURUST_ACTIVE_IMMORTAL_HEAP: std::cell::Cell<*mut std::ffi::c_void> = const { std::cell::Cell::new(std::ptr::null_mut()) };\n"
            <> "}\n"
            <> "#[cfg(not(miri))]\n#[cold]\n#[inline(never)]\n"
            <> "unsafe fn purust_alloc_immortal(layout: std::alloc::Layout) -> *mut u8 {\n"
            <> "    let h = PURUST_ACTIVE_IMMORTAL_HEAP.try_with(|c| c.get()).unwrap_or(std::ptr::null_mut());\n"
            <> "    if !h.is_null() { unsafe { mi_heap_malloc_aligned(h, layout.size(), layout.align()) as *mut u8 } }\n"
            <> "    else { unsafe { <mimalloc::MiMalloc as std::alloc::GlobalAlloc>::alloc(&mimalloc::MiMalloc, layout) } }\n"
            <> "}\n"
            <> "#[cfg(not(miri))]\n#[cold]\n#[inline(never)]\n"
            <> "unsafe fn purust_zalloc_immortal(layout: std::alloc::Layout) -> *mut u8 {\n"
            <> "    let h = PURUST_ACTIVE_IMMORTAL_HEAP.try_with(|c| c.get()).unwrap_or(std::ptr::null_mut());\n"
            <> "    if !h.is_null() { unsafe { mi_heap_zalloc_aligned(h, layout.size(), layout.align()) as *mut u8 } }\n"
            <> "    else { unsafe { <mimalloc::MiMalloc as std::alloc::GlobalAlloc>::alloc_zeroed(&mimalloc::MiMalloc, layout) } }\n"
            <> "}\n"
            <> "#[cfg(not(miri))]\n#[cold]\n#[inline(never)]\n"
            <> "unsafe fn purust_realloc_immortal(ptr: *mut u8, layout: std::alloc::Layout, new_size: usize) -> *mut u8 {\n"
            <> "    let h = PURUST_ACTIVE_IMMORTAL_HEAP.try_with(|c| c.get()).unwrap_or(std::ptr::null_mut());\n"
            <> "    if !h.is_null() { unsafe { mi_heap_realloc_aligned(h, ptr as *mut std::ffi::c_void, new_size, layout.align()) as *mut u8 } }\n"
            <> "    else { unsafe { <mimalloc::MiMalloc as std::alloc::GlobalAlloc>::realloc(&mimalloc::MiMalloc, ptr, layout, new_size) } }\n"
            <> "}\n"
            <> "#[cfg(not(miri))]\nstruct PurustMiMalloc;\n"
            <> "#[cfg(not(miri))]\nunsafe impl std::alloc::GlobalAlloc for PurustMiMalloc {\n"
            <> "    #[inline(always)]\n"
            <> "    unsafe fn alloc(&self, layout: std::alloc::Layout) -> *mut u8 {\n"
            <> "        if PURUST_IMMORTAL_ACTIVE.load(std::sync::atomic::Ordering::Relaxed) != 0 {\n"
            <> "            return unsafe { purust_alloc_immortal(layout) };\n"
            <> "        }\n"
            <> "        unsafe { mimalloc::MiMalloc.alloc(layout) }\n"
            <> "    }\n"
            <> "    #[inline(always)]\n"
            <> "    unsafe fn alloc_zeroed(&self, layout: std::alloc::Layout) -> *mut u8 {\n"
            <> "        if PURUST_IMMORTAL_ACTIVE.load(std::sync::atomic::Ordering::Relaxed) != 0 {\n"
            <> "            return unsafe { purust_zalloc_immortal(layout) };\n"
            <> "        }\n"
            <> "        unsafe { mimalloc::MiMalloc.alloc_zeroed(layout) }\n"
            <> "    }\n"
            <> "    #[inline(always)]\n"
            <> "    unsafe fn dealloc(&self, ptr: *mut u8, layout: std::alloc::Layout) {\n"
            <> "        unsafe { mimalloc::MiMalloc.dealloc(ptr, layout) }\n"
            <> "    }\n"
            <> "    #[inline(always)]\n"
            <> "    unsafe fn realloc(&self, ptr: *mut u8, layout: std::alloc::Layout, new_size: usize) -> *mut u8 {\n"
            <> "        if PURUST_IMMORTAL_ACTIVE.load(std::sync::atomic::Ordering::Relaxed) != 0 {\n"
            <> "            return unsafe { purust_realloc_immortal(ptr, layout, new_size) };\n"
            <> "        }\n"
            <> "        unsafe { mimalloc::MiMalloc.realloc(ptr, layout, new_size) }\n"
            <> "    }\n"
            <> "}\n"
            <> "#[cfg(not(miri))]\n#[global_allocator]\nstatic GLOBAL: PurustMiMalloc = PurustMiMalloc;\n\n"
            <> "#[cfg(not(miri))]\nunsafe fn purust_enter_immortal_heap() -> *mut std::ffi::c_void {\n"
            <> "    let heap = *PURUST_IMMORTAL_HEAP.get_or_init(|| unsafe { mi_heap_new() as usize }) as *mut std::ffi::c_void;\n"
            <> "    if heap.is_null() { return std::ptr::null_mut(); }\n"
            <> "    let prev = PURUST_ACTIVE_IMMORTAL_HEAP.try_with(|c| c.replace(heap)).unwrap_or(std::ptr::null_mut());\n"
            <> "    PURUST_IMMORTAL_ACTIVE.fetch_add(1, std::sync::atomic::Ordering::Relaxed);\n"
            <> "    ((prev as usize) | 1usize) as *mut std::ffi::c_void\n"
            <> "}\n"
            <> "#[cfg(not(miri))]\nunsafe fn purust_leave_immortal_heap(token: *mut std::ffi::c_void) {\n"
            <> "    let raw = token as usize;\n"
            <> "    if raw != 0 {\n"
            <> "        let prev = (raw & !1usize) as *mut std::ffi::c_void;\n"
            <> "        let _ = PURUST_ACTIVE_IMMORTAL_HEAP.try_with(|c| c.set(prev));\n"
            <> "        PURUST_IMMORTAL_ACTIVE.fetch_sub(1, std::sync::atomic::Ordering::Relaxed);\n"
            <> "    }\n"
            <> "}\n\n"
        immortalHeapInit =
          if not threaded then ""
          else "    #[cfg(not(miri))]\n    purust_core::module_values::register_immortal_heap_hooks(purust_enter_immortal_heap, purust_leave_immortal_heap);\n"
        mainEntry =
          immortalHeapDecls
          <> "fn main() {\n"
          <> "    // Avoid mid-run madvise TLB shootdowns across threads unless overridden by MIMALLOC_* env vars.\n"
          <> "    #[cfg(not(miri))]\n"
          <> "    unsafe {\n"
          <> "        mi_option_set_default(15, -1);\n"
          <> "        mi_option_set_default(4, 1);\n"
          <> "    }\n"
          <> immortalHeapInit
          <> valueEnumInit
          <> "    // Deeply recursive PureScript programs (and their drops) need more than\n"
          <> "    // the platform default; run on a thread with a large, configurable stack.\n"
          <> "    let stack_size = std::env::var(\"PURUST_STACK_SIZE\")\n"
          <> "        .ok()\n"
          <> "        .and_then(|value| value.parse::<usize>().ok())\n"
          <> "        .filter(|size| *size > 0)\n"
          <> "        .unwrap_or(if cfg!(miri) { 8 * 1024 * 1024 } else { 1024 * 1024 * 1024 });\n"
          <> (if threaded then "    let _phase_arena = if cfg!(miri) { perceus_ptr::PhaseArena::enter() } else { perceus_ptr::PhaseArena::enter_process() };\n" else "")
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
          <> (if threaded then "    drop(_phase_arena);\n" else "")
          <> "    purust_core::microtasks::finish_process();\n"
          <> "}\n"
    writeTextFileIfChanged (outDir <> "/src/main.rs") (if threaded then threadedRust mainEntry else mainEntry)
    hasStaleLib <- FS.exists (outDir <> "/src/lib.rs")
    when hasStaleLib (FS.unlink (outDir <> "/src/lib.rs"))

  arenaRecordsEnv <- Process.lookupEnv "PURUST_ARENA_RECORDS"
  let useArenaRecords = threaded && arenaRecordsEnv /= Just "0"
  emitCoreCrate outDir threaded allCoreTokens (Just (coreUsage { pruneUnused = useGrouped, arenaRecords = useArenaRecords })) fieldRenameMap typedRecordLayouts allShapes
  when usesGpu do
    let gpuDir = outDir <> "/purust_gpu"
    ensureDir gpuDir
    ensureDir (gpuDir <> "/src")
    writeTextFileIfChanged (gpuDir <> "/Cargo.toml") gpuRuntimeCrateCargo
    writeTextFileIfChanged (gpuDir <> "/src/lib.rs") (if threaded then threadedRust gpuRuntimeCrateLib else gpuRuntimeCrateLib)

  { perceusPlan, perceusChanged } <-
    if not threaded then
      pure { perceusPlan: { perceusTypes: [], pureFfiMods: Set.empty, planKey: "" }, perceusChanged: false }
    else do
      mbSaved <- PerceusLowering.loadPerceusCache outDir
      let savedMods = case mbSaved of
            Just s -> s.modules
            Nothing -> Map.empty
          resolvedArr = Map.toUnfoldable resolvedAll :: Array (Tuple String ResolvedMeta)
      infoArr <- Parallel.parMapEffect jobs (\(Tuple k r) -> case r.fresh of
        Just g -> pure $ Just $ Tuple k (PerceusLowering.extractModulePerceusInfo k g.code)
        Nothing -> case Map.lookup k savedMods of
          Just info -> pure $ Just $ Tuple k info
          Nothing -> do
            mbG <- loadCachedRust k
            pure $ map (\g -> Tuple k (PerceusLowering.extractModulePerceusInfo k g.code)) mbG
      ) resolvedArr
      let infoMap = Map.fromFoldable (Array.catMaybes infoArr)
          planP = PerceusLowering.computePerceusPlan infoMap
          changed = case mbSaved of
            Just s -> s.planKey /= planP.planKey
            Nothing -> true
      when changed (PerceusLowering.savePerceusCache outDir planP.planKey infoMap)
      pure { perceusPlan: planP, perceusChanged: changed }

  pruneStaleCrateDirs outDir (Set.fromFoldable workspaceMemberNames)

  case mbGroupPlan of
    Nothing ->
      emitUngroupedCrates jobs outDir threaded perceusPlan perceusChanged resolvedCargo.cargoKeyByIdent activeModSet resolvedAll freshResolvedArr loadCachedRust
    Just plan ->
      emitGroupedCrates jobs outDir threaded perceusPlan perceusChanged resolvedCargo.cargoKeyByIdent mainModuleSanitized plan resolvedAll loadCachedRust

pruneStaleCrateDirs :: String -> Set.Set String -> Effect Unit
pruneStaleCrateDirs outDir activeMembers = do
  entries <- FS.readdir outDir
  for_ entries \name ->
    when (isGeneratedCrateDir name && not (Set.member name activeMembers)) do
      FS.rm' (outDir <> "/" <> name) { force: true, maxRetries: 1, recursive: true, retryDelay: 50 }
  where
  isGeneratedCrateDir name =
    String.indexOf (Pattern "Purs_") name == Just 0
      || (case String.stripPrefix (Pattern "purs_g") name of
            Just rest -> not (String.null rest) && Array.all (\c -> c >= '0' && c <= '9') (SCU.toCharArray rest)
            Nothing -> false)

emitCoreCrate
  :: String
  -> Boolean
  -> Array String
  -> Maybe CoreUsageFilter
  -> Map String String
  -> TypedRecordLayouts
  -> Array String
  -> Effect Unit
emitCoreCrate outDir threaded allCoreTokens mbCoreUsage fieldRenameMap typedRecordLayouts allShapes = do
  let coreDir = outDir <> "/purust_core"
  ensureDir coreDir
  ensureDir (coreDir <> "/src")
  writeTextFileIfChanged (coreDir <> "/Cargo.toml") ("[package]\nname = \"purust_core\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> runtimeDependency threaded "../perceus_ptr")
  exeFp <- Bin.exeFingerprint
  let coreLibPath = coreDir <> "/src/lib.rs"
      coreStampPath = coreDir <> "/.purust-core.sha"
      coreTokensKey = case mbCoreUsage of
        Just u ->
          let b0 = if u.pruneUnused then allCoreTokens else Array.cons "__all__" allCoreTokens
          in if u.arenaRecords then Array.cons "__arena_records__" b0 else b0
        Nothing -> [ "__all__" ]
      coreInputHash = hashCoreInputs exeFp threaded coreTokensKey fieldRenameMap typedRecordLayouts allShapes
  coreLibExists <- FS.exists coreLibPath
  coreStampMatches <- if coreLibExists then do
      stampExists <- FS.exists coreStampPath
      if stampExists then (_ == coreInputHash) <$> FS.readTextFile UTF8 coreStampPath
      else pure false
    else pure false
  when (not coreStampMatches) do
    let preludeRsContent = (if threaded then threadedPrelude else identity) (codegenPreludeWithRenamesTypedLayoutsAndUsage mbCoreUsage fieldRenameMap typedRecordLayouts allShapes)
        -- Explicit O(1) Send/Sync impls for Value in threaded mode avoid rustc
        -- recursively expanding all specialized Record_* variants on every
        -- trait check (e.g. Box/Arc<dyn Any + Send + Sync>).
        threadedValueSendSync =
          if threaded then
            "\nunsafe impl Send for Value {}\nunsafe impl Sync for Value {}\nconst _: fn() = || {\n    fn assert_send_sync<T: Send + Sync>() {}\n    assert_send_sync::<PurustShared>();\n    assert_send_sync::<PurustPerceus>();\n    assert_send_sync::<PursString>();\n    assert_send_sync::<TypedFuncBox>();\n    assert_send_sync::<std::sync::Arc<dyn NativeRecord>>();\n    assert_send_sync::<std::sync::Arc<NativeArrayOwner>>();\n    assert_send_sync::<perceus_ptr::PerceusPtr<Thunk>>();\n    assert_send_sync::<perceus_ptr::PerceusPtr<RecordFields>>();\n};\n"
          else ""
    writeTextFileIfChanged coreLibPath (preludeRsContent <> threadedValueSendSync <> "\npub mod microtasks {\n"
      <> (if threaded then threadedRust microtasksSource else microtasksSource) <> "\n}\n")
    FS.writeTextFile UTF8 coreStampPath coreInputHash

emitUngroupedCrates
  :: Int
  -> String
  -> Boolean
  -> PerceusLowering.PerceusPlan
  -> Boolean
  -> Map String String
  -> Set.Set String
  -> Map String ResolvedMeta
  -> Array (Tuple String ResolvedMeta)
  -> (String -> Effect (Maybe GeneratedModule))
  -> Effect (Map String WrittenCrateShas)
emitUngroupedCrates jobs outDir threaded perceusPlan perceusChanged cargoKeyByIdent activeModSet resolvedAll freshResolvedArr loadCachedRust = do
  let rawTargets =
        if perceusChanged then (Map.toUnfoldable resolvedAll :: Array (Tuple String ResolvedMeta))
        else freshResolvedArr
      targets = Array.filter (\(Tuple k _) -> Set.member k activeModSet) rawTargets
      prunedFreshShas = Array.mapMaybe (\(Tuple k r) ->
        if Set.member k activeModSet then Nothing
        else Just $ Tuple k { libRsSha: "", cargoTomlSha: "", directDeps: r.directDeps, codeSize: r.codeSize }
      ) freshResolvedArr
  written <- Parallel.parMapEffect jobs (\(Tuple k r) -> do
    mbGen <- case r.fresh of
      Just g -> pure (Just g)
      Nothing -> loadCachedRust k
    case mbGen of
      Nothing -> pure Nothing
      Just g -> do
        let modDir = outDir <> "/Purs_" <> k
        ensureDir modDir
        ensureDir (modDir <> "/src")
        let allCrates = decodeCrateList r.cargo
            gpuDep = if Array.elem "purust_gpu" allCrates then "purust_gpu = { path = \"../purust_gpu\" }\n" else ""
            extDeps = renderCrateWorkspaceDeps cargoKeyByIdent (Array.filter (_ /= "purust_gpu") allCrates)
            pursDeps = String.joinWith "" (map (\i -> "Purs_" <> i <> " = { path = \"../Purs_" <> i <> "\" }\n") r.directDeps)
            modDeps = "purust_core = { path = \"../purust_core\" }\n"
              <> gpuDep
              <> runtimeDependency threaded "../perceus_ptr"
              <> extDeps
              <> pursDeps
            modCargoToml = "[package]\nname = \"Purs_" <> k <> "\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> modDeps
        writeTextFileIfChanged (modDir <> "/Cargo.toml") modCargoToml
        let newImportsRust = String.joinWith "\n" (map (\i -> "use Purs_" <> i <> "::*;") r.directDeps)
            strippedV = stripExistingPursImports g.code
            withImports = String.replace (Pattern "use purust_core::*;\n") (Replacement ("use purust_core::*;\n" <> newImportsRust <> "\n")) strippedV
            finalCode =
              if threaded then threadedModuleRust k perceusPlan.perceusTypes (Set.member k perceusPlan.pureFfiMods) withImports
              else withImports
        writeTextFileIfChanged (modDir <> "/src/lib.rs") finalCode
        pure $ Just $ Tuple k
          { libRsSha: Bin.sha256Utf8 finalCode
          , cargoTomlSha: Bin.sha256Utf8 modCargoToml
          , directDeps: r.directDeps
          , codeSize: r.codeSize
          }
  ) targets
  pure (Map.fromFoldable (Array.catMaybes written <> prunedFreshShas))

emitGroupedCrates
  :: Int
  -> String
  -> Boolean
  -> PerceusLowering.PerceusPlan
  -> Boolean
  -> Map String String
  -> String
  -> Grouping.GroupPlan
  -> Map String ResolvedMeta
  -> (String -> Effect (Maybe GeneratedModule))
  -> Effect (Map String WrittenCrateShas)
emitGroupedCrates jobs outDir threaded perceusPlan perceusChanged cargoKeyByIdent mainKey plan resolvedAll loadCachedRust = do
  let soloMainName = "Purs_" <> mainKey
      reemitAll = plan.repartitioned || perceusChanged
      dirtyGroups = Set.fromFoldable $ Array.mapMaybe (\(Tuple k r) -> case r.fresh of
        Just _ -> Map.lookup k plan.modToGroup
        Nothing -> Nothing
      ) (Map.toUnfoldable resolvedAll :: Array (Tuple String ResolvedMeta))
      groupsToUpdate =
        if reemitAll then plan.groupOrder
        else Array.filter (\g -> Set.member g dirtyGroups) plan.groupOrder
  -- 1. Emit Cargo.toml and src/lib.rs for updated (or all, when repartitioned) group crates in parallel.
  groupTomlShasArr <- Parallel.parMapEffect jobs (\gname -> do
    let members = fromMaybe [] (Map.lookup gname plan.groupMembers)
        isSoloMain = gname == soloMainName
        gdir = outDir <> "/" <> gname
    ensureDir gdir
    ensureDir (gdir <> "/src")
    when (not isSoloMain) (ensureDir (gdir <> "/src/mods"))
    let depGroups = Array.sort <<< Array.nub $ Array.concatMap (\m ->
          case Map.lookup m resolvedAll of
            Nothing -> []
            Just r -> Array.mapMaybe (\d ->
              case Map.lookup d plan.modToGroup of
                Just dg | dg /= gname -> Just dg
                _ -> Nothing
            ) r.directDeps
        ) members
        groupCrates = Array.concatMap (\m ->
          case Map.lookup m resolvedAll of
            Nothing -> []
            Just r -> decodeCrateList r.cargo
        ) members
        gpuDep = if Array.elem "purust_gpu" groupCrates then "purust_gpu = { path = \"../purust_gpu\" }\n" else ""
        extDeps = renderCrateWorkspaceDeps cargoKeyByIdent (Array.filter (_ /= "purust_gpu") groupCrates)
        groupDeps =
          "purust_core = { path = \"../purust_core\" }\n"
            <> gpuDep
            <> runtimeDependency threaded "../perceus_ptr"
            <> String.joinWith "" (map (\dg -> dg <> " = { path = \"../" <> dg <> "\" }\n") depGroups)
            <> extDeps
        groupCargoToml =
          "[package]\nname = \"" <> gname <> "\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\n[dependencies]\n" <> groupDeps
    writeTextFileIfChanged (gdir <> "/Cargo.toml") groupCargoToml
    when (not isSoloMain) do
      writeTextFileIfChanged (gdir <> "/src/lib.rs") (Grouping.emitGroupLibRs members)
      when reemitAll do
        let keepFiles = Set.fromFoldable (map (\m -> "Purs_" <> m <> ".rs") members)
        modFiles <- FS.readdir (gdir <> "/src/mods")
        for_ modFiles \fname ->
          when (String.indexOf (Pattern "Purs_") fname == Just 0 && not (Set.member fname keepFiles)) do
            FS.unlink (gdir <> "/src/mods/" <> fname)
    pure (Tuple gname (Bin.sha256Utf8 groupCargoToml))
  ) groupsToUpdate
  let groupTomlShaMap = Map.fromFoldable groupTomlShasArr

  -- 2. Emit module .rs files: always fresh reachable modules, plus all reachable modules when repartitioned.
  let allResolvedArr = Map.toUnfoldable resolvedAll :: Array (Tuple String ResolvedMeta)
      activeResolvedArr = Array.filter (\(Tuple k _) -> Map.member k plan.modToGroup) allResolvedArr
      prunedFreshShas = Array.mapMaybe (\(Tuple k r) ->
        if Map.member k plan.modToGroup then Nothing
        else case r.fresh of
          Nothing -> Nothing
          Just _ -> Just $ Tuple k
            { libRsSha: ""
            , cargoTomlSha: ""
            , directDeps: r.directDeps
            , codeSize: r.codeSize
            }
      ) allResolvedArr
      toWrite =
        if reemitAll then activeResolvedArr
        else Array.filter (\(Tuple _ r) -> case r.fresh of
          Just _ -> true
          Nothing -> false
        ) activeResolvedArr
  written <- Parallel.parMapEffect jobs (\(Tuple k r) -> do
    mbGen <- case r.fresh of
      Just g -> pure (Just g)
      Nothing -> loadCachedRust k
    case mbGen of
      Nothing -> pure Nothing
      Just g -> do
        let gname = fromMaybe ("Purs_" <> k) (Map.lookup k plan.modToGroup)
            isSubmod = gname /= "Purs_" <> k
            targetPath =
              if isSubmod then outDir <> "/" <> gname <> "/src/mods/Purs_" <> k <> ".rs"
              else outDir <> "/" <> gname <> "/src/lib.rs"
            wrapped = Grouping.wrapGroupedModuleSource k gname isSubmod r.directDeps plan.modToGroup g.code
            finalCode =
              if threaded then threadedModuleRust k perceusPlan.perceusTypes (Set.member k perceusPlan.pureFfiMods) wrapped
              else wrapped
        writeTextFileIfChanged targetPath finalCode
        pure $ Just $ Tuple k
          { libRsSha: Bin.sha256Utf8 finalCode
          , cargoTomlSha: fromMaybe "" (Map.lookup gname groupTomlShaMap)
          , directDeps: r.directDeps
          , codeSize: r.codeSize
          }
  ) toWrite
  pure (Map.fromFoldable (Array.catMaybes written <> prunedFreshShas))

ensureDir :: String -> Effect Unit
ensureDir dir = do
  exists <- FS.exists dir
  when (not exists) (FS.mkdir dir)

hashCoreInputs
  :: String
  -> Boolean
  -> Array String
  -> Map String String
  -> TypedRecordLayouts
  -> Array String
  -> String
hashCoreInputs exeFp threaded tokens fieldRenameMap typedRecordLayouts allShapes =
  let
    renStr = String.joinWith "," $ map (\(Tuple k v) -> k <> "=" <> v) (Map.toUnfoldable fieldRenameMap :: Array _)
    kindTag = case _ of
      FieldInt -> "I"
      FieldNumber -> "N"
      FieldFloat32 -> "F"
      FieldBoolean -> "B"
      FieldChar -> "C"
      FieldValueEnum mn en id_ -> "E:" <> mn <> ":" <> en <> ":" <> show id_
      FieldRecord sn b a -> "R:" <> sn <> ":" <> show b <> ":" <> show a
    refKindTag = case _ of
      FieldString -> "S"
      FieldBoxedRecord sn -> "BR:" <> sn
      FieldPerceus -> "P"
      FieldBoxedArray -> "BA"
    layoutsStr = String.joinWith ";" $ map (\(Tuple sn fm) ->
      sn <> ":" <> String.joinWith "," (map (\(Tuple f fk) -> f <> "=" <> kindTag fk) (Map.toUnfoldable fm :: Array _))
    ) (Map.toUnfoldable (copyLayoutsOf typedRecordLayouts) :: Array _)
    refLayoutsStr = String.joinWith ";" $ map (\(Tuple sn fm) ->
      sn <> ":" <> String.joinWith "," (map (\(Tuple f rk) -> f <> "=" <> refKindTag rk) (Map.toUnfoldable fm :: Array _))
    ) (Map.toUnfoldable (refLayoutsOf typedRecordLayouts) :: Array _)
  in
    Bin.sha256Utf8 $ String.joinWith "\x00"
      [ "core-v10"
      , exeFp
      , show threaded
      , String.joinWith "," tokens
      , renStr
      , layoutsStr
      , refLayoutsStr
      , String.joinWith ";" allShapes
      ]

stripExistingPursImports :: String -> String
stripExistingPursImports src =
  String.joinWith "\n" (Array.filter (\l -> not (String.indexOf (Pattern "use Purs_") l == Just 0 && String.contains (Pattern "::*;") l)) (String.split (Pattern "\n") src))
