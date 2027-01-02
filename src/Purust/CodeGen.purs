-- | Rust code generation entrypoint and expression emission hub.
module Purust.CodeGen
  ( codegenModule
  , codegenModuleWithValueEnums
  , codegenModuleWithOptions
  , codegenModuleWithLayouts
  , codegenModuleWithTypedLayouts
  , codegenModuleWithLayoutsAndEffs
  , codegenModuleWithMode
  , codegenModuleWithAutoPar
  , codegenModuleWithRouting
  , codegenModuleWithCross
  , codegenModuleWithCrossRouting
  , codegenModuleWithFullCross
  , codegenModuleWithFullCrossPruned
  , module TypeReprReExport
  , module LoopAnalysisReExport
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendModule)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.LocalNames (renameLocals)
import Purust.Analysis.ReturnCells (rewriteReturns)
import Purust.Analysis.ChildCalls as ChildCalls
import Purust.Analysis.ChildBranches as ChildBranches
import Purust.Analysis.FieldPermutations (fieldPermutation)
import Purust.Analysis.FieldPermutationPrinter (permutationFunction)
import Purust.Analysis.ChildBranchPrinter (predicateFunction)
import Purust.Analysis.RecordLayouts (RecordFieldKind, TypedRecordLayouts, emptyTypedRecordLayouts, fromCopyLayouts)
import Purust.Analysis.ClassFields (superclassFields)
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.Opt.ClosureDefunc (optimizeClosureDefunc)
import Purust.Opt.TailStepOpt (optimizeTailStepLoops)
import Purust.Opt.ThunkFusion (optimizeThunkProducers)
import Purust.Opt.ListFusion (optimizeListPipelines)
import Purust.Opt.LinearListFusion (computeLinearListFns)
import Purust.Opt.RecordScalarization (optimizeRecordLoops)
import Purust.Opt.ProductLoopScalarization (optimizeProductLoops)
import Purust.Opt.ChurchElimOpt (optimizeChurchElims)
import Purust.Opt.FunctionFusion (countedFunctionProducers)
import Purust.Opt.DecoderSchemas (specializeDecoderSchemas)
import Purust.Opt.BalancedLoop (prepareBalancedLoops)
import Purust.Opt.ArenaRegion.Analysis (collectArenaAdts, collectArenaFns)
import Purust.Opt.ArenaRegion.Emit (emitArenaAdtDefs, emitArenaCompanions)
import Purust.Opt.PrivateArcAdts (computePrivateArcAdts, promotePrivateArcAdts)
import Purust.Opt.ScopedEnvMap (collectScopedEnvFns)
import Purust.Opt.GenericFusion (optimizeGenericInstances)
import Purust.Opt.EndoWorkers (optimizeEndoWorkers)
import Purust.PerceusLowering (emitClassFreezeAndAdt, emitEnumFreezeAndAdt, isArenaEligibleAdt)
import Purust.Opt.CatamorphismFusion (optimizeCatamorphismFusion)
import Purust.ListIntrinsics as ListIntrinsics
import Purust.CodeGen.Array.ConstSliceOpt (computeConstStaticSliceCafs)
import Purust.CodeGen.Array.FlatRecFns (computeFlatRecFns)
import Purust.Opt.LoopVecOpt (computeConstCharArrays, computeRoStrMapForeachStrFns)
import Purust.Opt.UnboxedRecState (analyzeUnboxedRecStateFns)
import Purust.Opt.EqFoldBack (foldInlinedEqBranches)
import Purust.MapIntrinsics as MapIntrinsics
import Purust.Opt.StateIdentityOps as StateIdentityOps
import PureScript.Backend.Optimizer.CoreFn (Ann, ClassDecl, ExprType(..), Ident(..), Literal(..), Module(..), Prop(..), ProperName(..), Qualified(..))
import Data.List as List
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (DirectEffFnInfo, STWorkerSpec, UnboxedRetKind(..))
import Purust.CodeGen.ReuseContextOps (emptyReuseContext)
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, extractAllArgTypes, extractFinalRetType, extractAbsParams, uncurriedFnSignature, stripCodegenWrappers, directCallName, extractDirectAbsParams, freeVariables, recordFieldIdent, sanitizeIdent)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (copyScalarType, computeLocalCtorHelpers, computeLocalRecordHelpers)
import Purust.CodeGen.Array.STWorkerCross (computeModuleSTWorkersWithBorrows, computeSyncedLocalDirectEffFns, refineLocalDirectEffBorrows)
import Purust.CodeGen.Array.AutoPar (computeModulePureFnsWithExternal)
import Purust.CodeGen.Array.RoutingTypes (CrossModuleRouting, emptyCrossModuleRouting)
import Purust.CodeGen.Array.EmitConstTraverse (computeModulePhantomFunctors)
import Purust.CodeGen.Map.Analysis (computeLocalFoldStepFns)
import Purust.CodeGen.Map.RoAnalysis (computeRoStrMapFns)
import Purust.CodeGen.List.SpineFusion (analyzeSpineConsumers, analyzeSpineProducers)
import Purust.CodeGen.List.FilterAnalysis (computeEndoListBuilders)
import Purust.CodeGen.Loop.Analysis (computeLocalAndExportedStrBorrowFns, computeModuleRcPborrowWithExports, computeModuleUnboxedRetFnsWithExports, computeAdtBorrowFns, computeUnboxedRetFns, computeCowStrTupleFns)
import Purust.CodeGen.Loop.ValBorrowFns (computeSyncedLocalValBorrowFns)
import Purust.CodeGen.Loop.TcoRecordParam (computeTcoRecValFns)
import Purust.CodeGen.Loop.SliceForwardFns (computeSliceForwardFns)
import Purust.CodeGen.CompanionAnalysis (computeHoSpecFns, computeLocalEqWorkers, computeRevAccListBuilders)
import Purust.CodeGen.CompanionPruning (computeAsciiBorrowMaps, pruneDeadPrivateCompanions)
import Purust.CodeGen.Bindings (PrivateCompanion, codegenBindingGroup, codegenBindingGroupSplit)
import Purust.Opt.StringIntoOpt (computeOptStringIntoFns, computeSyncedLocalStringIntoFns)
import Purust.Opt.STStringBuilder (computeModuleSTStringBuilderWorkersWithExports)
import Purust.CodeGen.Expr (codegenExpr_)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), classifyEnumField, declHasUnboxedFields, enumFieldRustType, enumFieldStoreFromAbi, enumFieldTakeDummy)
import Purust.CodeGen.TypeRepr (codegenPrelude, codegenPreludeWithRenames, codegenPreludeWithRenamesAndLayouts, fieldRenames, recordFieldIdent, recordStructName, sanitizeIdent, getArity, extractAllArgTypes, extractFinalRetType, codegenExprType, codegenExprTypeWithValueEnums, uncurriedFnSignature) as TypeReprReExport
import Purust.CodeGen.Loop.Analysis (computeModuleRcPborrowFns, computeModuleStrBorrowFns, computeModuleUnboxedRetFns) as LoopAnalysisReExport

-- Callers without declaration metadata retain Rc layout; CLI supplies global enums.
codegenModule :: Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModule = codegenModuleWithValueEnums Set.empty
codegenModuleWithValueEnums :: ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithValueEnums = codegenModuleWithOptions { threaded: false, moduleValues: Set.empty, moduleExports: Set.empty, fieldRenames: Map.empty, knownRecordShapes: Set.empty, jsonSchemas: true, jsonLayouts: true, jsonArrays: true, uncurriedFns: Set.empty, externalStrBorrowFns: Map.empty }
codegenModuleWithOptions :: { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithOptions = codegenModuleWithTypedLayouts emptyTypedRecordLayouts
codegenModuleWithTypedLayouts :: TypedRecordLayouts -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithTypedLayouts = codegenModuleCore false emptyCrossModuleRouting false true false false Set.empty Map.empty Map.empty Map.empty Map.empty
codegenModuleWithLayouts :: Map.Map String (Map.Map String RecordFieldKind) -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithLayouts = codegenModuleWithLayoutsAndEffs Set.empty Map.empty
codegenModuleWithLayoutsAndEffs :: Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Map.Map String RecordFieldKind) -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithLayoutsAndEffs phantoms effs = codegenModuleWithMode false phantoms effs Map.empty
codegenModuleWithMode :: Boolean -> Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Set.Set Int) -> Map.Map String (Map.Map String RecordFieldKind) -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithMode devMode = codegenModuleWithAutoPar devMode true
codegenModuleWithAutoPar :: Boolean -> Boolean -> Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Set.Set Int) -> Map.Map String (Map.Map String RecordFieldKind) -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithAutoPar devMode autoPar = codegenModuleWithRouting devMode autoPar false
codegenModuleWithRouting :: Boolean -> Boolean -> Boolean -> Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Set.Set Int) -> Map.Map String (Map.Map String RecordFieldKind) -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithRouting = codegenModuleWithCrossRouting emptyCrossModuleRouting
codegenModuleWithCrossRouting :: CrossModuleRouting -> Boolean -> Boolean -> Boolean -> Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Set.Set Int) -> Map.Map String (Map.Map String RecordFieldKind) -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithCrossRouting crossRouting devMode autoPar autoGpu phantoms effs pborrows = codegenModuleWithFullCross crossRouting devMode autoPar autoGpu false phantoms effs pborrows Map.empty Map.empty
codegenModuleWithCross :: Boolean -> Boolean -> Boolean -> Boolean -> Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Set.Set Int) -> Map.Map String UnboxedRetKind -> Map.Map String (Map.Map String RecordFieldKind) -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithCross devMode autoPar autoGpu emitCrossUnboxed phantoms effs pborrows unb = codegenModuleWithFullCross emptyCrossModuleRouting devMode autoPar autoGpu emitCrossUnboxed phantoms effs pborrows unb Map.empty
codegenModuleWithFullCross :: CrossModuleRouting -> Boolean -> Boolean -> Boolean -> Boolean -> Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Set.Set Int) -> Map.Map String UnboxedRetKind -> Map.Map String STWorkerSpec -> Map.Map String (Map.Map String RecordFieldKind) -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithFullCross crossRouting devMode autoPar autoGpu emitCrossUnboxed phantoms effs pborrows unboxedRet externalSTWorkers copyLayouts =
  codegenModuleCore false crossRouting devMode autoPar autoGpu emitCrossUnboxed phantoms effs pborrows unboxedRet externalSTWorkers (fromCopyLayouts copyLayouts)
codegenModuleWithFullCrossPruned :: CrossModuleRouting -> Boolean -> Boolean -> Boolean -> Boolean -> Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Set.Set Int) -> Map.Map String UnboxedRetKind -> Map.Map String STWorkerSpec -> TypedRecordLayouts -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithFullCrossPruned = codegenModuleCore true
codegenModuleCore :: Boolean -> CrossModuleRouting -> Boolean -> Boolean -> Boolean -> Boolean -> Set.Set String -> Map.Map String DirectEffFnInfo -> Map.Map String (Set.Set Int) -> Map.Map String UnboxedRetKind -> Map.Map String STWorkerSpec -> TypedRecordLayouts -> { threaded :: Boolean, moduleValues :: Set Ident, moduleExports :: Set Ident, fieldRenames :: Map.Map String String, knownRecordShapes :: Set String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String, externalStrBorrowFns :: Map.Map String (Set.Set Int) } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleCore pruneCompanions crossRouting devMode autoPar autoGpu emitCrossUnboxed externalPhantomFunctors externalDirectEffFns externalFfiPborrows externalUnboxedRetFns externalSTWorkers typedRecordLayouts options inputValueEnums inputArities globalClassFields (Module coreFnMod) inputMod =
  let
    modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap inputMod.name)
    schemas = if not devMode && options.jsonSchemas then specializeDecoderSchemas options.jsonLayouts options.jsonArrays (codegenExprTypeWithValueEnums inputValueEnums modNameStr false) sanitizeIdent inputArities (Module coreFnMod) inputMod
      else { module: inputMod, arities: inputArities, code: "" }
    baseLocalReserved = Set.fromFoldable $
      map (\(Ident n) -> sanitizeIdent n) (Array.fromFoldable options.moduleExports)
        <> Array.concatMap (\d -> map (\c -> sanitizeIdent c.name) d.constructors) coreFnMod.dataDecls
        <> Array.concatMap (map (\(Tuple (Ident n) _) -> sanitizeIdent n) <<< _.bindings) schemas.module.bindings
    defunc = if devMode
      then { bindings: schemas.module.bindings, dataDecls: coreFnMod.dataDecls, arities: Map.empty, valueEnums: Set.empty }
      else optimizeClosureDefunc sanitizeIdent baseLocalReserved schemas.module.name options.moduleExports (not (Map.isEmpty schemas.module.foreign)) coreFnMod.dataDecls schemas.arities schemas.module.bindings
    valueEnums = Set.union inputValueEnums defunc.valueEnums
    moduleDataDecls = defunc.dataDecls
    tailSteppedBindings = if devMode then defunc.bindings else optimizeTailStepLoops schemas.module.name moduleDataDecls defunc.bindings
    backendMod = schemas.module { bindings = tailSteppedBindings, dataDecls = moduleDataDecls }
    schemasAritiesMap = if Map.isEmpty defunc.arities then schemas.arities else Map.union defunc.arities schemas.arities
    renames = options.fieldRenames
    enumFieldKindFor declName ctorName idx fTy = classifyEnumField devMode typedRecordLayouts renames options.knownRecordShapes valueEnums schemasAritiesMap globalClassFields modNameStr declName ctorName idx fTy
    declHasUnboxed decl = declHasUnboxedFields devMode typedRecordLayouts renames options.knownRecordShapes valueEnums schemasAritiesMap globalClassFields modNameStr decl

    scalarDummyFor declName ctorName idx fieldTy = case enumFieldKindFor declName ctorName idx fieldTy of
      EnumFieldDefault -> case codegenExprTypeWithValueEnums valueEnums modNameStr false fieldTy of
        "i64" -> Just "0_i64"
        "f64" -> Just "0.0_f64"
        "bool" -> Just "false"
        "char" -> Just "'\\0'"
        "()" -> Just "()"
        "crate::UnknownType" -> Just "purust_core::Value::Unit"
        "purust_core::Value" -> Just "purust_core::Value::Unit"
        _ -> Nothing
      k -> enumFieldTakeDummy k
    takeDummyForDecl decl = case Array.find (Array.null <<< _.fields) decl.constructors of
      Just ctor -> Just ("Self::" <> sanitizeIdent ctor.name)
      Nothing -> Array.findMap (\ctor ->
        map (\args -> "Self::" <> sanitizeIdent ctor.name <> "(" <> String.joinWith ", " args <> ")")
          (traverse identity (Array.mapWithIndex (scalarDummyFor decl.name ctor.name) ctor.fields))
      ) decl.constructors
    localTakeDummies = Map.fromFoldable $ Array.mapMaybe (\decl ->
      if isValueEnum valueEnums modNameStr decl.name then Nothing
      else
        let enumName = sanitizeIdent decl.name
        in map (\d -> Tuple ("crate::" <> enumName) (String.replace (Pattern "Self::") (Replacement ("crate::" <> enumName <> "::")) d)) (takeDummyForDecl decl)
    ) moduleDataDecls

    -- ADT enum definitions
    hasStandardMap = modNameStr == "Data_Map_Internal"
      && MapIntrinsics.hasStandardMapAdt moduleDataDecls
      && Map.member "Data_Tuple_Tuple" schemasAritiesMap
      && Map.member "Data_Maybe_Just" schemasAritiesMap
      && Map.member "Data_Ord_ordInt" schemasAritiesMap
    enumsCode = String.joinWith "\n" $ map (\decl ->
      let 
        enumName = sanitizeIdent decl.name
        baseCtors = map (\ctor ->
          let ctorNameClean = sanitizeIdent ctor.name
              fields = Array.mapWithIndex (\idx fieldTy -> enumFieldRustType valueEnums modNameStr (enumFieldKindFor decl.name ctor.name idx fieldTy) fieldTy) ctor.fields
          in "    " <> ctorNameClean <> if Array.length fields > 0 then "(" <> String.joinWith ", " fields <> ")" else ""
        ) decl.constructors
        ctors =
          if hasStandardMap && enumName == "Map" then
            baseCtors <>
              [ "    IntWin(Box<__PurustDenseIntWin>)"
              , "    IntTree(__PurustCowBTree<i64>)"
              , "    PairTree(Box<__PurustPairMap>)"
              , "    StrTree(__PurustStrBTree)"
              , "    FlatStr(Vec<(crate::UnknownType, crate::UnknownType)>)"
              , "    FlatStr7(Vec<(u64, crate::UnknownType)>)"
              , "    FlatStr7Int(Vec<(u64, i64)>)"
              ]
          else baseCtors
        takeBody = case takeDummyForDecl decl of
          Just dummy -> "std::option::Option::Some(std::mem::replace(self, " <> dummy <> "))"
          Nothing -> "std::option::Option::None"
        -- A nullary or all-Copy-scalar constructor provides a zero-cost
        -- temporary payload for Perceus in-place reuse.
        valueEnumBoxMethod =
          if isValueEnum valueEnums modNameStr decl.name && not (Array.null decl.constructors) then
            if Array.all (Array.null <<< _.fields) decl.constructors then
              let entries = map (\ctor -> "purust_core::Value::box_shared(std::rc::Rc::new(" <> enumName <> "::" <> sanitizeIdent ctor.name <> "))") decl.constructors
                  u8Methods =
                    if Array.length decl.constructors <= 255 then
                      let firstCtor = fromMaybe "" (map (\c -> "Self::" <> sanitizeIdent c.name) (Array.head decl.constructors))
                          fromU8Body = case Array.uncons decl.constructors of
                            Just { head: _, tail } | not (Array.null tail) ->
                              "match v { " <> String.joinWith " " (Array.mapWithIndex (\i c -> show (i + 1) <> " => Self::" <> sanitizeIdent c.name <> ",") tail) <> " _ => " <> firstCtor <> " }"
                            _ -> "{ let _ = v; " <> firstCtor <> " }"
                      in " #[inline(always)] pub fn __purust_from_u8(v: u8) -> Self { " <> fromU8Body <> " }" <>
                         " pub fn __purust_box_u8(v: u8) -> purust_core::Value { Self::__purust_from_u8(v).__purust_box() }" <>
                         " pub fn __purust_unbox_u8(v: &purust_core::Value) -> std::option::Option<u8> { v.try_unwrap_class::<Self>().map(|r| *r as u8) }"
                    else ""
              in "impl " <> enumName <> " { #[inline] pub fn __purust_box(self) -> purust_core::Value { std::thread_local! { static __PURUST_BOXED: [purust_core::Value; " <> show (Array.length entries) <> "] = [ " <> String.joinWith ", " entries <> " ]; } __PURUST_BOXED.with(|arr| arr[self as usize].clone()) }" <> u8Methods <> " }\n"
            else
              "impl " <> enumName <> " { #[inline] pub fn __purust_box(self) -> purust_core::Value { purust_core::Value::box_shared(std::rc::Rc::new(self)) } }\n"
          else ""
        nullarySingletons = String.joinWith "" $ Array.mapMaybe (\ctor ->
          if not (Array.null ctor.fields) then Nothing
          else let c = sanitizeIdent ctor.name in Just (" #[inline] pub fn __purust_ctor_" <> c <> "() -> std::rc::Rc<crate::" <> enumName <> "> { std::thread_local! { static __CELL: std::rc::Rc<crate::" <> enumName <> "> = std::rc::Rc::new(" <> enumName <> "::" <> c <> "); } __CELL.with(std::rc::Rc::clone) }")
        ) decl.constructors
        takeMethod = if isValueEnum valueEnums modNameStr decl.name then valueEnumBoxMethod else
          "impl " <> enumName <> " { #[inline(always)] pub fn __purust_take(&mut self) -> std::option::Option<Self> { " <> takeBody <> " }" <> nullarySingletons <> " }\n"
        isCustomMapDecl = hasStandardMap && decl.name == "Map"
        isValEnumDecl = isValueEnum valueEnums modNameStr decl.name
        arenaEligible = isArenaEligibleAdt modNameStr decl.name isCustomMapDecl isValEnumDecl (Array.length decl.constructors)
        adtGlue = emitEnumFreezeAndAdt enumName isCustomMapDecl isValEnumDecl arenaEligible (map (\c -> { ctorName: sanitizeIdent c.name, arity: Array.length c.fields }) decl.constructors)
      in
        (if isValueEnum valueEnums modNameStr decl.name then "#[derive(Clone, Copy)]" else "#[derive(Clone)]") <>
        "\npub enum " <> enumName <> " {\n" <> String.joinWith ",\n" ctors <> "\n}\n" <> takeMethod <> adtGlue
    ) moduleDataDecls

    -- Type class dictionary structs
    classesCode = String.joinWith "\n" $ map (\(classDecl :: ClassDecl) ->
      let className = sanitizeIdent classDecl.name
          superFields = map (\(Tuple scName scType) -> "    pub " <> recordFieldIdent renames scName <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false scType) (superclassFields classDecl)
          methFields = map (\(Tuple mName mTy) -> "    pub " <> recordFieldIdent renames mName <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false mTy) classDecl.methods
          fieldsCode = String.joinWith ",\n" (Array.concat [superFields, methFields])
          allFieldNames = map (\(Tuple n _) -> recordFieldIdent renames n) (Array.concat [superclassFields classDecl, classDecl.methods])
      in "#[derive(Clone)]\npub struct " <> className <> " {\n" <> fieldsCode <> "\n}\n" <> emitClassFreezeAndAdt className allFieldNames
    ) coreFnMod.classDecls

    -- Internal workers receive a consumed cell as their final argument. Their
    -- public counterparts retain the original ABI and allocation behaviour.
    reservedGlobals = Set.union baseLocalReserved (Set.fromFoldable (Array.concatMap (map (\(Tuple (Ident n) _) -> sanitizeIdent n) <<< _.bindings) backendMod.bindings))
    cataFused = if devMode then { bindings: backendMod.bindings, arities: Map.empty } else optimizeCatamorphismFusion sanitizeIdent reservedGlobals backendMod
    cataAritiesMap = if Map.isEmpty cataFused.arities then schemasAritiesMap else Map.union cataFused.arities schemasAritiesMap
    churchFused = if devMode then cataFused.bindings else optimizeChurchElims backendMod.name cataFused.bindings
    scalarized0 = if devMode then { bindings: churchFused, workers: Set.empty } else optimizeRecordLoops sanitizeIdent reservedGlobals backendMod.name churchFused
    scalarized = if devMode then { bindings: scalarized0.bindings, workers: Set.empty } else optimizeProductLoops sanitizeIdent reservedGlobals backendMod.name scalarized0.bindings
    fused = if devMode then { bindings: scalarized.bindings, workers: Set.empty } else optimizeThunkProducers sanitizeIdent reservedGlobals backendMod.name scalarized.bindings
    listFused = if devMode then fused.bindings else optimizeListPipelines backendMod.name fused.bindings
    genericFused = if devMode then listFused else optimizeGenericInstances backendMod.name listFused
    endoFused = if devMode then { bindings: genericFused, arities: Map.empty, workers: Set.empty } else optimizeEndoWorkers sanitizeIdent reservedGlobals backendMod.name cataAritiesMap genericFused
    globalAritiesMap = if Map.isEmpty endoFused.arities then cataAritiesMap else Map.union endoFused.arities cataAritiesMap
    namedGroups0 = map (\group -> group { bindings = map (\(Tuple ident expr) -> Tuple ident (renameLocals expr)) group.bindings }) endoFused.bindings
    localEqWorkers = if devMode then Map.empty else computeLocalEqWorkers valueEnums modNameStr globalAritiesMap globalClassFields namedGroups0
    namedGroups = if devMode || Map.isEmpty localEqWorkers then namedGroups0 else foldInlinedEqBranches modNameStr localEqWorkers namedGroups0
    -- The global signature map also contains local foreign declarations,
    -- which have no binding body here but still reserve their Rust names.
    bindingNames = Set.union
      (Set.fromFoldable (Array.concatMap (map (\(Tuple (Ident name) _) -> sanitizeIdent name) <<< _.bindings) namedGroups))
      reservedGlobals
    isReservedLocalName candidate =
      Set.member candidate bindingNames
        || Map.member (modNameStr <> "_" <> candidate) globalAritiesMap
    reusableDecls = if devMode then [] else Array.filter (\decl -> not (isValueEnum valueEnums modNameStr decl.name)
      && not (hasStandardMap && decl.name == "Map")
      && representation (ADT decl.name [unwrap backendMod.name, decl.name] []) == "std::rc::Rc<crate::" <> sanitizeIdent decl.name <> ">"
      && isJust (takeDummyForDecl decl)
      && Array.all (\ctor -> not (isReservedLocalName ("__purust_rebuild_" <> sanitizeIdent ctor.name))) decl.constructors) moduleDataDecls
    rebuilders = Map.fromFoldable $ Array.concatMap (\decl -> Array.mapMaybe (\ctor ->
      if Array.null ctor.fields then Nothing
      else Just $ Tuple ctor.name
        { name: "__purust_rebuild_" <> sanitizeIdent ctor.name
        , ctorName: ctor.name
        , typeName: decl.name
        , resultType: ADT decl.name [unwrap backendMod.name, decl.name] []
        , fields: ctor.fields
        }) decl.constructors) reusableDecls
    constructorHelper (Qualified mbMod (Ident ctor)) (ProperName tyName) = do
      helper <- Map.lookup ctor rebuilders
      if helper.typeName == tyName && (mbMod == Nothing || mbMod == Just backendMod.name)
        then Just { name: Qualified Nothing (Ident helper.name), resultType: helper.resultType }
        else Nothing
    representation = codegenExprTypeWithValueEnums valueEnums modNameStr false
    prepareWorker group (Tuple (Ident name) expr) = do
      let ty = fromMaybe (inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty expr) (Map.lookup (modNameStr <> "_" <> sanitizeIdent name) globalAritiesMap)
          args = extractAllArgTypes ty
          ret = extractFinalRetType ty
          workerName = sanitizeIdent name <> "__purust_reuse"
          isSelfRec = group.recursive && Array.length group.bindings == 1
      if (group.recursive && not isSelfRec) || Array.null args || isReservedLocalName workerName then Nothing else do
        Tuple params body <- extractAbsParams (Array.length args) expr
        let mbSelf = if isSelfRec then Just
              { isSelf: \(Qualified mbM (Ident nm)) -> nm == name && (mbM == Nothing || mbM == Just backendMod.name)
              , arity: Array.length args
              , worker: Qualified Nothing (Ident workerName)
              } else Nothing
        rewritten <- rewriteReturns representation constructorHelper mbSelf ret "__purust_cell" body
        paramsNE <- NonEmptyArray.fromArray params
        let workerTy = Func (Array.snoc args ret) ret
            workerParams = NonEmptyArray.snoc (NonEmptyArray.mapWithIndex (\i param -> Tuple (Just (Ident param)) (Level i)) paramsNE) (Tuple (Just (Ident "__purust_cell")) (Level (-1)))
        pure { original: modNameStr <> "_" <> sanitizeIdent name, name: workerName, ty: workerTy, recursive: isSelfRec
             , expr: NeutralExpr (Typed workerTy (NeutralExpr (Abs workerParams rewritten))) }
    workers = if devMode then [] else Array.concatMap (\group -> Array.mapMaybe (prepareWorker group) group.bindings) namedGroups
    workerOriginals = Set.fromFoldable (map _.original workers)
    -- These layouts contain only this tree and native Copy fields. Destruction
    -- cannot invoke an opaque payload destructor or closure while borrowed.
    plainTrees = Set.fromFoldable (Array.mapMaybe (\decl ->
      let native = "std::rc::Rc<crate::" <> sanitizeIdent decl.name <> ">"
      in if Array.all (\ctor -> Array.all (\ty -> representation ty == native
          || copyScalarType valueEnums modNameStr ty) ctor.fields) decl.constructors
        then Just native else Nothing) reusableDecls)
    plainScalarAdts = if devMode then Set.empty else Set.fromFoldable (Array.mapMaybe (\decl ->
      let native = "crate::" <> sanitizeIdent decl.name
      in if Array.all (\ctor -> Array.all (\ty -> copyScalarType valueEnums modNameStr ty) ctor.fields) decl.constructors
        then Just native else Nothing) moduleDataDecls)
    copyTagType ty = case unwrapType ty of
      ADT _ _ _ -> copyScalarType valueEnums modNameStr ty
      _ -> false
    closedCalls = if devMode then Set.empty else Set.map (\name -> modNameStr <> "_" <> sanitizeIdent name)
      (ChildCalls.closedFunctions backendMod.name namedGroups)
    nativeConstructors = Map.fromFoldable (Array.concatMap (\decl ->
      let resultType = ADT decl.name [unwrap backendMod.name, decl.name] []
          native = "crate::" <> sanitizeIdent decl.name
          repr = representation resultType
      in if not (declHasUnboxed decl) && (repr == "std::rc::Rc<" <> native <> ">" || (repr == native && copyTagType resultType))
        then map (\ctor -> Tuple ctor.name { resultType, fields: ctor.fields }) decl.constructors
        else []) moduleDataDecls)
    constructorInfo (Qualified mbMod (Ident name)) =
      if mbMod == Nothing || mbMod == Just backendMod.name then Map.lookup name nativeConstructors else Nothing
    localStackAdts =
      let
        listPrefix = if modNameStr == "Data_List_Types" then "crate::" else "Purs_Data_List_Types::"
        stdListEntry =
          if Map.member "Data_List_Types_Cons" globalAritiesMap then
            [ Tuple ("std::rc::Rc<" <> listPrefix <> "List>")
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
            ]
          else []
        localEntries = Array.mapMaybe (\decl ->
          if isValueEnum valueEnums modNameStr decl.name || Array.length decl.constructors /= 2 || declHasUnboxed decl then Nothing
          else
            let
              adtRepr = "std::rc::Rc<crate::" <> sanitizeIdent decl.name <> ">"
              selfOk = representation (ADT decl.name [ unwrap backendMod.name, decl.name ] []) == adtRepr
            in if not selfOk then Nothing
               else
                 let
                   nilMb = Array.find (\c -> Array.null c.fields) decl.constructors
                   consMb = Array.find (\c -> Array.length c.fields == 2) decl.constructors
                 in case nilMb, consMb of
                   Just nilC, Just consC | [ payloadTy, tailTy ] <- consC.fields, representation tailTy == adtRepr ->
                     let
                       payloadRepr = representation payloadTy
                       payloadIsValue = payloadRepr == "crate::UnknownType" || payloadRepr == "purust_core::Value"
                       payloadIsCopy = copyScalarType valueEnums modNameStr payloadTy
                     in Just (Tuple adtRepr
                       { adtMod: modNameStr
                       , adtModDotted: unwrap backendMod.name
                       , adtTypeName: decl.name
                       , nilCtorName: nilC.name
                       , consCtorName: consC.name
                       , payloadTy
                       , payloadRepr
                       , payloadIsValue
                       , payloadIsCopy
                       })
                   _, _ -> Nothing
        ) moduleDataDecls
      in Map.fromFoldable (stdListEntry <> localEntries)
    reservedPredicateNames = Set.unions
      [ bindingNames
      , Set.fromFoldable (map _.name (Map.values rebuilders))
      , Set.fromFoldable (map _.name workers)
      ]
    prepareChildCases (Tuple (Ident name) expr) = do
      let ty = fromMaybe (inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty expr) (Map.lookup (modNameStr <> "_" <> sanitizeIdent name) globalAritiesMap)
          args = extractAllArgTypes ty
      Tuple params body <- extractAbsParams (Array.length args) expr
      let cases = ChildCalls.constructorCases representation copyTagType
            params args (extractFinalRetType ty) body
      if Array.null cases then Nothing else Just (Tuple (modNameStr <> "_" <> sanitizeIdent name) cases)
    preparePostChildCase (Tuple (Ident name) expr) = do
      let fullName = modNameStr <> "_" <> sanitizeIdent name
          predicateName = sanitizeIdent name <> "__purust_child_rebuilds"
          ty = fromMaybe (inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty expr) (Map.lookup fullName globalAritiesMap)
          args = extractAllArgTypes ty
      guard (Set.member fullName closedCalls && Set.member fullName workerOriginals
        && Set.member (representation (extractFinalRetType ty)) plainTrees
        && not (Set.member predicateName reservedPredicateNames))
      Tuple params body <- extractAbsParams (Array.length args) expr
      result <- ChildBranches.constructorPredicate representation copyTagType constructorInfo
        params args (extractFinalRetType ty) body
      guard (result.predicate /= ChildBranches.Constant false)
      let generatedName = modNameStr <> "_" <> predicateName
          branch = { guards: [], constructor: result.constructor, typeName: result.typeName, fieldParams: result.fieldParams }
      code <- predicateFunction representation sanitizeIdent constructorInfo args generatedName result.predicate
      let permutation = do
            let helperName = sanitizeIdent name <> "__purust_permute_fields"
                fullHelperName = modNameStr <> "_" <> helperName
            guard (not (Set.member helperName reservedPredicateNames)
              && not (Set.member (helperName <> "__matches") reservedPredicateNames))
            plan <- fieldPermutation representation (copyScalarType valueEnums modNameStr)
              copyTagType constructorInfo params args (extractFinalRetType ty) body
            guard (plan.constructor == result.constructor && plan.typeName == result.typeName
              && plan.fieldParams == result.fieldParams)
            helperCode <- permutationFunction representation sanitizeIdent constructorInfo args fullHelperName plan
            pure { name: fullHelperName, code: helperCode }
      pure { fullName, branch, name: generatedName, permutation: map _.name permutation
           , code: code <> foldMap _.code permutation }
    postHelpers = if devMode then [] else Array.concatMap (Array.mapMaybe preparePostChildCase <<< _.bindings) namedGroups
    localUncurriedFns = Map.fromFoldable $ Array.concatMap (\group ->
      Array.mapMaybe (\(Tuple (Ident name) _) ->
        let fullName = modNameStr <> "_" <> sanitizeIdent name
        in Map.lookup fullName globalAritiesMap >>= uncurriedFnSignature >>= \sig ->
          if Array.null sig.argTypes then Nothing else Just (Tuple fullName sig)
      ) group.bindings
    ) namedGroups
    globalUncurriedFns = Map.fromFoldable $ Array.mapMaybe (\fullName ->
      Map.lookup fullName globalAritiesMap >>= uncurriedFnSignature >>= \sig ->
        if Array.null sig.argTypes then Nothing else Just (Tuple fullName sig)
    ) (Array.fromFoldable options.uncurriedFns)
    localOrdKinds = if devMode then Map.empty else MapIntrinsics.analyzeLocalOrdKinds modNameStr namedGroups
    localListMapAliases = if devMode then Set.empty else Set.fromFoldable $ Array.concatMap (\g ->
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
        let isMap = directCallName modNameStr bExpr == Just "Data_List_Types_listMap" || case stripCodegenWrappers bExpr of
              NeutralExpr (Accessor d (GetProp "map")) -> directCallName modNameStr d == Just "Data_List_Types_functorList"
              _ -> false
        in if isMap then Just rawNm else Nothing
      ) g.bindings
    ) namedGroups
    localListFilterAliases = if devMode then Set.empty else Set.fromFoldable $ Array.concatMap (\g ->
      if g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
        if directCallName modNameStr bExpr == Just "Data_List_filter" then Just rawNm else Nothing
      ) g.bindings
    ) namedGroups
    tcoListProducers = if devMode then Map.empty else Map.fromFoldable $ Array.concatMap (\g ->
      if not g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
        map (\prod -> Tuple (modNameStr <> "_" <> sanitizeIdent rawNm) (prod { fullName = modNameStr <> "_" <> sanitizeIdent rawNm }))
          (ListIntrinsics.analyzeTcoListProducer modNameStr rawNm bExpr)
      ) g.bindings
    ) namedGroups
    tcoListConsumers = if devMode then Map.empty else Map.fromFoldable $ Array.concatMap (\g ->
      if not g.recursive then []
      else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
        map (\cons -> Tuple (modNameStr <> "_" <> sanitizeIdent rawNm) (cons { fullName = modNameStr <> "_" <> sanitizeIdent rawNm }))
          (ListIntrinsics.analyzeTcoListConsumer modNameStr rawNm bExpr)
      ) g.bindings
    ) namedGroups
    hasStandardListTypes = modNameStr == "Data_List_Types"
      && ListIntrinsics.hasStandardListAdt coreFnMod.dataDecls
    hasStandardListMod = modNameStr == "Data_List"
      && Map.member "Data_List_Types_Cons" globalAritiesMap
      && Map.member "Data_NonEmpty_NonEmpty" globalAritiesMap
    mapRuntimeCode = if hasStandardMap then MapIntrinsics.emitMapRuntimeHelpers else ""
    listRuntimeCode =
      (if hasStandardListTypes then ListIntrinsics.emitListTypesRuntimeHelpers else "")
      <> (if hasStandardListMod then ListIntrinsics.emitListRuntimeHelpers else "")
    stateIdentityCode =
      if StateIdentityOps.hasStandardStateTrans modNameStr globalAritiesMap globalClassFields then
        StateIdentityOps.emitStateIdentityHelpers options.threaded
      else ""
    localStateIdApps = if devMode then Set.empty else Set.fromFoldable $ Array.concatMap (\g ->
      Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
        let isStateIdDict e = case stripCodegenWrappers e of
              NeutralExpr (App fn args)
                | [ a0 ] <- NonEmptyArray.toArray args
                , directCallName modNameStr fn == Just "Control_Monad_State_Trans_applicativeStateT"
                , directCallName modNameStr a0 == Just "Data_Identity_monadIdentity" -> true
              NeutralExpr (Lit (LitRecord props)) ->
                Array.any (\(Prop k v) ->
                  k == "Apply0" && case extractDirectAbsParams 1 v of
                    Just (Tuple _ aBody) -> case stripCodegenWrappers aBody of
                      NeutralExpr (App aFn aArgs)
                        | [ a0 ] <- NonEmptyArray.toArray aArgs
                        , directCallName modNameStr aFn == Just "Control_Monad_State_Trans_applyStateT"
                        , directCallName modNameStr a0 == Just "Data_Identity_monadIdentity" -> true
                      NeutralExpr (App aFn _)
                        | directCallName modNameStr aFn == Just "Control_Monad_State_Trans___purust_state_id_apply" -> true
                      aBody'
                        | directCallName modNameStr aBody' == Just "Control_Monad_State_Trans___purust_state_id_apply" -> true
                      _ -> false
                    Nothing -> false
                ) props
              _ -> false
        in if isStateIdDict bExpr then Just (modNameStr <> "_" <> sanitizeIdent rawNm) else Nothing
      ) g.bindings
    ) namedGroups
    localTraversables = if devMode then Map.empty else Map.fromFoldable $ Array.concatMap (\g ->
      Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
        let extractTraverseDef e = go [] [] Nothing e
              where
              go params lets mbXTy cur = case cur of
                NeutralExpr (Typed ty inner) ->
                  let nextXTy = case mbXTy of
                        Just t -> Just t
                        Nothing ->
                          let rem = 3 - Array.length params
                          in if rem > 0 then Array.index (extractAllArgTypes ty) (rem - 1) else Nothing
                  in go params lets nextXTy inner
                NeutralExpr (Syn.TypeApp inner _) -> go params lets mbXTy inner
                NeutralExpr (Abs ps inner) ->
                  let pNames = map (\(Tuple mbId lvl) -> case mbId of
                        Just (Ident nm) -> sanitizeIdent nm
                        Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray ps)
                      nextParams = params <> pNames
                  in if Array.length nextParams == 3 then
                       case nextParams of
                         [ appP, fP, xP ]
                           | appP /= "_" && fP /= "_" && xP /= "_"
                           , not (Array.any (\l -> l.name == fP || l.name == xP) lets) ->
                             let wrappedBody = Array.foldr (\l acc -> NeutralExpr (Let l.mbId l.lvl l.val acc)) inner lets
                                 xTy = fromMaybe (fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty e)) 2)) mbXTy
                             in Just { appParam: appP, fParam: fP, xParam: xP, xTy, body: wrappedBody }
                         _ -> Nothing
                     else if Array.length nextParams < 3 then
                       go nextParams lets mbXTy inner
                     else Nothing
                NeutralExpr (Let mbId lvl lVal lBody)
                  | Array.length params >= 1 && Array.length params < 3 ->
                      let lName = case mbId of
                            Just (Ident nm) -> sanitizeIdent nm
                            Nothing -> "lvl_" <> show (unwrap lvl)
                      in go params (Array.snoc lets { name: lName, mbId, lvl, val: lVal }) mbXTy lBody
                _ -> Nothing
        in case stripCodegenWrappers bExpr of
          NeutralExpr (Lit (LitRecord props)) ->
            case Array.find (\(Prop k _) -> k == "traverse") props of
              Just (Prop _ travFn) ->
                map (\def -> Tuple (modNameStr <> "_" <> sanitizeIdent rawNm) def) (extractTraverseDef travFn)
              Nothing -> Nothing
          _ -> Nothing
      ) g.bindings
    ) namedGroups
    exportedIdents = options.moduleExports
    localStrBorrowFns = if devMode then Map.empty else computeLocalAndExportedStrBorrowFns modNameStr globalAritiesMap globalClassFields options.externalStrBorrowFns exportedIdents backendMod.bindings namedGroups
    strBorrowFns = if devMode then Map.empty else Map.union localStrBorrowFns options.externalStrBorrowFns
    extKnownBorrows = Map.union crossRouting.externalValBorrow externalFfiPborrows
    localPborrowFns = if devMode then Map.empty else computeModuleRcPborrowWithExports inputValueEnums inputArities globalClassFields extKnownBorrows options.externalStrBorrowFns exportedIdents inputMod
    exportedPborrowFns = Map.keys localPborrowFns
    allFfiPborrowFns = if devMode then Map.empty else Map.union externalFfiPborrows localPborrowFns
    adtBorrowFns = if devMode then Map.empty else computeAdtBorrowFns valueEnums modNameStr globalAritiesMap globalClassFields (Set.union (Map.keys localStrBorrowFns) exportedPborrowFns) namedGroups
    exportedUnboxedRetFns = if devMode || not emitCrossUnboxed then Map.empty else computeModuleUnboxedRetFnsWithExports renames inputValueEnums inputArities globalClassFields exportedIdents exportedPborrowFns externalUnboxedRetFns inputMod
    privateWorkerSet = Set.union
      (Set.fromFoldable (map (\worker -> modNameStr <> "_" <> worker.name) workers))
      (Set.map (\(Ident name) -> modNameStr <> "_" <> sanitizeIdent name) (Set.union endoFused.workers (Set.union fused.workers scalarized.workers)))
    fnIterSet = if devMode then Set.empty else Set.map (\(Ident name) -> modNameStr <> "_" <> sanitizeIdent name) (countedFunctionProducers backendMod.name namedGroups)
    localUnboxedAdts = if devMode || modNameStr == "Data_Maybe" then Map.empty else Map.fromFoldable $ Array.mapMaybe (\decl ->
      let enumName = sanitizeIdent decl.name
          adtTy = ADT decl.name [ unwrap backendMod.name, decl.name ] []
          rcRepr = "std::rc::Rc<crate::" <> enumName <> ">"
          ok = not (isValueEnum valueEnums modNameStr decl.name) && not (hasStandardMap && decl.name == "Map") && not (declHasUnboxed decl) && representation adtTy == rcRepr && Array.length decl.constructors >= 1 && Array.length decl.constructors <= 4 && Array.all (\c -> Array.length c.fields <= 4 && not (Array.any (\fTy -> representation fTy == rcRepr) c.fields)) decl.constructors
      in if ok then Just (Tuple rcRepr (UnboxedAdt { modName: modNameStr, tyName: enumName, origTy: adtTy, ctors: Map.fromFoldable (map (\c -> Tuple (sanitizeIdent c.name) c.fields) decl.constructors) })) else Nothing
    ) moduleDataDecls
    localUnboxedRetFns = if devMode then Map.empty else Map.union exportedUnboxedRetFns (computeUnboxedRetFns renames valueEnums modNameStr globalAritiesMap globalClassFields adtBorrowFns privateWorkerSet fnIterSet localUnboxedAdts externalUnboxedRetFns namedGroups)
    unboxedRetFns = if devMode then Map.empty else Map.union localUnboxedRetFns externalUnboxedRetFns
    cowStrTupleFns = if devMode then Map.empty else computeCowStrTupleFns modNameStr globalAritiesMap localUnboxedRetFns strBorrowFns namedGroups
    asciiMaps = computeAsciiBorrowMaps devMode backendMod.name modNameStr globalAritiesMap globalClassFields strBorrowFns localUnboxedRetFns privateWorkerSet fnIterSet namedGroups
    unboxedAsciiFns = asciiMaps.unboxedAsciiFns
    sborrowAsciiFns = asciiMaps.sborrowAsciiFns
    hoSpecFns = if devMode then Map.empty else computeHoSpecFns valueEnums modNameStr globalAritiesMap globalClassFields strBorrowFns (Set.union (Map.keys adtBorrowFns) exportedPborrowFns) localUnboxedRetFns privateWorkerSet fnIterSet namedGroups
    effBlockedNames = Set.unions [ privateWorkerSet, fnIterSet, Map.keys strBorrowFns, exportedPborrowFns, Map.keys adtBorrowFns, Map.keys localUnboxedRetFns, Map.keys hoSpecFns ]
    localDirectEffFns0 = if devMode then Map.empty else computeSyncedLocalDirectEffFns valueEnums modNameStr globalAritiesMap globalClassFields effBlockedNames hasStandardMap hasStandardListTypes hasStandardListMod externalDirectEffFns exportedIdents backendMod.bindings namedGroups
    directEffFns0 = if devMode then externalDirectEffFns else Map.union localDirectEffFns0 externalDirectEffFns
    linearListInfo = if devMode then { headPeelListFns: Map.empty, rangeListFns: Map.empty } else computeLinearListFns valueEnums modNameStr globalAritiesMap namedGroups
    roStrMapFns = if devMode then Map.empty else computeRoStrMapFns valueEnums modNameStr localOrdKinds globalAritiesMap namedGroups
    roStrMapForeachStrFns = if devMode then Set.empty else computeRoStrMapForeachStrFns modNameStr roStrMapFns globalAritiesMap namedGroups
    spineProducers = if devMode then Map.empty else Map.filter (\sp -> classifyEnumField devMode typedRecordLayouts renames options.knownRecordShapes valueEnums globalAritiesMap globalClassFields sp.adtMod sp.adtType sp.ctorName sp.elemFieldIdx sp.elemTy == EnumFieldDefault) (analyzeSpineProducers valueEnums modNameStr globalAritiesMap globalClassFields namedGroups)
    spineConsumers = if devMode then Map.empty else analyzeSpineConsumers valueEnums modNameStr localStackAdts globalAritiesMap globalClassFields namedGroups
    unboxedRecStateFns = if devMode then Map.empty else analyzeUnboxedRecStateFns typedRecordLayouts renames valueEnums modNameStr options.knownRecordShapes globalAritiesMap globalClassFields (Set.unions [ effBlockedNames, Map.keys directEffFns0, Map.keys roStrMapFns ]) namedGroups
    tcoRecValFns = if devMode then Map.empty else computeTcoRecValFns typedRecordLayouts renames valueEnums modNameStr options.knownRecordShapes globalAritiesMap globalClassFields (Set.unions [ effBlockedNames, Map.keys directEffFns0, Map.keys roStrMapFns, Map.keys unboxedRecStateFns, Map.keys localUncurriedFns, Map.keys globalUncurriedFns ]) (hasStandardMap || hasStandardListTypes || hasStandardListMod) namedGroups
    localEqAliases = if devMode || Map.isEmpty localEqWorkers then Map.empty else Map.fromFoldable $ Array.concatMap (\g -> Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) -> case stripCodegenWrappers bExpr of
      NeutralExpr (Accessor dBase (GetProp "eq")) | Just dictFqn <- directCallName modNameStr dBase, Map.member dictFqn localEqWorkers -> Just (Tuple (modNameStr <> "_" <> sanitizeIdent rawNm) dictFqn)
      _ -> Nothing) g.bindings) namedGroups
    endoListBuilders = if devMode then Map.empty else computeEndoListBuilders modNameStr globalAritiesMap namedGroups
    modLocalPureFns = if autoPar then Map.union (computeModulePureFnsWithExternal valueEnums modNameStr globalAritiesMap crossRouting.externalPureFns namedGroups) crossRouting.externalPureFns else Map.empty
    candArenaAdts = if devMode then Map.empty else collectArenaAdts valueEnums modNameStr hasStandardMap (Array.filter (not <<< declHasUnboxed) moduleDataDecls)
    arenaBlockedNames = Set.unions [ privateWorkerSet, fnIterSet, exportedPborrowFns, Map.keys directEffFns0, Map.keys roStrMapFns, Map.keys hoSpecFns, Map.keys unboxedRecStateFns, Map.keys tcoRecValFns, Map.keys spineProducers, Map.keys spineConsumers, Map.keys endoListBuilders ]
    arenaInfo0 = if devMode then { arenaAdts: Map.empty, arenaFns: Map.empty, arenaEqWorkers: Set.empty } else collectArenaFns valueEnums modNameStr globalAritiesMap globalClassFields strBorrowFns localUnboxedRetFns unboxedAsciiFns sborrowAsciiFns arenaBlockedNames localEqWorkers localEqAliases candArenaAdts namedGroups
    privateArcAdts = computePrivateArcAdts { autoPar, devMode, threaded: options.threaded, hasForeign: not (Map.isEmpty schemas.module.foreign), valueEnums, modNameStr, modDotted: unwrap backendMod.name, exportedIdents: options.moduleExports, dataDecls: moduleDataDecls, localUnboxedAdts, aritiesMap: globalAritiesMap, globalClassFields, localPureFns: modLocalPureFns, arenaAdts: arenaInfo0.arenaAdts, arenaFns: arenaInfo0.arenaFns, namedGroups }
    arenaInfo = if Set.isEmpty privateArcAdts then arenaInfo0 else arenaInfo0 { arenaAdts = Map.filterWithKey (\k _ -> not (Set.member k privateArcAdts)) arenaInfo0.arenaAdts, arenaFns = Map.filterWithKey (\k _ -> not (Set.member k privateArcAdts)) arenaInfo0.arenaFns }
    allArenaFnNames = Array.foldl (\acc m -> Set.union acc (Map.keys m)) Set.empty (Array.fromFoldable (Map.values arenaInfo.arenaFns))
    scopedEnvFns = if devMode then Map.empty else collectScopedEnvFns valueEnums modNameStr globalAritiesMap localOrdKinds (Set.unions [ arenaBlockedNames, Map.keys localUnboxedRetFns, Map.keys strBorrowFns ]) namedGroups
    localStringIntoFns = if devMode then Map.empty else computeSyncedLocalStringIntoFns inputValueEnums inputArities globalClassFields options.externalStrBorrowFns exportedPborrowFns inputMod valueEnums modNameStr globalAritiesMap strBorrowFns adtBorrowFns sborrowAsciiFns exportedIdents (Set.unions [ privateWorkerSet, fnIterSet, exportedPborrowFns, Map.keys directEffFns0, Map.keys hoSpecFns, Map.keys localUnboxedRetFns, Map.keys roStrMapFns ]) namedGroups
    stringIntoFns = if devMode then Map.empty else Map.union localStringIntoFns crossRouting.externalStringInto
    optStringIntoFns = if devMode then Map.empty else computeOptStringIntoFns modNameStr globalAritiesMap localUnboxedRetFns (Set.unions [ privateWorkerSet, fnIterSet, Map.keys directEffFns0, Map.keys hoSpecFns, Map.keys roStrMapFns ]) namedGroups
    valBorrowSeed = Map.union crossRouting.externalValBorrow (Map.union allFfiPborrowFns (map (\ab -> Set.singleton ab.paramIdx) adtBorrowFns))
    localValBorrowFns = if devMode || hasStandardMap || hasStandardListTypes || hasStandardListMod then Map.empty else computeSyncedLocalValBorrowFns valueEnums modNameStr globalAritiesMap extKnownBorrows valBorrowSeed exportedIdents (Set.unions [ arenaBlockedNames, Map.keys strBorrowFns, exportedPborrowFns, Map.keys adtBorrowFns, Map.keys scopedEnvFns, Map.keys localStringIntoFns, allArenaFnNames, Map.keys linearListInfo.headPeelListFns, Map.keys linearListInfo.rangeListFns ]) (Set.unions [ Map.keys strBorrowFns, exportedPborrowFns, Map.keys adtBorrowFns, Map.keys localUnboxedRetFns, Map.keys directEffFns0, Map.keys localStringIntoFns ]) backendMod namedGroups
    valBorrowFns = if devMode then Map.empty else Map.union localValBorrowFns crossRouting.externalValBorrow
    moduleStWorkers = if devMode then Map.empty else computeModuleSTWorkersWithBorrows valueEnums modNameStr globalAritiesMap globalClassFields (Set.map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) exportedIdents) directEffFns0 externalSTWorkers valBorrowFns namedGroups
    directEffFns = if devMode then externalDirectEffFns else Map.union (refineLocalDirectEffBorrows valueEnums modNameStr exportedIdents externalDirectEffFns moduleStWorkers valBorrowFns localDirectEffFns0 namedGroups) externalDirectEffFns
    strBuilderWorkers = if devMode then Map.empty else computeModuleSTStringBuilderWorkersWithExports valueEnums modNameStr globalAritiesMap globalClassFields (Set.map (\(Ident n) -> modNameStr <> "_" <> sanitizeIdent n) exportedIdents) directEffFns moduleStWorkers crossRouting.externalStrBuilderWorkers namedGroups
    arenaEnumsCode = if devMode then "" else emitArenaAdtDefs valueEnums modNameStr arenaInfo.arenaAdts
    baseReuseContext = emptyReuseContext
      { workers = workerOriginals
      , childCases = if devMode then Map.empty else Map.fromFoldable (Array.concatMap (Array.mapMaybe prepareChildCases <<< _.bindings) namedGroups)
      , postChildCases = if devMode then Map.empty else Map.fromFoldable (map (\helper -> Tuple helper.fullName
          { branch: helper.branch, name: helper.name, permutation: helper.permutation }) postHelpers)
      , closedCalls = closedCalls
      , plainTrees = plainTrees
      , functionIterators = fnIterSet
      , privateWorkers = privateWorkerSet
      , constructors = Map.fromFoldable (map (\helper -> Tuple (modNameStr <> "_" <> helper.ctorName)
          { name: Qualified Nothing (Ident helper.name), resultType: helper.resultType, typeName: helper.typeName }) (Map.values rebuilders))
      , uncurriedFns = Map.union localUncurriedFns globalUncurriedFns
      , localOrdKinds = localOrdKinds
      , localListMapAliases = localListMapAliases
      , localListFilterAliases = localListFilterAliases
      , tcoListProducers = tcoListProducers
      , tcoListConsumers = tcoListConsumers
      , hasStandardMap = hasStandardMap
      , hasStandardListTypes = hasStandardListTypes
      , hasStandardListMod = hasStandardListMod
      , plainScalarAdts = plainScalarAdts
      , localEqWorkers = localEqWorkers
      , localEqAliases = localEqAliases
      , knownRecordShapes = options.knownRecordShapes
      , typedRecordLayouts = typedRecordLayouts
      , strBorrowFns = strBorrowFns
      , ffiPborrowFns = allFfiPborrowFns
      , localPborrowFns = localPborrowFns
      , exportedPborrowFns = if devMode then Set.empty else exportedPborrowFns
      , roStrMapFns = roStrMapFns
      , roStrMapForeachStrFns = roStrMapForeachStrFns
      , constCharArrays = if devMode then Map.empty else computeConstCharArrays modNameStr namedGroups
      , constStaticSliceCafs = if devMode then Map.empty else computeConstStaticSliceCafs typedRecordLayouts renames modNameStr namedGroups
      , localStackAdts = if devMode then Map.empty else localStackAdts
      , spineProducers = spineProducers
      , spineConsumers = spineConsumers
      , adtBorrowFns = adtBorrowFns
      , valBorrowFns = valBorrowFns, sliceForwardFns = if devMode || Map.isEmpty localValBorrowFns then Map.empty else computeSliceForwardFns valueEnums modNameStr globalAritiesMap localValBorrowFns (Set.unions [ privateWorkerSet, fnIterSet, Map.keys directEffFns, Map.keys strBorrowFns, Map.keys adtBorrowFns, Map.keys scopedEnvFns, Map.keys localStringIntoFns, allArenaFnNames ]) namedGroups
      , flatRecFns = if devMode then Map.empty else computeFlatRecFns typedRecordLayouts renames valueEnums modNameStr options.knownRecordShapes globalAritiesMap globalClassFields (Set.unions [ arenaBlockedNames, Map.keys strBorrowFns, Map.keys adtBorrowFns, Map.keys scopedEnvFns, allArenaFnNames ]) (Map.keys localUnboxedRetFns) namedGroups
      , localStateIdApps = localStateIdApps
      , phantomFunctors = if devMode then Set.empty else Set.union externalPhantomFunctors (computeModulePhantomFunctors backendMod)
      , localTraversables = localTraversables
      , localCtorHelpers = if devMode then Map.empty else computeLocalCtorHelpers modNameStr globalAritiesMap namedGroups
      , localFoldStepFns = if devMode then Map.empty else computeLocalFoldStepFns modNameStr globalAritiesMap namedGroups
      , localRecordHelpers = if devMode then Map.empty else computeLocalRecordHelpers modNameStr globalAritiesMap namedGroups
      , endoListBuilders = endoListBuilders
      , revAccListBuilders = if devMode then Map.empty else computeRevAccListBuilders modNameStr globalAritiesMap globalClassFields namedGroups
      , unboxedRetFns = unboxedRetFns, exportedUnboxedRetFnKeys = Map.keys exportedUnboxedRetFns
      , cowStrTupleFns = cowStrTupleFns
      , unboxedAsciiFns = unboxedAsciiFns
      , sborrowAsciiFns = sborrowAsciiFns
      , unboxedRecStateFns = unboxedRecStateFns
      , tcoRecValFns = tcoRecValFns
      , localTakeDummies = localTakeDummies
      , hoSpecFns = hoSpecFns
      , directEffFns = directEffFns
      , stWorkerSpecs = moduleStWorkers
      , headPeelListFns = linearListInfo.headPeelListFns
      , rangeListFns = linearListInfo.rangeListFns
      , arenaAdts = arenaInfo.arenaAdts
      , arenaFns = arenaInfo.arenaFns
      , arenaEqWorkers = arenaInfo.arenaEqWorkers
      , scopedEnvFns = scopedEnvFns
      , stringIntoFns = stringIntoFns, optStringIntoFns = optStringIntoFns, strBuilderWorkers = strBuilderWorkers
      , devMode = devMode, autoPar = autoPar, threadedMode = options.threaded, privateArcAdts = privateArcAdts, localPureFns = modLocalPureFns, gpuCtx = if not devMode && autoGpu then Just backendMod else Nothing, extGpuMods = if not devMode && autoGpu then crossRouting.externalGpuMods else Map.empty, explainRouting = crossRouting.explainRouting
      }
    workerGroups = map (\worker -> { recursive: worker.recursive, bindings: [Tuple (Ident worker.name) worker.expr] }) workers
    helperArities = Map.fromFoldable $ map (\helper -> Tuple (modNameStr <> "_" <> helper.name)
      (Func (Array.snoc helper.fields helper.resultType) helper.resultType)) (Array.fromFoldable (Map.values rebuilders))
    workerArities = Map.fromFoldable (map (\worker -> Tuple (modNameStr <> "_" <> worker.name) worker.ty) workers)
    baseArities = if Map.isEmpty workerArities && Map.isEmpty helperArities then globalAritiesMap else Map.union workerArities (Map.union helperArities globalAritiesMap)
    balancedLoops = if devMode then { pairs: [], code: "" } else prepareBalancedLoops
      { modName: backendMod.name
      , modNameStr
      , dataDecls: Array.filter (\d -> not (Set.member (sanitizeIdent d.name) privateArcAdts)) moduleDataDecls
      , namedGroups
      , plainTrees
      , closedCalls
      , representation
      , copyScalar: copyScalarType valueEnums modNameStr
      , copyEnum: copyTagType
      , sanitizeIdent
      , inferType: inferTypeExpr modNameStr baseArities globalClassFields Map.empty
      , extractArgs: extractAllArgTypes
      , extractRet: extractFinalRetType
      , emitExpr: \b e -> codegenExpr_ renames valueEnums modNameStr Set.empty baseReuseContext Nothing baseArities globalClassFields b (Set.fromFoldable (Map.keys b)) false e
      , freeVars: freeVariables
      }
    reuseContext = baseReuseContext { balancedSlabPairs = balancedLoops.pairs }
    rebuilderItems :: Array PrivateCompanion
    rebuilderItems = map (\helper ->
      let ret = representation helper.resultType
          params = Array.mapWithIndex (\i ty -> "a" <> show i <> ": " <> representation ty) helper.fields
          values = String.joinWith ", " (Array.mapWithIndex (\i ty -> enumFieldStoreFromAbi renames valueEnums globalClassFields modNameStr (enumFieldKindFor helper.typeName helper.ctorName i ty) ("a" <> show i)) helper.fields)
          payload = "crate::" <> sanitizeIdent helper.typeName <> "::" <> sanitizeIdent helper.ctorName <> (if Array.null helper.fields then "" else "(" <> values <> ")")
          fullNm = modNameStr <> "_" <> helper.name
          code = "fn " <> fullNm <> "(" <> String.joinWith ", " (Array.snoc params ("mut __purust_cell: " <> ret)) <> ") -> " <> ret <> " {\n" <>
                 "let payload = " <> payload <> ";\n" <>
                 "if let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut __purust_cell) { *slot = payload; __purust_cell } else { std::rc::Rc::new(payload) }\n}\n"
      in { names: [ fullNm ], code }
    ) (Array.fromFoldable (Map.values rebuilders))
    postHelperItems :: Array PrivateCompanion
    postHelperItems = map (\helper ->
      { names: [ helper.name ] <> Array.fromFoldable helper.permutation, code: helper.code }
    ) postHelpers
    initChunks = List.fromFoldable [ balancedLoops.code, stateIdentityCode, listRuntimeCode, mapRuntimeCode ]
    namedRes = Array.foldl (\acc group ->
      let res = codegenBindingGroupSplit codegenExpr_ options valueEnums coreFnMod.name modNameStr Set.empty reuseContext acc.arities globalClassFields group
      in { chunks: List.Cons res.code acc.chunks, privComps: acc.privComps <> res.privateCompanions, arities: res.arities }
    ) { chunks: initChunks, privComps: [], arities: baseArities } namedGroups
    workerRes = Array.foldl (\acc (Tuple worker group) ->
      let res = codegenBindingGroup codegenExpr_ options valueEnums coreFnMod.name modNameStr Set.empty reuseContext acc.arities globalClassFields group
          fullNm = modNameStr <> "_" <> worker.name
      in { items: Array.snoc acc.items { names: [ fullNm ], code: res.code }, arities: res.arities }
    ) { items: [], arities: namedRes.arities } (Array.zip workers workerGroups)
    arenaCompanionsCode = if devMode || Map.isEmpty arenaInfo.arenaFns then "" else emitArenaCompanions codegenExpr_ renames valueEnums modNameStr Set.empty reuseContext workerRes.arities globalClassFields namedGroups
    rootChunks = Array.reverse (List.toUnfoldable namedRes.chunks) <> [ arenaCompanionsCode, schemas.code ]
    allPrivateComps = rebuilderItems <> postHelperItems <> namedRes.privComps <> workerRes.items
    keptPrivateCodes = pruneDeadPrivateCompanions pruneCompanions rootChunks allPrivateComps
    bindingsCode = String.joinWith "" keptPrivateCodes <> String.joinWith "" (Array.reverse (List.toUnfoldable namedRes.chunks)) <> arenaCompanionsCode
  in promotePrivateArcAdts privateArcAdts
    ("// Code generated by purust for module " <> modNameStr <> "\n\n" <> enumsCode <> "\n" <> arenaEnumsCode <> "\n" <> classesCode <> "\n" <> bindingsCode <> "\n" <> schemas.code)
