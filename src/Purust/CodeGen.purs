module Purust.CodeGen
  ( codegenModule
  , codegenModuleWithValueEnums
  , codegenModuleWithOptions
  , codegenPrelude
  , codegenPreludeWithRenames
  , fieldRenames
  , sanitizeIdent
  , getArity
  , extractAllArgTypes
  , extractFinalRetType
  , codegenExprType
  , codegenExprTypeWithValueEnums
  , uncurriedFnSignature
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendOperatorNum(..), BackendOperatorOrd(..), BackendEffect(..), Pair(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendModule, BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.LocalNames (renameLocals)
import Purust.ModuleValues as ModuleValues
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.Prelude as RuntimePrelude
import Purust.ShareNullaries (shareNullaries, reuseNullaries)
import Purust.ReturnCells (rewriteReturns, reuseNestedConstructor)
import Purust.OwnedFields (OwnedFields, fieldSources, projectionChain, rewriteFields)
import Purust.ReuseFields (scalarFieldUpdate)
import Purust.ChildCalls as ChildCalls
import Purust.ChildBranches as ChildBranches
import Purust.FieldPermutations (fieldPermutation)
import Purust.FieldPermutationPrinter (permutationFunction)
import Purust.RecordBorrows (recordProjection)
import Purust.ChildBranchPrinter (predicateFunction)
import Purust.ChildUpdates (childUpdate)
import Purust.RecordUpdates (RecordUpdate(..), RecordReplacement(..), recordUpdate)
import Purust.ClassFields (superclassFields)
import Purust.DataLayout (ValueEnums, isValueEnum, isOpaqueForeignType, isForeignHandle)
import Purust.ThunkFusion (optimizeThunkProducers)
import Purust.ListFusion (optimizeListPipelines)
import Purust.RecordScalarization (optimizeRecordLoops)
import Purust.FunctionFusion (countedFunctionProducers)
import Purust.DecoderSchemas (specializeDecoderSchemas)
import Purust.BalancedLoop (BalancedSlabPair, prepareBalancedLoops)
import Purust.GenericFusion (optimizeGenericInstances)
import Purust.ListIntrinsics (ListCall(..), ListEqKind(..), ListOrdKind(..))
import Purust.ListIntrinsics as ListIntrinsics
import Purust.MapIntrinsics (KeyOrd(..), MapCall(..))
import Purust.MapIntrinsics as MapIntrinsics
import Purust.StateIdentityOps as StateIdentityOps
import Purust.Utf16 (rustStringLiteral, rustStrLiteral, rustCharLiteral)
import PureScript.Backend.Optimizer.CoreFn (Ann, ClassDecl, ExprType(..), Ident(..), Literal(..), Module(..), ModuleName(..), ProperName(..), Prop(..), Qualified(..))
import PureScript.Backend.Optimizer.CoreFn as CoreFn
import Data.String as String
import Data.Char (toCharCode)
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldMap)
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Map (Map)
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Either (Either(..))
import Partial.Unsafe (unsafeCrashWith)

-- Generated builder metadata is separate from ordinary signatures, so a
-- foreign function with a similar spelling can never become a cell helper.
type ReuseContext =
  { workers :: Set String
  , privateWorkers :: Set String
  , functionIterators :: Set String
  , childCases :: Map String (Array ChildCalls.ConstructorCase)
  , postChildCases :: Map String { branch :: ChildCalls.ConstructorCase, name :: String, permutation :: Maybe String }
  , closedCalls :: Set String
  , plainTrees :: Set String
  , constructors :: Map String
      { name :: Qualified Ident, resultType :: ExprType, typeName :: String }
  , uncurriedFns :: Map String { argTypes :: Array ExprType, retType :: ExprType }
  , balancedSlabPairs :: Array BalancedSlabPair
  , localOrdKinds :: Map String KeyOrd
  , hasStandardMap :: Boolean
  , hasStandardListTypes :: Boolean
  , hasStandardListMod :: Boolean
  }

-- Callers without declaration metadata retain the Rc layout. The CLI supplies
-- a global enum context to codegenModuleWithValueEnums for every module.
codegenModule :: Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModule = codegenModuleWithValueEnums Set.empty

codegenModuleWithValueEnums :: ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithValueEnums = codegenModuleWithOptions { threaded: false, moduleValues: Set.empty, fieldRenames: Map.empty, jsonSchemas: true, jsonLayouts: true, jsonArrays: true, uncurriedFns: Set.empty }

-- Source usage facts stop at the CoreFn boundary. Rust clone/move decisions
-- use liveness from the transformed backend tree and runtime Rc uniqueness.
-- Callers with original TAST declarations opt into bounded module sharing.
-- The ownership mode is explicit, independent of the Rc/Arc text transform.
codegenModuleWithOptions :: { threaded :: Boolean, moduleValues :: Set Ident, fieldRenames :: Map.Map String String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String } -> ValueEnums -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Module Ann -> BackendModule -> String
codegenModuleWithOptions options valueEnums inputArities globalClassFields (Module coreFnMod) inputMod =
  let
    schemas = if options.jsonSchemas then specializeDecoderSchemas options.jsonLayouts options.jsonArrays (codegenExprTypeWithValueEnums valueEnums modNameStr false) sanitizeIdent inputArities (Module coreFnMod) inputMod
      else { module: inputMod, arities: inputArities, code: "" }
    backendMod = schemas.module
    globalAritiesMap = schemas.arities
    modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap inputMod.name)
    renames = options.fieldRenames
    
    -- Traduction des Enums (ADTs)
    enumsCode = String.joinWith "\n" $ map (\decl ->
      let 
        enumName = sanitizeIdent decl.name
        ctors = map (\ctor ->
          let ctorNameClean = sanitizeIdent ctor.name
              fields = map (\fieldTy -> codegenExprTypeWithValueEnums valueEnums modNameStr false fieldTy) ctor.fields
          in "    " <> ctorNameClean <> if Array.length fields > 0 then "(" <> String.joinWith ", " fields <> ")" else ""
        ) decl.constructors
        takeBody = case Array.find (Array.null <<< _.fields) decl.constructors of
          Just ctor -> "std::option::Option::Some(std::mem::replace(self, Self::" <> sanitizeIdent ctor.name <> "))"
          Nothing -> "std::option::Option::None"
        -- A real nullary constructor is a valid temporary payload. Types with
        -- no such constructor retain the existing reconstruction path.
        valueEnumBoxMethod =
          if isValueEnum valueEnums modNameStr decl.name && not (Array.null decl.constructors) then
            let entries = map (\ctor -> "purust_core::Value::Class(std::rc::Rc::new(" <> enumName <> "::" <> sanitizeIdent ctor.name <> "))") decl.constructors
            in "impl " <> enumName <> " { #[inline] pub fn __purust_box(self) -> purust_core::Value { std::thread_local! { static __PURUST_BOXED: [purust_core::Value; " <> show (Array.length entries) <> "] = [ " <> String.joinWith ", " entries <> " ]; } __PURUST_BOXED.with(|arr| arr[self as usize].clone()) } }\n"
          else ""
        takeMethod = if isValueEnum valueEnums modNameStr decl.name then valueEnumBoxMethod else
          "impl " <> enumName <> " { pub fn __purust_take(&mut self) -> std::option::Option<Self> { " <> takeBody <> " } }\n"
      in
        (if isValueEnum valueEnums modNameStr decl.name then "#[derive(Clone, Copy)]" else "#[derive(Clone)]") <>
        "\npub enum " <> enumName <> " {\n" <> String.joinWith ",\n" ctors <> "\n}\n" <> takeMethod
    ) coreFnMod.dataDecls

    -- Traduction des Classes (Type Classes)
    classesCode = String.joinWith "\n" $ map (\(classDecl :: ClassDecl) ->
      let 
        className = sanitizeIdent classDecl.name
        
        superFields = map (\(Tuple scName scType) ->
          "    pub " <> recordFieldIdent renames scName <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false scType
        ) (superclassFields classDecl)
        
        methFields = map (\(Tuple mName mTy) ->
          "    pub " <> recordFieldIdent renames mName <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false mTy
        ) classDecl.methods
        
        fieldsCode = String.joinWith ",\n" (Array.concat [superFields, methFields])
      in
        "#[derive(Clone)]\npub struct " <> className <> " {\n" <> fieldsCode <> "\n}\n"
    ) coreFnMod.classDecls

    -- Internal workers receive a consumed cell as their final argument. Their
    -- public counterparts retain the original ABI and allocation behaviour.
    reservedGlobals = Set.fromFoldable (Array.mapMaybe (map sanitizeIdent <<< String.stripPrefix (Pattern (modNameStr <> "_"))) (Array.fromFoldable (Map.keys globalAritiesMap)))
    scalarized = optimizeRecordLoops sanitizeIdent reservedGlobals backendMod.name backendMod.bindings
    fused = optimizeThunkProducers sanitizeIdent reservedGlobals backendMod.name scalarized.bindings
    listFused = optimizeListPipelines backendMod.name fused.bindings
    genericFused = optimizeGenericInstances backendMod.name listFused
    namedGroups = map (\group -> group { bindings = map (\(Tuple ident expr) -> Tuple ident (renameLocals expr)) group.bindings }) genericFused
    -- The global signature map also contains local foreign declarations,
    -- which have no binding body here but still reserve their Rust names.
    bindingNames = Set.union
      (Set.fromFoldable (Array.concatMap (map (\(Tuple (Ident name) _) -> sanitizeIdent name) <<< _.bindings) namedGroups))
      reservedGlobals
    reusableDecls = Array.filter (\decl -> not (isValueEnum valueEnums modNameStr decl.name)
      && representation (ADT decl.name [unwrap backendMod.name, decl.name] []) == "std::rc::Rc<crate::" <> sanitizeIdent decl.name <> ">"
      && Array.any (Array.null <<< _.fields) decl.constructors
      && Array.all (\ctor -> not (Set.member ("__purust_rebuild_" <> sanitizeIdent ctor.name) bindingNames)) decl.constructors) coreFnMod.dataDecls
    rebuilders = Map.fromFoldable $ Array.concatMap (\decl -> map (\ctor ->
      Tuple ctor.name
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
      let ty = inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty expr
          args = extractAllArgTypes ty
          ret = extractFinalRetType ty
          workerName = sanitizeIdent name <> "__purust_reuse"
      if group.recursive || Array.null args || Set.member workerName bindingNames then Nothing else do
        Tuple params body <- extractAbsParams (Array.length args) expr
        rewritten <- rewriteReturns representation constructorHelper ret "__purust_cell" body
        paramsNE <- NonEmptyArray.fromArray params
        let workerTy = Func (Array.snoc args ret) ret
            workerParams = NonEmptyArray.snoc (NonEmptyArray.mapWithIndex (\i param -> Tuple (Just (Ident param)) (Level i)) paramsNE) (Tuple (Just (Ident "__purust_cell")) (Level (-1)))
        pure { original: modNameStr <> "_" <> sanitizeIdent name, name: workerName, ty: workerTy
             , expr: NeutralExpr (Typed workerTy (NeutralExpr (Abs workerParams rewritten))) }
    workers = Array.concatMap (\group -> Array.mapMaybe (prepareWorker group) group.bindings) namedGroups
    workerOriginals = Set.fromFoldable (map _.original workers)
    -- These layouts contain only this tree and native Copy fields. Destruction
    -- cannot invoke an opaque payload destructor or closure while borrowed.
    plainTrees = Set.fromFoldable (Array.mapMaybe (\decl ->
      let native = "std::rc::Rc<crate::" <> sanitizeIdent decl.name <> ">"
      in if Array.all (\ctor -> Array.all (\ty -> representation ty == native
          || copyScalarType valueEnums modNameStr ty) ctor.fields) decl.constructors
        then Just native else Nothing) reusableDecls)
    copyTagType ty = case unwrapType ty of
      ADT _ _ _ -> copyScalarType valueEnums modNameStr ty
      _ -> false
    closedCalls = Set.map (\name -> modNameStr <> "_" <> sanitizeIdent name)
      (ChildCalls.closedFunctions backendMod.name namedGroups)
    nativeConstructors = Map.fromFoldable (Array.concatMap (\decl ->
      let resultType = ADT decl.name [unwrap backendMod.name, decl.name] []
          native = "crate::" <> sanitizeIdent decl.name
          repr = representation resultType
      in if repr == "std::rc::Rc<" <> native <> ">" || (repr == native && copyTagType resultType)
        then map (\ctor -> Tuple ctor.name { resultType, fields: ctor.fields }) decl.constructors
        else []) coreFnMod.dataDecls)
    constructorInfo (Qualified mbMod (Ident name)) =
      if mbMod == Nothing || mbMod == Just backendMod.name then Map.lookup name nativeConstructors else Nothing
    reservedPredicateNames = Set.unions
      [ bindingNames
      , Set.fromFoldable (map _.name (Map.values rebuilders))
      , Set.fromFoldable (map _.name workers)
      ]
    prepareChildCases (Tuple (Ident name) expr) = do
      let ty = inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty expr
          args = extractAllArgTypes ty
      Tuple params body <- extractAbsParams (Array.length args) expr
      let cases = ChildCalls.constructorCases representation copyTagType
            params args (extractFinalRetType ty) body
      if Array.null cases then Nothing else Just (Tuple (modNameStr <> "_" <> sanitizeIdent name) cases)
    preparePostChildCase (Tuple (Ident name) expr) = do
      let fullName = modNameStr <> "_" <> sanitizeIdent name
          predicateName = sanitizeIdent name <> "__purust_child_rebuilds"
          ty = inferTypeExpr modNameStr globalAritiesMap globalClassFields Map.empty expr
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
    postHelpers = Array.concatMap (Array.mapMaybe preparePostChildCase <<< _.bindings) namedGroups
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
    localOrdKinds = MapIntrinsics.analyzeLocalOrdKinds modNameStr namedGroups
    hasStandardMap = modNameStr == "Data_Map_Internal"
      && MapIntrinsics.hasStandardMapAdt coreFnMod.dataDecls
      && Map.member "Data_Tuple_Tuple" globalAritiesMap
      && Map.member "Data_Maybe_Just" globalAritiesMap
      && Map.member "Data_Ord_ordInt" globalAritiesMap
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
    baseReuseContext =
      { workers: workerOriginals
      , childCases: Map.fromFoldable (Array.concatMap (Array.mapMaybe prepareChildCases <<< _.bindings) namedGroups)
      , postChildCases: Map.fromFoldable (map (\helper -> Tuple helper.fullName
          { branch: helper.branch, name: helper.name, permutation: helper.permutation }) postHelpers)
      , closedCalls
      , plainTrees
      , functionIterators: Set.map (\(Ident name) -> modNameStr <> "_" <> sanitizeIdent name)
          (countedFunctionProducers backendMod.name namedGroups)
      , privateWorkers: Set.union
          (Set.fromFoldable (map (\worker -> modNameStr <> "_" <> worker.name) workers))
          (Set.map (\(Ident name) -> modNameStr <> "_" <> sanitizeIdent name) (Set.union fused.workers scalarized.workers))
      , constructors: Map.fromFoldable (map (\helper -> Tuple (modNameStr <> "_" <> helper.ctorName)
          { name: Qualified Nothing (Ident helper.name), resultType: helper.resultType, typeName: helper.typeName }) (Map.values rebuilders))
      , uncurriedFns: Map.union localUncurriedFns globalUncurriedFns
      , balancedSlabPairs: []
      , localOrdKinds
      , hasStandardMap
      , hasStandardListTypes
      , hasStandardListMod
      }
    workerGroups = map (\worker -> { recursive: false, bindings: [Tuple (Ident worker.name) worker.expr] }) workers
    helperArities = Map.fromFoldable $ map (\helper -> Tuple (modNameStr <> "_" <> helper.name)
      (Func (Array.snoc helper.fields helper.resultType) helper.resultType)) (Array.fromFoldable (Map.values rebuilders))
    workerArities = Map.fromFoldable (map (\worker -> Tuple (modNameStr <> "_" <> worker.name) worker.ty) workers)
    baseArities = Map.union workerArities (Map.union helperArities globalAritiesMap)
    balancedLoops = prepareBalancedLoops
      { modName: backendMod.name
      , modNameStr
      , dataDecls: coreFnMod.dataDecls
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
    rebuildersCode = foldMap (\helper ->
      let ret = representation helper.resultType
          params = Array.mapWithIndex (\i ty -> "a" <> show i <> ": " <> representation ty) helper.fields
          values = String.joinWith ", " (Array.mapWithIndex (\i _ -> "a" <> show i) helper.fields)
          payload = "crate::" <> sanitizeIdent helper.typeName <> "::" <> sanitizeIdent helper.ctorName <> (if Array.null helper.fields then "" else "(" <> values <> ")")
      in "fn " <> modNameStr <> "_" <> helper.name <> "(" <> String.joinWith ", " (Array.snoc params ("mut __purust_cell: " <> ret)) <> ") -> " <> ret <> " {\n" <>
         "let payload = " <> payload <> ";\n" <>
         "if let std::option::Option::Some(slot) = std::rc::Rc::get_mut(&mut __purust_cell) { *slot = payload; __purust_cell } else { std::rc::Rc::new(payload) }\n}\n") (Map.values rebuilders)
    bindingsRes = Array.foldl (\acc group ->
      let res = codegenBindingGroup options valueEnums coreFnMod.name modNameStr Set.empty reuseContext acc.arities globalClassFields group
      in { code: acc.code <> res.code, arities: res.arities }
    ) { code: rebuildersCode <> mapRuntimeCode <> listRuntimeCode <> stateIdentityCode <> foldMap _.code postHelpers <> balancedLoops.code, arities: baseArities } (namedGroups <> workerGroups)

    bindingsCode = bindingsRes.code


  in
    "// Code generated by purust for module " <> modNameStr <> "\n\n" <>
    enumsCode <> "\n" <>
    classesCode <> "\n" <>
    bindingsCode <> "\n" <> schemas.code

-- The generic carrier owns Record_a; keep a closed { a :: ... } disjoint.
-- Ordinary closed records always use Record_, so ClosedRecord_a cannot clash.
recordStructName :: Map.Map String String -> Array String -> String
recordStructName = recordStructNameImpl recordStructNameReference

foreign import recordStructNameImpl
  :: (Map.Map String String -> Array String -> String)
  -> Map.Map String String -> Array String -> String

recordStructNameReference :: Map.Map String String -> Array String -> String
recordStructNameReference renames fields = case String.joinWith "_" (map (fieldBaseReference renames) (Array.nub (Array.sortBy compare fields))) of
  "" -> "Record_a"
  "a" -> "ClosedRecord_a"
  shape -> "Record_" <> shape

codegenPrelude :: Set.Set String -> String
codegenPrelude fields = codegenPreludeWithRenames (fieldRenames (shapeLabels fields)) (Array.fromFoldable fields)

-- The CLI shares one compilation-wide map so the prelude, every module and the
-- class dictionaries agree on each label spelling. Shapes are ordered so the
-- native carrier enumerates its fields in the order the source wrote them;
-- `chooseRecordShapes` in Purust.ModuleMetadata keeps one ordered representative per label set.
codegenPreludeWithRenames :: Map.Map String String -> Array String -> String
codegenPreludeWithRenames renames = RuntimePrelude.codegenPrelude
  { struct: recordStructName renames
  , field: recordFieldIdent renames
  , method: fieldBase renames
  }

unwrapType :: ExprType -> ExprType
unwrapType (ForAll _ t) = unwrapType t
unwrapType (CoreFn.TypeApp t _) = unwrapType t
unwrapType (TypeVar _) = Any
unwrapType (ConstrainedType cs t) = 
  let csArgs = map (\(Tuple fqn args) -> 
        let className = fromMaybe "" (Array.last fqn)
        in ADT className fqn args) cs
  in case unwrapType t of
    Func args retTy -> Func (csArgs <> args) retTy
    other -> Func csArgs other
unwrapType t = t

printType :: ExprType -> String
printType (Func _ _) = "Func"
printType (ForAll _ t) = "ForAll(" <> printType t <> ")"
printType (ConstrainedType _ t) = "ConstrainedType(" <> printType t <> ")"
printType (CoreFn.TypeApp a _) = "TypeApp(" <> printType a <> ", [...])"
printType (TypeVar _) = "TypeVar"
printType (Int) = "Int"
printType (Boolean) = "Boolean"
printType Any = "Any"
printType _ = "Other"

codegenExprType :: String -> Boolean -> ExprType -> String
codegenExprType = codegenExprTypeWithValueEnums Set.empty

codegenExprTypeWithValueEnums :: ValueEnums -> String -> Boolean -> ExprType -> String
codegenExprTypeWithValueEnums enums =
  codegenExprTypeWithValueEnumsImpl codegenExprTypeWithValueEnumsPure (Set.toMap enums)

-- Keep the PureScript renderer as the JavaScript reference. The native fast
-- path borrows the layout map and the type tree; unsupported shapes delegate
-- here with the original arguments. Exposing the concrete Map at the FFI
-- boundary keeps the erased Set newtype from boxing the callback.
foreign import codegenExprTypeWithValueEnumsImpl
  :: (Map (Tuple String String) Unit -> String -> Boolean -> ExprType -> String)
  -> Map (Tuple String String) Unit
  -> String
  -> Boolean
  -> ExprType
  -> String

codegenExprTypeWithValueEnumsPure :: Map (Tuple String String) Unit -> String -> Boolean -> ExprType -> String
codegenExprTypeWithValueEnumsPure enums currentMod _ ty = case unwrapType ty of
  Unit -> "()"
  Int -> "i64"
  Boolean -> "bool"
  Number -> "f64"
  String -> "String"
  Char -> "char"
  ADT className fqn _ -> 
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        actualClassName = fromMaybe className (Array.last fqn)
    -- Pipes' recursive newtype X = X X has no finite inhabitant and no
    -- dataDecl layout. Use the native empty type, not a missing Rc<X>.
    in if actualClassName == "Void" || (modName == "Pipes_Internal" && actualClassName == "X") then "purust_core::Void"
       else if modName == "Prim" || String.indexOf (Pattern "Prim_") modName == Just 0 || String.indexOf (Pattern "Prim") modName == Just 0 then "crate::UnknownType"
           else if modName == "Effect" || modName == "Effect_Exception" || modName == "Effect_Console" || modName == "Effect_Ref" || modName == "Effect_Uncurried" || modName == "Control_Monad_ST_Internal" || modName == "Data_Array_ST" then "crate::UnknownType"
           -- Only the opaque Foreign carrier uses Value. ForeignError has a
           -- recursive native ADT layout, including its constructor fields.
           else if modName == "Foreign" && actualClassName == "Foreign" then "crate::UnknownType"
           -- A rejection is the original arbitrary value, not an Error wrapper.
           -- Promise.Aff also reads string rejections through unsafeToForeign.
           else if modName == "Promise_Rejection" && actualClassName == "Rejection" then "crate::UnknownType"
           -- Preserve the Aff runtime ABI without erasing native dictionary
           -- layouts in sibling modules such as Effect.Aff.Class.
           else if modName == "Effect_Aff" || modName == "Effect_Aff_AVar" || modName == "Effect_Aff_Compat" then "crate::UnknownType"
           -- Exists hides its parameter but preserves the contained value; it
           -- has no constructor or native struct to allocate.
           else if modName == "Data_Exists" && actualClassName == "Exists" then "crate::UnknownType"
           -- VariantCase carries heterogeneous payloads and their comparators
           -- through unsafeCoerce. Preserve the contained Value, not Rc<opaque>;
           -- Both case carriers retain their payload; dictionaries stay native.
           else if modName == "Data_Variant_Internal" && (actualClassName == "VariantCase" || actualClassName == "VariantFCase") then "crate::UnknownType"
           -- The public row variant is the { type, value } record transported
           -- by VariantRep, not a native ADT or one of Variant's dictionaries.
           else if modName == "Data_Variant" && actualClassName == "Variant" then "crate::UnknownType"
           -- VariantFRep also transports its mapper alongside type and value.
           else if modName == "Data_Functor_Variant" && actualClassName == "VariantF" then "crate::UnknownType"
           -- Free's private, constructorless Val stores heterogeneous bind
           -- payloads via unsafeCoerce. Only this carrier uses Value; Free,
           -- FreeView and the Step constructors keep their native layouts.
           else if modName == "Control_Monad_Free" && actualClassName == "Val" then "crate::UnknownType"
           else if (modName == "Data_Function_Uncurried" || modName == "Control_Monad_ST_Uncurried") && (String.indexOf (Pattern "Fn") actualClassName == Just 0 || String.indexOf (Pattern "STFn") actualClassName == Just 0) then "crate::UnknownType"
           -- A foreign import data type with no Rust FFI binding has no native
           -- layout; values cross through unsafeCoerce as boxed runtime Values.
           else if isOpaqueForeignType (Set.fromMap enums) modName actualClassName then "crate::UnknownType"
           else if isValueEnum (Set.fromMap enums) modName actualClassName then
             (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> sanitizeIdent actualClassName
           else if modName == currentMod then "std::rc::Rc<crate::" <> sanitizeIdent actualClassName <> ">"
           else "std::rc::Rc<Purs_" <> modName <> "::" <> sanitizeIdent actualClassName <> ">"
  Func args ret -> 
    let arity = Array.length args
        argStrs = map (codegenExprTypeWithValueEnumsPure enums currentMod false) args
        retStr = codegenExprTypeWithValueEnumsPure enums currentMod true ret
        typeArgs = String.joinWith ", " (argStrs <> [retStr])
    in if arity > 0 && arity <= maxNativeFunctionArity then "purust_core::Func" <> show arity <> "<" <> typeArgs <> ">"
       else "crate::UnknownType"
  _ -> "crate::UnknownType"

-- A tail-call jump has no value to box. Detect it from the expression rather
-- than the emitted Rust suffix: moving constructor fields can add outer blocks.
continuesLoop :: String -> Maybe LoopContext -> NeutralExpr -> Boolean
continuesLoop currentMod mbLoop = go
  where
  callee (NeutralExpr (Typed _ inner)) = callee inner
  callee (NeutralExpr (Syn.TypeApp inner _)) = callee inner
  callee (NeutralExpr (Var qualified@(Qualified _ (Ident name)))) =
    Just (getTyPrefix currentMod qualified <> sanitizeIdent name)
  callee (NeutralExpr (Local (Just (Ident name)) _)) = Just (sanitizeIdent name)
  callee _ = Nothing

  go (NeutralExpr syntax) = case syntax of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    Let _ _ _ body -> go body
    LetRec _ _ body -> go body
    Branch branches fallback -> go fallback && Array.all (\(Pair _ body) -> go body) (NonEmptyArray.toArray branches)
    App fn args -> case mbLoop, callee fn of
      Just loop, Just name -> loop.tco && name == loop.name && NonEmptyArray.length args == Array.length loop.params
      _, _ -> false
    _ -> false

boxUnbox :: Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnbox renames valueEnums globalClassFields currentMod expected actual code =
  boxUnboxImpl boxUnboxReference renames (Set.toMap valueEnums) globalClassFields currentMod expected actual code

foreign import boxUnboxImpl
  :: (Map.Map String String -> Map (Tuple String String) Unit -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String)
  -> Map.Map String String -> Map (Tuple String String) Unit -> Map.Map String (Array (Tuple String ExprType))
  -> String -> ExprType -> ExprType -> String -> String

boxUnboxReference :: Map.Map String String -> Map (Tuple String String) Unit -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnboxReference renames enums fields currentMod expected actual code =
  boxUnboxPure renames (Set.fromMap enums) fields currentMod expected actual code

stripLeadingComment :: String -> String
stripLeadingComment s =
  let trimmed = String.trim s
  in if SCU.take 2 trimmed == "/*" then
    case String.indexOf (Pattern "*/") trimmed of
      Just idx -> stripLeadingComment (SCU.drop (idx + 2) trimmed)
      Nothing -> trimmed
  else trimmed

isClosedStaticFunc :: Int -> String -> Boolean
isClosedStaticFunc actArity s =
  let stripped = stripLeadingComment s
      prefix = "purust_core::Func" <> show actArity <> "::Static("
  in SCU.take (SCU.length prefix) stripped == prefix
    && SCU.drop (SCU.length stripped - 1) stripped == ")"

-- Keep every recursive step of the reference independent of the native path.
boxUnboxPure :: Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> ExprType -> ExprType -> String -> String
boxUnboxPure renames valueEnums globalClassFields currentMod expected actual code =
  let
    expStr = codegenExprTypeWithValueEnums valueEnums currentMod true expected
    actStr = codegenExprTypeWithValueEnums valueEnums currentMod true actual
  in
    -- Equal representations need no inspection of the (potentially large)
    -- generated body. Rust syntax checks use code units: counting code points
    -- allocates an array for every character in the native strings library.
    if expStr == actStr then code
    else if SCU.take (SCU.length "unimplemented!()") code == "unimplemented!()" || (SCU.take (SCU.length "/* Typed ") code == "/* Typed " && String.contains (Pattern "unimplemented!()") code && not (String.contains (Pattern "\n") code)) then code
    else if SCU.drop (SCU.length code - 15) code == "continue;\n    }" then code
    else case unwrapType expected, unwrapType actual of
      Func expArgs expRet, Func actArgs actRet ->
        let expArity = Array.length expArgs
            actArity = Array.length actArgs
        in if expArity == actArity && expArity > 0 && expArity <= maxNativeFunctionArity then
             let
               expArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               argsCall = String.joinWith ", " (Array.mapWithIndex (\i (Tuple expTy actTy) -> boxUnboxPure renames valueEnums globalClassFields currentMod actTy expTy ("_a" <> show i)) (Array.zip expArgs actArgs))
               retStr = codegenExprTypeWithValueEnums valueEnums currentMod true expRet
             in if expArity == 2 && expArgTypes == [ "crate::UnknownType", "crate::UnknownType" ]
                  && isClosedStaticFunc 2 code
                  && SCU.take 26 code == "purust_core::Func2::Static"
                  && String.contains (Pattern "_a0.as_str().cmp(_a1.as_str())") code
                  && codegenExprTypeWithValueEnums valueEnums currentMod true actRet == retStr then
                  String.replaceAll (Pattern "_a0.as_str().cmp(_a1.as_str())") (Replacement "_a0.unwrap_string_ref().cmp(_a1.unwrap_string_ref())")
                    (String.replaceAll (Pattern "String, String") (Replacement "crate::UnknownType, crate::UnknownType")
                      (String.replaceAll (Pattern "_a0: String, _a1: String") (Replacement "_a0: crate::UnknownType, _a1: crate::UnknownType") code))
                else if isClosedStaticFunc actArity code then
                  "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet actRet ("(" <> code <> ")(" <> argsCall <> ")") <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  "purust_core::Func" <> show expArity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> ").clone(); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet actRet ("_f(" <> argsCall <> ")") <> " } }))"
           else if actArity > expArity && expArity > 0 && actArity <= maxNativeFunctionArity then
             let
               expArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               retStr = codegenExprTypeWithValueEnums valueEnums currentMod true expRet
               
               remainingActArgs = Array.drop expArity actArgs
               remArity = Array.length remainingActArgs
               isStatic = isClosedStaticFunc actArity code
               directAnyInner = expRet == Any && remArity >= 1 && remArity <= maxNativeFunctionArity
               innerParamTys = if directAnyInner then Array.replicate remArity Any else remainingActArgs
               innerRetTy = if directAnyInner then Any else actRet
               remArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) innerParamTys
               remArgsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show (expArity + i) <> ": " <> ty) remArgTypes)
               remRetStr = codegenExprTypeWithValueEnums valueEnums currentMod true innerRetTy
               
               allArgsCall = String.joinWith ", " (Array.mapWithIndex (\i actTy -> 
                 let paramTy = fromMaybe Any (Array.index (expArgs <> innerParamTys) i)
                     varRef = if i < expArity then "_a" <> show i <> ".clone()" else "_a" <> show i
                 in boxUnboxPure renames valueEnums globalClassFields currentMod actTy paramTy varRef
               ) actArgs)
               
               callExpr = (if isStatic then "(" <> code <> ")" else "_f2") <> "(" <> allArgsCall <> ")"
               callResult = if directAnyInner then boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet callExpr else callExpr
               innerClosure = if isStatic then
                   "purust_core::Func" <> show remArity <> "::Shared(std::rc::Rc::new(move |" <> remArgsDecl <> "| -> " <> remRetStr <> " { " <> callResult <> " }))"
                 else
                   "purust_core::Func" <> show remArity <> "::Shared(std::rc::Rc::new({ let _f2 = _f.clone(); move |" <> remArgsDecl <> "| -> " <> remRetStr <> " { " <> callResult <> " } }))"
               bodyExpr = if directAnyInner then
                   "purust_core::Value::Func" <> show remArity <> "(" <> innerClosure <> ")"
                 else
                   boxUnboxPure renames valueEnums globalClassFields currentMod expRet (Func remainingActArgs actRet) innerClosure
               
             in if isStatic then
                  "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> bodyExpr <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  "purust_core::Func" <> show expArity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> ").clone(); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> bodyExpr <> " } }))"
           else
             let
               expArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) expArgs
               argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
               retStr = codegenExprTypeWithValueEnums valueEnums currentMod true expRet
               
               buildCall :: Int -> ExprType -> String -> Tuple ExprType String
               buildCall idx currentTy accCode = 
                 if idx >= expArity then Tuple currentTy accCode
                 else 
                   case unwrapType currentTy of
                     Func actArgTys actRetTy ->
                       let stepArity = Array.length actArgTys
                           -- consume 'stepArity' arguments from expArgs
                           argsToPass = Array.slice idx (idx + stepArity) expArgs
                           argsStrs = Array.mapWithIndex (\i paramTy -> 
                               let actArgTy = fromMaybe Any (Array.index actArgTys i)
                               in boxUnboxPure renames valueEnums globalClassFields currentMod actArgTy paramTy ("_a" <> show (idx + i))
                             ) argsToPass
                           nextCode = "(" <> accCode <> ")(" <> String.joinWith ", " argsStrs <> ")"
                       in buildCall (idx + stepArity) actRetTy nextCode
                     _ -> 
                       -- currentTy is Any (Value), so it must be unwrapped
                       let paramTy = fromMaybe Any (Array.index expArgs idx)
                           boxedArg = boxUnboxPure renames valueEnums globalClassFields currentMod Any paramTy ("_a" <> show idx)
                           nextCode = "(" <> accCode <> ").unwrap_func1()(" <> boxedArg <> ")"
                       in buildCall (idx + 1) Any nextCode
                   
             in if isClosedStaticFunc actArity code && expArity > 0 && expArity <= maxNativeFunctionArity then
                  let Tuple finalActRet allArgsCall = buildCall 0 (Func actArgs actRet) ("(" <> code <> ")")
                  in "purust_core::Func" <> show expArity <> "::Static(|" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet finalActRet allArgsCall <> " } as fn(" <> String.joinWith ", " expArgTypes <> ") -> " <> retStr <> ")"
                else
                  let Tuple finalActRet allArgsCall = buildCall 0 (Func actArgs actRet) "_f"
                  in "purust_core::Func" <> show expArity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> ").clone(); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet finalActRet allArgsCall <> " } }))"
      
      Func expArgs expRet, _ ->
        let arity = Array.length expArgs
            -- When the boxed function already has the expected Value-level
            -- signature, unwrap it directly. The general path below would
            -- allocate an Rc closure whose body only forwards its arguments.
            alreadyBoxed = arity > 0
              && Array.all (\expTy -> codegenExprTypeWithValueEnums valueEnums currentMod false expTy == "crate::UnknownType") expArgs
              && codegenExprTypeWithValueEnums valueEnums currentMod true expRet == "crate::UnknownType"
        in if (actStr == "crate::UnknownType" || actStr == "purust_core::Value") && arity > 0 && arity <= maxNativeFunctionArity then
             if alreadyBoxed then "(" <> code <> ").unwrap_func" <> show arity <> "()"
             else
               let
                 expArgTypes = map (codegenExprTypeWithValueEnums valueEnums currentMod false) expArgs
                 argsDecl = String.joinWith ", " (Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> ty) expArgTypes)
                 argsCall = String.joinWith ", " (Array.mapWithIndex (\i expTy -> boxUnboxPure renames valueEnums globalClassFields currentMod Any expTy ("_a" <> show i)) expArgs)
                 retStr = codegenExprTypeWithValueEnums valueEnums currentMod true expRet
               in "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> ").unwrap_func" <> show arity <> "(); move |" <> argsDecl <> "| -> " <> retStr <> " { " <> boxUnboxPure renames valueEnums globalClassFields currentMod expRet Any ("_f(" <> argsCall <> ")") <> " } }))"
           else code

      _, Func actArgs actRet ->
        let arity = Array.length actArgs
            -- A function already typed at Value level keeps its Static/Shared
            -- variant instead of gaining an Rc forwarding closure, so the
            -- callee can still dispatch statically after unwrap_funcN.
            alreadyBoxed = arity > 0
              && Array.all (\actTy -> codegenExprTypeWithValueEnums valueEnums currentMod false actTy == "crate::UnknownType") actArgs
              && codegenExprTypeWithValueEnums valueEnums currentMod true actRet == "crate::UnknownType"
        in if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && arity > 0 && arity <= maxNativeFunctionArity then
             if alreadyBoxed then "purust_core::Value::Func" <> show arity <> "(" <> code <> ")"
             else
               let
                 argsDecl = String.joinWith ", " (Array.mapWithIndex (\i _ -> "mut _a" <> show i <> ": crate::UnknownType") actArgs)
                 argsCall = String.joinWith ", " (Array.mapWithIndex (\i actTy -> boxUnboxPure renames valueEnums globalClassFields currentMod actTy Any ("_a" <> show i)) actArgs)
                 argTysDecl = String.joinWith ", " (map (\_ -> "crate::UnknownType") actArgs)
               in if isClosedStaticFunc arity code then
                    "purust_core::Value::Func" <> show arity <> "(purust_core::Func" <> show arity <> "::Static(|" <> argsDecl <> "| -> crate::UnknownType { " <> boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet ("(" <> code <> ")(" <> argsCall <> ")") <> " } as fn(" <> argTysDecl <> ") -> crate::UnknownType))"
                  else
                    "purust_core::Value::Func" <> show arity <> "(purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new({ let _f = (" <> code <> ").clone(); move |" <> argsDecl <> "| -> crate::UnknownType { " <> boxUnboxPure renames valueEnums globalClassFields currentMod Any actRet ("_f(" <> argsCall <> ")") <> " } })))"
           else code

      _, _ ->
        let isActADT = case unwrapType actual of 
              ADT _ _ _ -> true
              _ -> false
            isExpADT = case unwrapType expected of
              ADT _ _ _ -> true
              _ -> false
            -- A class dictionary is a native struct; box it as the record shape so
            -- the dynamic field accessors (get_/__purust_get_field) and the
            -- record-to-class unboxing can read it. Class-boxing it hides the
            -- fields (`Value::Class` has no projection arm).
            classDictShape = case unwrapType actual of
              ADT _ fqn _ ->
                let
                  modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                  name = sanitizeIdent (fromMaybe "" (Array.last fqn))
                in case Map.lookup (modName <> "_" <> name) globalClassFields of
                     Just fields | not (Array.null fields) ->
                       Just (Tuple (recordStructName renames (map (\(Tuple field _) -> field) fields)) fields)
                     _ -> Nothing
              _ -> Nothing
        in if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && isActADT then
             case classDictShape of
               Just (Tuple shape fields) ->
                 let
                   fieldInits = String.joinWith ", " (map (\(Tuple field fieldType) ->
                         recordFieldIdent renames field <> ": Some(" <>
                           boxUnboxPure renames valueEnums globalClassFields currentMod Any fieldType
                             ("(__purust_boxed)." <> recordFieldIdent renames field <> ".clone()") <> ")") fields)
                   fieldPairs = String.joinWith ", " (map (\(Tuple field fieldType) ->
                         "(" <> show field <> ", " <>
                           boxUnboxPure renames valueEnums globalClassFields currentMod Any fieldType
                             ("(__purust_boxed)." <> recordFieldIdent renames field <> ".clone()") <> ")") fields)
                 in "{ let __purust_boxed = " <> code <> "; purust_core::Value::" <> shape <>
                    (if shape == "Record_a"
                       then "(perceus_ptr::PerceusPtr::new(purust_core::Record_a::from_fields(vec![" <> fieldPairs <> "])))"
                       else "(perceus_ptr::PerceusPtr::new(purust_core::" <> shape <> " { " <> fieldInits <> " }))") <> " }"
               Nothing ->
                 let
                    -- Foreign data handles keep the legacy carrier consumed by
                    -- their native FFI. Only generated ADTs use ClassShared.
                    -- Object also keeps this ABI for direct codegen callers.
                   nativeHandle = case unwrapType actual of
                     ADT className fqn _ ->
                       let
                         modName = String.replaceAll (Pattern ".") (Replacement "_")
                           (String.joinWith "_" (Array.dropEnd 1 fqn))
                         -- Layout facts retain the PureScript name, including
                         -- apostrophes; Rust identifier mangling is separate.
                         name = fromMaybe className (Array.last fqn)
                         in isForeignHandle valueEnums modName name || (modName == "Foreign_Object" && name == "Object")
                     _ -> false
                   valueEnumActual = case unwrapType actual of
                     ADT className fqn _ ->
                       let
                         modName = String.replaceAll (Pattern ".") (Replacement "_")
                           (String.joinWith "_" (Array.dropEnd 1 fqn))
                         name = fromMaybe className (Array.last fqn)
                       in isValueEnum valueEnums modName name
                     _ -> false
                   -- A shared ADT is already an owned Rc. Erase that owner
                   -- unsized instead of nesting a second Rc around it, which
                   -- would allocate and free an extra box per dynamic crossing.
                 in if valueEnumActual
                   then "(" <> code <> ").__purust_box()"
                   else if nativeHandle
                   then "purust_core::Value::Class(std::rc::Rc::new(" <> code <> "))"
                   else if String.take (String.length "std::rc::Rc<") actStr == "std::rc::Rc<"
                     then "purust_core::Value::ClassShared(" <> code <> ")"
                     else "purust_core::Value::Class(std::rc::Rc::new(" <> code <> "))"
        else if (actStr == "crate::UnknownType" || actStr == "purust_core::Value") && isExpADT then
          let
            -- `std::rc::Rc<X>` is the shared ADT representation before the
            -- threaded Rc -> Arc rewrite (see Purust.Threading). Its owner is
            -- stored unsized in the shared carrier: unboxing hands it back
            -- with one refcount bump instead of rebuilding a nested box.
            rcPrefix = "std::rc::Rc<"
            sharedExpected = String.take (String.length rcPrefix) expStr == rcPrefix
            sharedInner = String.take (String.length expStr - String.length rcPrefix - 1) (String.drop (String.length rcPrefix) expStr)
            downcast value = if sharedExpected
              then "(" <> value <> ").unwrap_class_shared::<" <> sharedInner <> ">()"
              else "(" <> value <> ").unwrap_class::<" <> expStr <> ">().clone()"
          in case unwrapType expected of
            ADT className fqn _ ->
              let modName = String.replaceAll (Pattern ".") (Replacement "_")
                    (String.joinWith "_" (Array.dropEnd 1 fqn))
                  name = sanitizeIdent (fromMaybe className (Array.last fqn))
                  nativeName = (if modName == currentMod then "crate::" else "Purs_" <> modName <> "::") <> name
              in if modName == "Foreign_Object" && name == "Object" then
                "(" <> code <> ").__purust_foreign_object()"
              else case Map.lookup (modName <> "_" <> name) globalClassFields of
                Nothing -> downcast code
                Just fields ->
                  let fieldValues = map (\(Tuple field fieldType) ->
                        let projection = "__purust_class_value.__purust_get_field(" <> show field <> ")"
                            message = show ("Missing field " <> field <> " for class " <> name)
                            converted = case unwrapType fieldType of
                              Func arguments result | Array.length arguments > 0 && Array.length arguments <= maxNativeFunctionArity ->
                                -- TAST can omit an unused dictionary. Preserve that
                                -- laziness: a missing method fails only if called.
                                let parameters = Array.mapWithIndex (\index argument -> "_argument_" <> show index <> ": " <>
                                      codegenExprTypeWithValueEnums valueEnums currentMod false argument) arguments
                                in "match " <> projection <> " { Some(__purust_method) => " <>
                                  boxUnboxPure renames valueEnums globalClassFields currentMod fieldType Any "__purust_method" <>
                                  ", None => purust_core::Func" <> show (Array.length arguments) <>
                                  "::Static(|" <> String.joinWith ", " parameters <> "| -> " <>
                                  codegenExprTypeWithValueEnums valueEnums currentMod true result <> " { panic!(" <> message <> ") }) }"
                              _ -> boxUnboxPure renames valueEnums globalClassFields currentMod fieldType Any (projection <> ".expect(" <> message <> ")")
                        in recordFieldIdent renames field <> ": " <> converted
                      ) fields
                  in "{ let __purust_class_value = " <> code <> "; " <>
                     "if matches!(__purust_class_value.resolve(), purust_core::Value::Class(_) | purust_core::Value::ClassShared(_)) { " <>
                     downcast "__purust_class_value" <> " } else { std::rc::Rc::new(" <>
                     nativeName <> " { " <> String.joinWith ", " fieldValues <> " }) } }"
            _ -> downcast code
        else if expStr == "()" && actStr == "crate::UnknownType" then "(" <> code <> ").unwrap_unit()"
        else if expStr == "crate::UnknownType" && actStr == "()" then "crate::mk_unit(" <> code <> ")"
        else if expStr == "i64" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then "(" <> code <> ").unwrap_int()"
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "i64" then "crate::mk_int(" <> code <> ")"
        else if expStr == "bool" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then "(" <> code <> ").unwrap_bool()"
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "bool" then "crate::mk_bool(" <> code <> ")"
        else if expStr == "f64" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then "(" <> code <> ").unwrap_number()"
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "f64" then "crate::mk_number(" <> code <> ")"
        else if expStr == "f64" && actStr == "i64" then "(" <> code <> " as f64)"
        else if expStr == "i64" && actStr == "f64" then "(" <> code <> " as i64)"
        else if expStr == "char" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then "(" <> code <> ").unwrap_char()"
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "char" then "crate::mk_char(" <> code <> ")"
        else if expStr == "String" && (actStr == "crate::UnknownType" || actStr == "purust_core::Value") then "(" <> code <> ").into_string()"
        -- An owned String gives a diverging expression a sized expected type.
        -- Borrowing it as &str first makes Rust infer an unsized `str` for !.
        else if (expStr == "crate::UnknownType" || expStr == "purust_core::Value") && actStr == "String" then "purust_core::Value::String(" <> code <> ")"
        -- Function adapters can receive a nominal handle where the wrapped
        -- function expects a scalar. Retain the handle's runtime tag and use
        -- the checked scalar projection; an incompatible unsafeCoerce must
        -- fail when called instead of emitting an ill-typed Rust call.
        else if isActADT && Array.elem expStr [ "()", "i64", "f64", "bool", "char", "String" ] then
          boxUnboxPure renames valueEnums globalClassFields currentMod expected Any
            (boxUnboxPure renames valueEnums globalClassFields currentMod Any actual code)
        else code

extractAllArgTypes :: ExprType -> Array ExprType
extractAllArgTypes ty = case unwrapType ty of
  Func args _ -> args
  _ -> []

extractFinalRetType :: ExprType -> ExprType
extractFinalRetType ty = case unwrapType ty of
  Func _ retTy -> retTy
  other -> other

-- A single App can supply parameters of both a function and its result.
applicationResultType :: Int -> ExprType -> ExprType
applicationResultType 0 ty = ty
applicationResultType count ty = case unwrapType ty of
  Func args result ->
    if count < Array.length args then Func (Array.drop count args) result
    else applicationResultType (count - Array.length args) result
  _ -> Any

extractAbsParams :: Int -> NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractAbsParams 0 expr = Just (Tuple [] expr)
extractAbsParams n (NeutralExpr (Typed _ expr)) = extractAbsParams n expr
extractAbsParams n (NeutralExpr (Syn.TypeApp expr _)) = extractAbsParams n expr
extractAbsParams n (NeutralExpr (Abs params body)) = 
  let pNames = map (\(Tuple mbId lvl) -> case mbId of
                 Just (Ident x) -> sanitizeIdent x
                 Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
      len = Array.length pNames
  in if n >= len then
       case extractAbsParams (n - len) body of
         Just (Tuple rest inner) -> Just (Tuple (pNames <> rest) inner)
         Nothing -> Nothing
     else Nothing
extractAbsParams n (NeutralExpr (Let ident ty val body)) =
  case extractAbsParams n body of
    Just (Tuple rest inner) -> Just (Tuple rest (NeutralExpr (Let ident ty val inner)))
    Nothing -> Nothing
extractAbsParams _ _ = Nothing

-- Count consecutive lambda binders. Stop before a let or branch that
-- computes a function-valued result.
leadingAbsArity :: NeutralExpr -> Int
leadingAbsArity (NeutralExpr (Typed _ inner)) = leadingAbsArity inner
leadingAbsArity (NeutralExpr (Abs params body)) = NonEmptyArray.length params + leadingAbsArity body
leadingAbsArity _ = 0

-- Apply an already-emitted function value to a binding's remaining
-- parameters, boxing every argument to the expected type. Call sites use this
-- instead of building a `FuncN::Shared(Rc::new(...))` closure and applying it
-- immediately, which allocated on every call.
buildCallBindingGroupAt :: Map.Map String String -> ValueEnums -> Map.Map String (Array (Tuple String ExprType)) -> String -> Array (Tuple ExprType String) -> ExprType -> String -> Int -> Tuple ExprType String
buildCallBindingGroupAt renames valueEnums globalClassFields currentMod argsCodeAndType = go
  where
  go accTy accCode idx = if idx >= Array.length argsCodeAndType then Tuple accTy accCode else
    case unwrapType accTy of
      Func argTys retTy ->
        let arity = Array.length argTys
        in if arity > 0 && arity <= maxNativeFunctionArity then
             let availableArgsCount = Array.length argsCodeAndType - idx
             in if availableArgsCount >= arity then
                  let passedArgs = Array.slice idx (idx + arity) argsCodeAndType
                      boxedArgs = Array.mapWithIndex (\i (Tuple argTy argCode) ->
                          let expectedTy = fromMaybe Any (Array.index argTys i)
                          in boxUnbox renames valueEnums globalClassFields currentMod expectedTy argTy argCode
                        ) passedArgs
                      nextCode = "(" <> accCode <> ")(" <> String.joinWith ", " boxedArgs <> ")"
                  in go retTy nextCode (idx + arity)
                else
                  let (Tuple argTy argCode) = fromMaybe (Tuple Any "") (Array.index argsCodeAndType idx)
                  in go Any ("(" <> accCode <> ").unwrap_func1()(" <> boxUnbox renames valueEnums globalClassFields currentMod Any argTy argCode <> ")") (idx + 1)
           else
             let (Tuple argTy argCode) = fromMaybe (Tuple Any "") (Array.index argsCodeAndType idx)
             in go Any ("(" <> accCode <> ").unwrap_func1()(" <> boxUnbox renames valueEnums globalClassFields currentMod Any argTy argCode <> ")") (idx + 1)
      _ ->
        let (Tuple argTy argCode) = fromMaybe (Tuple Any "") (Array.index argsCodeAndType idx)
        in go Any ("(" <> accCode <> ").unwrap_func1()(" <> boxUnbox renames valueEnums globalClassFields currentMod Any argTy argCode <> ")") (idx + 1)

-- Rebuild the function type a body expression actually returns: nested
-- lambdas keep their curried grouping, while a direct accessor or global keeps
-- the flat remaining signature.
shapeFunctionType :: String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> ExprType -> NeutralExpr -> ExprType
shapeFunctionType modNameStr aritiesMap globalClassFields bound = go
  where
  go currentTy expr = case expr of
    NeutralExpr (Typed _ _) -> inferTypeExpr modNameStr aritiesMap globalClassFields bound expr
    NeutralExpr (Syn.TypeApp _ _) -> inferTypeExpr modNameStr aritiesMap globalClassFields bound expr
    NeutralExpr (Abs params body) ->
      let
        expectedArgs = extractAllArgTypes currentTy
        arity = NonEmptyArray.length params
        paramTys = Array.take arity expectedArgs
        restArgs = Array.drop arity expectedArgs
        retTy = extractFinalRetType currentTy
        bodyExpectedTy = if Array.length restArgs > 0 then Func restArgs retTy else retTy
      in Func paramTys (go bodyExpectedTy body)
    NeutralExpr (UncurriedAbs params body) ->
      let
        expectedArgs = extractAllArgTypes currentTy
        arity = Array.length params
        paramTys = Array.take arity expectedArgs
        restArgs = Array.drop arity expectedArgs
        retTy = extractFinalRetType currentTy
        bodyExpectedTy = if Array.length restArgs > 0 then Func restArgs retTy else retTy
      in Func paramTys (go bodyExpectedTy body)
    _ -> currentTy

codegenBindingGroup :: { threaded :: Boolean, moduleValues :: Set Ident, fieldRenames :: Map.Map String String, jsonSchemas :: Boolean, jsonLayouts :: Boolean, jsonArrays :: Boolean, uncurriedFns :: Set String } -> ValueEnums -> ModuleName -> String -> Set.Set String -> ReuseContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> BackendBindingGroup Ident NeutralExpr -> { code :: String, arities :: Map.Map String ExprType }
codegenBindingGroup options valueEnums _ modNameStr allZeroArity reuseContext aritiesMap globalClassFields group =
  let renames = options.fieldRenames
  in if Array.null group.bindings then { code: "", arities: aritiesMap } else
    let
      isSelfRecursive = group.recursive && Array.length group.bindings == 1
      groupArities = Map.fromFoldable $ map (\(Tuple ident expr) -> 
        let rawIdentName = case ident of
              Ident i -> sanitizeIdent i
            identName = modNameStr <> "_" <> rawIdentName
            inferredTy = inferTypeExpr modNameStr aritiesMap globalClassFields Map.empty expr
        in Tuple identName inferredTy
      ) group.bindings
      
      mergedArities = Map.union aritiesMap groupArities
      
      code = foldMap (\(Tuple ident expr) ->
      let
        rawIdentName = case ident of
          Ident i -> sanitizeIdent i
        identName = modNameStr <> "_" <> rawIdentName
        inferredType = fromMaybe Any (Map.lookup identName mergedArities)
        innerExpr = case expr of
           NeutralExpr (Typed _ inner) -> inner
           _ -> expr
        ownsEtaArgs (NeutralExpr syntax) = case syntax of
          Typed _ inner -> ownsEtaArgs inner
          Syn.TypeApp inner _ -> ownsEtaArgs inner
          CtorDef _ _ _ _ -> true
          Var (Qualified (Just _) _) -> true
          _ -> false
        { paramsCode, retCode, bodyCode, isFunc } =
          let allArgTypes = extractAllArgTypes inferredType
          in if Array.length allArgTypes > 0 then
            let
              retType = extractFinalRetType inferredType
              argTypes = allArgTypes
              extracted = extractAbsParams (Array.length argTypes) innerExpr
              paramsArr = case extracted of
                Just (Tuple p _) -> p
                Nothing -> Array.mapWithIndex (\i _ -> "a" <> show i) argTypes
              deduped = dedupArgs paramsArr
              mbLoop = if isSelfRecursive then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [] } else Nothing
              paramPairs = Array.zip deduped argTypes
              pCode = String.joinWith ", " $ map (\(Tuple pName ty) ->
                let p = sanitizeIdent pName in
                (if p == "_" then "" else "mut ") <> p <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) paramPairs
              bound = Map.fromFoldable (map (\(Tuple k v) -> Tuple (if k == "_" then "_" else sanitizeIdent k) v) paramPairs)
              nativeOverride =
                if reuseContext.hasStandardMap then MapIntrinsics.overrideMapBinding rawIdentName deduped
                else if reuseContext.hasStandardListTypes then ListIntrinsics.overrideListTypesBinding rawIdentName deduped
                else if reuseContext.hasStandardListMod then ListIntrinsics.overrideListBinding rawIdentName deduped
                else Nothing
              bodyCodeRaw = case nativeOverride, extracted of
                Just nativeMapBody, _ -> nativeMapBody
                Nothing, Just (Tuple _ body) -> 
                    let bodyRaw = codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext mbLoop mergedArities globalClassFields bound Set.empty false body
                        bodyTy = inferTypeExpr modNameStr mergedArities globalClassFields bound body
                    in if continuesLoop modNameStr mbLoop body then bodyRaw
                       else boxUnbox renames valueEnums globalClassFields modNameStr retType bodyTy bodyRaw
                Nothing, Nothing
                  | isSelfRecursive
                  , prefixArity <- leadingAbsArity expr
                  , prefixArity > 0
                  , remainingTypes <- Array.drop prefixArity argTypes
                  , not (Array.null remainingTypes)
                  , Array.length remainingTypes <= maxNativeFunctionArity
                  , Just (Tuple prefixParams body) <- extractAbsParams prefixArity expr ->
                      let
                        -- Preserve the public ABI. Within this wrapper, the
                        -- same name resolves to a worker returning the actual
                        -- function value. Recursive calls use its native arity.
                        workerParams = dedupArgs prefixParams
                        workerTypes = Array.take prefixArity argTypes
                        workerReturn = Func remainingTypes retType
                        workerType = Func workerTypes workerReturn
                        workerArities = Map.insert identName workerType mergedArities
                        workerBound = Map.fromFoldable (Array.zip workerParams workerTypes)
                        workerLoop = Just { name: identName, params: workerParams, view: Nothing, tco: true, impl: Nothing, captures: [] }
                        workerBody = codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext workerLoop workerArities globalClassFields workerBound Set.empty false body
                        workerBodyType = inferTypeExpr modNameStr workerArities globalClassFields workerBound body
                        workerCode = if continuesLoop modNameStr workerLoop body then workerBody
                          else boxUnbox renames valueEnums globalClassFields modNameStr workerReturn workerBodyType workerBody
                        workerArgs = String.joinWith ", " $ Array.zipWith
                          (\name ty -> (if name == "_" then "" else "mut ") <> name <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false ty)
                          workerParams workerTypes
                        passedArgs = map (\name -> name <> ".clone()") deduped
                        call = identName <> "(" <> String.joinWith ", " (Array.take prefixArity passedArgs) <> ")"
                        fallback =
                          "{\nfn " <> identName <> "(" <> workerArgs <> ") -> "
                          <> codegenExprTypeWithValueEnums valueEnums modNameStr true workerReturn <> " {\n"
                          <> "    loop {\n        break " <> workerCode <> ";\n    }\n}\n"
                          <> "(" <> call <> ")(" <> String.joinWith ", " (Array.drop prefixArity passedArgs) <> ")\n}"
                      in case deduped, argTypes, retType of
                        [count, callback, seed], [Int, Func [Int] Int, Int], Int
                          | Set.member identName reuseContext.functionIterators ->
                            "if " <> count <> " >= 0 { let mut _function_count = " <> count <>
                            "; let mut _function_result = " <> seed <> "; while _function_count > 0 { " <>
                            "_function_result = (" <> callback <> ")(_function_result); _function_count -= 1; } " <>
                            "_function_result } else " <> fallback
                        _, _, _ -> fallback
                -- Partial eta expansion: the binding body is a lambda with
                -- fewer parameters than the public arity (class accessors such
                -- as `\\dict -> dict.add`). Emit the body and apply the
                -- remaining public parameters directly instead of building and
                -- calling a closure, which allocated on every call.
                Nothing, Nothing
                  | not isSelfRecursive
                  , prefixArity <- leadingAbsArity expr
                  , prefixArity > 0
                  , prefixArity < Array.length argTypes
                  , Just (Tuple prefixParams body) <- extractAbsParams prefixArity expr ->
                      let
                        prefixTypes = Array.take prefixArity argTypes
                        remainingTypes = Array.drop prefixArity argTypes
                        prefixNames = prefixParams
                        prefixBound = Map.fromFoldable (Array.filter (\(Tuple name _) -> name /= "_")
                          (Array.zip prefixNames prefixTypes))
                        aliases = Array.mapWithIndex (\i name -> if name == "_" then "" else "    let " <> name <> " = a" <> show i <> ";\n") prefixNames
                        pointFreeLetRec = case stripCodegenWrappers body of
                          NeutralExpr (LetRec lrLvl lrBinds lrBody) -> case NonEmptyArray.toArray lrBinds of
                            [ Tuple (Ident lrName) lrVal ] ->
                              let lrSan = sanitizeIdent lrName
                                  lrValTy = inferTypeExpr modNameStr mergedArities globalClassFields prefixBound lrVal
                                  remLen = Array.length remainingTypes
                              in if localVarName lrBody == Just lrSan then
                                   case extractLetRecAbs lrValTy lrVal of
                                     Just lrInfo | Array.length lrInfo.argTypes == remLen
                                       , Set.member lrSan (freeVariables lrVal)
                                       , directSelfCallsOnly lrSan remLen lrInfo.body ->
                                         let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remainingTypes
                                             argExprs = Array.zipWith (\nm ty -> NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident nm)) (Level (-1)))))) argNames remainingTypes
                                             callExpr = if lrInfo.isUncurried then
                                               NeutralExpr (UncurriedApp lrBody argExprs)
                                             else case NonEmptyArray.fromArray argExprs of
                                               Just nea -> NeutralExpr (App lrBody nea)
                                               Nothing -> lrBody
                                             appliedLetRec = NeutralExpr (LetRec lrLvl lrBinds (NeutralExpr (Typed retType callExpr)))
                                             extBound = Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) prefixBound (Array.zip argNames remainingTypes)
                                             moveArgs = Array.mapWithIndex (\i ty -> "    let mut __purust_arg_" <> show i <> ": " <>
                                               codegenExprTypeWithValueEnums valueEnums modNameStr true ty <> " = a" <> show (prefixArity + i) <> ";\n") remainingTypes
                                             bodyCode = codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields extBound Set.empty false appliedLetRec
                                             actualTy = inferTypeExpr modNameStr mergedArities globalClassFields extBound appliedLetRec
                                         in Just (foldMap identity moveArgs <> foldMap identity aliases <> boxUnbox renames valueEnums globalClassFields modNameStr retType actualTy bodyCode)
                                     _ -> Nothing
                                 else Nothing
                            _ -> Nothing
                          _ -> Nothing
                      in case pointFreeLetRec of
                        Just directCode -> directCode
                        Nothing ->
                          let
                            captures = Array.mapWithIndex (\i ty -> "    let __purust_arg_" <> show i <> ": " <>
                              codegenExprTypeWithValueEnums valueEnums modNameStr true ty <> " = a" <> show (prefixArity + i) <> ".clone();\n") remainingTypes
                            bodyCode = codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields prefixBound Set.empty false body
                            bodyBaseTy = if Array.length remainingTypes > 0 then Func remainingTypes retType else retType
                            bodyExpectedTy = shapeFunctionType modNameStr mergedArities globalClassFields prefixBound bodyBaseTy body
                            remainingArgs = Array.mapWithIndex (\i ty -> Tuple ty ("__purust_arg_" <> show i <> ".clone()")) remainingTypes
                            Tuple actualRetTy callCode = buildCallBindingGroupAt renames valueEnums globalClassFields modNameStr remainingArgs bodyExpectedTy bodyCode 0
                          in foldMap identity captures <> foldMap identity aliases <> boxUnbox renames valueEnums globalClassFields modNameStr retType actualRetTy callCode
                Nothing, Nothing -> 
                   let shapeTypeToAST :: ExprType -> NeutralExpr -> ExprType
                       -- Typed applications may retain a flattened public
                       -- signature while emitting a unary partial application.
                       -- Use the same representation inference as codegenExpr_.
                       shapeTypeToAST _ typed@(NeutralExpr (Typed _ _)) =
                         inferTypeExpr modNameStr mergedArities globalClassFields bound typed
                       shapeTypeToAST _ typed@(NeutralExpr (Syn.TypeApp _ _)) =
                         inferTypeExpr modNameStr mergedArities globalClassFields bound typed
                       shapeTypeToAST currentTy (NeutralExpr (Abs params body)) = 
                         let expectedArgs = extractAllArgTypes currentTy
                             arity = NonEmptyArray.length params
                             paramTys = Array.take arity expectedArgs
                             restArgs = Array.drop arity expectedArgs
                             retTy = extractFinalRetType currentTy
                             bodyExpectedTy = if Array.length restArgs > 0 then Func restArgs retTy else retTy
                         in Func paramTys (shapeTypeToAST bodyExpectedTy body)
                       shapeTypeToAST currentTy (NeutralExpr (UncurriedAbs params body)) = 
                         let expectedArgs = extractAllArgTypes currentTy
                             arity = Array.length params
                             paramTys = Array.take arity expectedArgs
                             restArgs = Array.drop arity expectedArgs
                             retTy = extractFinalRetType currentTy
                             bodyExpectedTy = if Array.length restArgs > 0 then Func restArgs retTy else retTy
                         in Func paramTys (shapeTypeToAST bodyExpectedTy body)
                       shapeTypeToAST currentTy _ = currentTy
                       
                       -- Eta expansion needs the binding's parameter types,
                       -- including when only one Typed wrapper remains.
                       fnCode = codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields bound Set.empty false expr
                       fnTy = shapeTypeToAST inferredType expr
                       -- Constructor/global-function wrappers consume fresh
                       -- by-value arguments once. Their closed callee cannot
                       -- capture the synthetic parameters introduced here.
                       argsCodeAndType = Array.mapWithIndex (\i p -> let ty = fromMaybe Any (Array.index argTypes i) in Tuple ty
                         (sanitizeIdent p <> if ownsEtaArgs expr then "" else ".clone()")) deduped
                       
                       Tuple actualRetTy callCode = buildCallBindingGroupAt renames valueEnums globalClassFields modNameStr argsCodeAndType fnTy fnCode 0
                   in boxUnbox renames valueEnums globalClassFields modNameStr retType actualRetTy callCode
            in { paramsCode: pCode, retCode: codegenExprTypeWithValueEnums valueEnums modNameStr true retType, bodyCode: bodyCodeRaw, isFunc: true }
          else 
            let isAbs = case innerExpr of
                  NeutralExpr (Abs _ _) -> true
                  _ -> false
            in if isAbs then
              let
                params = case innerExpr of
                  NeutralExpr (Abs p _) -> p
                  _ -> unsafeCrashWith "impossible"
                paramsArr = map (\(Tuple mbId _) -> case mbId of
                  Just (Ident n) -> n
                  _ -> "_") (NonEmptyArray.toArray params)
                deduped = dedupArgs paramsArr
                mbLoop = if isSelfRecursive then Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [] } else Nothing
                argTys = extractAllArgTypes inferredType
                pCode = String.joinWith ", " $ Array.mapWithIndex (\i pName ->
                  let p = sanitizeIdent pName 
                      pt = fromMaybe Any (Array.index argTys i)
                      ptStr = codegenExprTypeWithValueEnums valueEnums modNameStr false pt
                  in (if p == "_" then "" else "mut ") <> p <> ": " <> ptStr) deduped
                retCode = codegenExprTypeWithValueEnums valueEnums modNameStr true (extractFinalRetType inferredType)
                bound = Map.empty
                body = case innerExpr of
                  NeutralExpr (Abs _ b) -> b
                  _ -> unsafeCrashWith "impossible"
                genResult = genAbs renames valueEnums modNameStr allZeroArity reuseContext mbLoop mergedArities globalClassFields bound Set.empty deduped inferredType body
              in { paramsCode: pCode, retCode: retCode, bodyCode: genResult, isFunc: true }
            else
              let
                bodyCodeRaw = codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields Map.empty Set.empty false expr
                bodyType = inferTypeExpr modNameStr mergedArities globalClassFields Map.empty expr
              in
                { paramsCode: ""
                , retCode: codegenExprTypeWithValueEnums valueEnums modNameStr true inferredType
                , bodyCode: boxUnbox renames valueEnums globalClassFields modNameStr inferredType bodyType bodyCodeRaw
                , isFunc: false
                }
        
        bodyCodeWithLoop = if isSelfRecursive && isFunc then
            "    loop {\n" <>
            "        break " <> bodyCode <> ";\n" <>
            "    }"
          else bodyCode
          
        bodyCodeFinal = if not group.recursive && not isFunc && Set.member ident options.moduleValues
            && not (Set.member identName reuseContext.privateWorkers) then
          ModuleValues.memoizedBody options.threaded identName retCode bodyCodeWithLoop
          else bodyCodeWithLoop
      in case isFunc, Map.lookup identName reuseContext.uncurriedFns of
        false, Just sig ->
          let
            fnCompanionName = identName <> "__purust_fn"
            n = Array.length sig.argTypes
            companionRetStr = codegenExprTypeWithValueEnums valueEnums modNameStr true sig.retType
            fallbackParams = Array.mapWithIndex (\i ty -> "mut _a" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) sig.argTypes
            fallbackBoxedArgs = Array.mapWithIndex (\i ty -> boxUnbox renames valueEnums globalClassFields modNameStr Any ty ("_a" <> show i)) sig.argTypes
            fallbackCompanion =
              "pub fn " <> fnCompanionName <> "(" <> String.joinWith ", " fallbackParams <> ") -> " <> companionRetStr <> " {\n" <>
              "    " <> boxUnbox renames valueEnums globalClassFields modNameStr sig.retType Any ("(" <> identName <> "()).unwrap_func" <> show n <> "()(" <> String.joinWith ", " fallbackBoxedArgs <> ")") <> "\n" <>
              "}\n\n"
          in case extractUncurriedAbs expr of
            Just (Tuple rawParams uBody)
              | Array.length rawParams == n ->
                  let
                    rawNames = map (\(Tuple mbId lvl) -> case mbId of
                      Just (Ident nm) -> sanitizeIdent nm
                      Nothing -> "lvl_" <> show (unwrap lvl)) rawParams
                    deduped = dedupArgs rawNames
                    paramPairs = Array.zip deduped sig.argTypes
                    companionParams = String.joinWith ", " $ map (\(Tuple pName ty) ->
                      (if pName == "_" then "" else "mut ") <> pName <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr true ty) paramPairs
                    uBound = Map.fromFoldable (Array.filter (\(Tuple k _) -> k /= "_") paramPairs)
                    uBodyFinal = case if reuseContext.hasStandardMap then MapIntrinsics.overrideMapUncurriedBinding rawIdentName deduped else Nothing of
                      Just nativeMapBody -> nativeMapBody
                      Nothing ->
                        let uBodyRaw = codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext Nothing mergedArities globalClassFields uBound Set.empty false uBody
                            uBodyTy = inferTypeExpr modNameStr mergedArities globalClassFields uBound uBody
                        in boxUnbox renames valueEnums globalClassFields modNameStr sig.retType uBodyTy uBodyRaw
                    companionFn =
                      "pub fn " <> fnCompanionName <> "(" <> companionParams <> ") -> " <> companionRetStr <> " {\n" <>
                      "    // AST: " <> printAST expr <> "\n" <>
                      uBodyFinal <> "\n" <>
                      "}\n\n"
                    wrapperParams = Array.mapWithIndex (\i _ -> "mut _a" <> show i <> ": crate::UnknownType") sig.argTypes
                    wrapperArgs = Array.mapWithIndex (\i ty -> boxUnbox renames valueEnums globalClassFields modNameStr ty Any ("_a" <> show i)) sig.argTypes
                    wrapperFnTypes = Array.replicate n "crate::UnknownType"
                    wrapperCall = fnCompanionName <> "(" <> String.joinWith ", " wrapperArgs <> ")"
                    wrapperBody =
                      "purust_core::Value::Func" <> show n <> "(purust_core::Func" <> show n <> "::Static(|" <>
                      String.joinWith ", " wrapperParams <> "| -> crate::UnknownType {\n    " <>
                      boxUnbox renames valueEnums globalClassFields modNameStr Any sig.retType wrapperCall <>
                      "\n} as fn(" <> String.joinWith ", " wrapperFnTypes <> ") -> crate::UnknownType))"
                  in
                    companionFn <>
                    "pub fn " <> identName <> "() -> " <> retCode <> " {\n" <>
                    "    " <> wrapperBody <> "\n" <>
                    "}\n\n"
            _ ->
              "pub fn " <> identName <> "()" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
              "    // AST: " <> printAST expr <> "\n" <>
              bodyCodeFinal <> "\n" <>
              "}\n\n" <>
              fallbackCompanion
        _, _ ->
          (if isFunc && Set.member identName reuseContext.privateWorkers then "fn " else "pub fn ") <> identName <> "(" <> paramsCode <> ")" <> (if retCode == "" then "" else " -> " <> retCode) <> " {\n" <>
          "    // AST: " <> printAST expr <> "\n" <>
          bodyCodeFinal <> "\n" <>
          "}\n\n" <>
          -- Keep the executable entry alias while qualifying imported main values.
          (if rawIdentName == "main" then "pub use " <> identName <> " as main;\n\n" else "")
      ) group.bindings
    in { code: code, arities: mergedArities }



getTyPrefix :: forall a. String -> Qualified a -> String
getTyPrefix modNameStr (Qualified mbMod _) = case mbMod of
  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
  Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"


-- A discarded callback argument needs no representation conversion. Its
-- incoming ABI is known at the call boundary even when optimization retained
-- an older parameter annotation on a constant function such as void's mapper.
alignDiscardedCallbackArgs :: ExprType -> ExprType -> NeutralExpr -> NeutralExpr
alignDiscardedCallbackArgs expected actual expr =
  let
    strip (NeutralExpr (Typed _ wrapped)) = strip wrapped
    strip (NeutralExpr (Syn.TypeApp wrapped _)) = strip wrapped
    strip other = other
    inner = strip expr
    align params body = case unwrapType expected, unwrapType actual of
      Func expectedArgs _, Func actualArgs result
        | Array.length expectedArgs == Array.length params
        , Array.length actualArgs == Array.length params ->
            let
              used = freeVariables body
              names = map (\(Tuple mbId level) -> case mbId of
                Just (Ident name) -> sanitizeIdent name
                Nothing -> "lvl_" <> show (unwrap level)) params
              args = Array.mapWithIndex (\i name ->
                if Set.member name used then fromMaybe Any (Array.index actualArgs i)
                else fromMaybe Any (Array.index expectedArgs i)) names
            in if args == actualArgs then expr else NeutralExpr (Typed (Func args result) inner)
      _, _ -> expr
  in case inner of
    NeutralExpr (Abs params body) -> align (NonEmptyArray.toArray params) body
    NeutralExpr (UncurriedAbs params body) -> align params body
    _ -> expr

-- A literal positive power of two divides like a low-bit mask.
literalPowerOfTwoMask :: NeutralExpr -> Maybe Int
literalPowerOfTwoMask expr = case stripCodegenWrappers expr of
  NeutralExpr (Lit (LitInt k)) -> go k 0
  _ -> Nothing
  where
  go n mask
    | n == 1 = Just mask
    | n <= 0 = Nothing
    | n `mod` 2 /= 0 = Nothing
    | otherwise = go (n `div` 2) (mask * 2 + 1)

-- A `Data.Function.Uncurried` FnN type is a boxed function value: one
-- `unwrap_funcN` reaches its native arity instead of one unwrap per argument.
uncurriedFnArity :: Array String -> Array ExprType -> Maybe Int
uncurriedFnArity fqn args = case fqn of
  [ "Data", "Function", "Uncurried", name ]
    | String.indexOf (Pattern "Fn") name == Just 0
    , Array.length args >= 2
    , Array.length args - 1 <= maxNativeFunctionArity -> Just (Array.length args - 1)
  _ -> Nothing

uncurriedFnSignature :: ExprType -> Maybe { argTypes :: Array ExprType, retType :: ExprType }
uncurriedFnSignature ty = case unwrapType ty of
  ADT _ fqn typeArgs
    | Just n <- uncurriedFnArity fqn typeArgs ->
        Just { argTypes: Array.take n typeArgs, retType: fromMaybe Any (Array.last typeArgs) }
  _ -> Nothing

extractUncurriedAbs :: NeutralExpr -> Maybe (Tuple (Array (Tuple (Maybe Ident) Level)) NeutralExpr)
extractUncurriedAbs expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedAbs params body) -> Just (Tuple params body)
  _ -> Nothing

-- Collect the parameter names of a (possibly curried) lambda, with its
-- innermost body. Uncurried binder groups flatten the same way.
flattenLambda :: NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
flattenLambda expr = case stripCodegenWrappers expr of
  NeutralExpr (Abs params inner) -> case flattenLambda inner of
    Just (Tuple names body) -> Just (Tuple (map paramName (NonEmptyArray.toArray params) <> names) body)
    Nothing -> Nothing
  NeutralExpr (UncurriedAbs params inner) -> case flattenLambda inner of
    Just (Tuple names body) -> Just (Tuple (map paramName params <> names) body)
    Nothing -> Nothing
  other -> Just (Tuple [] other)

paramName :: Tuple (Maybe Ident) Level -> String
paramName (Tuple mbId _) = case mbId of
  Just (Ident n) -> sanitizeIdent n
  Nothing -> ""

-- A self-recursive loop under tail-call compilation. `view` records a captured
-- `Array Int` that the body reads by index: the loop is then also generated
-- over a borrowed slice, so the runtime representation is dispatched once per
-- call instead of on every read.
type LoopContext =
  { name :: String
  , params :: Array String
  , view :: Maybe ArrayView
  -- False while rendering a tail-call argument or a let-bound value: those are
  -- evaluated before the jump, so they must not emit `continue`.
  , tco :: Boolean
  -- Rust worker `fn` emitted for a local recursive binding, with its leading
  -- captured arguments. A non-tail self-call then lowers to a direct call
  -- instead of allocating a closure for every element.
  , impl :: Maybe { name :: String, result :: ExprType, paramTypes :: Array ExprType }
  , captures :: Array String
  }

-- The same loop context with the tail-call rewrite disabled. Index reads still
-- see the borrowed array view.
argLoopContext :: Maybe LoopContext -> Maybe LoopContext
argLoopContext = map \loop -> loop { tco = false }

-- `arg` is the Rust parameter holding `&[i64]` (when `boxed == false`) or
-- `&[purust_core::Value]` (when `boxed == true`) for `source`.
type ArrayView = { source :: String, arg :: String, boxed :: Boolean }

-- Direct subexpressions, used by the conservative scans below. Unlisted
-- constructors have no expression children.
exprChildren :: NeutralExpr -> Array NeutralExpr
exprChildren (NeutralExpr expr) = case expr of
  Syn.TypeApp a _ -> [ a ]
  App fn args -> Array.cons fn (NonEmptyArray.toArray args)
  Abs _ body -> [ body ]
  UncurriedApp fn args -> Array.cons fn args
  UncurriedAbs _ body -> [ body ]
  UncurriedEffectApp fn args -> Array.cons fn args
  UncurriedEffectAbs _ body -> [ body ]
  Accessor base _ -> [ base ]
  Update base props -> Array.cons base (map (\(Prop _ v) -> v) props)
  CtorSaturated _ _ _ _ fields -> map (\(Tuple _ v) -> v) fields
  LetRec _ binds body -> Array.cons body (map (\(Tuple _ v) -> v) (NonEmptyArray.toArray binds))
  Let _ _ value body -> [ value, body ]
  EffectBind _ _ value body -> [ value, body ]
  EffectPure value -> [ value ]
  EffectDefer inner -> [ inner ]
  Branch branches def -> Array.snoc (Array.concatMap (\(Pair cond body) -> [ cond, body ]) (NonEmptyArray.toArray branches)) def
  PrimOp op -> case op of
    Op1 _ a -> [ a ]
    Op2 _ a b -> [ a, b ]
  PrimEffect operation -> Array.fromFoldable operation
  Typed _ inner -> [ inner ]
  Lit (LitArray values) -> values
  Lit (LitRecord props) -> map (\(Prop _ v) -> v) props
  _ -> []

-- Identifiers bound anywhere inside an expression. A view is rejected when the
-- loop body could shadow the captured array.
boundNames :: NeutralExpr -> Set.Set String
boundNames expr@(NeutralExpr syn) = ownBinders syn <> foldMap boundNames (exprChildren expr)
  where
  identName (Ident n) = sanitizeIdent n
  binderSet = Set.fromFoldable <<< Array.mapMaybe (\(Tuple mbId _) -> identName <$> mbId)
  ownBinders = case _ of
    Abs params _ -> binderSet (NonEmptyArray.toArray params)
    UncurriedAbs params _ -> binderSet params
    UncurriedEffectAbs params _ -> binderSet params
    Let mbId _ _ _ -> Set.fromFoldable (identName <$> mbId)
    LetRec _ binds _ -> Set.fromFoldable (map (\(Tuple ident _) -> identName ident) (NonEmptyArray.toArray binds))
    EffectBind mbId _ _ _ -> Set.fromFoldable (identName <$> mbId)
    _ -> Set.empty

-- Array operands of direct index reads, in no particular order.
indexReadArrays :: String -> NeutralExpr -> Array NeutralExpr
indexReadArrays currentMod = go
  where
  go expr@(NeutralExpr syn) = own syn <> foldMap go (exprChildren expr)
  own syn = case syn of
    UncurriedApp producer args -> case directCallName currentMod producer, args of
      Just "Data_Array_unsafeIndexImpl", [ xs, _ ] -> [ xs ]
      _, _ -> []
    PrimOp (Op2 OpArrayIndex xs _) -> [ xs ]
    Accessor xs (GetIndex _) -> [ xs ]
    _ -> []

-- A captured array read by index inside a loop. When every index read expects
-- `Array Int`, we emit both `&[i64]` (`_view`) and `&[Value]` (`_bview`) fast
-- paths; for polymorphic or opaque boxed arrays we emit `&[Value]` (`_bview`).
intViewCandidate
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Array String
  -> NeutralExpr
  -> Maybe { source :: String, emitIntView :: Boolean }
intViewCandidate valueEnums currentMod aritiesMap globalClassFields bound capturedArr body =
  Array.findMap tryVar capturedArr
  where
  reads = indexReadArrays currentMod body
  shadowed = boundNames body
  isLocal name e = case stripCodegenWrappers e of
    NeutralExpr (Local (Just (Ident n)) _) -> sanitizeIdent n == name
    _ -> false
  tryVar name =
    if Set.member name shadowed then Nothing
    else
      let matching = Array.filter (isLocal name) reads
      in if Array.null matching then Nothing
      else case Map.lookup name bound of
        Just ty | codegenExprTypeWithValueEnums valueEnums currentMod false ty == "crate::UnknownType" ->
          let allIntReads = Array.all (\r -> unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound r) == Array Int) matching
          in Just { source: name, emitIntView: allIntReads }
        _ -> Nothing

-- The borrowed slice backing a loop's captured array, when an index read
-- targets exactly that variable.
viewSliceOf :: Maybe LoopContext -> NeutralExpr -> Maybe ArrayView
viewSliceOf mbLoop e = case mbLoop >>= _.view, stripCodegenWrappers e of
  Just view, NeutralExpr (Local (Just (Ident name)) _) | sanitizeIdent name == view.source -> Just view
  _, _ -> Nothing

-- Variables only borrowed by an index read: the accessor takes `&self`, so
-- the receiver must not be cloned. Only a plain variable reference qualifies;
-- a computed receiver is a temporary with nothing to keep alive.
borrowedReadVars :: NeutralExpr -> Set.Set String
borrowedReadVars e = case stripCodegenWrappers e of
  NeutralExpr (Local _ _) -> freeVariables e
  _ -> Set.empty

-- Strip the erasure wrappers used to inspect a callee or producer expression.
stripCodegenWrappers :: NeutralExpr -> NeutralExpr
stripCodegenWrappers (NeutralExpr (Typed _ inner)) = stripCodegenWrappers inner
stripCodegenWrappers (NeutralExpr (Syn.TypeApp inner _)) = stripCodegenWrappers inner
stripCodegenWrappers e = e

-- Rust spelling of a direct global call target.
directCallName :: String -> NeutralExpr -> Maybe String
directCallName currentMod e = case stripCodegenWrappers e of
  NeutralExpr (Var q@(Qualified _ (Ident name))) -> Just (getTyPrefix currentMod q <> sanitizeIdent name)
  _ -> Nothing

-- Bounds of a direct rangeImpl application.
rangeApplication :: String -> NeutralExpr -> Maybe (Tuple NeutralExpr NeutralExpr)
rangeApplication currentMod e = case stripCodegenWrappers e of
  NeutralExpr (UncurriedApp producer args)
    | Just "Data_Array_rangeImpl" <- directCallName currentMod producer -> case args of
        [ startArg, endArg ] -> Just (Tuple startArg endArg)
        _ -> Nothing
  _ -> Nothing

-- A known foreign array helper applied to a statically known callback runs as
-- a monomorphic loop. The callback is emitted inside the caller's crate, so
-- neither the per-element dispatch nor the boxed accumulator survives, while
-- the array representation itself stays unchanged. A range producer stays
-- virtual, so a fused pipeline never materializes an intermediate array.
typedTraversalCall :: Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array NeutralExpr -> Array String -> NeutralExpr -> Maybe (Tuple ExprType String)
typedTraversalCall renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive argsArray argsCodeArray fn = case calleeName fn of
  Just callee -> case argsArray of
    [ cbArg, initArg, xsArg ] | callee == "Data_Foldable_foldlArray" -> foldTraversal "foldl" true cbArg initArg xsArg
    [ cbArg, initArg, xsArg ] | callee == "Data_Foldable_foldrArray" -> foldTraversal "foldr" false cbArg initArg xsArg
    [ predArg, xsArg ] | callee == "Data_Array_filterImpl" -> filterTraversal predArg xsArg
    [ predArg, xsArg ] | callee == "Data_Array_anyImpl" -> anyAllTraversal "any" predArg xsArg
    [ predArg, xsArg ] | callee == "Data_Array_allImpl" -> anyAllTraversal "all" predArg xsArg
    [ xsArg, idxArg ] | callee == "Data_Array_unsafeIndexImpl" -> unsafeIndexTraversal xsArg idxArg
    _ -> Nothing
  Nothing -> Nothing
  where
  infer ty = inferTypeExpr currentMod aritiesMap globalClassFields bound ty

  rustTy ty = codegenExprTypeWithValueEnums valueEnums currentMod false ty

  primitiveTy ty = case rustTy ty of
    "i64" -> Just ty
    "f64" -> Just ty
    "bool" -> Just ty
    "char" -> Just ty
    _ -> Nothing

  -- A boxed Value is a valid callback representation too: the generic
  -- callbacks are compiled that way, so a virtual producer can be consumed
  -- without materializing it.
  representableTy ty = isJust (primitiveTy ty) || rustTy ty == "crate::UnknownType"

  stripExpr = stripCodegenWrappers
  calleeName = directCallName currentMod

  arrayElement ty = case unwrapType ty of
    Array el -> Just el
    _ -> Nothing

  -- The element type of an array argument: its own annotation when PBO kept
  -- one, otherwise the declared result of a producer call such as rangeImpl.
  arrayElementFromExpr expr = case arrayElement (infer expr) of
    Just el -> Just el
    Nothing -> case stripExpr expr of
      NeutralExpr (UncurriedApp producer _) -> do
        callee <- calleeName producer
        declared <- Map.lookup callee aritiesMap
        case unwrapType declared of
          ADT _ fqn args ->
            case Array.last fqn of
              Just fnName | String.indexOf (Pattern "Fn") fnName == Just 0 -> case Array.last args of
                Just retTy -> arrayElement retTy
                Nothing -> Nothing
              _ -> Nothing
          _ -> Nothing
      _ -> Nothing

  functionParts ty = case unwrapType ty of
    Func argTys retTy -> Just (Tuple argTys retTy)
    _ -> Nothing

  -- An erased callback signature still matches a concrete instantiation: the
  -- call's well-typedness fixes the element and accumulator types.
  matchesAny left right = left == right || left == Any || right == Any

  -- Emit the callback as a concrete Rust closure. A global native function is
  -- called directly once its declared signature matches the instantiated one;
  -- a capture-free lambda has its body emitted with the parameters bound.
  callableFor argTys retTy arg = case stripExpr arg of
    NeutralExpr (Var q@(Qualified _ (Ident name))) ->
      let fullName = getTyPrefix currentMod q <> sanitizeIdent name
          declared = Map.lookup fullName aritiesMap
          sameRust left right = rustTy left == rustTy right
      in case declared >>= functionParts of
        Just (Tuple declArgs declRet)
          | Array.length declArgs == Array.length argTys
          , Array.all identity (Array.zipWith sameRust declArgs argTys)
          , sameRust declRet retTy
          , Array.all representableTy argTys
          , representableTy retTy ->
              let names = Array.mapWithIndex (\i _ -> "__purust_cb_" <> show i) argTys
                  params = String.joinWith ", " (Array.zipWith (\n ty -> n <> ": " <> rustTy ty) names argTys)
                  callArgs = String.joinWith ", " names
              in Just ("move |" <> params <> "| " <> fullName <> "(" <> callArgs <> ")")
        _ -> Nothing
    NeutralExpr (Abs _ _) -> flattenLambda arg >>= \(Tuple names body) -> inlineLambda (map (\n -> if String.null n then "_" else n) names) body
    NeutralExpr (UncurriedAbs _ _) -> flattenLambda arg >>= \(Tuple names body) -> inlineLambda (map (\n -> if String.null n then "_" else n) names) body
    _ -> Nothing
    where
    inlineLambda names body =
      let bound' = Map.union (Map.fromFoldable (Array.zip names argTys)) bound
      in if Array.length names /= Array.length argTys
           then Nothing
           else if not (Array.all representableTy argTys) || not (representableTy retTy)
             then Nothing
             else
               let bodyVars = freeVariables body
                   paramsSet = Set.fromFoldable names
               in if not (Set.isEmpty (Set.difference bodyVars paramsSet)) then Nothing
                  else
                    let bodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound' alive false body
                        bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields bound' body
                    in if bodyTy /= retTy then Nothing
                       else
                         let converted = boxUnbox renames valueEnums globalClassFields currentMod retTy bodyTy bodyCode
                             paramsCode = String.joinWith ", " (Array.zipWith (\n ty -> n <> ": " <> rustTy ty) names argTys)
                         in Just ("move |" <> paramsCode <> "| " <> converted)

  rangeArgs = rangeApplication currentMod

  -- Split a known associative integer operation so its reduction can use
  -- independent accumulators. The declared signature must be exactly Int.
  associativeFold arg = case stripExpr arg of
    NeutralExpr (Var q@(Qualified _ (Ident name))) ->
      let fullName = getTyPrefix currentMod q <> sanitizeIdent name
      in case Map.lookup fullName aritiesMap >>= functionParts of
        Just (Tuple [ a, b ] ret) | a == Int && b == Int && ret == Int ->
          case fullName of
            "Data_Semiring_intAdd" -> Just "sum"
            "Data_Semiring_intMul" -> Just "product"
            _ -> Nothing
        _ -> Nothing
    -- `\a b -> a + b` (either order, curried or not) is the same reduction.
    NeutralExpr (Abs _ _) ->
      let isLocal name e = case stripExpr e of
            NeutralExpr (Local (Just (Ident n)) _) -> sanitizeIdent n == name
            _ -> false
      in case flattenLambda arg of
        Just (Tuple [ p0, p1 ] body) | not (String.null p0) && not (String.null p1) ->
          let used = freeVariables body
              paramsOnly = Set.fromFoldable [ p0, p1 ]
          in if not (Set.isEmpty (Set.difference used paramsOnly))
               then Nothing
               else case stripExpr body of
                 NeutralExpr (PrimOp (Op2 op a b)) ->
                   let kind = case op of
                         OpIntNum OpAdd -> Just "sum"
                         OpIntNum OpMultiply -> Just "product"
                         _ -> Nothing
                   in if (isLocal p0 a && isLocal p1 b) || (isLocal p1 a && isLocal p0 b) then kind else Nothing
                 _ -> Nothing
        _ -> Nothing
    _ -> Nothing

  uncurriedAppArgs name expr = case stripExpr expr of
    NeutralExpr (UncurriedApp producer args) | Just name' <- calleeName producer, name' == name -> Just args
    _ -> Nothing

  filterApp expr = case uncurriedAppArgs "Data_Array_filterImpl" expr of
    Just [ predArg, innerXs ] -> Just (Tuple predArg innerXs)
    _ -> Nothing

  replicateApp expr = case uncurriedAppArgs "Data_Array_replicateImpl" expr of
    Just [ countArg, valueArg ] -> Just (Tuple countArg valueArg)
    _ -> Nothing

  -- A range producer (possibly filtered) can stay virtual: its bounds are
  -- evaluated in argument order and the consumers below iterate it directly.
  rangePipeline expr = case filterApp expr of
    Just (Tuple predArg innerXs) -> case rangeArgs innerXs of
      Just (Tuple startArg endArg) -> Just { startArg, endArg, pred: Just predArg }
      Nothing -> Nothing
    Nothing -> case rangeArgs expr of
      Just (Tuple startArg endArg) -> Just { startArg, endArg, pred: Nothing }
      Nothing -> Nothing

  argCodeFor later expr = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables later)) false expr

  rangeCodes startArg endArg =
    let startCode = argCodeFor endArg startArg
        endCode = argCodeFor (NeutralExpr (Lit (LitInt 0))) endArg
    in Tuple startCode endCode

  foldTraversal helperName leftToRight cbArg initArg xsArg = do
    accTy <- primitiveTy (infer initArg)
    Tuple cbArgs cbRet <- functionParts (infer cbArg)
    if Array.length cbArgs /= 2 || not (matchesAny cbRet accTy)
      then Nothing
      else do
        let first = fromMaybe Any (Array.index cbArgs 0)
            second = fromMaybe Any (Array.index cbArgs 1)
            initCode = fromMaybe "" (Array.index argsCodeArray 1)

            -- A range producer (optionally filtered) stays virtual.
            rangeFold = case rangePipeline xsArg of
              Just pipeline | leftToRight && matchesAny first accTy && matchesAny second Int -> do
                let Tuple startCode endCode = rangeCodes pipeline.startArg pipeline.endArg
                case associativeFold cbArg, accTy == Int of
                  Just "sum", true -> case pipeline.pred of
                    Just predArg -> do
                      predC <- callableFor [ Int ] Boolean predArg
                      pure (Tuple accTy ("purust_core::typed::sum_filter_range(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ", " <> predC <> ")"))
                    Nothing ->
                      pure (Tuple accTy ("purust_core::typed::sum_range(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ")"))
                  Just "product", true -> case pipeline.pred of
                    Just predArg -> do
                      predC <- callableFor [ Int ] Boolean predArg
                      pure (Tuple accTy ("purust_core::typed::product_filter_range(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ", " <> predC <> ")"))
                    Nothing ->
                      pure (Tuple accTy ("purust_core::typed::product_range(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ")"))
                  _, _ -> do
                    foldC <- callableFor [ accTy, Int ] accTy cbArg
                    case pipeline.pred of
                      Just predArg -> do
                        predC <- callableFor [ Int ] Boolean predArg
                        pure (Tuple accTy ("purust_core::typed::foldl_filter_range::<i64, " <> rustTy accTy <> ", _, _>(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ", " <> predC <> ", " <> foldC <> ")"))
                      Nothing ->
                        pure (Tuple accTy ("purust_core::typed::foldl_range::<i64, " <> rustTy accTy <> ", _>(" <> startCode <> ", " <> endCode <> ", " <> initCode <> ", " <> foldC <> ")"))
              _ -> Nothing

            -- A replicated element folds without materializing the array.
            -- An erased element type keeps the boxed representation, which is
            -- exactly what the generic callback expects.
            replicatedFold = do
              Tuple countArg valueArg <- replicateApp xsArg
              if not (leftToRight && matchesAny first accTy)
                then Nothing
                else do
                  closure <- callableFor [ accTy, second ] accTy cbArg
                  let countCode = argCodeFor valueArg countArg
                      valueCode = argCodeFor (NeutralExpr (Lit (LitInt 0))) valueArg
                  pure (Tuple accTy ("purust_core::typed::foldl_replicate::<" <> rustTy second <> ", " <> rustTy accTy <> ", _>(" <> countCode <> ", " <> valueCode <> ", " <> initCode <> ", " <> closure <> ")"))

            -- A filtered array can also stay virtual: one loop tests the
            -- predicate and folds the retained elements.
            filteredFold = do
              Tuple predArg innerXs <- filterApp xsArg
              if not leftToRight then Nothing else do
                elTy <- arrayElementFromExpr innerXs
                _ <- primitiveTy elTy
                if not (matchesAny first accTy && matchesAny second elTy)
                  then Nothing
                  else do
                    let xsCode = argCodeFor (NeutralExpr (Lit (LitInt 0))) innerXs
                    predC <- callableFor [ elTy ] Boolean predArg
                    -- A known associative integer operation accumulates
                    -- without the per-element callback.
                    if isJust (associativeFold cbArg) && accTy == Int && elTy == Int
                      then do
                        let helper = if associativeFold cbArg == Just "product" then "product_filter_array" else "sum_filter_array"
                        pure (Tuple accTy ("purust_core::typed::" <> helper <> "(" <> xsCode <> ", " <> initCode <> ", " <> predC <> ")"))
                      else do
                        foldC <- callableFor [ accTy, elTy ] accTy cbArg
                        pure (Tuple accTy ("purust_core::typed::foldl_filter::<" <> rustTy elTy <> ", " <> rustTy accTy <> ", _, _>(" <> xsCode <> ", " <> initCode <> ", " <> predC <> ", " <> foldC <> ")"))

            arrayFold = do
              elTy <- arrayElementFromExpr xsArg
              _ <- primitiveTy elTy
              if not ((if leftToRight then matchesAny first accTy && matchesAny second elTy else matchesAny first elTy && matchesAny second accTy))
                then Nothing
                else do
                  let xsCode = fromMaybe "" (Array.index argsCodeArray 2)
                  -- A known associative integer operation accumulates
                  -- without the per-element callback.
                  if leftToRight && isJust (associativeFold cbArg) && accTy == Int && elTy == Int
                    then do
                      let helper = if associativeFold cbArg == Just "product" then "product_array" else "sum_array"
                      pure (Tuple accTy ("purust_core::typed::" <> helper <> "(" <> xsCode <> ", " <> initCode <> ")"))
                    else do
                      let ordered = if leftToRight then [ accTy, elTy ] else [ elTy, accTy ]
                      closure <- callableFor ordered accTy cbArg
                      let call = "purust_core::typed::" <> helperName <> "::<" <> rustTy elTy <> ", " <> rustTy accTy <> ", _>(" <> xsCode <> ", " <> initCode <> ", " <> closure <> ")"
                      pure (Tuple accTy call)
        case rangeFold of
          Just result -> Just result
          Nothing -> case replicatedFold of
            Just result -> Just result
            Nothing -> case filteredFold of
              Just result -> Just result
              Nothing -> arrayFold

  filterTraversal predArg xsArg = case rangePipeline xsArg of
    Just pipeline | isNothing pipeline.pred -> do
      predC <- callableFor [ Int ] Boolean predArg
      let Tuple startCode endCode = rangeCodes pipeline.startArg pipeline.endArg
      pure (Tuple (Array Int) ("purust_core::typed::filter_range::<i64, _>(" <> startCode <> ", " <> endCode <> ", " <> predC <> ")"))
    _ -> case replicateApp xsArg of
      Just (Tuple countArg valueArg) -> do
        -- An erased element type keeps the boxed representation, which is
        -- exactly what the generic predicate expects.
        let elTy = case arrayElementFromExpr xsArg of
              Just el | isJust (primitiveTy el) -> el
              _ -> Any
        closure <- callableFor [ elTy ] Boolean predArg
        let countCode = argCodeFor valueArg countArg
            valueCode = argCodeFor (NeutralExpr (Lit (LitInt 0))) valueArg
        pure (Tuple (Array elTy) ("purust_core::typed::filter_replicate::<" <> rustTy elTy <> ", _>(" <> countCode <> ", " <> valueCode <> ", " <> closure <> ")"))
      _ -> do
        elTy <- arrayElementFromExpr xsArg
        _ <- primitiveTy elTy
        closure <- callableFor [ elTy ] Boolean predArg
        let xsCode = fromMaybe "" (Array.index argsCodeArray 1)
            call = "purust_core::typed::filter::<" <> rustTy elTy <> ", _>(" <> xsCode <> ", " <> closure <> ")"
        pure (Tuple (Array elTy) call)

  -- An `Array Int` read copies the integer instead of the boxed element, and a
  -- loop view reads the borrowed slice directly.
  unsafeIndexTraversal xsArg idxArg = case viewSliceOf mbLoop xsArg of
    Just view -> do
      let idxCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false idxArg
      if not view.boxed then
        pure (Tuple Int (view.arg <> "[(" <> idxCode <> ") as usize]"))
      else if unwrapType (infer xsArg) == Array Int then
        pure (Tuple Int ("match &" <> view.arg <> "[(" <> idxCode <> ") as usize] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int() }"))
      else
        pure (Tuple Any (view.arg <> "[(" <> idxCode <> ") as usize].clone()"))
    Nothing ->
      if unwrapType (infer xsArg) == Array Int
        then do
          -- The accessor borrows the receiver: keep the variable alive without
          -- cloning the buffer reference on every read.
          let xsCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.difference alive (borrowedReadVars xsArg)) false xsArg
              idxCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false idxArg
          pure (Tuple Int ("(" <> xsCode <> ").array_get_int((" <> idxCode <> ") as usize)"))
        else Nothing

  -- Predicate scans over a known array or range stop at the first witness.
  anyAllTraversal helperName predArg xsArg = case rangePipeline xsArg of
    Just pipeline | isNothing pipeline.pred -> do
      predC <- callableFor [ Int ] Boolean predArg
      let Tuple startCode endCode = rangeCodes pipeline.startArg pipeline.endArg
      pure (Tuple Boolean ("purust_core::typed::" <> helperName <> "_range::<i64, _>(" <> startCode <> ", " <> endCode <> ", " <> predC <> ")"))
    _ -> do
      elTy <- arrayElementFromExpr xsArg
      _ <- primitiveTy elTy
      predC <- callableFor [ elTy ] Boolean predArg
      let xsCode = fromMaybe "" (Array.index argsCodeArray 1)
      pure (Tuple Boolean ("purust_core::typed::" <> helperName <> "_array::<" <> rustTy elTy <> ", _>(" <> xsCode <> ", " <> predC <> ")"))

genApp :: Boolean -> Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> ExprType -> NeutralExpr -> Array NeutralExpr -> String
genApp _ renames valueEnums modNameStr allZeroArity reuseContext _ aritiesMap globalClassFields bound alive appTy fn [] =
    -- PBO's nullary case continuations and FFI Fn0 use the same boxed callback
    -- ABI: a dummy Unit argument, with the result boxed independently of it.
    let fnTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound fn
        fnCode = codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false fn
        boxedFn = boxUnbox renames valueEnums globalClassFields modNameStr Any fnTy fnCode
    in boxUnbox renames valueEnums globalClassFields modNameStr appTy Any
      ("(" <> boxedFn <> ").unwrap_func1()(purust_core::Value::Unit)")
genApp isUncurried renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn originalArgs =
    let
        getInner :: NeutralExpr -> NeutralExpr
        getInner (NeutralExpr (Typed _ inner)) = getInner inner
        getInner (NeutralExpr (Syn.TypeApp inner _)) = getInner inner
        getInner e = e

        isSpecialTypedInner :: NeutralExpr -> Boolean
        isSpecialTypedInner (NeutralExpr e) = case e of
          Abs _ _ -> true
          UncurriedAbs _ _ -> true
          UncurriedEffectAbs _ _ -> true
          Lit (LitRecord _) -> true
          Let _ _ _ _ -> true
          LetRec _ _ _ -> true
          PrimUndefined -> true
          Typed _ inner -> isSpecialTypedInner inner
          Syn.TypeApp inner _ -> isSpecialTypedInner inner
          _ -> false

        operandType :: NeutralExpr -> String
        operandType operand = codegenExprTypeWithValueEnums valueEnums modNameStr false
          (inferTypeExpr modNameStr aritiesMap globalClassFields bound operand)

        mbFnName = case getInner fn of
          NeutralExpr (Var (Qualified mbMod (Ident name))) ->
            let prefix = case mbMod of
                  Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                  Nothing -> modNameStr
            in Just (prefix <> "_" <> sanitizeIdent name)
          NeutralExpr (Local (Just (Ident name)) _) -> Just (sanitizeIdent name)
          _ -> Nothing

        -- When a boxed dynamic function (e.g. a polymorphic comparator parameter
        -- of type `Value`) is wrapped in `Typed (Func argTys retTy)` only to be
        -- called immediately with at least `arity` arguments, bypass the
        -- throwaway `FuncN::Shared` adapter and call `unwrap_funcN` directly.
        directDynamicFn = case fn of
          NeutralExpr (Typed _ _) ->
            let unwrapped = getInner fn
                fnTy = unwrapType (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)
            in case unwrapped, fnTy of
              NeutralExpr (Var _), _ -> Nothing
              _, Func argTys _
                | arity <- Array.length argTys
                , arity > 0
                , arity <= maxNativeFunctionArity
                , Array.length originalArgs >= arity
                , not (isSpecialTypedInner unwrapped)
                , operandType unwrapped == "crate::UnknownType" ->
                    Just { inner: unwrapped, arity }
              _, _ -> Nothing
          _ -> Nothing

        calleeDefArgs = case mbLoop, mbFnName of
          Just loop, Just n | n == loop.name && Array.length originalArgs == Array.length loop.params ->
            map (\p -> fromMaybe Any (Map.lookup (sanitizeIdent p) bound)) loop.params
          _, _ -> case getInner fn of
            NeutralExpr (Var (Qualified mbMod (Ident name))) ->
              let modPrefix = case mbMod of
                    Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                    Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
                  fullName = modPrefix <> sanitizeIdent name
                  key = if fullName == "main" then "main" else fullName
              in case Map.lookup key aritiesMap of
                Just defTy | Array.length (extractAllArgTypes defTy) > 0 -> extractAllArgTypes defTy
                _ -> extractAllArgTypes (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)
            _ -> case directDynamicFn of
              Just { arity } -> Array.replicate arity Any
              Nothing -> extractAllArgTypes (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)

        stripRedundantAnyTyped :: NeutralExpr -> NeutralExpr
        stripRedundantAnyTyped expr = case expr of
          NeutralExpr (Typed _ _) ->
            let inner = getInner expr
            in if not (isSpecialTypedInner inner) && operandType inner == "crate::UnknownType"
                 then inner
                 else expr
          _ -> expr

        argsArray = Array.mapWithIndex (\i arg ->
          let expectedTy = fromMaybe Any (Array.index calleeDefArgs i)
              alignClassLiteral expr = case expr of
                NeutralExpr (Typed _ inner) -> alignClassLiteral inner
                NeutralExpr (Lit (LitRecord _)) -> case unwrapType expectedTy of
                  ADT _ fqn _ | Map.member (String.joinWith "_" fqn) globalClassFields -> NeutralExpr (Typed expectedTy expr)
                  _ -> arg
                _ -> arg
              aligned = alignClassLiteral arg
              unwrappedForAny =
                if codegenExprTypeWithValueEnums valueEnums modNameStr false expectedTy == "crate::UnknownType"
                  then stripRedundantAnyTyped aligned
                  else aligned
          in alignDiscardedCallbackArgs expectedTy
            (inferTypeExpr modNameStr aritiesMap globalClassFields bound unwrappedForAny) unwrappedForAny) originalArgs
        buildCall :: ExprType -> String -> Int -> Tuple ExprType String
        buildCall accTy accCode idx = if idx >= Array.length argsCodeArray then Tuple accTy accCode else
            case unwrapType accTy of
              Func argTys retTy ->
                let arity = Array.length argTys
                in if arity > 0 && arity <= maxNativeFunctionArity then
                     let availableArgsCount = Array.length argsCodeArray - idx
                     in if availableArgsCount >= arity then
                          let passedArgs = Array.slice idx (idx + arity) argsCodeArray
                              passedArgsTys = Array.slice idx (idx + arity) argsArray
                              boxedArgs = Array.mapWithIndex (\i argCode -> 
                                  let argExpr = fromMaybe (NeutralExpr (Var (Qualified Nothing (Ident "")))) (Array.index passedArgsTys i)
                                      argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                                      expectedTy = fromMaybe Any (Array.index argTys i)
                                  in boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                                ) passedArgs
                              nextCode = "(" <> accCode <> ")(" <> String.joinWith ", " boxedArgs <> ")"
                          in buildCall retTy nextCode (idx + arity)
                        else
                          let missingCount = arity - availableArgsCount
                              passedArgs = Array.slice idx (Array.length argsCodeArray) argsCodeArray
                              passedArgsTys = Array.slice idx (Array.length argsCodeArray) argsArray
                              boxedPassedArgs = Array.mapWithIndex (\i argCode -> 
                                  let argExpr = fromMaybe (NeutralExpr (Var (Qualified Nothing (Ident "")))) (Array.index passedArgsTys i)
                                      argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                                      expectedTy = fromMaybe Any (Array.index argTys i)
                                  in boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                                ) passedArgs
                              etaArgs = Array.mapWithIndex (\i _ -> "eta_" <> show i) (Array.replicate missingCount unit)
                              evalArgs = Array.mapWithIndex (\i _ -> "eval_arg_" <> show i) passedArgs
                              letArgsCode = Array.mapWithIndex (\i boxedArg -> "        let mut eval_arg_" <> show i <> " = " <> boxedArg <> ";\n") boxedPassedArgs
                              missingEtasTypes = Array.drop availableArgsCount argTys
                              innerArgs = evalArgs <> etaArgs
                              innerCall = "_fn_ptr(" <> String.joinWith ", " innerArgs <> ")"
                              etaArgsDecl = String.joinWith ", " (Array.mapWithIndex (\i eta -> "mut " <> eta <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Array.index missingEtasTypes i))) etaArgs)
                              retTyStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retTy
                              letFnCode = "        let mut _fn_eval = (" <> accCode <> ");\n"
                              clonesCode = "    let mut _fn_ptr = _fn_eval.clone();\n" <> String.joinWith "" (map (\arg -> "    let mut " <> arg <> " = " <> arg <> ".clone();\n") evalArgs)
                              closureCode = "purust_core::Func" <> show missingCount <> "::Shared(std::rc::Rc::new(move |" <> etaArgsDecl <> "| -> " <> retTyStr <> " {\n" <> clonesCode <> "    " <> innerCall <> "\n}))"
                              blockCode = "{\n" <> letFnCode <> String.joinWith "" letArgsCode <> "    " <> closureCode <> "\n}"
                          in Tuple (Func missingEtasTypes retTy) blockCode
                   else
                     let argCode = fromMaybe "" (Array.index argsCodeArray idx)
                         argExpr = fromMaybe (NeutralExpr (Var (Qualified Nothing (Ident "")))) (Array.index argsArray idx)
                         argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                         boxedArg = boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                     in buildCall Any ("(" <> accCode <> ").unwrap_func1()(" <> boxedArg <> ")") (idx + 1)
              ADT _ fqn typeArgs
                | Just fnArity <- uncurriedFnArity fqn typeArgs
                , Array.length argsCodeArray - idx >= fnArity ->
                    -- A Value::FuncN always stores Value parameters and a
                    -- Value result, so every argument is boxed and the call
                    -- yields a boxed value.
                    let passedArgs = Array.slice idx (idx + fnArity) argsCodeArray
                        passedArgsTys = Array.slice idx (idx + fnArity) argsArray
                        boxedArgs = Array.mapWithIndex (\i argCode ->
                            let argExpr = fromMaybe (NeutralExpr (Var (Qualified Nothing (Ident "")))) (Array.index passedArgsTys i)
                                argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                            in boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                          ) passedArgs
                        nextCode = "(" <> accCode <> ").unwrap_func" <> show fnArity <> "()(" <> String.joinWith ", " boxedArgs <> ")"
                    in buildCall Any nextCode (idx + fnArity)
              _
                | isUncurried && idx == 0 && Array.length argsCodeArray > 0 && Array.length argsCodeArray <= maxNativeFunctionArity ->
                    let fnArity = Array.length argsCodeArray
                        boxedArgs = Array.mapWithIndex (\i argCode ->
                            let argExpr = fromMaybe (NeutralExpr (Var (Qualified Nothing (Ident "")))) (Array.index argsArray i)
                                argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                            in boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                          ) argsCodeArray
                        nextCode = "(" <> accCode <> ").unwrap_func" <> show fnArity <> "()(" <> String.joinWith ", " boxedArgs <> ")"
                    in buildCall Any nextCode fnArity
              _ ->
                let argCode = fromMaybe "" (Array.index argsCodeArray idx)
                    argExpr = fromMaybe (NeutralExpr (Var (Qualified Nothing (Ident "")))) (Array.index argsArray idx)
                    argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                    boxedArg = boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                in buildCall Any ("(" <> accCode <> ").unwrap_func1()(" <> boxedArg <> ")") (idx + 1)
        -- TAST retains the record -> native class type of a dictionary
        -- newtype constructor, even when PBO omits its private $Dict binding.
        -- Require the exact qualified class and constructor convention; a
        -- similarly named ordinary function must keep its normal call.
        dictionaryResult =
          let result = applicationResultType 1 (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn)
          in case getInner fn, unwrapType result of
            NeutralExpr (Var qualified@(Qualified _ (Ident name))), ADT _ fqn _
              | Just className <- Array.last fqn
              , name == className <> "$Dict"
              , getTyPrefix modNameStr qualified <> sanitizeIdent className == String.joinWith "_" fqn
              , Map.member (String.joinWith "_" fqn) globalClassFields
              , Array.length argsArray == 1 -> Just result
            _, _ -> Nothing
        argsFree = map freeVariables argsArray
        borrowFn = case directDynamicFn of
          Just { inner } -> isUnconvertedLocal operandType inner
          Nothing -> case unwrapType (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) of
            Func argTys _ ->
              let arity = Array.length argTys
              in arity > 0 && arity <= maxNativeFunctionArity && Array.length argsArray >= arity
                && String.indexOf (Pattern ("purust_core::Func" <> show arity <> "<")) (operandType fn) == Just 0
                && isUnconvertedLocal operandType fn
            _ -> false
        borrowedFnVars = if borrowFn then freeVariables fn else Set.empty
        -- Calling FuncN borrows its receiver. A partial application instead
        -- captures an owned value, so it keeps the normal clone/move path.
        aliveForFn = Set.difference (Set.union alive (Array.foldl Set.union Set.empty argsFree)) borrowedFnVars
        fnCode = case directDynamicFn of
          Just { inner } -> codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForFn false inner
          Nothing -> codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForFn false fn
        -- Arguments of a returned function belong to a subsequent call.
        lookupArity fname = 
          let key = if fname == "main" then "main" else fname
          in case Map.lookup key aritiesMap of
            Just ty -> Array.length (extractAllArgTypes ty)
            Nothing -> 0
            
        argsCodeArray = Array.mapWithIndex (\i arg -> 
            let subsequentArgsFree = Array.drop (i + 1) argsFree
                -- An argument may itself pass or capture the callee. Keep its
                -- owned value alive for the duration of the receiver borrow.
                aliveForArg = Set.union borrowedFnVars (Set.union alive (Array.foldl Set.union Set.empty subsequentArgsFree))
            in codegenExpr_ renames valueEnums modNameStr allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
          ) argsArray
        tcoTemps params = Array.mapWithIndex (\i argCode ->
          let argTy = case Array.index argsArray i of
                Just arg -> inferTypeExpr modNameStr aritiesMap globalClassFields bound arg
                Nothing -> Any
              paramTy = case Array.index params i of
                Just name -> fromMaybe argTy (Map.lookup (sanitizeIdent name) bound)
                Nothing -> argTy
              converted = boxUnbox renames valueEnums globalClassFields modNameStr paramTy argTy argCode
          in "        let _tco_temp_" <> show i <> " = " <> converted <> ";\n"
          ) argsCodeArray
          
        m = Array.length argsArray
        typedCall = typedTraversalCall renames valueEnums modNameStr allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive argsArray argsCodeArray fn
        -- A saturated self-call of the enclosing local worker lowers to the
        -- worker `fn` directly. Tail positions still use the loop jump above;
        -- this covers argument positions, where the bridge closure would
        -- otherwise be allocated once per evaluation.

        directLocalCall = case mbLoop, mbFnName of
          Just loop, Just n | n == loop.name && m == Array.length loop.params && not loop.tco, Just implName <- loop.impl ->
            let
              -- A recursive thunk may be erased at this call site. Its direct
              -- worker still returns the concrete type declared at the binding.
              resultTy = implName.result
              convertArg i =
                let argExpr = fromMaybe (NeutralExpr (Fail "missing argument")) (Array.index argsArray i)
                    argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                    paramTy = fromMaybe argTy (Array.index implName.paramTypes i)
                in boxUnbox renames valueEnums globalClassFields modNameStr paramTy argTy (fromMaybe "" (Array.index argsCodeArray i))
              capturedArgs = map (\c -> c <> ".clone()") loop.captures
              callArgs = capturedArgs <> Array.mapWithIndex (\i _ -> convertArg i) argsCodeArray
            in Just (Tuple resultTy (implName.name <> "(" <> String.joinWith ", " callArgs <> ")"))
          _, _ -> Nothing
        resultCode = case typedCall of
          Just (Tuple actualTy typedCode) -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy typedCode
          Nothing -> case directLocalCall of
            Just (Tuple actualTy directCode) -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy directCode
            Nothing -> plainResult
        plainResult = 
            let isTco = case mbLoop, mbFnName of
                  Just { name: ln, params: lp, tco: true }, Just n -> n == ln && m == Array.length lp
                  _, _ -> false
            in case dictionaryResult, Array.head argsArray, Array.head argsCodeArray of
               Just result, Just argument, Just code ->
                 boxUnbox renames valueEnums globalClassFields modNameStr result
                   (inferTypeExpr modNameStr aritiesMap globalClassFields bound argument) code
               _, _, _ -> if isTco then
                 case mbLoop of
                   Just { params: lp, tco: true } ->
                       let tempsCode = tcoTemps lp
                           assignsCode = Array.mapWithIndex (\i pName -> "        " <> sanitizeIdent pName <> " = _tco_temp_" <> show i <> ";\n") lp
                       in "{\n" <> String.joinWith "" tempsCode <> String.joinWith "" assignsCode <> "        continue;\n    }"
                   _ -> ""
               else case getInner fn of
                 NeutralExpr (Var (Qualified mbMod (Ident name))) -> 
                   let sName = sanitizeIdent name
                   in
                        let modPrefix = case mbMod of
                              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                              Nothing -> String.replaceAll (Pattern ".") (Replacement "_") modNameStr <> "_"
                            fullName = modPrefix <> sName
                        in if fullName == "Data_Eq_eqInt" && m == 2 then
                             "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() == (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Semiring_addInt" && m == 2 then
                             "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() + (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Ring_subInt" && m == 2 then
                             "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() - (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Semiring_mulInt" && m == 2 then
                             "purust_core::mk_int((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() * (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Ord_lessThanInt" && m == 2 then
                             "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() < (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if fullName == "Data_Ord_greaterThanInt" && m == 2 then
                             "purust_core::mk_bool((" <> fromMaybe "" (Array.index argsCodeArray 0) <> ").init_int.unwrap() > (" <> fromMaybe "" (Array.index argsCodeArray 1) <> ").init_int.unwrap())"
                           else if (case mbLoop of
                                 Just { name: ln, params: lp, tco: true } -> fullName == ln && m == Array.length lp
                                 _ -> false) then
                             case mbLoop of
                               Just { params: lp, tco: true } ->
                                     let tempsCode = tcoTemps lp
                                         assignsCode = Array.mapWithIndex (\i pName -> "        " <> sanitizeIdent pName <> " = _tco_temp_" <> show i <> ";\n") lp
                                      in "{\n" <>
                                        String.joinWith "" tempsCode <>
                                        String.joinWith "" assignsCode <>
                                        "        continue;\n" <>
                                        "    }"
                               _ -> ""
                           else if Map.member (if fullName == "main" then "main" else fullName) aritiesMap then
                             -- Top-level function
                             let n = lookupArity fullName
                                 fnTy = fromMaybe Any (Map.lookup (if fullName == "main" then "main" else fullName) aritiesMap)
                                 expectedArgTys = extractAllArgTypes fnTy
                                 boxedArgs = Array.mapWithIndex (\i argCode -> 
                                    let argExpr = fromMaybe (NeutralExpr (Var (Qualified Nothing (Ident "")))) (Array.index argsArray i)
                                        argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                                        expectedTy = fromMaybe Any (Array.index expectedArgTys i)
                                    in boxUnbox renames valueEnums globalClassFields modNameStr expectedTy argTy argCode
                                 ) argsCodeArray
                             in if n > 0 then
                               if m == n then
                                 boxUnbox renames valueEnums globalClassFields modNameStr appTy (extractFinalRetType fnTy) (fullName <> "(" <> String.joinWith ", " boxedArgs <> ")")
                               else if m < n then
                                 let missingCount = n - m
                                     etaArgs = Array.mapWithIndex (\i _ -> "eta_" <> show i) (Array.replicate missingCount unit)
                                     evalArgs = Array.mapWithIndex (\i _ -> "eval_arg_" <> show i) argsCodeArray
                                     letArgsCode = Array.mapWithIndex (\i boxedArg -> "        let mut eval_arg_" <> show i <> " = " <> boxedArg <> ";\n") boxedArgs
                                     
                                     missingEtasTypes = Array.drop m expectedArgTys
                                     retTy = extractFinalRetType fnTy

                                     innerArgs = evalArgs <> etaArgs
                                     innerCall = fullName <> "(" <> String.joinWith ", " innerArgs <> ")"
                                     
                                     etaArgsDecl = String.joinWith ", " (Array.mapWithIndex (\i eta -> "mut " <> eta <> ": " <> codegenExprTypeWithValueEnums valueEnums modNameStr false (fromMaybe Any (Array.index missingEtasTypes i))) etaArgs)
                                     retTyStr = codegenExprTypeWithValueEnums valueEnums modNameStr true retTy
                                     clonesCode = String.joinWith "" (map (\arg -> "    let mut " <> arg <> " = " <> arg <> ".clone();\n") evalArgs)
                                     closureCode = "purust_core::Func" <> show missingCount <> "::Shared(std::rc::Rc::new(move |" <> etaArgsDecl <> "| -> " <> retTyStr <> " {\n" <> clonesCode <> "    " <> innerCall <> "\n}))"
                                     
                                     blockCode = "{\n" <> String.joinWith "" letArgsCode <> "    " <> closureCode <> "\n}"
                                 in boxUnbox renames valueEnums globalClassFields modNameStr appTy (Func missingEtasTypes retTy) blockCode
                               else
                                 let firstNArgs = Array.take n boxedArgs
                                     baseCall = fullName <> "(" <> String.joinWith ", " firstNArgs <> ")"
                                     remainingTy = extractFinalRetType fnTy
                             in case buildCall remainingTy baseCall n of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                             else
                               case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) fnCode 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                           else
                             case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) fnCode 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                 _ -> case directDynamicFn of
                   Just { arity } ->
                     let passedArgs = Array.slice 0 arity argsCodeArray
                         passedArgsTys = Array.slice 0 arity argsArray
                         boxedAnyArgs = Array.mapWithIndex (\i argCode ->
                           let argExpr = fromMaybe (NeutralExpr (Var (Qualified Nothing (Ident "")))) (Array.index passedArgsTys i)
                               argTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                           in boxUnbox renames valueEnums globalClassFields modNameStr Any argTy argCode
                         ) passedArgs
                         directCall = "(" <> fnCode <> ").unwrap_func" <> show arity <> "()(" <> String.joinWith ", " boxedAnyArgs <> ")"
                     in case buildCall Any directCall arity of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                   Nothing ->
                     case buildCall (inferTypeExpr modNameStr aritiesMap globalClassFields bound fn) fnCode 0 of Tuple actualTy callCode -> boxUnbox renames valueEnums globalClassFields modNameStr appTy actualTy callCode
                   
    in resultCode

genAbs :: Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array String -> ExprType -> NeutralExpr -> String
genAbs renames valueEnums = genAbsWithEffect renames false valueEnums

genEffectAbs :: Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array String -> ExprType -> NeutralExpr -> String
genEffectAbs renames valueEnums = genAbsWithEffect renames true valueEnums

genAbsWithEffect :: Map.Map String String -> Boolean -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Array String -> ExprType -> NeutralExpr -> String
genAbsWithEffect renames executeEffect valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive [] _ body =
    -- Empty UncurriedAbs binders still introduce a function. Emitting the body
    -- here eagerly evaluates unselected case branches and duplicates shared
    -- continuations during self-compilation.
    let callbackTy = Func [Unit] Any
    in boxUnbox renames valueEnums globalClassFields currentMod Any callbackTy
      (genAbsWithEffect renames executeEffect valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive ["_"] callbackTy body)
genAbsWithEffect renames executeEffect valueEnums currentMod allZeroArity reuseContext _ aritiesMap globalClassFields bound alive paramsArr fnTy body =
    let
      capturedVars = Set.difference (freeVariables body) (Set.fromFoldable paramsArr)
      expectedArgTys = extractAllArgTypes fnTy
      expectedRetTy = extractFinalRetType fnTy

      newBound = Array.foldr (\(Tuple i p) b -> 
          let pTy = fromMaybe Any (Array.index expectedArgTys i)
          in if p == "_" then b else Map.insert (sanitizeIdent p) pTy b
        ) bound (Array.mapWithIndex Tuple paramsArr)

      arity = Array.length paramsArr
      isFuncN = arity > 0 && arity <= maxNativeFunctionArity && arity == Array.length expectedArgTys
    in if isFuncN then
      let
        bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
        rawCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields newBound capturedVars false body
        
        remainingArgs = Array.drop arity expectedArgTys
        innermostExpectedRetTy = if Array.length remainingArgs > 0 then Func remainingArgs expectedRetTy else expectedRetTy
        boxedBody = boxUnbox renames valueEnums globalClassFields currentMod innermostExpectedRetTy
          (if executeEffect then Any else bodyTy)
          (if executeEffect then "(" <> rawCode <> ").unwrap_func1()(purust_core::Value::Unit)" else rawCode)
        
        argsCodeArr = Array.mapWithIndex (\i _ -> "mut _a" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index expectedArgTys i))) paramsArr
        argsCode = String.joinWith ", " argsCodeArr
        
        processParam (Tuple i p) st =
            if p == "_" then
                { code: st.code <> "    drop(_a" <> show i <> ");\n", bound: st.bound }
            else if Set.member p st.bound then
                { code: st.code <> "    drop(_a" <> show i <> ");\n", bound: st.bound }
            else
                let boundParams = Set.insert p st.bound
                in if Set.member p (freeVariables body) then
                    { code: "    let mut " <> sanitizeIdent p <> " = _a" <> show i <> ";\n" <> st.code, bound: boundParams }
                else
                    { code: st.code <> "    drop(_a" <> show i <> ");\n", bound: boundParams }
        
        letBindingsAndDrops = (Array.foldr processParam { code: "", bound: Set.empty } (Array.mapWithIndex Tuple paramsArr)).code
        
        retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true innermostExpectedRetTy
        
        toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection capturedVars alive))
        outsideClonesCode = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toCloneOutside)
        
        realCapturedVars = Set.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) capturedVars
        
        closureCode = if Set.isEmpty realCapturedVars then
            "purust_core::Func" <> show arity <> "::Static(|" <> argsCode <> "| -> " <> retTyStr <> " {\n" <> letBindingsAndDrops <> "    " <> boxedBody <> "\n} as fn(" <> String.joinWith ", " (map (\(Tuple i _) -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index expectedArgTys i))) (Array.mapWithIndex Tuple paramsArr)) <> ") -> " <> retTyStr <> ")"
          else
            "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsCode <> "| -> " <> retTyStr <> " {\n" <> letBindingsAndDrops <> "    " <> boxedBody <> "\n}))"
            
      in if Array.length toCloneOutside > 0 then
           "{\n" <> outsideClonesCode <> "    " <> closureCode <> "\n}"
         else closureCode
    else
      let
        initialState = { 
          freeVars: freeVariables body, 
          isInnermost: true, 
          code: 
            let bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
                rawCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields newBound capturedVars false body
                remainingArgs = Array.drop (Array.length paramsArr) expectedArgTys
                innermostExpectedRetTy = if Array.length remainingArgs > 0 then Func remainingArgs expectedRetTy else expectedRetTy
            in boxUnbox renames valueEnums globalClassFields currentMod innermostExpectedRetTy
                 (if executeEffect then Any else bodyTy)
                 (if executeEffect then "(" <> rawCode <> ").unwrap_func1()(purust_core::Value::Unit)" else rawCode)
        }
        
        finalState = Array.foldr (\(Tuple i p) st -> 
            let
               pTy = fromMaybe Any (Array.index expectedArgTys i)
               pCode = "mut _a0: " <> codegenExprTypeWithValueEnums valueEnums currentMod false pTy
               remainingArgTys = Array.drop (i + 1) expectedArgTys
               thisRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys expectedRetTy else expectedRetTy
               retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true thisRetTy
               
               neededByInner = st.freeVars
               pIsUsed = Set.member p neededByInner
               
               letBindingAndDrop = 
                   if p == "_" then "    drop(_a0);\n"
                   else if pIsUsed then "    let mut " <> sanitizeIdent p <> " = _a0;\n"
                   else "    drop(_a0);\n"
               thisClosureCaptures = Set.delete p neededByInner
               realThisClosureCaptures = Set.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) thisClosureCaptures
               toClone = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable thisClosureCaptures)
               clonesCode = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toClone)
               
               newCode = if Set.isEmpty realThisClosureCaptures then
                   "purust_core::Func1::Static(|" <> pCode <> "| -> " <> retTyStr <> " {\n" <>
                   clonesCode <> letBindingAndDrop <> "    " <> st.code <> "\n" <>
                   "} as fn(" <> codegenExprTypeWithValueEnums valueEnums currentMod false pTy <> ") -> " <> retTyStr <> ")"
                 else
                   "purust_core::Func1::Shared(std::rc::Rc::new(move |" <> pCode <> "| -> " <> retTyStr <> " {\n" <>
                   clonesCode <> letBindingAndDrop <> "    " <> st.code <> "\n" <>
                   "}))"
            in { freeVars: thisClosureCaptures, isInnermost: false, code: newCode }
        ) initialState (Array.mapWithIndex Tuple paramsArr)
        
        toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection finalState.freeVars alive))
        outsideClonesCode = String.joinWith "" (map (\v -> "let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n    ") toCloneOutside)
        wrappedCode = if Array.length toCloneOutside > 0 then
            "{\n    " <> outsideClonesCode <> finalState.code <> "\n}"
          else finalState.code
      in wrappedCode

-- Native ADT reads borrow their Rc receiver. Representation-changing wrappers
-- and non-locals still need the normal ownership path when evaluating the base.
isBorrowableLocal :: (NeutralExpr -> String) -> NeutralExpr -> Boolean
isBorrowableLocal operandType operand =
  String.indexOf (Pattern "std::rc::Rc<") (operandType operand) == Just 0 && isUnconvertedLocal operandType operand

isUnconvertedLocal :: (NeutralExpr -> String) -> NeutralExpr -> Boolean
isUnconvertedLocal operandType = go
  where
  representation = operandType
  go (NeutralExpr (Local _ _)) = true
  go wrapped@(NeutralExpr (Typed _ inner)) =
    if representation wrapped == representation inner then go inner else false
  go (NeutralExpr (Syn.TypeApp inner _)) = go inner
  go _ = false

-- Reuse only a native local projected by the constructor being rebuilt, after
-- its last use. Non-local bases and representation conversions keep allocating.
consumedConstructorSource :: (NeutralExpr -> String) -> String -> String -> Set String -> Array NeutralExpr -> Maybe String
consumedConstructorSource operandType resultType ctorName alive fields =
  Array.head (Array.mapMaybe source fields)
  where
  source (NeutralExpr (Typed _ inner)) = source inner
  source (NeutralExpr (Syn.TypeApp inner _)) = source inner
  source (NeutralExpr (Accessor base (GetCtorField _ _ _ (Ident projectedCtor) _ _)))
    | projectedCtor == ctorName
    , operandType base == resultType
    , isBorrowableLocal operandType base =
        Array.head (Array.filter (\name -> not (Set.member name alive))
          (Array.fromFoldable (freeVariables base)))
  source _ = Nothing

ownedFieldSources :: ValueEnums -> String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set String -> Array NeutralExpr -> Array OwnedFields
ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound alive =
  fieldSources operandType localName (\key -> map extractAllArgTypes (Map.lookup key aritiesMap)) sanitizeIdent currentMod alive
  where
  operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
  localName operand = if isBorrowableLocal operandType operand
    then Array.head (Array.fromFoldable (freeVariables operand)) else Nothing

rewriteOwnedFields :: ValueEnums -> String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> OwnedFields -> NeutralExpr -> Maybe NeutralExpr
rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound = rewriteFields operandType localName
  where
  operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
  localName operand = if isBorrowableLocal operandType operand
    then Array.head (Array.fromFoldable (freeVariables operand)) else Nothing

bindOwnedFields :: OwnedFields -> Map.Map String ExprType -> Map.Map String ExprType
bindOwnedFields fields bound = Array.foldl (\acc (Tuple name ty) -> Map.insert name ty acc)
  bound (Array.zip fields.names fields.types)

ownedFieldsPattern :: OwnedFields -> String
ownedFieldsPattern fields = fields.constructor <> "(" <> String.joinWith ", " (map ("mut " <> _) fields.names) <> ")"

copyScalarType :: ValueEnums -> String -> ExprType -> Boolean
copyScalarType enums current ty = case unwrapType ty of
  Int -> true
  Number -> true
  Boolean -> true
  Char -> true
  ADT _ fqn _ -> case Array.last fqn of
    Just name -> isValueEnum enums (if Array.length fqn < 2 then current else String.joinWith "_" (Array.dropEnd 1 fqn)) name
    Nothing -> false
  _ -> false

-- Syntax proves that the value has no payload or deferred computation. Native
-- representation checks exclude value enums and wrappers requiring conversion.
nullaryValue :: ValueEnums -> String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> NeutralExpr -> Maybe { key :: String, ty :: ExprType }
nullaryValue valueEnums currentMod aritiesMap globalClassFields bound expr = do
  key <- identify expr
  pure { key, ty: inferTypeExpr currentMod aritiesMap globalClassFields bound expr }
  where
  representation value = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
  identify wrapped@(NeutralExpr (Typed _ inner))
    | representation wrapped == representation inner = identify inner
  identify (NeutralExpr (Syn.TypeApp inner _)) = identify inner
  identify value@(NeutralExpr (CtorSaturated _ _ _ (Ident ctor) fields))
    | Array.null fields
    , native <- representation value
    , String.indexOf (Pattern "std::rc::Rc<") native == Just 0 = Just (native <> "::" <> ctor)
  identify value@(NeutralExpr (CtorDef _ _ (Ident ctor) fields))
    | Array.null fields
    , native <- representation value
    , String.indexOf (Pattern "std::rc::Rc<") native == Just 0 = Just (native <> "::" <> ctor)
  identify _ = Nothing

-- Only a positive tag test on a borrowed native local establishes this fact.
-- Matching a nullary expression in the body also proves the payload is empty.
reuseTestedNullaries :: ValueEnums -> String -> Map String ExprType -> Map String (Array (Tuple String ExprType)) -> Map String ExprType -> NeutralExpr -> NeutralExpr -> NeutralExpr
reuseTestedNullaries valueEnums currentMod aritiesMap globalClassFields bound cond body =
  case tested cond of
    Just { key, value } -> reuseNullaries
      (nullaryValue valueEnums currentMod aritiesMap globalClassFields bound)
      representation key value body
    Nothing -> body
  where
  representation value = codegenExprTypeWithValueEnums valueEnums currentMod false
    (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
  tested wrapped@(NeutralExpr (Typed _ inner))
    | representation wrapped == representation inner = tested inner
  tested (NeutralExpr (Syn.TypeApp inner _)) = tested inner
  tested (NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident ctor))) value)))
    | isBorrowableLocal representation value = Just { key: representation value <> "::" <> ctor, value }
  tested _ = Nothing

-- A scope returns its body. Keep the surrounding TAST result type on that
-- return path when optimization leaves an obsolete annotation inside it;
-- annotating its bound values would instead change their independent types.
annotateScopedResult :: ExprType -> NeutralExpr -> NeutralExpr
annotateScopedResult ty expr@(NeutralExpr syn) = case syn of
  Let ident level value body -> NeutralExpr (Let ident level value (annotateScopedResult ty body))
  LetRec level bindings body -> NeutralExpr (LetRec level bindings (annotateScopedResult ty body))
  Typed _ inner -> annotateScopedResult ty inner
  Syn.TypeApp inner argument -> NeutralExpr (Syn.TypeApp (annotateScopedResult ty inner) argument)
  _ -> NeutralExpr (Typed ty expr)

codegenExpr_ :: Map.Map String String -> ValueEnums -> String -> Set.Set String -> ReuseContext -> Maybe LoopContext -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> Set.Set String -> Boolean -> NeutralExpr -> String
codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr@(NeutralExpr syn) =
  let
    borrowedRecordScalar :: ExprType -> NeutralExpr -> Maybe String
    borrowedRecordScalar expected value = do
      projection <- recordProjection
        (inferTypeExpr currentMod aritiesMap globalClassFields bound)
        (codegenExprTypeWithValueEnums valueEnums currentMod false)
        expected value
      -- These labels do not have runtime getters in codegenPrelude.
      if Array.any (\field -> Array.elem field [ "", "unwrap", "clone", "as_ref", "tag", "vals", "call" ]) projection.fields
        then Nothing
        else do
          name <- localName projection.root
          method <- case expected of
            Int -> Just "unwrap_int"
            Number -> Just "unwrap_number"
            Boolean -> Just "unwrap_bool"
            Char -> Just "unwrap_char"
            _ -> Nothing
          let path = "(&" <> name <> ")" <> Array.foldMap
                (\field -> ".__purust_borrow_" <> fieldBase renames field <> "()") projection.fields
          pure ("/* purust record: borrowed scalar */(" <> path <> ")." <> method <> "()")
      where
      localName (NeutralExpr (Typed _ inner)) = localName inner
      localName (NeutralExpr (Syn.TypeApp inner _)) = localName inner
      localName (NeutralExpr (Local mbId lvl)) = Just case mbId of
        Just (Ident name) -> sanitizeIdent name
        Nothing -> "lvl_" <> show (unwrap lvl)
      localName _ = Nothing

    scalarOperand expected value actual raw = fromMaybe
      (boxUnbox renames valueEnums globalClassFields currentMod expected actual raw)
      (borrowedRecordScalar expected value)
  in
    if isEffectNode expr && not inEffectBlock then
      let
        freeVars = freeVariables expr
        toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection freeVars alive))
        outsideClonesCode = String.joinWith "" (map (\v -> "let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n    ") toCloneOutside)
        toCloneInside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable freeVars)
        insideClonesCode = "// FREEVARS: " <> String.joinWith ", " (Array.fromFoldable freeVars) <> "\n" <> String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toCloneInside)
        bodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound freeVars true expr
      in
        if Array.length toCloneInside == 0 then
          "{\n    " <> outsideClonesCode <> "purust_core::Value::Func1(purust_core::Func1::Static(|mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
          "        " <> bodyCode <> "\n" <>
          "    } as fn(crate::UnknownType) -> crate::UnknownType))\n}"
        else if Array.length toCloneOutside > 0 then
          "{\n    " <> outsideClonesCode <> "purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
          insideClonesCode <> "        " <> bodyCode <> "\n" <>
          "    })))\n}"
        else
          "{\n    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
          insideClonesCode <> "        " <> bodyCode <> "\n" <>
          "    })))\n}"
    else case syn of
  Syn.TypeApp a _ ->
    codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock a

  Typed ty innerRaw -> 
    let 
      stripTyped :: NeutralExpr -> NeutralExpr
      stripTyped (NeutralExpr (Typed _ i)) = stripTyped i
      stripTyped (NeutralExpr (Syn.TypeApp i _)) = stripTyped i
      stripTyped other = other
      inner = stripTyped innerRaw
      -- An erased annotation can still surround a real abstraction. Keep its
      -- inferred function shape instead of extracting zero parameters from Any.
      effectiveTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
    in if continuesLoop currentMod mbLoop inner then
      codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
    else case inner of
      NeutralExpr PrimUndefined | unwrapType ty == Unit -> "()"
      NeutralExpr (Let _ _ _ _) | unwrapType ty /= Any ->
        codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock (annotateScopedResult ty inner)
      NeutralExpr (LetRec _ _ _) | unwrapType ty /= Any ->
        codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock (annotateScopedResult ty inner)
      NeutralExpr (Abs params body) ->
        let
          argTys = extractAllArgTypes effectiveTy
          n = Array.length argTys
          Tuple paramsArr innerBody = case extractAbsParams n innerRaw of
            Just (Tuple p b) -> Tuple p b
            Nothing -> 
              -- Fallback if we couldn't extract all expected params
              let
                p1 = map (\(Tuple mbId lvl) -> case mbId of
                           Just (Ident name) -> sanitizeIdent name
                           Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
                -- Two shapes have fewer binders than the type has arguments:
                -- a curried lambda whose body computes a function (binders own
                -- the leading arguments) and a data lambda whose implicit
                -- leading class dictionaries were dropped (binders own the
                -- trailing value types, the pattern must match the value).
                -- Only the latter shifts: its body patterns on the binder and
                -- is not itself a function.
                stripTy (NeutralExpr (Typed _ e)) = stripTy e
                stripTy (NeutralExpr (Syn.TypeApp e _)) = stripTy e
                stripTy e = e
                bodyIsBranch = case stripTy body of
                  NeutralExpr (Branch _ _) -> true
                  _ -> false
                tentativeBound = Array.foldl (\b (Tuple i name) -> if name == "_" then b else Map.insert name (fromMaybe Any (Array.index argTys i)) b) bound (Array.mapWithIndex Tuple p1)
                tentativeBodyTy = inferTypeExpr currentMod aritiesMap globalClassFields tentativeBound body
                bodyReturnsFunction = case unwrapType tentativeBodyTy of
                  Func _ _ -> true
                  _ -> false
                isClassDictTy candidateTy = case unwrapType candidateTy of
                  CoreFn.ADT _ fqn _ ->
                    let
                      dictMod = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                      dictName = sanitizeIdent (fromMaybe "" (Array.last fqn))
                    in case Map.lookup (dictMod <> "_" <> dictName) globalClassFields of
                         Just _ -> true
                         _ -> false
                  _ -> false
                leadingDicts = Array.length (Array.takeWhile isClassDictTy argTys)
                implicitParams =
                  if bodyIsBranch && not bodyReturnsFunction && leadingDicts > 0 && not (Array.null p1) && Array.length p1 == Array.length argTys - leadingDicts
                    then Array.replicate leadingDicts "_"
                    else []
              in Tuple (implicitParams <> p1) body
              
          actualTy = 
                let retTy = extractFinalRetType effectiveTy
                    filledArgTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index argTys i)) paramsArr
                    remainingArgTys = Array.drop (Array.length paramsArr) argTys
                    finalRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys retTy else retTy
                in Func filledArgTys finalRetTy
        in "/* Typed Abs */" <> boxUnbox renames valueEnums globalClassFields currentMod effectiveTy actualTy (genAbs renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy innerBody)
      NeutralExpr (UncurriedAbs params body) ->
        let
          paramsArr = map (\(Tuple mbId lvl) -> case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)) params
          actualTy = 
            let argTys = extractAllArgTypes effectiveTy
                retTy = extractFinalRetType effectiveTy
                filledArgTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index argTys i)) paramsArr
                remainingArgTys = Array.drop (Array.length paramsArr) argTys
                finalRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys retTy else retTy
            in Func filledArgTys finalRetTy
        in "/* Typed UncurriedAbs */" <> boxUnbox renames valueEnums globalClassFields currentMod effectiveTy actualTy (genAbs renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy body)
      NeutralExpr (UncurriedEffectAbs params body) ->
        let
          paramsArr = map (\(Tuple mbId lvl) -> case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)) params
          actualTy = 
            let argTys = extractAllArgTypes effectiveTy
                retTy = extractFinalRetType effectiveTy
                filledArgTys = Array.mapWithIndex (\i _ -> fromMaybe Any (Array.index argTys i)) paramsArr
                remainingArgTys = Array.drop (Array.length paramsArr) argTys
                finalRetTy = if Array.length remainingArgTys > 0 then Func remainingArgTys retTy else retTy
            in Func filledArgTys finalRetTy
        in "/* Typed UncurriedEffectAbs */" <> boxUnbox renames valueEnums globalClassFields currentMod effectiveTy actualTy (genEffectAbs renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr actualTy body)
      NeutralExpr (Lit (LitRecord props)) ->
        case unwrapType ty of
          Unit | Array.null props -> "()"
          ADT _ fqnParts _
            | Array.length fqnParts >= 2
            , codegenExprTypeWithValueEnums valueEnums currentMod false ty /= "crate::UnknownType" ->
            let
              className = sanitizeIdent (fromMaybe "Unknown" (Array.last fqnParts))
              modName = String.joinWith "_" (Array.dropEnd 1 fqnParts)
              structName = if modName == currentMod then "crate::" <> className else "Purs_" <> modName <> "::" <> className
              propsArr = Array.fromFoldable props
              propsCode = Array.mapWithIndex (\i (Prop p val) ->
                let subsequentProps = Array.drop (i + 1) propsArr
                    aliveForProp = Set.union alive (Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty subsequentProps)
                    valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForProp false val
                    valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                    expectedTy = let findFieldTy k (ADT _ fqn _) =
                                       let modStr = String.joinWith "_" (Array.dropEnd 1 fqn)
                                           nameStr = fromMaybe "" (Array.last fqn)
                                           mbDecl = Map.lookup (modStr <> "_" <> nameStr) globalClassFields
                                       in case mbDecl of
                                            Just classFields -> case Array.find (\(Tuple fn _) -> fn == k) classFields of
                                              Just (Tuple _ t) -> t
                                              Nothing -> valTy
                                            Nothing -> valTy
                                     findFieldTy _ _ = valTy
                                 in findFieldTy p (unwrapType ty)
                 in recordFieldIdent renames p <> ": " <> boxUnbox renames valueEnums globalClassFields currentMod expectedTy valTy valCode
              ) propsArr
              fields = String.joinWith ", " propsCode
              -- `Foreign.Object` is a native map rather than a record shape, so
              -- a record literal coerced into it (`fromHomogeneous`) is built
              -- field by field.
              entriesCode = Array.mapWithIndex (\i (Prop p val) ->
                let subsequentProps = Array.drop (i + 1) propsArr
                    aliveForProp = Set.union alive (Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) Set.empty subsequentProps)
                    valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForProp false val
                    valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                    boxed = boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
                 in "(String::from(" <> show p <> "), " <> boxed <> ")"
              ) propsArr
            in if modName == "Foreign_Object" && className == "Object"
               then "std::rc::Rc::new(purust_core::SharedRecord::from_entries(vec![" <> String.joinWith ", " entriesCode <> "]))"
               else "std::rc::Rc::new(" <> structName <> " { " <> fields <> " })"
          _ ->
            let innerCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
                innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inner
            in "/* Typed " <> codegenExprTypeWithValueEnums valueEnums currentMod true ty <> " <- " <> codegenExprTypeWithValueEnums valueEnums currentMod true innerTy <> " : " <> printAST inner <> " */" <> boxUnbox renames valueEnums globalClassFields currentMod ty innerTy innerCode
      _ ->
        let innerCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
            innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inner
            fixedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (Typed ty inner))
        in fromMaybe
          ("/* Typed " <> codegenExprTypeWithValueEnums valueEnums currentMod true ty <> " <- " <> codegenExprTypeWithValueEnums valueEnums currentMod true innerTy <> " : " <> printAST inner <> " */" <> boxUnbox renames valueEnums globalClassFields currentMod fixedTy innerTy innerCode)
          (borrowedRecordScalar fixedTy expr)

  App fn args -> 
    let appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
        candidates = ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound alive (NonEmptyArray.toArray args)
        transfer fields = do
          rewritten <- rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound fields expr
          -- Calls move whole nodes only when every field is used. This avoids
          -- cloning unused payloads on the shared path.
          if Array.all (\name -> Set.member name (freeVariables rewritten)) fields.names
            then Just { fields, rewritten } else Nothing
    in case Array.head (Array.mapMaybe transfer candidates) of
      Just { fields, rewritten } ->
        let movedBound = bindOwnedFields fields bound
            fallback = "{ let " <> ownedFieldsPattern fields <> " = std::rc::Rc::unwrap_or_clone(" <> fields.source <> ") else { unreachable!() }; " <>
              codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields movedBound alive inEffectBlock rewritten <> " }"
            directName (NeutralExpr (Typed _ inner)) = directName inner
            directName (NeutralExpr (Syn.TypeApp inner _)) = directName inner
            directName (NeutralExpr (Var qualified@(Qualified _ (Ident name)))) = Just (Tuple qualified (getTyPrefix currentMod qualified <> sanitizeIdent name))
            directName _ = Nothing
            workerWithArgs movedArgs = do
              Tuple (Qualified mbMod (Ident name)) fullName <- directName fn
              fnType <- Map.lookup fullName aritiesMap
              if not (Set.member fullName reuseContext.workers)
                || Array.length (extractAllArgTypes fnType) /= Array.length movedArgs
                || codegenExprTypeWithValueEnums valueEnums currentMod false appTy /= "std::rc::Rc<" <> fields.nativeType <> ">"
                then Nothing else
                  let worker = NeutralExpr (Var (Qualified mbMod (Ident (sanitizeIdent name <> "__purust_reuse"))))
                      cell = NeutralExpr (Local (Just (Ident fields.source)) (Level (-1)))
                  in Just (genApp false renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields movedBound alive appTy worker (Array.snoc movedArgs cell))
            workerCall = case rewritten of
              NeutralExpr (App _ movedArgs) -> workerWithArgs (NonEmptyArray.toArray movedArgs)
              _ -> Nothing
            typeRepresentation = codegenExprTypeWithValueEnums valueEnums currentMod false
            representation value = typeRepresentation
              (inferTypeExpr currentMod aritiesMap globalClassFields movedBound value)
            closedCall value = case stripCall value of
              NeutralExpr (App head callArgs) -> case directName head of
                Just (Tuple _ name) -> case Map.lookup name aritiesMap of
                  Just ty -> Set.member name reuseContext.closedCalls
                    && Array.length (extractAllArgTypes ty) == NonEmptyArray.length callArgs
                    && Array.all identity (Array.zipWith (\expected actual ->
                        typeRepresentation expected == representation actual)
                      (extractAllArgTypes ty) (NonEmptyArray.toArray callArgs))
                    && typeRepresentation (extractFinalRetType ty) == representation value
                  Nothing -> false
                Nothing -> false
              _ -> false
            stripCall value@(NeutralExpr syntax) = case syntax of
              Typed _ inner | representation value == representation inner -> stripCall inner
              Syn.TypeApp inner _ | representation value == representation inner -> stripCall inner
              _ -> value
            childPlan = do
              Tuple _ fullName <- directName fn
              cases <- Map.lookup fullName reuseContext.childCases
              guard (Set.member ("std::rc::Rc<" <> fields.nativeType <> ">") reuseContext.plainTrees)
              movedArgs <- case rewritten of
                NeutralExpr (App _ xs) -> Just (NonEmptyArray.toArray xs)
                _ -> Nothing
              Array.head (Array.mapMaybe (\branch -> do
                let qualified@(Qualified _ (Ident ctor)) = branch.constructor
                    ProperName typeName = branch.typeName
                helper <- Map.lookup (getTyPrefix currentMod qualified <> sanitizeIdent ctor) reuseContext.constructors
                guard (ctor == fields.constructorName && helper.typeName == typeName
                  && typeRepresentation helper.resultType == "std::rc::Rc<" <> fields.nativeType <> ">")
                update <- childUpdate typeRepresentation representation closedCall
                  (copyScalarType valueEnums currentMod) branch fields movedArgs
                guards <- traverse (\condition -> do
                  original <- Array.index (NonEmptyArray.toArray args) condition.parameter
                  let test = NeutralExpr (PrimOp (Op1 (OpIsTag condition.constructor) original))
                      code = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing
                        aritiesMap globalClassFields bound (Set.insert fields.source alive) false test
                  pure (if condition.matches then "(" <> code <> ")" else "!(" <> code <> ")")) branch.guards
                pure { update, guards }) cases)
            postChildPlan = do
              Tuple _ fullName <- directName fn
              post <- Map.lookup fullName reuseContext.postChildCases
              guard (Set.member ("std::rc::Rc<" <> fields.nativeType <> ">") reuseContext.plainTrees)
              movedArgs <- case rewritten of
                NeutralExpr (App _ xs) -> Just (NonEmptyArray.toArray xs)
                _ -> Nothing
              let qualified@(Qualified _ (Ident ctor)) = post.branch.constructor
                  ProperName typeName = post.branch.typeName
              helper <- Map.lookup (getTyPrefix currentMod qualified <> sanitizeIdent ctor) reuseContext.constructors
              guard (ctor == fields.constructorName && helper.typeName == typeName
                && typeRepresentation helper.resultType == "std::rc::Rc<" <> fields.nativeType <> ">")
              update <- childUpdate typeRepresentation representation closedCall
                (copyScalarType valueEnums currentMod) post.branch fields movedArgs
              -- The predicate and fallback both receive the computed child.
              -- Rebuild the argument permutation from fields, never from the
              -- original call expression, which would execute recursion twice.
              argumentFields <- traverse (\i -> Array.findIndex (_ == i) post.branch.fieldParams)
                (Array.mapWithIndex (\i _ -> i) movedArgs)
              computedArgs <- traverse (\i -> do
                name <- Array.index fields.names i
                ty <- Array.index fields.types i
                pure (NeutralExpr (Typed ty (NeutralExpr (Local (Just (Ident name)) (Level (-1))))))) argumentFields
              afterCall <- workerWithArgs computedArgs
              pure { update, name: post.name, permutation: post.permutation, argumentFields, afterCall }
            reuseCall call = "{ let mut " <> fields.source <> " = " <> fields.source <> "; " <>
              "let _taken = std::rc::Rc::get_mut(&mut " <> fields.source <> ").and_then(|node| node.__purust_take()); " <>
              "match _taken { std::option::Option::Some(" <> ownedFieldsPattern fields <> ") => " <> call <> ", " <>
              "std::option::Option::None => " <> fallback <> ", _ => unreachable!() } }"
        in case workerCall of
          Nothing -> fallback
          Just call ->
            let normal = reuseCall call
                postNormal = case postChildPlan of
                  Nothing -> normal
                  Just post ->
                    let replacement = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing
                          aritiesMap globalClassFields movedBound alive false post.update.replacement
                        reference i = "_purust_post_field_" <> show i
                        references = Array.mapWithIndex (\i _ -> reference i) fields.names
                        pattern = fields.constructor <> "(" <> String.joinWith ", " references <> ")"
                        copiedScalars = String.joinWith " " (Array.mapMaybe (\(Tuple i ty) ->
                          if copyScalarType valueEnums currentMod ty then
                            map (\name -> "let mut " <> name <> " = (*" <> reference i <> ").clone();") (Array.index fields.names i)
                          else Nothing) (Array.mapWithIndex Tuple fields.types))
                        childName = fromMaybe "_purust_post_child" (Array.index fields.names post.update.index)
                        predicate = post.name <> "(" <> String.joinWith ", " (map reference post.argumentFields) <> ")"
                        permutation = case post.permutation of
                          Just name -> " else if " <> name <> "(_purust_post_slot) { " <> fields.source <> " }"
                          Nothing -> ""
                    in "{ /* purust child call: post-call fields */ let mut " <> fields.source <> " = " <> fields.source <> "; " <>
                      "if let std::option::Option::Some(_purust_post_slot) = std::rc::Rc::get_mut(&mut " <> fields.source <> ") { " <>
                      "let " <> pattern <> " = _purust_post_slot else { unreachable!() }; " <> copiedScalars <> " " <>
                      "let mut " <> childName <> " = std::mem::replace(" <> reference post.update.index <> ", (*" <> reference post.update.sibling <> ").clone()); " <>
                      "let _purust_post_child = " <> replacement <> "; *" <> reference post.update.index <> " = _purust_post_child; " <>
                      "if " <> predicate <> " { " <> fields.source <> " }" <> permutation <> " else { " <>
                      "let std::option::Option::Some(" <> ownedFieldsPattern fields <> ") = _purust_post_slot.__purust_take() else { unreachable!() }; " <>
                      post.afterCall <> " } } else " <> normal <> " }"
            in case childPlan of
              Nothing -> postNormal
              Just { update, guards } ->
                let replacement = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing
                      aritiesMap globalClassFields movedBound alive false update.replacement
                    reference i = "_purust_child_field_" <> show i
                    references = Array.mapWithIndex (\i _ -> reference i) fields.names
                    pattern = fields.constructor <> "(" <> String.joinWith ", " references <> ")"
                    copiedScalars = String.joinWith " " (Array.mapMaybe (\(Tuple i ty) ->
                      if copyScalarType valueEnums currentMod ty then
                        map (\name -> "let mut " <> name <> " = (*" <> reference i <> ").clone();") (Array.index fields.names i)
                      else Nothing) (Array.mapWithIndex Tuple fields.types))
                    childName = fromMaybe "_purust_owned_child" (Array.index fields.names update.index)
                    fast = "{ /* purust child call: retained fields */ let mut " <> fields.source <> " = " <> fields.source <> "; " <>
                      "if let std::option::Option::Some(_purust_child_slot) = std::rc::Rc::get_mut(&mut " <> fields.source <> ") { " <>
                      "let " <> pattern <> " = _purust_child_slot else { unreachable!() }; " <> copiedScalars <> " " <>
                      "let mut " <> childName <> " = std::mem::replace(" <> reference update.index <> ", (*" <> reference update.sibling <> ").clone()); " <>
                      "let _purust_new_child = " <> replacement <> "; *" <> reference update.index <> " = _purust_new_child; " <>
                      fields.source <> " } else " <> normal <> " }"
                in if Array.null guards then fast else
                  "if " <> String.joinWith " && " guards <> " { " <> fast <> " } else { " <> postNormal <> " }"
      Nothing ->
        let argsArr = NonEmptyArray.toArray args
        in case tailRecEffectCall currentMod fn argsArr of
          Just trCall ->
            emitTailRecEffect renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive inEffectBlock trCall.callback trCall.seed
          Nothing -> case tailRecPureCall currentMod fn argsArr of
            Just trPure | isJust (extractTailRecCallback currentMod aritiesMap globalClassFields bound trPure.callback) ->
              emitTailRecPure renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy trPure
            _ -> case directCallName currentMod fn, argsArr of
              Just "Control_Monad_ST_Internal_run", [ action ] | executesInEffectBlock currentMod action ->
                let ran = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive true action
                in boxUnbox renames valueEnums globalClassFields currentMod appTy Any ran
              _, _ ->
                let
                  emitBalancedSlab = case matchBalancedSlabCall reuseContext.balancedSlabPairs currentMod fn argsArr of
                    Just { pair, builderScalarArgs, consumerOtherArgs } ->
                      let
                        emitArgsWithTypes argsExprs expectedTys extraAlive =
                          let
                            go idx acc = case Array.index argsExprs idx of
                              Nothing -> acc
                              Just aExpr ->
                                let expTy = fromMaybe Any (Array.index expectedTys idx)
                                    restAlive = Array.foldl (\s e -> Set.union s (freeVariables e)) extraAlive (Array.drop (idx + 1) argsExprs)
                                    aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound aExpr
                                    aCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound restAlive false aExpr
                                    boxed = boxUnbox renames valueEnums globalClassFields currentMod expTy aTy aCode
                                in go (idx + 1) (Array.snoc acc boxed)
                          in go 0 []
                        otherAlive = Array.foldl (\s e -> Set.union s (freeVariables e)) alive consumerOtherArgs
                        bCodes = emitArgsWithTypes builderScalarArgs pair.builderScalarArgTypes otherAlive
                        cCodes = emitArgsWithTypes consumerOtherArgs pair.consumerOtherArgTypes alive
                        callCode = "{\n    let __purust_slab = " <> pair.builderSlab <> "(" <> String.joinWith ", " bCodes <> ");\n    " <>
                          pair.consumerSlab <> "(" <> String.joinWith ", " (Array.cons "__purust_slab.root" cCodes) <> ")\n}"
                      in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy pair.consumerRetType callCode)
                    Nothing -> Nothing
                  emitStateId = map (\stSpec -> boxUnbox renames valueEnums globalClassFields currentMod appTy stSpec.retType stSpec.helper)
                    (StateIdentityOps.matchStateIdentityCall currentMod aritiesMap globalClassFields fn argsArr)
                  emitArrIntrinsic = map (\arrSpec -> emitArrayIntrinsic renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy arrSpec)
                    (arrayIntrinsicCall currentMod inEffectBlock fn argsArr)
                  emitEffLoop = if inEffectBlock then map (\loopSpec -> emitInlineEffectLoop renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive loopSpec) (inlineEffectLoopCall currentMod fn argsArr) else Nothing
                  emitRefMod = if inEffectBlock then map (\modSpec -> emitInlineRefModify renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive modSpec) (inlineRefModifyCall currentMod fn argsArr) else Nothing
                  emitDirectNow = if inEffectBlock then map (\nowFn ->
                    let argsFree = map freeVariables argsArr
                        argCodes = Array.mapWithIndex (\i arg ->
                          let subsequent = Array.drop (i + 1) argsFree
                              aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                              argCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForArg false arg
                              argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                              expectedArgTy = case nowFn.paramTypes of
                                Just tys -> fromMaybe Any (Array.index tys i)
                                Nothing -> Any
                          in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                        ) argsArr
                    in nowFn.target <> "(" <> String.joinWith ", " argCodes <> ")") (directNowEffectCall currentMod fn argsArr) else Nothing
                  orElse Nothing f = f unit
                  orElse j _ = j
                  specialized =
                    emitInlineOrdImplCall renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
                      `orElse` (\_ -> emitBalancedSlab)
                      `orElse` (\_ -> emitStateId)
                      `orElse` (\_ -> emitMapIntrinsicCall renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr)
                      `orElse` (\_ -> emitListIntrinsicCall renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr)
                      `orElse` (\_ -> emitArrIntrinsic)
                      `orElse` (\_ -> emitEffLoop)
                      `orElse` (\_ -> emitRefMod)
                      `orElse` (\_ -> emitDirectNow)
                in case specialized of
                  Just code -> code
                  Nothing ->
                    let dictTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true appTy
                    in if not (Map.isEmpty bound)
                        && not inEffectBlock
                        && SCU.take 12 dictTyStr == "std::rc::Rc<"
                        && isClassDictType globalClassFields appTy
                        && isJust (directCallName currentMod fn)
                        && isPureClosedExpr aritiesMap allZeroArity bound expr then
                         let innerDict = genApp false renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields Map.empty Set.empty appTy fn argsArr
                         in "{ std::thread_local! { static __PURUST_DICT: std::cell::OnceCell<" <> dictTyStr <> "> = const { std::cell::OnceCell::new() }; } __PURUST_DICT.with(|slot| slot.get_or_init(|| { " <> innerDict <> " }).clone()) }"
                       else
                         genApp false renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
  UncurriedApp fn args ->
    let appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (UncurriedApp fn args))
    in case emitMapIntrinsicCall renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args, directCallName currentMod fn of
      Just mapCode, _ -> mapCode
      Nothing, Just fullName
        | Just sig <- Map.lookup fullName reuseContext.uncurriedFns
        , Array.length args == Array.length sig.argTypes ->
            let argsFree = map freeVariables args
                argCodes = Array.mapWithIndex (\i arg ->
                  let subsequent = Array.drop (i + 1) argsFree
                      aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                      argCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                      argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                      expectedArgTy = fromMaybe Any (Array.index sig.argTypes i)
                  in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                ) args
                callCode = fullName <> "__purust_fn(" <> String.joinWith ", " argCodes <> ")"
            in boxUnbox renames valueEnums globalClassFields currentMod appTy sig.retType callCode
      Nothing, _ -> genApp true renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args
  UncurriedEffectApp fn args -> 
    case fn of
      NeutralExpr (Typed _ (NeutralExpr (Accessor _ (GetProp "logRecord")))) -> 
        let arg0 = Array.head args
        in case arg0 of
             Just a0 -> "println!(\"{}\", " <> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false a0 <> ".a);"
             Nothing -> "// Unsupported UncurriedEffectApp without args\n"
      NeutralExpr (Accessor _ (GetProp "logRecord")) -> 
        let arg0 = Array.head args
        in case arg0 of
             Just a0 -> "println!(\"{}\", " <> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false a0 <> ".a);"
             Nothing -> "// Unsupported UncurriedEffectApp without args\n"
      NeutralExpr (Typed _ (NeutralExpr (Var (Qualified _ (Ident "logRecord"))))) -> 
        let arg0 = Array.head args
        in case arg0 of
             Just a0 -> "println!(\"{}\", " <> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false a0 <> ".a);"
             Nothing -> "// Unsupported UncurriedEffectApp without args\n"
      NeutralExpr (Var (Qualified _ (Ident "logRecord"))) -> 
        let arg0 = Array.head args
        in case arg0 of
             Just a0 -> "println!(\"{}\", " <> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false a0 <> ".a);"
             Nothing -> "// Unsupported UncurriedEffectApp without args\n"
      _ -> 
        let appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (UncurriedEffectApp fn args))
        in case directUncurriedEffectCall currentMod fn args of
          Just nowFn ->
            let argsFree = map freeVariables args
                argCodes = Array.mapWithIndex (\i arg ->
                  let subsequent = Array.drop (i + 1) argsFree
                      aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                      argCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForArg false arg
                      argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                      expectedArgTy = case nowFn.paramTypes of
                        Just tys -> fromMaybe Any (Array.index tys i)
                        Nothing -> Any
                  in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                ) args
                callCode = nowFn.target <> "(" <> String.joinWith ", " argCodes <> ")"
            in boxUnbox renames valueEnums globalClassFields currentMod appTy Any callCode
          Nothing -> genApp true renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args

  Update base props ->
    let
      propsArr = props
      baseVars = freeVariables base
      propVars = Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty propsArr
      operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
        (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
      -- A local read has no evaluation to defer. Keep it alive while evaluating
      -- every RHS in order, then move it at last use. Retained aliases in those
      -- RHS values still make the ordinary setters take their copying path.
      moveAfterProps = case inferTypeExpr currentMod aritiesMap globalClassFields bound base of
        Record (Row _ Nothing) ->
          isUnconvertedLocal operandType base && operandType base == "crate::UnknownType"
            && Set.isEmpty (Set.intersection baseVars alive)
            && not (Set.isEmpty (Set.intersection baseVars propVars))
        _ -> false
      -- Flatten replacements in source order before detaching any level. The
      -- source root remains alive throughout, including inside opaque callbacks.
      plan = recordUpdate (inferTypeExpr currentMod aritiesMap globalClassFields bound base) operandType
        (\root -> isUnconvertedLocal operandType root && freeVariables root == baseVars) propsArr
      childName depth = "_record_child" <> if depth == 0 then "" else "_" <> show depth
      valueName depth i = (if depth == 0 then "_record" else childName (depth - 1)) <> "_update_" <> show i
      stagedValues depth (RecordUpdate replacements) = Array.concat (Array.mapWithIndex (\i (Prop _ replacement) ->
        case replacement of
          RecordValue value -> [Tuple (valueName depth i) value]
          RecordChild child -> stagedValues (depth + 1) child) replacements)
      staged = stagedValues 0 plan
      boxedValue aliveForValue v =
        let valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForValue false v
            valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
        in boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
      propsCode = if moveAfterProps then Array.mapWithIndex (\i (Tuple name v) ->
        let laterVars = Array.foldl (\acc (Tuple _ sv) -> Set.union acc (freeVariables sv))
              (Set.union baseVars alive) (Array.drop (i + 1) staged)
        in "let " <> name <> " = " <> boxedValue laterVars v <> ";") staged
        else Array.mapWithIndex (\i (Prop k v) ->
          let laterVars = Array.foldl (\acc (Prop _ sv) -> Set.union acc (freeVariables sv)) alive (Array.drop (i + 1) propsArr)
          in "_base.set_" <> fieldBase renames k <> "(" <> boxedValue laterVars v <> ");") propsArr
      aliveForBase = if moveAfterProps then alive else Set.union alive propVars
      baseCode = "    let mut _base = " <> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForBase false base <> ";\n"
      valuesCode = "    " <> String.joinWith "\n    " propsCode <> "\n"
      -- One child per level makes depth-based temporary names unambiguous.
      -- Detach outside-in, restore inside-out; make_mut copies shared versions.
      setters depth parent (RecordUpdate replacements) = String.joinWith "\n    "
        (Array.mapWithIndex (\i (Prop k replacement) ->
          let setter = parent <> ".set_" <> fieldBase renames k
          in case replacement of
            RecordValue _ -> setter <> "(" <> valueName depth i <> ");"
            RecordChild child ->
              "let mut " <> childName depth <> " = " <> parent <> ".get_" <> fieldBase renames k <> "();\n    " <>
              setter <> "(purust_core::Value::Unit);\n    " <>
              setters (depth + 1) (childName depth) child <>
              "\n    " <> setter <> "(" <> childName depth <> ");") replacements)
    in
      "{\n" <>
      (if moveAfterProps then valuesCode <> baseCode <> "    " <> setters 0 "_base" plan <> "\n"
       else baseCode <> valuesCode) <>
      "    _base\n" <>
      "}"

  Branch branches def ->
    let
      branchesArr = map (\(Pair cond body) -> Pair cond
        (reuseTestedNullaries valueEnums currentMod aritiesMap globalClassFields bound cond body))
        (NonEmptyArray.toArray branches)
      branchTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      genBranchBody body =
        if continuesLoop currentMod mbLoop body then
          codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false body
        else if inEffectBlock then
          if executesInEffectBlock currentMod body then
            codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive true body
          else
            let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false body
                boxed = boxUnbox renames valueEnums globalClassFields currentMod Any
                  (inferTypeExpr currentMod aritiesMap globalClassFields bound body) raw
            in evalEffectCode boxed
        else
          let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false body
          in boxUnbox renames valueEnums globalClassFields currentMod branchTy
            (inferTypeExpr currentMod aritiesMap globalClassFields bound body) raw
      branchCode = Array.mapWithIndex (\i (Pair cond body) -> 
        let 
            subsequentBranches = Array.drop (i + 1) branchesArr
            varsSubsequent = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) subsequentBranches
            aliveForCond = Set.union alive (Set.union (freeVariables body) varsSubsequent)
            condCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForCond false cond
            condTy = inferTypeExpr currentMod aritiesMap globalClassFields bound cond
            condFinal = scalarOperand Boolean cond condTy condCode
        in "if " <> condFinal <> " {\n        " <> genBranchBody body <> "\n    }") branchesArr
      defCode = "{\n        " <> genBranchBody def <> "\n    }"
    in
      String.joinWith " else " branchCode <> " else " <> defCode
  PrimOp (Op1 op a) ->
    let aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
        operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
          (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
        aliveForA = case op, unwrapType aTy of
          OpIsTag _, ADT _ _ _
            | isBorrowableLocal operandType a -> Set.difference alive (freeVariables a)
          _, _ -> alive
        aStrRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForA false a
        -- `length (filter p xs)` counts matches without building the array.
        filterCount = case stripCodegenWrappers a of
          NeutralExpr (UncurriedApp producer filterArgs)
            | Just "Data_Array_filterImpl" <- directCallName currentMod producer
            , [ predArg, innerXs ] <- filterArgs ->
                let
                  elementTy = case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound innerXs) of
                    Array el -> Just el
                    _ -> Nothing
                  predAt ty = case stripCodegenWrappers predArg of
                    NeutralExpr (Abs _ _) -> case flattenLambda predArg of
                      Just (Tuple [ name ] body) | not (String.null name) ->
                        let bound' = Map.insert name ty bound
                            bodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound' alive false body
                            bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields bound' body
                            -- The closure is emitted inline: `move` captures would
                            -- consume outer locals that the surrounding expression
                            -- still uses. Capture clones instead and rewrite the
                            -- body to reference them.
                            captured = Array.fromFoldable (Set.difference
                              (Set.intersection (freeVariables body) (Set.fromFoldable (Map.keys bound)))
                              (Set.singleton name))
                            captureName capturedName = "__purust_cap_" <> capturedName
                            capturePrelude = Array.foldl (\acc capturedName ->
                              acc <> "let mut " <> captureName capturedName <> " = " <> capturedName <> ".clone(); ")
                              "" captured
                            substitutedBody = Array.foldl (\acc capturedName ->
                              replaceIdentifier capturedName (captureName capturedName) acc) bodyCode captured
                        in if bodyTy == Boolean
                             then Just ("{ " <> capturePrelude <> "move |" <> name <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty <> "| " <> boxUnbox renames valueEnums globalClassFields currentMod Boolean bodyTy substitutedBody <> " }")
                             else Nothing
                      _ -> Nothing
                    _ -> Nothing
                in case rangeApplication currentMod innerXs of
                  Just (Tuple startArg endArg) -> case predAt Int of
                    Just predC ->
                      let startCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables endArg)) false startArg
                          endCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false endArg
                      in Just ("purust_core::typed::count_filter_range::<i64, _>(" <> startCode <> ", " <> endCode <> ", " <> predC <> ")")
                    Nothing -> Nothing
                  Nothing -> case elementTy of
                    Just elTy ->
                      let rustEl = codegenExprTypeWithValueEnums valueEnums currentMod false elTy
                          -- Only the primitive representations have a Repr impl;
                          -- anything else counts through the boxed Value.
                          representable = Array.elem rustEl [ "i64", "f64", "bool", "char", "crate::UnknownType" ]
                          argTy = if representable then elTy else Any
                          argRust = if representable then rustEl else "crate::UnknownType"
                      in case predAt argTy of
                        Just predC ->
                          let xsCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false innerXs
                          in Just ("purust_core::typed::count_filter_array::<" <> argRust <> ", _>(" <> xsCode <> ", " <> predC <> ")")
                        Nothing -> Nothing
                    Nothing -> Nothing
          _ -> Nothing
    in case op of
      OpBooleanNot -> "!(" <> scalarOperand Boolean a aTy aStrRaw <> " /* aTy: " <> codegenExprTypeWithValueEnums valueEnums currentMod true aTy <> ", a is " <> printAST a <> ", fn ty is " <> (case a of
        NeutralExpr (App fn _) -> printType (inferTypeExpr currentMod aritiesMap globalClassFields bound fn) <> ", lvl_3 in bound: " <> (case Map.lookup "lvl_3" bound of
          Just t -> printType t
          Nothing -> "none") <> ", lvl_3 in arities: " <> (case Map.lookup "lvl_3" aritiesMap of
          Just t -> printType t
          Nothing -> "none")
        _ -> "not app") <> " */)"
      OpIntBitNot -> "((!(" <> scalarOperand Int a aTy aStrRaw <> " as i32)) as i64)"
      OpIntNegate -> "((" <> scalarOperand Int a aTy aStrRaw <> " as i32).wrapping_neg() as i64)"
      OpNumberNegate -> "-(" <> scalarOperand Number a aTy aStrRaw <> ")"
      OpArrayLength -> case rangeApplication currentMod a of
        Just (Tuple startArg endArg) ->
          let startCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables endArg)) false startArg
              endCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false endArg
          in "purust_core::typed::length_range(" <> startCode <> ", " <> endCode <> ")"
        Nothing -> case filterCount of
          Just code -> code
          Nothing -> case stripCodegenWrappers a of
            NeutralExpr (UncurriedApp producer args)
              | Just "Data_Array_replicateImpl" <- directCallName currentMod producer
              , [ countArg, valueArg ] <- args ->
                  let countCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive (freeVariables valueArg)) false countArg
                      valueCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false valueArg
                  in "{ let _purust_replicated = " <> valueCode <> "; (" <> countCode <> ").max(0) }"
            _ -> "((" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy aStrRaw <> ").array_len() as i64)"
      OpIsTag (Qualified mbMod (Ident ctorName)) ->
        let ctorModule = case mbMod of
              Just (ModuleName name) -> String.replaceAll (Pattern ".") (Replacement "_") name
              Nothing -> currentMod
            -- An opaque FFI result still has the constructor's declared layout.
            tagTy = fromMaybe aTy (map extractFinalRetType
              (Map.lookup (ctorModule <> "_" <> sanitizeIdent ctorName) aritiesMap))
        in case unwrapType tagTy of
          ADT className fqn _ -> 
             let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                 actualClassName = fromMaybe className (Array.last fqn)
                 enumName = if modName == currentMod then "crate::" <> sanitizeIdent actualClassName else "Purs_" <> modName <> "::" <> sanitizeIdent actualClassName
                 cName = sanitizeIdent ctorName
                 prefixedKey = modName <> "_" <> cName
                 lookupRes = Map.lookup prefixedKey aritiesMap
                 hasArgs = case map unwrapType lookupRes of
                   Just (Func _ _) -> true
                   _ -> false
                 suffix = if hasArgs then "(..)" else ""
                 boxedA = boxUnbox renames valueEnums globalClassFields currentMod (ADT className fqn []) aTy aStrRaw
                 debugComment = "/* OpIsTag Debug: " <> prefixedKey <> " -> " <> (case lookupRes of
                   Just t -> printType t
                   Nothing -> "Nothing") <> " */ "
                 receiver = "(" <> boxedA <> ")" <> if isValueEnum valueEnums modName actualClassName then "" else ".as_ref()"
             in debugComment <> "matches!(" <> receiver <> ", " <> enumName <> "::" <> cName <> suffix <> ")"
          _ -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any aTy aStrRaw <> ".__purust_ctor_tag() == \"" <> ctorName <> "\")"
  PrimOp (Op2 op a b) ->
    let aliveForA = Set.union alive (freeVariables b)
        aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
        bTy = inferTypeExpr currentMod aritiesMap globalClassFields bound b
        aStrRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForA false a
        -- The right operand of `&&`/`||` is the value of the whole expression
        -- when it is evaluated, so a tail-recursive call there is still a loop
        -- continuation. Everywhere else, an operand is not a tail position.
        bLoop = case op of
          OpBooleanAnd -> mbLoop
          OpBooleanOr -> mbLoop
          _ -> argLoopContext mbLoop
        bStrRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext bLoop aritiesMap globalClassFields bound alive false b
        aStrInt = scalarOperand Int a aTy aStrRaw
        bStrInt = scalarOperand Int b bTy bStrRaw
        aStrBool = scalarOperand Boolean a aTy aStrRaw
        bStrBool = scalarOperand Boolean b bTy bStrRaw
        aStrNum = scalarOperand Number a aTy aStrRaw
        bStrNum = scalarOperand Number b bTy bStrRaw
        aStrChar = scalarOperand Char a aTy aStrRaw
        bStrChar = scalarOperand Char b bTy bStrRaw
        aStrStr = boxUnbox renames valueEnums globalClassFields currentMod String aTy aStrRaw
        bStrStr = boxUnbox renames valueEnums globalClassFields currentMod String bTy bStrRaw
        strOrdOperand canBorrow operand _ fallbackStr = case stripCodegenWrappers operand of
          NeutralExpr (Lit (LitString s)) -> rustStrLiteral s
          _ -> case localVarName operand of
            Just nm | canBorrow -> case map unwrapType (Map.lookup nm bound) of
              Just String -> nm <> ".as_str()"
              Just Any -> nm <> ".unwrap_string_ref()"
              _ -> "(" <> fallbackStr <> ").as_str()"
            _ -> "(" <> fallbackStr <> ").as_str()"
        aCanBorrowStr = case localVarName a of
          Just nm -> Set.member nm alive || not (Set.member nm (freeVariables b))
          Nothing -> false
    in case op of
      OpIntNum OpAdd -> "(((" <> aStrInt <> ") as i32).wrapping_add((" <> bStrInt <> ") as i32) as i64)"
      OpIntNum OpSubtract -> "(((" <> aStrInt <> ") as i32).wrapping_sub((" <> bStrInt <> ") as i32) as i64)"
      OpIntNum OpMultiply -> "purust_core::int_mul(" <> aStrInt <> ", " <> bStrInt <> ")"
      -- Prelude's Int division is Euclidean and returns zero for a zero
      -- divisor. Evaluate both operands once, also when the divisor is zero.
      OpIntNum OpDivide -> "{ let _div_l: i64 = " <> aStrInt <> "; let _div_r: i64 = " <> bStrInt <> "; _div_l.checked_div_euclid(_div_r).unwrap_or(0_i64) }"
      OpIntNum OpMod -> case literalPowerOfTwoMask b of
        -- Euclidean remainder of a positive power of two is the low-bit mask,
        -- which keeps the surrounding loops vectorizable.
        Just mask -> "((" <> aStrInt <> ") & " <> show mask <> ")"
        Nothing -> "{ let _mod_l: i64 = " <> aStrInt <> "; let _mod_r: i64 = " <> bStrInt <> "; _mod_l.checked_rem_euclid(_mod_r).unwrap_or(0_i64) }"
      OpIntBitAnd -> "(((" <> aStrInt <> " as i32) & (" <> bStrInt <> " as i32)) as i64)"
      OpIntBitOr -> "(((" <> aStrInt <> " as i32) | (" <> bStrInt <> " as i32)) as i64)"
      OpIntBitXor -> "(((" <> aStrInt <> " as i32) ^ (" <> bStrInt <> " as i32)) as i64)"
      OpIntBitShiftLeft -> "((" <> aStrInt <> " as i32).wrapping_shl(((" <> bStrInt <> ") as u32) & 31) as i64)"
      OpIntBitShiftRight -> "((" <> aStrInt <> " as i32).wrapping_shr(((" <> bStrInt <> ") as u32) & 31) as i64)"
      OpIntBitZeroFillShiftRight -> "((" <> aStrInt <> " as u32).wrapping_shr(((" <> bStrInt <> ") as u32) & 31) as i32 as i64)"
      OpIntOrd OpEq -> "(" <> aStrInt <> " == " <> bStrInt <> ")"
      OpIntOrd OpNotEq -> "(" <> aStrInt <> " != " <> bStrInt <> ")"
      OpIntOrd OpGt -> "(" <> aStrInt <> " > " <> bStrInt <> ")"
      OpIntOrd OpGte -> "(" <> aStrInt <> " >= " <> bStrInt <> ")"
      OpIntOrd OpLt -> "(" <> aStrInt <> " < " <> bStrInt <> ")"
      OpIntOrd OpLte -> "(" <> aStrInt <> " <= " <> bStrInt <> ")"
      OpNumberOrd OpEq -> "(" <> aStrNum <> " == " <> bStrNum <> ")"
      OpNumberOrd OpNotEq -> "(" <> aStrNum <> " != " <> bStrNum <> ")"
      OpNumberOrd OpGt -> "(" <> aStrNum <> " > " <> bStrNum <> ")"
      OpNumberOrd OpGte -> "(" <> aStrNum <> " >= " <> bStrNum <> ")"
      OpNumberOrd OpLt -> "(" <> aStrNum <> " < " <> bStrNum <> ")"
      OpNumberOrd OpLte -> "(" <> aStrNum <> " <= " <> bStrNum <> ")"
      OpStringOrd OpEq -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " == " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpNotEq -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " != " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpGt -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " > " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpGte -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " >= " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpLt -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " < " <> strOrdOperand true b bTy bStrStr <> ")"
      OpStringOrd OpLte -> "(" <> strOrdOperand aCanBorrowStr a aTy aStrStr <> " <= " <> strOrdOperand true b bTy bStrStr <> ")"
      OpCharOrd OpEq -> "(" <> aStrChar <> " == " <> bStrChar <> ")"
      OpCharOrd OpNotEq -> "(" <> aStrChar <> " != " <> bStrChar <> ")"
      OpCharOrd OpGt -> "(" <> aStrChar <> " > " <> bStrChar <> ")"
      OpCharOrd OpGte -> "(" <> aStrChar <> " >= " <> bStrChar <> ")"
      OpCharOrd OpLt -> "(" <> aStrChar <> " < " <> bStrChar <> ")"
      OpCharOrd OpLte -> "(" <> aStrChar <> " <= " <> bStrChar <> ")"
      OpBooleanOrd OpEq -> "(" <> aStrBool <> " == " <> bStrBool <> ")"
      OpBooleanOrd OpNotEq -> "(" <> aStrBool <> " != " <> bStrBool <> ")"
      OpBooleanOrd OpGt -> "(" <> aStrBool <> " > " <> bStrBool <> ")"
      OpBooleanOrd OpGte -> "(" <> aStrBool <> " >= " <> bStrBool <> ")"
      OpBooleanOrd OpLt -> "(" <> aStrBool <> " < " <> bStrBool <> ")"
      OpBooleanOrd OpLte -> "(" <> aStrBool <> " <= " <> bStrBool <> ")"
      OpBooleanAnd -> "(" <> aStrBool <> " && " <> bStrBool <> ")"
      OpBooleanOr -> "(" <> aStrBool <> " || " <> bStrBool <> ")"
      OpArrayIndex -> case viewSliceOf mbLoop a of
        Just view ->
          if not view.boxed then view.arg <> "[(" <> bStrInt <> ") as usize]"
          else case unwrapType aTy of
            Array Int -> "match &" <> view.arg <> "[(" <> bStrInt <> ") as usize] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int() }"
            _ -> view.arg <> "[(" <> bStrInt <> ") as usize].clone()"
        Nothing ->
          let aStrRawBorrowed = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.difference aliveForA (borrowedReadVars a)) false a
              aStr = boxUnbox renames valueEnums globalClassFields currentMod Any aTy aStrRawBorrowed
              indexed = "(" <> aStr <> ").array_get((" <> bStrInt <> ") as usize)"
          in case unwrapType aTy of
            Array Int -> "(" <> aStr <> ").array_get_int((" <> bStrInt <> ") as usize)"
            _ -> indexed
      OpNumberNum OpAdd -> "(" <> aStrNum <> " + " <> bStrNum <> ")"
      OpNumberNum OpSubtract -> "(" <> aStrNum <> " - " <> bStrNum <> ")"
      OpNumberNum OpMultiply -> "(" <> aStrNum <> " * " <> bStrNum <> ")"
      OpNumberNum OpDivide -> "(" <> aStrNum <> " / " <> bStrNum <> ")"
      -- EuclideanRing Number has a zero remainder, including in PBO's evaluator.
      OpNumberNum OpMod -> "{ let _ = " <> aStrNum <> "; let _ = " <> bStrNum <> "; 0.0_f64 }"
      OpStringAppend -> emitStringAppendChain renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive a b
  Accessor base (GetIndex index) -> case viewSliceOf mbLoop base of
    Just view ->
      if not view.boxed then view.arg <> "[" <> show index <> "]"
      else
        let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
        in case unwrapType baseTy of
          Array Int -> "match &" <> view.arg <> "[" <> show index <> "] { purust_core::Value::Int(__n) => *__n, __v => __v.unwrap_int() }"
          _ -> view.arg <> "[" <> show index <> "].clone()"
    Nothing ->
      let baseCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.difference alive (borrowedReadVars base)) false base
          baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
      in case unwrapType baseTy of
        Array Int -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any baseTy baseCode <> ").array_get_int(" <> show index <> ")"
        _ -> "(" <> boxUnbox renames valueEnums globalClassFields currentMod Any baseTy baseCode <> ").array_get(" <> show index <> ")"
  Accessor base (GetProp k) -> 
    let baseStr = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false base
        baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
        -- Opaque ADTs lowered to Value use dynamic fields even when their
        -- TAST annotation is nominal. Both access and unboxing must agree.
        nativeFields = case unwrapType baseTy of
          ADT _ _ _ -> codegenExprTypeWithValueEnums valueEnums currentMod false baseTy /= "crate::UnknownType"
          _ -> false
        resultTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr syn)
        accCode = if nativeFields
          then "(" <> baseStr <> ")." <> recordFieldIdent renames k <> ".clone()"
          else "(" <> baseStr <> ").get_" <> fieldBase renames k <> "()"
        actualTy = if nativeFields then resultTy else Any
    in boxUnbox renames valueEnums globalClassFields currentMod resultTy actualTy accCode
  Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx) ->
    let operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
          (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
        aliveForBase = if isBorrowableLocal operandType base
          then Set.difference alive (freeVariables base)
          else alive
        baseRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForBase false base
        baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
        modName = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
        cName = sanitizeIdent ctorName
        matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref f" else "_") (Array.range 0 fieldIdx)) <> (if fieldIdx >= 0 then ", .." else "")
        expectedBaseTy = ADT tyNameStr [modName, tyNameStr] []
        baseStr = boxUnbox renames valueEnums globalClassFields currentMod expectedBaseTy baseTy baseRaw
    -- Keep the temporary parent alive until its child is cloned. A match also
    -- avoids rustc's pathological type-checking cost for nested if-let reads.
    in "{ match (" <> baseStr <> ").as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => f.clone(), _ => unreachable!() } }"
  Var (Qualified mbMod (Ident name)) ->
        let
          modPrefix = case mbMod of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
            Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_"
          fullName = modPrefix <> sanitizeIdent name
          
          key = if fullName == "main" then "main" else fullName
          isTopLevel = true
          expectedArgsLength = case Map.lookup key aritiesMap of
            Just ty -> Array.length (extractAllArgTypes ty)
            Nothing -> 0

          varCode = if isTopLevel then
            if expectedArgsLength == 0 then
               fullName <> "()"
            else
               "purust_core::Func" <> show expectedArgsLength <> "::Static(" <> fullName <> ")"
          else
            fullName
            
          isAlive = Set.member fullName alive
        in if isAlive then varCode <> ".clone()" else varCode
  Let mbId lvl val body ->
    let
      name = case mbId of
        Just (Ident nameRaw) -> sanitizeIdent nameRaw
        Nothing -> "lvl_" <> show (unwrap lvl)
      bodyVars = freeVariables body
      aliveForVal = Set.union alive bodyVars
      valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
      newBound = Map.insert name valTy bound
      -- if name is not in bodyVars, it's dead immediately
      deadCode = if Set.member name bodyVars then "" else "    drop(" <> name <> ");\n"
      newMbLoop = case mbLoop of
        Just l | l.name == name -> Nothing
        _ -> mbLoop
      -- Deep chains of plain lets (effect sequences, dictionary cascades) used
      -- to nest one Rust block per binding, so rustc's parser recursed once per
      -- binding and overflowed its stack on large modules. Emit consecutive
      -- plain lets as a single block of `let` statements instead. The chain is
      -- generated lazily from the shape analysis: both the flat and the plain
      -- branch generate the body, so building them eagerly would duplicate
      -- every continuation and blow up exponentially.
      collectLetChain acc e = case stripCodegenWrappers e of
        NeutralExpr (Let chainIdent chainLevel chainValue chainBody)
          | Array.null (projectionChain chainValue)
          , isNothing (inlineJoinThunk (fromMaybe ("lvl_" <> show (unwrap chainLevel)) (map (\(Ident n) -> sanitizeIdent n) chainIdent)) chainValue chainBody) ->
              let entry = { ident: chainIdent, level: chainLevel, value: chainValue, body: chainBody } in
              case stripCodegenWrappers chainBody of
                NeutralExpr (Let _ _ _ _) -> collectLetChain (Array.snoc acc entry) chainBody
                _ -> Just { lets: Array.snoc acc entry, body: chainBody }
        _ -> Nothing
      chainInfo = collectLetChain [] expr
      inlineTailRecInLet :: String -> NeutralExpr -> NeutralExpr -> Maybe { callback :: NeutralExpr, seed :: NeutralExpr }
      inlineTailRecInLet letName letVal letBody = case stripCodegenWrappers letBody of
        NeutralExpr (App fn args)
          | Just trCall <- tailRecEffectCall currentMod fn (NonEmptyArray.toArray args)
          , Just cbLocal <- localVarName trCall.callback
          , cbLocal == letName
          , not (Set.member letName (freeVariables trCall.seed))
          , not (Set.member letName (freeVariables letVal))
          , isJust (extractTailRecCallback currentMod aritiesMap globalClassFields bound letVal) ->
              Just { callback: letVal, seed: trCall.seed }
        _ -> Nothing
      genFlatChain chain =
          let
            lastInlined = case Array.last chain.lets of
              Just lastLet ->
                let lastName = case lastLet.ident of
                      Just (Ident nameRaw) -> sanitizeIdent nameRaw
                      Nothing -> "lvl_" <> show (unwrap lastLet.level)
                in case stripCodegenWrappers chain.body of
                  NeutralExpr (App fn args)
                    | Just trCall <- tailRecEffectCall currentMod fn (NonEmptyArray.toArray args)
                    , Just cbLocal <- localVarName trCall.callback
                    , cbLocal == lastName
                    , not (Set.member lastName (freeVariables trCall.seed))
                    , not (Set.member lastName (freeVariables lastLet.value)) ->
                        Just (Left { prefix: Array.dropEnd 1 chain.lets, callback: lastLet.value, seed: trCall.seed })
                  _ ->
                    if inEffectBlock then
                      map (\inlined -> Right { prefix: Array.dropEnd 1 chain.lets, expr: inlined })
                        (inlineEffectLet currentMod lastName lastLet.value chain.body)
                    else Nothing
              Nothing -> Nothing
            step st chainLet =
              let
                chainName = case chainLet.ident of
                  Just (Ident nameRaw) -> sanitizeIdent nameRaw
                  Nothing -> "lvl_" <> show (unwrap chainLet.level)
                chainBodyVars = freeVariables chainLet.body
                chainAliveForVal = Set.union alive chainBodyVars
                chainValCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext st.mbLoop) aritiesMap globalClassFields st.bound chainAliveForVal false chainLet.value
                chainValTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound chainLet.value
                chainDead = if Set.member chainName chainBodyVars then "" else "    drop(" <> chainName <> ");\n"
                chainMbLoop = case st.mbLoop of
                  Just l | l.name == chainName -> Nothing
                  _ -> st.mbLoop
              in { code: st.code <> "    let mut " <> chainName <> " = " <> chainValCode <> ";\n" <> chainDead
                 , bound: Map.insert chainName chainValTy st.bound
                 , mbLoop: chainMbLoop
                 }
          in case lastInlined of
            Just (Left info) ->
              let folded = Array.foldl step { code: "", bound, mbLoop } info.prefix
              in case extractTailRecCallback currentMod aritiesMap globalClassFields folded.bound info.callback of
                Just _ ->
                  let tailCode = emitTailRecEffect renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields folded.bound alive inEffectBlock info.callback info.seed
                  in "{\n" <> folded.code <> "    " <> tailCode <> "\n}"
                Nothing ->
                  let foldedAll = Array.foldl step { code: "", bound, mbLoop } chain.lets
                      chainBodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext foldedAll.mbLoop aritiesMap globalClassFields foldedAll.bound alive inEffectBlock chain.body
                  in "{\n" <> foldedAll.code <> "    " <> chainBodyCode <> "\n}"
            Just (Right info) ->
              let folded = Array.foldl step { code: "", bound, mbLoop } info.prefix
                  chainBodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext folded.mbLoop aritiesMap globalClassFields folded.bound alive true info.expr
              in "{\n" <> folded.code <> "    " <> chainBodyCode <> "\n}"
            Nothing ->
              let folded = Array.foldl step { code: "", bound, mbLoop } chain.lets
                  chainBodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext folded.mbLoop aritiesMap globalClassFields folded.bound alive inEffectBlock chain.body
              in "{\n" <> folded.code <> "    " <> chainBodyCode <> "\n}"
      helperFor qualified@(Qualified _ (Ident ctor)) (ProperName typeName) = do
        helper <- Map.lookup (getTyPrefix currentMod qualified <> ctor) reuseContext.constructors
        if helper.typeName == typeName then Just { name: helper.name, resultType: helper.resultType } else Nothing
      isBuilder qualified = Array.any (\helper -> helper.name == qualified) (Array.fromFoldable (Map.values reuseContext.constructors))
      representation = codegenExprTypeWithValueEnums valueEnums currentMod false
      candidates = ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound alive (projectionChain val)
      transfer fields = do
        rewritten <- rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound fields expr
        reused <- reuseNestedConstructor representation helperFor isBuilder ("std::rc::Rc<" <> fields.nativeType <> ">") fields.source rewritten
        pure { fields, reused }
    in case inlineTailRecInLet name val body of
      Just tr -> emitTailRecEffect renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive inEffectBlock tr.callback tr.seed
      Nothing -> case if inEffectBlock then inlineEffectLet currentMod name val body else Nothing of
        Just inlinedEff -> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive true inlinedEff
        Nothing -> case inlineJoinThunk name val body of
          Just inlinedJoin -> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock inlinedJoin
          Nothing -> case Array.head (Array.mapMaybe transfer candidates) of
            Nothing -> case chainInfo of
              Just chain | Array.length chain.lets >= 2 -> genFlatChain chain
              _ ->
                "{\n" <>
                "    let mut " <> name <> " = " <> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForVal false val <> ";\n" <>
                deadCode <>
                "    " <> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body <> "\n" <>
                "}"
            Just { fields, reused } ->
              "{ let mut " <> fields.source <> " = " <> fields.source <> "; " <>
              "let _taken = std::rc::Rc::get_mut(&mut " <> fields.source <> ").and_then(|node| node.__purust_take()); " <>
              "match _taken { std::option::Option::Some(" <> ownedFieldsPattern fields <> ") => " <>
              codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields (bindOwnedFields fields bound) alive inEffectBlock reused <>
              ", std::option::Option::None => " <>
              codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound (Set.insert fields.source alive) inEffectBlock expr <>
              ", _ => unreachable!() } }"

  PrimEffect operation ->
    let prefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
        operand otherAlive value = boxUnbox renames valueEnums globalClassFields currentMod Any
          (inferTypeExpr currentMod aritiesMap globalClassFields bound value)
          (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound otherAlive false value)
        call = case operation of
          EffectRefNew value -> "Control_Monad_ST_Internal_new_now(" <> operand alive value <> ")"
          EffectRefRead reference -> "Control_Monad_ST_Internal_read_now(" <> operand alive reference <> ")"
          EffectRefWrite reference value ->
            "Control_Monad_ST_Internal_write_now(" <> operand (Set.union alive (freeVariables reference)) value <> ", " <> operand alive reference <> ")"
    in prefix <> call

  EffectBind mbIdent lvl val body ->
    let name = case mbIdent of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
        
        stripEffectDefer :: NeutralExpr -> NeutralExpr
        stripEffectDefer e@(NeutralExpr effectSyntax) = case effectSyntax of
          EffectDefer inner -> stripEffectDefer inner
          Abs _ inner -> stripEffectDefer inner
          UncurriedEffectAbs _ inner -> stripEffectDefer inner
          Let ident l v innerBody -> NeutralExpr (Let ident l v (stripEffectDefer innerBody))
          LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripEffectDefer innerBody))
          Typed ty inner -> NeutralExpr (Typed ty (stripEffectDefer inner))
          _ -> e
          
        realVal = stripEffectDefer val
        fusedPeek = do
          peekCall <- extractPeekImplCall currentMod realVal
          let fieldVar = "__purust_peek_" <> name
          branches <- extractFusedPeekBranch name fieldVar body
          pure { peekCall, fieldVar, branches }
    in case fusedPeek of
      Just { peekCall, fieldVar, branches } ->
        let
          arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
          branchVars = Set.union (freeVariables branches.justArm) (freeVariables branches.nothingArm)
          aliveForIdx = Set.union alive (Set.union (freeVariables peekCall.arr) branchVars)
          idxRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForIdx false peekCall.idx
          idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.idx) idxRaw
          arrRefCode = case localVarName peekCall.arr of
            Just arrVar -> "&" <> arrVar
            Nothing ->
              let arrRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound (Set.union alive branchVars) false peekCall.arr
              in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound peekCall.arr) arrRaw <> ")"
          justBound = Map.insert fieldVar Any bound
          genArm armBound armExpr =
            let armExecutesInline = inEffectBlock && executesInEffectBlock currentMod armExpr
                rawArm = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields armBound alive inEffectBlock armExpr
            in if armExecutesInline || isEffectNode armExpr then rawArm else evalEffectCode rawArm
        in
          "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> arrPrefix <> "Data_Array_ST_peek_now(" <> idxCode <> ", " <> arrRefCode <> ") {\n    " <>
          genArm justBound branches.justArm <> "\n} else {\n    " <>
          genArm bound branches.nothingArm <> "\n}"
      Nothing ->
        let
          valExecutesInline = executesInEffectBlock currentMod realVal
          aliveForVal = Set.union alive (freeVariables body)
          rawValCode =
            if valExecutesInline then
              codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForVal true realVal
            else
              boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound realVal)
                (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForVal true realVal)
          
          valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
          
          bodyVars = freeVariables body
          valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
          boundTy = case unwrapType valTy of
            ADT _ _ [t] -> t
            _ -> Any
          newBound = Map.insert name boundTy bound
          newMbLoop = case mbLoop of
            Just l | l.name == name -> Nothing
            _ -> mbLoop
          bodyExecutesInline = inEffectBlock && executesInEffectBlock currentMod body
          rawBodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields newBound alive inEffectBlock body
          bodyCode = if bodyExecutesInline || isEffectNode body then rawBodyCode else evalEffectCode rawBodyCode
        in
        "{\n" <>
        -- A binder the continuation discards must not be converted to its declared
        -- type: the annotation can be an effect-shape approximation (a `Unit` where
        -- the run yields a `Step`), and `unwrap_unit` would panic inside the fiber
        -- (silently swallowed, stalling the runtime). Drop the raw value instead.
        (if Set.member name bodyVars
           then "    let mut " <> name <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any valCode <> ";\n"
           else "    drop(" <> valCode <> ");\n") <>
        "    " <> bodyCode <> "\n" <>
        "}"
  EffectPure val ->
    -- An effect returns a boxed value, even when that value is itself a function.
    boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound val)
      (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false val)
  Local mbId lvl -> 
    let name = case mbId of
          Just (Ident nameRaw) -> sanitizeIdent nameRaw
          Nothing -> "lvl_" <> show (unwrap lvl)
    in if Set.member name alive then name <> ".clone()" else name
  Lit lit -> case lit of
    LitInt i ->
      if i > top || i < bottom then "(" <> show i <> "_i64 as i32 as i64)" else show i
    LitNumber n
      -- Rust has no `Infinity`/`NaN` literals, and PureScript's Show instance
      -- loses the sign of negative zero.
      | n /= n -> "f64::NAN"
      | n == 1.0 / 0.0 -> "f64::INFINITY"
      | n == -(1.0 / 0.0) -> "f64::NEG_INFINITY"
      | n == 0.0 && 1.0 / n < 0.0 -> "-0.0"
      | otherwise -> show n
    LitString s -> rustStringLiteral s
    LitChar c -> rustCharLiteral c
    LitBoolean b -> if b then "true" else "false"
    LitArray arr -> 
      let arrCode = Array.mapWithIndex (\i a -> 
            let subsequent = Array.drop (i + 1) arr
                aliveForA = Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))
                aCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForA false a
                aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound a
            in boxUnbox renames valueEnums globalClassFields currentMod Any aTy aCode
          ) arr
      in "crate::mk_array(vec![" <> String.joinWith ", " arrCode <> "])"
    LitRecord props ->
      let arrProps = props
          structName = recordStructName renames (map (\(Prop k _) -> k) arrProps)
          propCode setter i (Prop k v) =
            let subsequent = Array.drop (i + 1) arrProps
                aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Prop _ sv) -> freeVariables sv) subsequent))
                vCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForV false v
                vTy = inferTypeExpr currentMod aritiesMap globalClassFields bound v
                vFinal = boxUnbox renames valueEnums globalClassFields currentMod Any vTy vCode
            in if setter
              then "(" <> show k <> ", " <> vFinal <> ")"
              else recordFieldIdent renames k <> ": Some(" <> vFinal <> ")"
          fields = String.joinWith ", " (Array.mapWithIndex (propCode false) arrProps)
      in if structName == "Record_a" then
           "purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(crate::Record_a::from_fields(vec![" <>
           String.joinWith ", " (Array.mapWithIndex (propCode true) arrProps) <>
           "])))"
         else
           "purust_core::Value::" <> structName <> "(perceus_ptr::PerceusPtr::new(" <> structName <> " { " <> fields <> (if Array.length props > 0 then ", " else "") <> "..Default::default() }))"
  Abs params body -> 
    let
      paramsArr = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)) (NonEmptyArray.toArray params)
    in genAbs renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (\_ -> Any) paramsArr) Any) body
  UncurriedAbs params body ->
    let
      paramsArr = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)) params
    in genAbs renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (\_ -> Any) paramsArr) Any) body
  UncurriedEffectAbs params body ->
    let
      paramsArr = map (\(Tuple mbId lvl) -> case mbId of
        Just (Ident n) -> sanitizeIdent n
        Nothing -> "lvl_" <> show (unwrap lvl)) params
    in genEffectAbs renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive paramsArr (Func (map (\_ -> Any) paramsArr) Any) body
  PrimUndefined -> "purust_core::Value::Record_a(perceus_ptr::PerceusPtr::new(crate::Record_a { ..Default::default() }))"
  CtorSaturated (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) fields ->
    case shareNullaries (nullaryValue valueEnums currentMod aritiesMap globalClassFields bound)
      (Set.union alive (Set.union (freeVariables expr) (Set.fromFoldable (Map.keys bound)))) expr of
      Just shared -> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock shared
      Nothing ->
        let
          modPrefix = getTyPrefix currentMod (Qualified mbMod (Ident tyNameStr))
          structKey = modPrefix <> sanitizeIdent tyNameStr
        in case Map.lookup structKey globalClassFields of
          Just classFields ->
            let
              structName = case mbMod of
                Just (ModuleName mn) ->
                   let mnStr = String.replaceAll (Pattern ".") (Replacement "_") mn
                   in if mnStr == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> mnStr <> "::" <> sanitizeIdent tyNameStr
                Nothing -> "crate::" <> sanitizeIdent tyNameStr
              structFieldsCode = String.joinWith ", " (Array.mapWithIndex (\i (Tuple _ val) ->
                let (Tuple fieldName expectedTy) = fromMaybe (Tuple ("field" <> show i) Any) (Array.index classFields i)
                    subsequent = Array.drop (i + 1) fields
                    aliveForV = Set.union alive (Array.foldl Set.union Set.empty (map (\(Tuple _ sv) -> freeVariables sv) subsequent))
                    valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForV false val
                    valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                    resCode = boxUnbox renames valueEnums globalClassFields currentMod expectedTy valTy valCode
                in recordFieldIdent renames fieldName <> ": " <> resCode
              ) fields)
            in "std::rc::Rc::new(" <> structName <> " { " <> structFieldsCode <> " })"
          Nothing ->
            let
               enumPrefix = case mbMod of
                 Just (ModuleName mn) ->
                    let mnStr = String.replaceAll (Pattern ".") (Replacement "_") mn
                    in if mnStr == currentMod then "crate::" else "Purs_" <> mnStr <> "::"
                 Nothing -> "crate::"
               enumName = sanitizeIdent tyNameStr
               ctorClean = sanitizeIdent ctorName
               operandType operand = codegenExprTypeWithValueEnums valueEnums currentMod false
                 (inferTypeExpr currentMod aritiesMap globalClassFields bound operand)
               source = consumedConstructorSource operandType
                 ("std::rc::Rc<" <> enumPrefix <> enumName <> ">") ctorName alive
                 (map (\(Tuple _ val) -> val) fields)
               values = map (\(Tuple _ val) -> val) fields
               candidates = ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound alive values
               transfer = do
                 name <- source
                 owned <- Array.find (\candidate -> candidate.source == name && candidate.constructor == enumPrefix <> enumName <> "::" <> ctorClean) candidates
                 rewritten <- traverse (rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound owned) values
                 pure { owned, rewritten }
               -- Evaluate every field before touching the old node. Keep the source
               -- alive even if a field stores it: get_mut then detects that alias.
               aliveForFields = case source of
                 Just name -> Set.insert name alive
                 Nothing -> alive

               renderFields fieldBound fieldAlive fieldValues = if Array.null fieldValues then "" else
                   "(" <> String.joinWith ", " (Array.mapWithIndex (\i val ->
                     let subsequent = Array.drop (i + 1) fieldValues
                         aliveForV = Set.union fieldAlive (Array.foldl Set.union Set.empty (map freeVariables subsequent))
                         valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound aliveForV false val
                         valTy = inferTypeExpr currentMod aritiesMap globalClassFields fieldBound val
                         ctorFqn = (case mbMod of
                           Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                           Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_") <> sanitizeIdent ctorName
                         expectedFieldTy = case Map.lookup ctorFqn aritiesMap of
                           Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) i)
                           Nothing -> Any
                     in boxUnbox renames valueEnums globalClassFields currentMod expectedFieldTy valTy valCode
                   ) fieldValues) <> ")"
               ctorModule = case mbMod of
                 Just (ModuleName mn) -> mn
                 Nothing -> currentMod
               constructed = enumPrefix <> enumName <> "::" <> ctorClean <> renderFields bound aliveForFields values
               fallback = case source of
                 Nothing -> "std::rc::Rc::new(" <> constructed <> ")"
                 Just name ->
                   "{ let _rebuilt = " <> constructed <> "; let mut _reused = " <> name <> "; " <>
                   "if let std::option::Option::Some(_slot) = std::rc::Rc::get_mut(&mut _reused) { " <>
                   "*_slot = _rebuilt; _reused } else { std::rc::Rc::new(_rebuilt) } }"
            in if isValueEnum valueEnums ctorModule tyNameStr then constructed else case transfer of
                 Nothing -> fallback
                 Just { owned, rewritten } ->
                   let fieldBound = bindOwnedFields owned bound
                       representation value = codegenExprTypeWithValueEnums valueEnums currentMod false
                         (inferTypeExpr currentMod aritiesMap globalClassFields fieldBound value)
                       update = do
                         index <- scalarFieldUpdate valueEnums
                           (codegenExprTypeWithValueEnums valueEnums currentMod false) representation owned rewritten
                         value <- Array.index values index
                         pure { index, value }
                       rebuilt = enumPrefix <> enumName <> "::" <> ctorClean <>
                         renderFields fieldBound alive rewritten
                   in case update of
                     Just { index, value } ->
                       let valueCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop)
                             aritiesMap globalClassFields bound aliveForFields false value
                           pattern = owned.constructor <> "(" <> String.joinWith ", "
                             (Array.mapWithIndex (\i _ -> if i == index then "_updated_field" else "_") owned.names) <> ")"
                       in "{ let _new_field = " <> valueCode <> "; let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                          "if let std::option::Option::Some(" <> pattern <> ") = std::rc::Rc::get_mut(&mut " <> owned.source <> ") { " <>
                          "*_updated_field = _new_field; " <> owned.source <> " } else " <> fallback <> " }"
                     Nothing -> "{ let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                      "let _taken = std::rc::Rc::get_mut(&mut " <> owned.source <> ").and_then(|node| node.__purust_take()); " <>
                      "match _taken { std::option::Option::Some(" <> ownedFieldsPattern owned <> ") => { let _rebuilt = " <> rebuilt <> "; " <>
                      "*std::rc::Rc::get_mut(&mut " <> owned.source <> ").unwrap() = _rebuilt; " <> owned.source <> " }, " <>
                      "std::option::Option::None => " <> fallback <> ", _ => unreachable!() } }"
  CtorDef _ (ProperName tyNameStr) (Ident ctorName) fields -> 
      let rustCtor = "crate::" <> sanitizeIdent tyNameStr <> "::" <> sanitizeIdent ctorName
          len = Array.length fields
          ctorTy = fromMaybe Any (Map.lookup (currentMod <> "_" <> sanitizeIdent ctorName) aritiesMap)
          argTys = extractAllArgTypes ctorTy
          retTy = extractFinalRetType ctorTy
          retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true retTy
          argNames = Array.mapWithIndex (\i _ -> "a" <> show i) fields
          argsCode = String.joinWith ", " (Array.mapWithIndex (\i a -> "mut " <> a <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index argTys i))) argNames)
          innerCall = "std::rc::Rc::new(" <> rustCtor <> "(" <> String.joinWith ", " argNames <> "))"
      in if len == 0 then
           if isValueEnum valueEnums currentMod tyNameStr then rustCtor else "std::rc::Rc::new(" <> rustCtor <> ")"
         else if len <= maxNativeFunctionArity then "purust_core::Func" <> show len <> "::Static(|" <> argsCode <> "| -> " <> retTyStr <> " { " <> innerCall <> " } as fn(" <> String.joinWith ", " (map (\i -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index argTys i))) (Array.range 0 (len - 1))) <> ") -> " <> retTyStr <> ")"
         else "/* ERROR: Ctor with > 12 fields */ std::rc::Rc::new(" <> rustCtor <> ")"

  LetRec _ binds body ->
    let
      bindsArray = NonEmptyArray.toArray binds
      
      declCode = String.joinWith "\n    " (map (\(Tuple (Ident n) _) -> 
          "let mut " <> sanitizeIdent n <> " = purust_core::Value::Thunk(perceus_ptr::PerceusPtr::new(crate::Thunk { ..Default::default() }));"
        ) bindsArray)
      
      evalCode = String.joinWith "\n    " (Array.mapWithIndex (\i (Tuple (Ident n) val) -> 
          let clonesCode = String.joinWith "\n        " (map (\(Tuple (Ident cn) _) -> 
                  "let mut " <> sanitizeIdent cn <> " = " <> sanitizeIdent cn <> ".clone();"
                ) bindsArray)
              subsequentVals = Array.drop (i + 1) bindsArray
              varsSubsequent = Array.foldl (\acc (Tuple _ v) -> Set.union acc (freeVariables v)) Set.empty subsequentVals
              bindsVarsForAlive = Array.foldl (\acc (Tuple (Ident bn) _) -> Set.insert (sanitizeIdent bn) acc) Set.empty bindsArray
              aliveForVal = Set.union alive (Set.union bindsVarsForAlive (Set.union (freeVariables body) varsSubsequent))
              
              valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              lrAbs = extractLetRecAbs valTy val
              isSelfRecursive = Set.member (sanitizeIdent n) (freeVariables val)
              isTCO = isSelfRecursive && isJust lrAbs
                
          in if isTCO then
               let lrInfo = case lrAbs of
                     Just info -> info
                     Nothing -> { params: [], argTypes: [], retType: Any, body: val, isUncurried: false }
                   allArgTypes = lrInfo.argTypes
                   retType = lrInfo.retType
                   paramsArr = lrInfo.params
                   dedupedParams = dedupArgs paramsArr
                   innerExprRaw = lrInfo.body
                   innerExpr = case stripCodegenWrappers innerExprRaw of
                     NeutralExpr (Let jmId jmLvl jmVal jmBody) ->
                       let jmName = case jmId of
                             Just (Ident jn) -> sanitizeIdent jn
                             Nothing -> "lvl_" <> show (unwrap jmLvl)
                       in fromMaybe innerExprRaw (inlineJoinThunk jmName jmVal jmBody)
                     _ -> innerExprRaw
                     
                   -- Saturated recursive calls use the loop/direct worker.
                   -- A singleton worker can also rebuild its first-class self
                   -- reference from its ordinary captures at each entry. Both
                   -- avoid thunk -> closure -> thunk cycles retaining the env.
                   needsSelfValue = not (directSelfCallsOnly (sanitizeIdent n) (Array.length allArgTypes) innerExpr)
                   rebuildSelf = needsSelfValue && Array.length bindsArray == 1
                     && Array.length allArgTypes <= maxNativeFunctionArity
                   omittedCaptures = Set.fromFoldable (dedupedParams <>
                     if not needsSelfValue || rebuildSelf
                       then [sanitizeIdent n] else [])
                   capturedSet = Set.difference (freeVariables val) omittedCaptures
                   capturedArr = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable capturedSet)
                   
                   -- A captured array read by index: the loop is also generated
                   -- over borrowed slices of that buffer (unboxed `&[i64]` when
                   -- all reads expect Int, plus boxed `&[Value]`).
                   viewCandidate = intViewCandidate valueEnums currentMod aritiesMap globalClassFields bound capturedArr innerExpr
                   intViewContext = viewCandidate >>= \vc -> if vc.emitIntView then Just { source: vc.source, arg: "__purust_view", boxed: false } else Nothing
                   boxedViewContext = map (\vc -> { source: vc.source, arg: "__purust_view", boxed: true }) viewCandidate

                   -- Inner function definition
                   fnName = sanitizeIdent n <> "_impl"
                   capturedArgs = map (\c -> "mut " <> sanitizeIdent c <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))) capturedArr
                   paramPairs = Array.zip dedupedParams allArgTypes
                   funcArgs = map (\(Tuple p ty) -> "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs
                   allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs)
                   
                   workerLoop = Just { name: sanitizeIdent n, params: dedupedParams, view: Nothing, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr }
                   viewLoop = Just { name: sanitizeIdent n, params: dedupedParams, view: intViewContext, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr }
                   bviewLoop = Just { name: sanitizeIdent n, params: dedupedParams, view: boxedViewContext, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr }
                   innerBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound paramPairs
                   loopBodyAlive = Set.fromFoldable (capturedArr <> if rebuildSelf then [sanitizeIdent n] else [])
                   bodyRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext workerLoop aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
                   bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr
                   boxedBody = if continuesLoop currentMod workerLoop innerExpr then bodyRaw
                     else boxUnbox renames valueEnums globalClassFields currentMod retType bodyTy bodyRaw
                   
                   retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true retType
                   boxedViewBodyMb = case intViewContext of
                     Just _ ->
                       let viewBodyRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext viewLoop aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
                       in Just (if continuesLoop currentMod viewLoop innerExpr then viewBodyRaw
                         else boxUnbox renames valueEnums globalClassFields currentMod retType (inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr) viewBodyRaw)
                     Nothing -> Nothing
                   boxedBViewBodyMb = case boxedViewContext of
                     Just _ ->
                       let bviewBodyRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext bviewLoop aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
                       in Just (if continuesLoop currentMod bviewLoop innerExpr then bviewBodyRaw
                         else boxUnbox renames valueEnums globalClassFields currentMod retType (inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr) bviewBodyRaw)
                     Nothing -> Nothing
                   selfReferenced = containsIdentifier (sanitizeIdent n) (boxedBody <> fromMaybe "" boxedViewBodyMb <> fromMaybe "" boxedBViewBodyMb)
                   selfBindingCode = if rebuildSelf && selfReferenced then
                     "let mut " <> sanitizeIdent n <> " = {\n        " <> capturedClones <> "\n        " <> finalBridgeCode <> "\n    };\n        "
                     else ""
                   fnCode = "fn " <> fnName <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> "loop {\n            break " <> boxedBody <> ";\n        }\n    }"
                   viewFnCode =
                     (case boxedViewBodyMb of
                       Just boxedViewBody ->
                         "fn " <> fnName <> "_view(__purust_view: &[i64], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> "loop {\n            break " <> boxedViewBody <> ";\n        }\n    }\n        "
                       Nothing -> "")
                     <> (case boxedBViewBodyMb of
                       Just boxedBViewBody ->
                         "fn " <> fnName <> "_bview(__purust_view: &[purust_core::Value], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        " <> selfBindingCode <> "loop {\n            break " <> boxedBViewBody <> ";\n        }\n    }"
                       Nothing -> "")
                   
                   -- Bridge closure
                   arity = Array.length paramPairs
                   bridgeCode = if arity > 0 && arity <= maxNativeFunctionArity then
                       let
                           argsDecl = String.joinWith ", " (map (\(Tuple p ty) -> "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs)
                           clones = String.joinWith "\n        " (map (\c -> "let mut " <> sanitizeIdent c <> " = " <> sanitizeIdent c <> ".clone();") capturedArr)
                           innerArgs = String.joinWith ", " (map sanitizeIdent capturedArr <> map sanitizeIdent dedupedParams)
                           innerCallGeneric = fnName <> "(" <> innerArgs <> ")"
                           innerCall = case viewCandidate of
                             Just vc | vc.emitIntView ->
                               "if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".int_array_now() { " <> fnName <> "_view(__purust_items.as_slice(), " <> innerArgs <> ") } else if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> innerArgs <> ") } else { " <> innerCallGeneric <> " }"
                             Just vc ->
                               "if let std::option::Option::Some(__purust_items) = " <> sanitizeIdent vc.source <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> innerArgs <> ") } else { " <> innerCallGeneric <> " }"
                             Nothing -> innerCallGeneric
                       in if Array.length capturedArr == 0 then
                            "purust_core::Func" <> show arity <> "::Static(|" <> argsDecl <> "| -> " <> codegenExprTypeWithValueEnums valueEnums currentMod true retType <> " {\n        " <> innerCall <> "\n    } as fn(" <> String.joinWith ", " (map (\(Tuple _ ty) -> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs) <> ") -> " <> codegenExprTypeWithValueEnums valueEnums currentMod true retType <> ")"
                          else
                            "purust_core::Func" <> show arity <> "::Shared(std::rc::Rc::new(move |" <> argsDecl <> "| -> " <> codegenExprTypeWithValueEnums valueEnums currentMod true retType <> " {\n        " <> clones <> "\n        " <> innerCall <> "\n    }))"
                     else "unimplemented!(\"LetRec arity > 12\")"
                     
                   finalBridgeCode = boxUnbox renames valueEnums globalClassFields currentMod Any valTy bridgeCode
                   capturedClones = String.joinWith "\n        " (map (\c -> "let mut " <> sanitizeIdent c <> " = " <> sanitizeIdent c <> ".clone();") capturedArr)
               in "let val_" <> sanitizeIdent n <> " = {\n        " <> clonesCode <> "\n        " <> capturedClones <> "\n        " <> fnCode <> "\n        " <> viewFnCode <> "\n        " <> finalBridgeCode <> "\n    };"
             else
               let valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForVal false val
                   boxedValCode = boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode
               in "let val_" <> sanitizeIdent n <> " = {\n        " <> clonesCode <> "\n        " <> boxedValCode <> "\n    };"
        ) bindsArray)
        
      mutCode = String.joinWith "\n    " (map (\(Tuple (Ident n) _) -> 
          "if let purust_core::Value::Thunk(ref thunk) = " <> sanitizeIdent n <> " {\n" <>
          "    assert!(thunk.value.set(val_" <> sanitizeIdent n <> ").is_ok(), \"recursive value initialized twice\");\n" <>
          "} else { unreachable!() }"
        ) bindsArray)
        
      newMbLoop = case mbLoop of
        Just l | Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == l.name) bindsArray -> Nothing
        _ -> mbLoop
      directSingletonLetRec = case bindsArray of
        [ Tuple (Ident n) val ] ->
          let nSan = sanitizeIdent n
              valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
              isSelfRecursive = Set.member nSan (freeVariables val)
          in case extractLetRecAbs valTy val of
            Just lrInfo | isSelfRecursive && Array.length lrInfo.argTypes > 0 ->
              let allArgTypes = lrInfo.argTypes
                  retType = lrInfo.retType
                  arity = Array.length allArgTypes
                  paramsArr = lrInfo.params
                  innerExprRaw = lrInfo.body
                  innerExpr = case stripCodegenWrappers innerExprRaw of
                    NeutralExpr (Let jmId jmLvl jmVal jmBody) ->
                      let jmName = case jmId of
                            Just (Ident jn) -> sanitizeIdent jn
                            Nothing -> "lvl_" <> show (unwrap jmLvl)
                      in fromMaybe innerExprRaw (inlineJoinThunk jmName jmVal jmBody)
                    _ -> innerExprRaw
                  needsSelfValue = not (directSelfCallsOnly nSan arity innerExpr)
                  extractSelfCallArgs e = case stripCodegenWrappers e of
                    NeutralExpr (App fn callArgs)
                      | localVarName fn == Just nSan
                      , NonEmptyArray.length callArgs == arity ->
                          Just (NonEmptyArray.toArray callArgs)
                    NeutralExpr (UncurriedApp fn callArgs)
                      | localVarName fn == Just nSan
                      , Array.length callArgs == arity ->
                          Just callArgs
                    _ -> Nothing
                  matchBodyCall = case extractSelfCallArgs body of
                    Just callArgs
                      | not (Set.member nSan (Array.foldl Set.union Set.empty (map freeVariables callArgs))) ->
                          Just (Left callArgs)
                    _ -> case stripCodegenWrappers body of
                      NeutralExpr (Let bMbId bLvl callExpr restBody)
                        | Just callArgs <- extractSelfCallArgs callExpr
                        , not (Set.member nSan (Array.foldl Set.union Set.empty (map freeVariables callArgs)))
                        , not (Set.member nSan (freeVariables restBody)) ->
                            Just (Right { bMbId, bLvl, callExpr, callArgs, restBody })
                      _ -> Nothing
                  emitWorkerAndBody =
                    let dedupedParams = dedupArgs paramsArr
                        omittedCaptures = Set.fromFoldable (Array.snoc dedupedParams nSan)
                        capturedSet = Set.difference (freeVariables val) omittedCaptures
                        capturedArr = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable capturedSet)
                        viewCandidate = intViewCandidate valueEnums currentMod aritiesMap globalClassFields bound capturedArr innerExpr
                        intViewContext = viewCandidate >>= \vc -> if vc.emitIntView then Just { source: vc.source, arg: "__purust_view", boxed: false } else Nothing
                        boxedViewContext = map (\vc -> { source: vc.source, arg: "__purust_view", boxed: true }) viewCandidate
                        fnName = nSan <> "_impl"
                        capturedArgs = map (\c -> "mut " <> sanitizeIdent c <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))) capturedArr
                        paramPairs = Array.zip dedupedParams allArgTypes
                        funcArgs = map (\(Tuple p ty) -> "mut " <> sanitizeIdent p <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) paramPairs
                        allArgsCode = String.joinWith ", " (capturedArgs <> funcArgs)
                        workerLoop = Just { name: nSan, params: dedupedParams, view: Nothing, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr }
                        viewLoop = Just { name: nSan, params: dedupedParams, view: intViewContext, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr }
                        bviewLoop = Just { name: nSan, params: dedupedParams, view: boxedViewContext, tco: true, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr }
                        innerBound = Array.foldl (\b (Tuple p ty) -> Map.insert (sanitizeIdent p) ty b) bound paramPairs
                        loopBodyAlive = Set.fromFoldable capturedArr
                        bodyRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext workerLoop aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
                        bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr
                        boxedBody = if continuesLoop currentMod workerLoop innerExpr then bodyRaw
                          else boxUnbox renames valueEnums globalClassFields currentMod retType bodyTy bodyRaw
                        retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true retType
                        boxedViewBodyMb = case intViewContext of
                          Just _ ->
                            let viewBodyRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext viewLoop aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
                            in Just (if continuesLoop currentMod viewLoop innerExpr then viewBodyRaw
                              else boxUnbox renames valueEnums globalClassFields currentMod retType (inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr) viewBodyRaw)
                          Nothing -> Nothing
                        boxedBViewBodyMb = case boxedViewContext of
                          Just _ ->
                            let bviewBodyRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext bviewLoop aritiesMap globalClassFields innerBound loopBodyAlive false innerExpr
                            in Just (if continuesLoop currentMod bviewLoop innerExpr then bviewBodyRaw
                              else boxUnbox renames valueEnums globalClassFields currentMod retType (inferTypeExpr currentMod aritiesMap globalClassFields innerBound innerExpr) bviewBodyRaw)
                          Nothing -> Nothing
                        fnCode = "fn " <> fnName <> "(" <> allArgsCode <> ") -> " <> retTyStr <> " {\n        loop {\n            break " <> boxedBody <> ";\n        }\n    }"
                        viewFnCode =
                          (case boxedViewBodyMb of
                            Just boxedViewBody -> "fn " <> fnName <> "_view(__purust_view: &[i64], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        loop {\n            break " <> boxedViewBody <> ";\n        }\n    }\n    "
                            Nothing -> "")
                          <> (case boxedBViewBodyMb of
                            Just boxedBViewBody -> "fn " <> fnName <> "_bview(__purust_view: &[purust_core::Value], " <> allArgsCode <> ") -> " <> retTyStr <> " {\n        loop {\n            break " <> boxedBViewBody <> ";\n        }\n    }"
                            Nothing -> "")
                        emitDirectCall callArgs aliveAfterCall =
                          let argsFree = map freeVariables callArgs
                              allArgsFvs = Array.foldl Set.union Set.empty argsFree
                              aliveForCaps = Set.union aliveAfterCall allArgsFvs
                              capDecls = Array.mapWithIndex (\i c ->
                                let cSan = sanitizeIdent c
                                    exprStr = if Set.member c aliveForCaps then cSan <> ".clone()" else cSan
                                in "let __lr_cap_" <> show i <> " = " <> exprStr <> ";"
                              ) capturedArr
                              argDecls = Array.mapWithIndex (\i arg ->
                                let subVars = Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree)
                                    aAlive = Set.union aliveAfterCall subVars
                                    aRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aAlive false arg
                                    aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                    pTy = fromMaybe Any (Array.index allArgTypes i)
                                in "let __lr_arg_" <> show i <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy aTy aRaw <> ";"
                              ) callArgs
                              capRefs = Array.mapWithIndex (\i _ -> "__lr_cap_" <> show i) capturedArr
                              argRefs = Array.mapWithIndex (\i _ -> "__lr_arg_" <> show i) callArgs
                              allRefs = String.joinWith ", " (capRefs <> argRefs)
                              callSite = case viewCandidate of
                                Just vc ->
                                  case Array.findIndex (_ == vc.source) capturedArr of
                                    Just srcIdx | vc.emitIntView ->
                                      "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".int_array_now() { " <> fnName <> "_view(__purust_items.as_slice(), " <> allRefs <> ") } else if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> allRefs <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
                                    Just srcIdx ->
                                      "if let std::option::Option::Some(__purust_items) = __lr_cap_" <> show srcIdx <> ".boxed_array_now() { " <> fnName <> "_bview(__purust_items.as_slice(), " <> allRefs <> ") } else { " <> fnName <> "(" <> allRefs <> ") }"
                                    Nothing -> fnName <> "(" <> allRefs <> ")"
                                Nothing -> fnName <> "(" <> allRefs <> ")"
                          in "{\n        " <> String.joinWith "\n        " (capDecls <> argDecls) <> "\n        " <> callSite <> "\n    }"
                    in case matchBodyCall of
                      Just (Left callArgs) ->
                        let expectedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound body
                            directCall = boxUnbox renames valueEnums globalClassFields currentMod expectedTy retType (emitDirectCall callArgs alive)
                        in Just ("{\n    " <> fnCode <> "\n    " <> viewFnCode <> "\n    " <> directCall <> "\n}")
                      Just (Right { bMbId, bLvl, callExpr, callArgs, restBody }) ->
                        let bName = case bMbId of
                              Just (Ident bn) -> sanitizeIdent bn
                              Nothing -> "lvl_" <> show (unwrap bLvl)
                            restVars = freeVariables restBody
                            callTy = inferTypeExpr currentMod aritiesMap globalClassFields bound callExpr
                            directCall = boxUnbox renames valueEnums globalClassFields currentMod callTy retType (emitDirectCall callArgs (Set.union alive restVars))
                            deadStmt = if Set.member bName restVars then "" else "    drop(" <> bName <> ");\n"
                            restBound = Map.insert bName callTy bound
                            restMbLoop = case newMbLoop of
                              Just l | l.name == bName -> Nothing
                              _ -> newMbLoop
                            restCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext restMbLoop aritiesMap globalClassFields restBound alive inEffectBlock restBody
                        in Just ("{\n    " <> fnCode <> "\n    " <> viewFnCode <> "\n    let mut " <> bName <> " = " <> directCall <> ";\n" <> deadStmt <> "    " <> restCode <> "\n}")
                      Nothing | directSelfCallsOnly nSan arity body ->
                        let bodyLoop = Just { name: nSan, params: dedupedParams, view: Nothing, tco: false, impl: Just { name: fnName, result: retType, paramTypes: allArgTypes }, captures: map sanitizeIdent capturedArr }
                            bodyAlive = Set.union alive (Set.fromFoldable capturedArr)
                            bodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext bodyLoop aritiesMap globalClassFields bound bodyAlive inEffectBlock body
                        in Just ("{\n    " <> fnCode <> "\n    " <> bodyCode <> "\n}")
                      Nothing -> Nothing
              in if needsSelfValue then Nothing else emitWorkerAndBody
            _ -> Nothing
        _ -> Nothing
    in case directSingletonLetRec of
      Just fastLetRec -> fastLetRec
      Nothing ->
        let bodyCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext newMbLoop aritiesMap globalClassFields bound alive inEffectBlock body
        in "{\n    " <> declCode <> "\n    " <> evalCode <> "\n    " <> mutCode <> "\n    " <> bodyCode <> "\n}"

  EffectDefer inner -> codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock inner
  Fail _ -> "unimplemented!() /* Unsupported Expr: Fail */"


isEffectNode :: NeutralExpr -> Boolean
isEffectNode (NeutralExpr e) = case e of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  PrimEffect _ -> true
  UncurriedEffectApp _ _ -> true
  Let _ _ _ body -> isEffectNode body
  LetRec _ _ body -> isEffectNode body
  Typed _ inner -> isEffectNode inner
  EffectDefer inner -> isEffectNode inner
  _ -> false

directNowEffectCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { target :: String, paramTypes :: Maybe (Array ExprType) }
directNowEffectCall currentMod fn args = do
  name <- directCallName currentMod fn
  let stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::" else "Purs_Control_Monad_ST_Internal::"
      refPrefix = if currentMod == "Effect_Ref" then "crate::" else "Purs_Effect_Ref::"
      arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
      fn1Any = Func [ Any ] Any
  case name, Array.length args of
    "Control_Monad_ST_Internal_new", 1 -> Just { target: stPrefix <> "Control_Monad_ST_Internal_new_now", paramTypes: Nothing }
    "Control_Monad_ST_Internal_read", 1 -> Just { target: stPrefix <> "Control_Monad_ST_Internal_read_now", paramTypes: Nothing }
    "Control_Monad_ST_Internal_write", 2 -> Just { target: stPrefix <> "Control_Monad_ST_Internal_write_now", paramTypes: Nothing }
    "Control_Monad_ST_Internal_modifyImpl", 2 -> Just { target: stPrefix <> "Control_Monad_ST_Internal_modifyImpl_now", paramTypes: Just [ fn1Any, Any ] }
    "Effect_Ref__new", 1 -> Just { target: refPrefix <> "Effect_Ref__new_now", paramTypes: Nothing }
    "Effect_Ref_new", 1 -> Just { target: refPrefix <> "Effect_Ref__new_now", paramTypes: Nothing }
    "Effect_Ref_read", 1 -> Just { target: refPrefix <> "Effect_Ref_read_now", paramTypes: Nothing }
    "Effect_Ref_write", 2 -> Just { target: refPrefix <> "Effect_Ref_write_now", paramTypes: Nothing }
    "Effect_Ref_modifyImpl", 2 -> Just { target: refPrefix <> "Effect_Ref_modifyImpl_now", paramTypes: Just [ fn1Any, Any ] }
    "Data_Array_ST_unsafeFreeze", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_unsafeFreeze_now", paramTypes: Nothing }
    "Data_Array_ST_unsafeThaw", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_unsafeThaw_now", paramTypes: Nothing }
    "Data_Array_ST_freeze", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_freeze_now", paramTypes: Nothing }
    "Data_Array_ST_thaw", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_thaw_now", paramTypes: Nothing }
    "Data_Array_ST_clone", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_clone_now", paramTypes: Nothing }
    "Data_Array_ST_length", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_length_now", paramTypes: Nothing }
    "Data_Array_ST_poke", 3 -> Just { target: arrStPrefix <> "Data_Array_ST_poke_now", paramTypes: Just [ Int, Any, Any ] }
    "Data_Array_ST_push", 2 -> Just { target: arrStPrefix <> "Data_Array_ST_push_now", paramTypes: Nothing }
    "Data_Array_ST_pushAll", 2 -> Just { target: arrStPrefix <> "Data_Array_ST_pushAll_now", paramTypes: Nothing }
    "Data_Array_ST_splice", 4 -> Just { target: arrStPrefix <> "Data_Array_ST_splice_now", paramTypes: Just [ Int, Int, Any, Any ] }
    _, _ -> Nothing

directUncurriedEffectCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { target :: String, paramTypes :: Maybe (Array ExprType) }
directUncurriedEffectCall currentMod fn args = do
  name <- directCallName currentMod fn
  let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
  case name, Array.length args of
    "Data_Array_ST_new", 0 -> Just { target: arrStPrefix <> "Data_Array_ST_new_now", paramTypes: Nothing }
    "Data_Array_ST_unsafeFreezeImpl", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_unsafeFreeze_now", paramTypes: Nothing }
    "Data_Array_ST_unsafeThawImpl", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_unsafeThaw_now", paramTypes: Nothing }
    "Data_Array_ST_freezeImpl", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_freeze_now", paramTypes: Nothing }
    "Data_Array_ST_thawImpl", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_thaw_now", paramTypes: Nothing }
    "Data_Array_ST_cloneImpl", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_clone_now", paramTypes: Nothing }
    "Data_Array_ST_lengthImpl", 1 -> Just { target: arrStPrefix <> "Data_Array_ST_length_now", paramTypes: Nothing }
    "Data_Array_ST_pokeImpl", 3 -> Just { target: arrStPrefix <> "Data_Array_ST_poke_now", paramTypes: Just [ Int, Any, Any ] }
    "Data_Array_ST_pushImpl", 2 -> Just { target: arrStPrefix <> "Data_Array_ST_push_now", paramTypes: Nothing }
    "Data_Array_ST_pushAllImpl", 2 -> Just { target: arrStPrefix <> "Data_Array_ST_pushAll_now", paramTypes: Nothing }
    "Data_Array_ST_spliceImpl", 4 -> Just { target: arrStPrefix <> "Data_Array_ST_splice_now", paramTypes: Just [ Int, Int, Any, Any ] }
    _, _ -> Nothing

data InlineEffectLoop
  = InlineForLoop NeutralExpr NeutralExpr NeutralExpr
  | InlineWhileLoop NeutralExpr NeutralExpr
  | InlineUntilLoop NeutralExpr
  | InlineForeachLoop NeutralExpr NeutralExpr

inlineEffectLoopCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe InlineEffectLoop
inlineEffectLoopCall currentMod fn args = do
  name <- directCallName currentMod fn
  case name, args of
    "Control_Monad_ST_Internal_for", [ lo, hi, body ] -> Just (InlineForLoop lo hi body)
    "Effect_forE", [ lo, hi, body ] -> Just (InlineForLoop lo hi body)
    "Control_Monad_ST_Internal_while", [ cond, body ] -> Just (InlineWhileLoop cond body)
    "Effect_whileE", [ cond, body ] -> Just (InlineWhileLoop cond body)
    "Effect_untilE", [ cond ] -> Just (InlineUntilLoop cond)
    "Control_Monad_ST_Internal_foreach", [ arr, body ] -> Just (InlineForeachLoop arr body)
    "Effect_foreachE", [ arr, body ] -> Just (InlineForeachLoop arr body)
    _, _ -> Nothing

inlineRefModifyCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { kind :: String, fnPrefix :: String, cb :: NeutralExpr, ref :: NeutralExpr }
inlineRefModifyCall currentMod fn args = do
  name <- directCallName currentMod fn
  let stPrefix = if currentMod == "Control_Monad_ST_Internal" then "crate::Control_Monad_ST_Internal_" else "Purs_Control_Monad_ST_Internal::Control_Monad_ST_Internal_"
      refPrefix = if currentMod == "Effect_Ref" then "crate::Effect_Ref_" else "Purs_Effect_Ref::Effect_Ref_"
  case name, args of
    "Effect_Ref_modify_", [ cb, ref ] -> Just { kind: "modify_", fnPrefix: refPrefix, cb, ref }
    "Effect_Ref_modify", [ cb, ref ] -> Just { kind: "modify", fnPrefix: refPrefix, cb, ref }
    "Effect_Ref_modifyImpl", [ cb, ref ] -> Just { kind: "modifyImpl", fnPrefix: refPrefix, cb, ref }
    "Control_Monad_ST_Internal_modifyImpl", [ cb, ref ] -> Just { kind: "modifyImpl", fnPrefix: stPrefix, cb, ref }
    _, _ -> Nothing

stripEffectWrappers :: NeutralExpr -> NeutralExpr
stripEffectWrappers e@(NeutralExpr syntax) = case syntax of
  EffectDefer inner -> stripEffectWrappers inner
  Typed _ inner -> stripEffectWrappers inner
  Syn.TypeApp inner _ -> stripEffectWrappers inner
  _ -> e

stripEffectLambda :: NeutralExpr -> NeutralExpr
stripEffectLambda e@(NeutralExpr syntax) = case syntax of
  EffectDefer inner -> stripEffectLambda inner
  Abs _ inner -> stripEffectLambda inner
  UncurriedEffectAbs _ inner -> stripEffectLambda inner
  Let ident l v innerBody -> NeutralExpr (Let ident l v (stripEffectLambda innerBody))
  LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripEffectLambda innerBody))
  Typed ty inner -> NeutralExpr (Typed ty (stripEffectLambda inner))
  _ -> e

inlineEffectLet :: String -> String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineEffectLet currentMod letName letVal letBody
  | executesInEffectBlock currentMod letVal =
      if localVarName letBody == Just letName then
        Just letVal
      else case stripEffectWrappers letBody of
        NeutralExpr (EffectBind ebMbId ebLvl ebVal ebCont)
          | localVarName ebVal == Just letName
          , not (Set.member letName (freeVariables ebCont)) ->
              Just (NeutralExpr (EffectBind ebMbId ebLvl letVal ebCont))
        _ -> Nothing
  | otherwise = Nothing

isMaybeNothing :: String -> NeutralExpr -> Boolean
isMaybeNothing currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) -> true
  _ -> directCallName currentMod expr == Just "Data_Maybe_Nothing"

extractPeekImplCall :: String -> NeutralExpr -> Maybe { idx :: NeutralExpr, arr :: NeutralExpr }
extractPeekImplCall currentMod expr = case stripCodegenWrappers expr of
  NeutralExpr (UncurriedEffectApp fn [ justArg, nothingArg, idx, arr ])
    | directCallName currentMod fn == Just "Data_Array_ST_peekImpl"
    , directCallName currentMod justArg == Just "Data_Maybe_Just"
    , isMaybeNothing currentMod nothingArg ->
        Just { idx, arr }
  _ -> Nothing

isMaybeTagTest :: String -> String -> NeutralExpr -> Boolean
isMaybeTagTest expectedCtor varName cond = case stripCodegenWrappers cond of
  NeutralExpr (PrimOp (Op1 (OpIsTag (Qualified _ (Ident ctor))) base)) ->
    ctor == expectedCtor && localVarName base == Just varName
  _ -> false

replaceJustField :: String -> String -> NeutralExpr -> Maybe NeutralExpr
replaceJustField targetVar replacementVar = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  go (NeutralExpr syntax) = case syntax of
    Accessor base (GetCtorField _ _ (ProperName "Maybe") (Ident "Just") _ 0)
      | localVarName base == Just targetVar ->
          Just (NeutralExpr (Local (Just (Ident replacementVar)) (Level (-1))))
    Local mbId lvl ->
      if identNameOf mbId lvl == targetVar then Nothing
      else Just (NeutralExpr (Local mbId lvl))
    Var q -> Just (NeutralExpr (Var q))
    Lit lit -> case lit of
      LitArray xs -> NeutralExpr <<< Lit <<< LitArray <$> traverse go xs
      LitRecord ps -> NeutralExpr <<< Lit <<< LitRecord <$> traverse (\(Prop k v) -> Prop k <$> go v) ps
      _ -> Just (NeutralExpr (Lit lit))
    App fn args -> (\f as -> NeutralExpr (App f as)) <$> go fn <*> traverse go args
    UncurriedApp fn args -> (\f as -> NeutralExpr (UncurriedApp f as)) <$> go fn <*> traverse go args
    UncurriedEffectApp fn args -> (\f as -> NeutralExpr (UncurriedEffectApp f as)) <$> go fn <*> traverse go args
    Accessor base acc -> (\b -> NeutralExpr (Accessor b acc)) <$> go base
    Update base props -> (\b ps -> NeutralExpr (Update b ps)) <$> go base <*> traverse (\(Prop k v) -> Prop k <$> go v) props
    CtorSaturated q ct tn cn fields ->
      (\fs -> NeutralExpr (CtorSaturated q ct tn cn fs)) <$> traverse (\(Tuple k v) -> Tuple k <$> go v) fields
    CtorDef ct tn cn fields -> Just (NeutralExpr (CtorDef ct tn cn fields))
    PrimOp op -> case op of
      Op1 op1 a -> (\a' -> NeutralExpr (PrimOp (Op1 op1 a'))) <$> go a
      Op2 op2 a b -> (\a' b' -> NeutralExpr (PrimOp (Op2 op2 a' b'))) <$> go a <*> go b
    PrimEffect eff -> case eff of
      EffectRefNew a -> (\a' -> NeutralExpr (PrimEffect (EffectRefNew a'))) <$> go a
      EffectRefRead a -> (\a' -> NeutralExpr (PrimEffect (EffectRefRead a'))) <$> go a
      EffectRefWrite a b -> (\a' b' -> NeutralExpr (PrimEffect (EffectRefWrite a' b'))) <$> go a <*> go b
    PrimUndefined -> Just (NeutralExpr PrimUndefined)
    Branch branches def ->
      (\bs d -> NeutralExpr (Branch bs d)) <$> traverse (\(Pair c b) -> Pair <$> go c <*> go b) branches <*> go def
    Fail msg -> Just (NeutralExpr (Fail msg))
    Typed ty inner -> NeutralExpr <<< Typed ty <$> go inner
    Syn.TypeApp inner tys -> (\i -> NeutralExpr (Syn.TypeApp i tys)) <$> go inner
    EffectDefer inner -> NeutralExpr <<< EffectDefer <$> go inner
    EffectPure inner -> NeutralExpr <<< EffectPure <$> go inner
    EffectBind mbId lvl v b -> do
      v' <- go v
      let bName = identNameOf mbId lvl
      b' <- if bName == targetVar then Just b else go b
      pure (NeutralExpr (EffectBind mbId lvl v' b'))
    Let mbId lvl v b -> do
      v' <- go v
      let bName = identNameOf mbId lvl
      b' <- if bName == targetVar then Just b else go b
      pure (NeutralExpr (Let mbId lvl v' b'))
    LetRec lvl binds b ->
      if Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == targetVar) (NonEmptyArray.toArray binds) then
        Just (NeutralExpr (LetRec lvl binds b))
      else
        (\bs b' -> NeutralExpr (LetRec lvl bs b')) <$> traverse (\(Tuple i v) -> Tuple i <$> go v) binds <*> go b
    Abs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) (NonEmptyArray.toArray params) then
        Just (NeutralExpr (Abs params b))
      else NeutralExpr <<< Abs params <$> go b
    UncurriedAbs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) params then
        Just (NeutralExpr (UncurriedAbs params b))
      else NeutralExpr <<< UncurriedAbs params <$> go b
    UncurriedEffectAbs params b ->
      if Array.any (\(Tuple mbId lvl) -> identNameOf mbId lvl == targetVar) params then
        Just (NeutralExpr (UncurriedEffectAbs params b))
      else NeutralExpr <<< UncurriedEffectAbs params <$> go b

extractFusedPeekBranch :: String -> String -> NeutralExpr -> Maybe { justArm :: NeutralExpr, nothingArm :: NeutralExpr }
extractFusedPeekBranch bName fieldVar cont = case stripCodegenWrappers cont of
  NeutralExpr (Branch branches def) -> case NonEmptyArray.toArray branches of
    [ Pair c1 a1, Pair c2 a2 ]
      | isMaybeTagTest "Just" bName c1 && isMaybeTagTest "Nothing" bName c2
      , not (Set.member bName (freeVariables a2)) -> do
          justArm <- replaceJustField bName fieldVar a1
          pure { justArm, nothingArm: a2 }
      | isMaybeTagTest "Nothing" bName c1 && isMaybeTagTest "Just" bName c2
      , not (Set.member bName (freeVariables a1)) -> do
          justArm <- replaceJustField bName fieldVar a2
          pure { justArm, nothingArm: a1 }
    [ Pair c1 a1 ]
      | isMaybeTagTest "Just" bName c1
      , not (Set.member bName (freeVariables def)) -> do
          justArm <- replaceJustField bName fieldVar a1
          pure { justArm, nothingArm: def }
      | isMaybeTagTest "Nothing" bName c1
      , not (Set.member bName (freeVariables a1)) -> do
          justArm <- replaceJustField bName fieldVar def
          pure { justArm, nothingArm: a1 }
    _ -> Nothing
  _ -> Nothing

extractStateValueBody :: NeutralExpr -> Maybe { lets :: Array { name :: String, val :: NeutralExpr }, stateExpr :: NeutralExpr, valueExpr :: NeutralExpr }
extractStateValueBody = go []
  where
  go acc e = case stripCodegenWrappers e of
    NeutralExpr (Let mbId lvl v b) ->
      let nm = case mbId of
            Just (Ident n) -> sanitizeIdent n
            Nothing -> "lvl_" <> show (unwrap lvl)
      in go (Array.snoc acc { name: nm, val: v }) b
    NeutralExpr (Lit (LitRecord props))
      | Array.length props == 2 -> do
          Prop _ stateExpr <- Array.find (\(Prop k _) -> k == "state") props
          Prop _ valueExpr <- Array.find (\(Prop k _) -> k == "value") props
          pure { lets: acc, stateExpr, valueExpr }
    _ -> Nothing

emitInlineRefModify ::
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  { kind :: String, fnPrefix :: String, cb :: NeutralExpr, ref :: NeutralExpr } ->
  String
emitInlineRefModify renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive spec =
  case stripCodegenWrappers spec.cb of
    NeutralExpr (Abs params cbBody)
      | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
          let pName = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
              cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound spec.cb
              pTy = fromMaybe Any (Array.head (extractAllArgTypes cbTy))
              aliveForRef = Set.union alive (Set.delete pName (freeVariables cbBody))
              refRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForRef false spec.ref
              refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) refRaw
              cbBound = if pName == "_" then bound else Map.insert pName pTy bound
              paramBind = if pName == "_" then "let _ = __purust_ref_cur;\n" else "let mut " <> pName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod pTy Any "__purust_ref_cur" <> ";\n"
          in case spec.kind, extractStateValueBody cbBody of
            "modifyImpl", Just sv ->
              let
                renderLets st idx = case Array.index sv.lets idx of
                  Nothing ->
                    let stateAlive = Set.union alive (freeVariables sv.valueExpr)
                        stateRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields st.bound stateAlive false sv.stateExpr
                        stateCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.stateExpr) stateRaw
                        valRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields st.bound alive false sv.valueExpr
                        valCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields st.bound sv.valueExpr) valRaw
                    in st.code <> "    (" <> stateCode <> ", " <> valCode <> ")"
                  Just entry ->
                    let restVars = Array.foldl (\acc l -> Set.union acc (freeVariables l.val)) (Set.union (freeVariables sv.stateExpr) (freeVariables sv.valueExpr)) (Array.drop (idx + 1) sv.lets)
                        entryAlive = Set.union alive restVars
                        entryCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields st.bound entryAlive false entry.val
                        entryTy = inferTypeExpr currentMod aritiesMap globalClassFields st.bound entry.val
                        deadStmt = if Set.member entry.name restVars then "" else "    drop(" <> entry.name <> ");\n"
                    in renderLets { code: st.code <> "    let mut " <> entry.name <> " = " <> entryCode <> ";\n" <> deadStmt, bound: Map.insert entry.name entryTy st.bound } (idx + 1)
                svBody = renderLets { code: paramBind, bound: cbBound } 0
              in "{\n    let __purust_ref = " <> refCode <> ";\n    " <> spec.fnPrefix <> "modifyImpl_sv(|mut __purust_ref_cur: crate::UnknownType| -> (crate::UnknownType, crate::UnknownType) {\n    " <> svBody <> "\n    }, __purust_ref)\n}"
            _, _ ->
              let bodyRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields cbBound alive false cbBody
                  bodyCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields cbBound cbBody) bodyRaw
                  helperName = case spec.kind of
                    "modify_" -> spec.fnPrefix <> "modify__inline"
                    "modify" -> spec.fnPrefix <> "modify_inline"
                    _ -> spec.fnPrefix <> "modifyImpl_inline"
              in "{\n    let __purust_ref = " <> refCode <> ";\n    " <> helperName <> "(|mut __purust_ref_cur: crate::UnknownType| -> crate::UnknownType {\n    " <> paramBind <> "    " <> bodyCode <> "\n    }, __purust_ref)\n}"
    _ ->
      let aliveForCb = Set.union alive (freeVariables spec.ref)
          cbRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForCb false spec.cb
          cbCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.cb) cbRaw
          refRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false spec.ref
          refCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound spec.ref) refRaw
      in case spec.kind of
        "modify_" -> "{\n    let __purust_ref_cb = " <> cbCode <> ";\n    " <> spec.fnPrefix <> "modify__inline(|__purust_ref_cur| (__purust_ref_cb)(__purust_ref_cur), " <> refCode <> ")\n}"
        "modify" -> "{\n    let __purust_ref_cb = " <> cbCode <> ";\n    " <> spec.fnPrefix <> "modify_inline(|__purust_ref_cur| (__purust_ref_cb)(__purust_ref_cur), " <> refCode <> ")\n}"
        _ -> spec.fnPrefix <> "modifyImpl_now(" <> cbCode <> ", " <> refCode <> ")"

emitInlineEffectLoop ::
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  InlineEffectLoop ->
  String
emitInlineEffectLoop renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive loopSpec =
  let
    execEff effBound effAlive effExpr =
      let realEff = stripEffectLambda effExpr
      in if executesInEffectBlock currentMod realEff then
           codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields effBound effAlive true realEff
         else
           evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any
             (inferTypeExpr currentMod aritiesMap globalClassFields effBound realEff)
             (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields effBound effAlive false realEff))
  in case loopSpec of
    InlineForLoop lo hi body ->
      let aliveForLo = Set.union alive (Set.union (freeVariables hi) (freeVariables body))
          aliveForHi = Set.union alive (freeVariables body)
          loCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound lo)
            (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForLo false lo)
          hiCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound hi)
            (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForHi false hi)
      in case stripCodegenWrappers body of
        NeutralExpr (Abs params inner)
          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
              let idxName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  innerReal = stripEffectLambda inner
                  loopAlive = Set.union alive (Set.delete idxName (freeVariables innerReal))
                  loopBound = if idxName == "_" then bound else Map.insert idxName Int bound
                  bindIdx = if idxName == "_" then "" else "        let mut " <> idxName <> ": i64 = __purust_for_i;\n"
                  bodyCode = execEff loopBound loopAlive innerReal
              in "{\n    let __purust_for_lo: i64 = " <> loCode <> ";\n    let __purust_for_hi: i64 = " <> hiCode <> ";\n    for __purust_for_i in __purust_for_lo..__purust_for_hi {\n" <> bindIdx <> "        drop(" <> bodyCode <> ");\n    }\n    crate::Value::Unit\n}"
        _ ->
          let fnRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false body
              fnCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Int ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound body) fnRaw
          in "{\n    let __purust_for_lo: i64 = " <> loCode <> ";\n    let __purust_for_hi: i64 = " <> hiCode <> ";\n    let __purust_for_fn = " <> fnCode <> ";\n    for __purust_for_i in __purust_for_lo..__purust_for_hi {\n        drop(" <> evalEffectCode "(__purust_for_fn)(__purust_for_i)" <> ");\n    }\n    crate::Value::Unit\n}"
    InlineWhileLoop cond body ->
      let condReal = stripEffectLambda cond
          bodyReal = stripEffectLambda body
          loopAlive = Set.union alive (Set.union (freeVariables condReal) (freeVariables bodyReal))
          condCode = execEff bound loopAlive condReal
          bodyCode = execEff bound loopAlive bodyReal
      in "{\n    while (" <> condCode <> ").unwrap_bool() {\n        drop(" <> bodyCode <> ");\n    }\n    crate::Value::Unit\n}"
    InlineUntilLoop cond ->
      let condReal = stripEffectLambda cond
          loopAlive = Set.union alive (freeVariables condReal)
          condCode = execEff bound loopAlive condReal
      in "{\n    while !(" <> condCode <> ").unwrap_bool() {}\n    crate::Value::Unit\n}"
    InlineForeachLoop arr body ->
      let aliveForArr = Set.union alive (freeVariables body)
          arrRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForArr false arr
          arrCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound arr) arrRaw
      in case stripCodegenWrappers body of
        NeutralExpr (Abs params inner)
          | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
              let elName = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound body
                  elTy = fromMaybe Any (Array.head (extractAllArgTypes cbTy))
                  innerReal = stripEffectLambda inner
                  loopAlive = Set.union alive (Set.delete elName (freeVariables innerReal))
                  loopBound = if elName == "_" then bound else Map.insert elName elTy bound
                  bindEl = if elName == "_" then "" else "        let mut " <> elName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__purust_fe_el.clone()" <> ";\n"
                  bodyCode = execEff loopBound loopAlive innerReal
              in "{\n    let __purust_fe_arr = (" <> arrCode <> ").unwrap_array();\n    for __purust_fe_el in __purust_fe_arr.iter() {\n" <> bindEl <> "        drop(" <> bodyCode <> ");\n    }\n    crate::Value::Unit\n}"
        _ ->
          let fnRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false body
              fnCode = boxUnbox renames valueEnums globalClassFields currentMod (Func [ Any ] Any) (inferTypeExpr currentMod aritiesMap globalClassFields bound body) fnRaw
          in "{\n    let __purust_fe_arr = (" <> arrCode <> ").unwrap_array();\n    let __purust_fe_fn = " <> fnCode <> ";\n    for __purust_fe_el in __purust_fe_arr.iter() {\n        drop(" <> evalEffectCode "(__purust_fe_fn)(__purust_fe_el.clone())" <> ");\n    }\n    crate::Value::Unit\n}"

executesInEffectBlock :: String -> NeutralExpr -> Boolean
executesInEffectBlock currentMod (NeutralExpr e) = case e of
  EffectBind _ _ _ _ -> true
  EffectPure _ -> true
  PrimEffect _ -> true
  UncurriedEffectApp _ _ -> true
  Branch _ _ -> true
  Fail _ -> true
  App fn args ->
    let argsArr = NonEmptyArray.toArray args
    in isJust (directNowEffectCall currentMod fn argsArr)
      || isJust (inlineEffectLoopCall currentMod fn argsArr)
      || isJust (inlineRefModifyCall currentMod fn argsArr)
      || isJust (tailRecEffectCall currentMod fn argsArr)
      || isEffectArrayIntrinsic currentMod fn argsArr
  Let mbId lvl val body ->
    executesInEffectBlock currentMod body
      || (let bName = case mbId of
                Just (Ident n) -> sanitizeIdent n
                Nothing -> "lvl_" <> show (unwrap lvl)
          in localVarName body == Just bName && executesInEffectBlock currentMod val)
  LetRec _ _ body -> executesInEffectBlock currentMod body
  Typed _ inner -> executesInEffectBlock currentMod inner
  Syn.TypeApp inner _ -> executesInEffectBlock currentMod inner
  EffectDefer inner -> executesInEffectBlock currentMod inner
  _ -> false

isClassDictType :: Map.Map String (Array (Tuple String ExprType)) -> ExprType -> Boolean
isClassDictType globalClassFields ty = case unwrapType ty of
  ADT _ fqn _ ->
    let modName = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
        clsName = sanitizeIdent (fromMaybe "" (Array.last fqn))
    in Map.member (modName <> "_" <> clsName) globalClassFields
  _ -> false

isPureClosedExpr :: Map.Map String ExprType -> Set.Set String -> Map.Map String ExprType -> NeutralExpr -> Boolean
isPureClosedExpr aritiesMap allZeroArity bound root =
  let fvs = Array.fromFoldable (freeVariables root)
      closedVars = Array.all (\v -> not (Map.member v bound) && (Map.member v aritiesMap || Set.member v allZeroArity)) fvs
      noEffects (NeutralExpr syn) = case syn of
        EffectBind _ _ _ _ -> false
        PrimEffect _ -> false
        UncurriedEffectApp _ _ -> false
        LetRec _ _ _ -> false
        Fail _ -> false
        App f as -> noEffects f && Array.all noEffects (NonEmptyArray.toArray as)
        UncurriedApp f as -> noEffects f && Array.all noEffects as
        Accessor b _ -> noEffects b
        Update b ps -> noEffects b && Array.all (\(Prop _ v) -> noEffects v) ps
        CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> noEffects v) fs
        PrimOp (Op1 _ a) -> noEffects a
        PrimOp (Op2 _ a b) -> noEffects a && noEffects b
        Branch bs d -> Array.all (\(Pair c b) -> noEffects c && noEffects b) (NonEmptyArray.toArray bs) && noEffects d
        Let _ _ v b -> noEffects v && noEffects b
        Typed _ inner -> noEffects inner
        Syn.TypeApp inner _ -> noEffects inner
        EffectDefer inner -> noEffects inner
        EffectPure inner -> noEffects inner
        Lit (LitArray xs) -> Array.all noEffects xs
        Lit (LitRecord ps) -> Array.all (\(Prop _ v) -> noEffects v) ps
        Abs _ b -> noEffects b
        UncurriedAbs _ b -> noEffects b
        UncurriedEffectAbs _ _ -> false
        _ -> true
  in closedVars && noEffects root

emitStringAppendChain ::
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Maybe LoopContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  NeutralExpr ->
  NeutralExpr ->
  String
emitStringAppendChain renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive lhs rhs =
  let
    flatten e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 OpStringAppend x y)) -> flatten x <> flatten y
      NeutralExpr (Lit (LitString "")) -> []
      _ -> [ e ]
    parts = flatten lhs <> flatten rhs
  in case parts of
    [] -> "String::new()"
    [ single ] ->
      let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false single
      in boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound single) raw
    _ ->
      let
        partsFree = map freeVariables parts
        partInfos = Array.mapWithIndex (\i p ->
          case stripCodegenWrappers p of
            NeutralExpr (Lit (LitString s)) ->
              { decl: "", ref: rustStrLiteral s }
            _ ->
              let subsequent = Array.drop (i + 1) partsFree
                  subVars = Array.foldl Set.union Set.empty subsequent
                  aliveForP = Set.union alive subVars
                  pTy = inferTypeExpr currentMod aritiesMap globalClassFields bound p
                  varName = "__sp_" <> show i
              in case localVarName p of
                Just nm | map unwrapType (Map.lookup nm bound) == Just String && (Set.member nm alive || not (Set.member nm subVars)) ->
                  { decl: "", ref: nm <> ".as_str()" }
                _ ->
                  let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound aliveForP false p
                      strCode = boxUnbox renames valueEnums globalClassFields currentMod String pTy raw
                  in { decl: "    let " <> varName <> ": String = " <> strCode <> ";\n", ref: varName <> ".as_str()" }
        ) parts
        decls = String.joinWith "" (map _.decl partInfos)
        capSum = String.joinWith " + " (map (\info -> info.ref <> ".len()") partInfos)
        pushes = String.joinWith "" (map (\info -> "    __sb.push_str(" <> info.ref <> ");\n") partInfos)
      in "{\n" <> decls <> "    let mut __sb = String::with_capacity(" <> capSum <> ");\n" <> pushes <> "    __sb\n}"

isTrivialPureArg :: NeutralExpr -> Boolean
isTrivialPureArg e = case stripCodegenWrappers e of
  NeutralExpr PrimUndefined -> true
  NeutralExpr (Lit (LitInt _)) -> true
  NeutralExpr (Lit (LitBoolean _)) -> true
  NeutralExpr (Lit (LitNumber _)) -> true
  NeutralExpr (Lit (LitChar _)) -> true
  NeutralExpr (Lit (LitString _)) -> true
  NeutralExpr (CtorSaturated _ _ _ _ []) -> true
  NeutralExpr (Var (Qualified _ (Ident "unit"))) -> true
  _ -> false

inlineableDupJoinBody :: Int -> NeutralExpr -> Boolean
inlineableDupJoinBody limit root = isJust (go limit root)
  where
  go :: Int -> NeutralExpr -> Maybe Int
  go rem (NeutralExpr syn)
    | rem <= 0 = Nothing
    | otherwise = case syn of
        Typed _ inner -> go rem inner
        Syn.TypeApp inner _ -> go rem inner
        Let _ _ _ _ -> Nothing
        LetRec _ _ _ -> Nothing
        Abs _ _ -> Nothing
        UncurriedAbs _ _ -> Nothing
        UncurriedEffectAbs _ _ -> Nothing
        _ -> Array.foldl (\mbR child -> mbR >>= \r -> go r child) (Just (rem - 1)) (Array.fromFoldable syn)

inlineJoinThunk :: String -> NeutralExpr -> NeutralExpr -> Maybe NeutralExpr
inlineJoinThunk joinName joinVal cont = case stripCodegenWrappers joinVal of
  NeutralExpr (Abs params joinBody)
    | [ Tuple pMbId pLvl ] <- NonEmptyArray.toArray params ->
        let pName = case pMbId of
              Just (Ident n) -> sanitizeIdent n
              Nothing -> "lvl_" <> show (unwrap pLvl)
            joinFvs = freeVariables joinBody
            maxDup = if inlineableDupJoinBody 64 joinBody then 4 else 1
        in if (pName == "_" || not (Set.member pName joinFvs)) && not (Set.member joinName joinFvs) then
             case inlineJoinCalls maxDup joinName joinFvs joinBody cont of
               Just { count, expr: rewritten } | count >= 1 && count <= maxDup -> Just rewritten
               _ -> Nothing
           else Nothing
  _ -> Nothing

inlineJoinCalls :: Int -> String -> Set.Set String -> NeutralExpr -> NeutralExpr -> Maybe { count :: Int, expr :: NeutralExpr }
inlineJoinCalls maxDup joinName joinFvs joinBody = go
  where
  identNameOf mbId lvl = case mbId of
    Just (Ident n) -> sanitizeIdent n
    Nothing -> "lvl_" <> show (unwrap lvl)

  combineList :: forall a. (a -> Maybe { count :: Int, expr :: a }) -> Array a -> Maybe { count :: Int, expr :: Array a }
  combineList f xs = Array.foldl (\mbAcc x -> do
      acc <- mbAcc
      r <- f x
      let total = acc.count + r.count
      guard (total <= maxDup)
      pure { count: total, expr: Array.snoc acc.expr r.expr }
    ) (Just { count: 0, expr: [] }) xs

  go e@(NeutralExpr syntax) = case syntax of
    App fn args
      | localVarName fn == Just joinName
      , [ arg ] <- NonEmptyArray.toArray args
      , isTrivialPureArg arg ->
          Just { count: 1, expr: joinBody }
    Local mbId lvl ->
      if identNameOf mbId lvl == joinName then Nothing
      else Just { count: 0, expr: e }
    Var _ -> Just { count: 0, expr: e }
    CtorDef _ _ _ _ -> Just { count: 0, expr: e }
    PrimUndefined -> Just { count: 0, expr: e }
    Fail _ -> Just { count: 0, expr: e }
    Lit lit -> case lit of
      LitArray xs -> do
        r <- combineList go xs
        pure { count: r.count, expr: NeutralExpr (Lit (LitArray r.expr)) }
      LitRecord ps -> do
        r <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) ps
        pure { count: r.count, expr: NeutralExpr (Lit (LitRecord r.expr)) }
      _ -> Just { count: 0, expr: e }
    App fn args -> do
      rf <- go fn
      ra <- combineList go (NonEmptyArray.toArray args)
      let total = rf.count + ra.count
      guard (total <= maxDup)
      argsNe <- NonEmptyArray.fromArray ra.expr
      pure { count: total, expr: NeutralExpr (App rf.expr argsNe) }
    UncurriedApp fn args -> do
      rf <- go fn
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedApp rf.expr ra.expr) }
    UncurriedEffectApp fn args -> do
      rf <- go fn
      ra <- combineList go args
      let total = rf.count + ra.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (UncurriedEffectApp rf.expr ra.expr) }
    Accessor base acc -> do
      rb <- go base
      pure { count: rb.count, expr: NeutralExpr (Accessor rb.expr acc) }
    Update base props -> do
      rb <- go base
      rp <- combineList (\(Prop k v) -> map (\rv -> { count: rv.count, expr: Prop k rv.expr }) (go v)) props
      let total = rb.count + rp.count
      guard (total <= maxDup)
      pure { count: total, expr: NeutralExpr (Update rb.expr rp.expr) }
    CtorSaturated q ct tn cn fields -> do
      rf <- combineList (\(Tuple k v) -> map (\rv -> { count: rv.count, expr: Tuple k rv.expr }) (go v)) fields
      pure { count: rf.count, expr: NeutralExpr (CtorSaturated q ct tn cn rf.expr) }
    PrimOp op -> case op of
      Op1 op1 a -> do
        ra <- go a
        pure { count: ra.count, expr: NeutralExpr (PrimOp (Op1 op1 ra.expr)) }
      Op2 op2 a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimOp (Op2 op2 ra.expr rb.expr)) }
    PrimEffect eff -> case eff of
      EffectRefNew a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefNew r.expr)) }) (go a)
      EffectRefRead a -> map (\r -> { count: r.count, expr: NeutralExpr (PrimEffect (EffectRefRead r.expr)) }) (go a)
      EffectRefWrite a b -> do
        ra <- go a
        rb <- go b
        let total = ra.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (PrimEffect (EffectRefWrite ra.expr rb.expr)) }
    Branch branches def -> do
      rbs <- combineList (\(Pair c b) -> do
        rc <- go c
        rb <- go b
        let t = rc.count + rb.count
        guard (t <= maxDup)
        pure { count: t, expr: Pair rc.expr rb.expr }
      ) (NonEmptyArray.toArray branches)
      rd <- go def
      let total = rbs.count + rd.count
      guard (total <= maxDup)
      bsNe <- NonEmptyArray.fromArray rbs.expr
      pure { count: total, expr: NeutralExpr (Branch bsNe rd.expr) }
    Typed ty inner -> map (\r -> { count: r.count, expr: NeutralExpr (Typed ty r.expr) }) (go inner)
    Syn.TypeApp inner tys -> map (\r -> { count: r.count, expr: NeutralExpr (Syn.TypeApp r.expr tys) }) (go inner)
    EffectDefer inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectDefer r.expr) }) (go inner)
    EffectPure inner -> map (\r -> { count: r.count, expr: NeutralExpr (EffectPure r.expr) }) (go inner)
    EffectBind mbId lvl v b -> do
      rv <- go v
      let bName = identNameOf mbId lvl
      if bName == joinName then pure { count: rv.count, expr: NeutralExpr (EffectBind mbId lvl rv.expr b) }
      else do
        guard (not (Set.member bName joinFvs && Set.member joinName (freeVariables b)))
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (EffectBind mbId lvl rv.expr rb.expr) }
    Let mbId lvl v b -> do
      rv <- go v
      let bName = identNameOf mbId lvl
      if bName == joinName then pure { count: rv.count, expr: NeutralExpr (Let mbId lvl rv.expr b) }
      else do
        guard (not (Set.member bName joinFvs && Set.member joinName (freeVariables b)))
        rb <- go b
        let total = rv.count + rb.count
        guard (total <= maxDup)
        pure { count: total, expr: NeutralExpr (Let mbId lvl rv.expr rb.expr) }
    LetRec lvl binds b ->
      let names = map (\(Tuple (Ident n) _) -> sanitizeIdent n) (NonEmptyArray.toArray binds)
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && Set.member joinName (freeVariables e) then Nothing
         else do
           rbs <- combineList (\(Tuple i v) -> map (\rv -> { count: rv.count, expr: Tuple i rv.expr }) (go v)) (NonEmptyArray.toArray binds)
           rb <- go b
           let total = rbs.count + rb.count
           guard (total <= maxDup)
           bsNe <- NonEmptyArray.fromArray rbs.expr
           pure { count: total, expr: NeutralExpr (LetRec lvl bsNe rb.expr) }
    Abs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) (NonEmptyArray.toArray params)
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && Set.member joinName (freeVariables b) then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (Abs params r.expr) }) (go b)
    UncurriedAbs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) params
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && Set.member joinName (freeVariables b) then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (UncurriedAbs params r.expr) }) (go b)
    UncurriedEffectAbs params b ->
      let names = map (\(Tuple mbId lvl) -> identNameOf mbId lvl) params
      in if Array.elem joinName names then Just { count: 0, expr: e }
         else if Array.any (\n -> Set.member n joinFvs) names && Set.member joinName (freeVariables b) then Nothing
         else map (\r -> { count: r.count, expr: NeutralExpr (UncurriedEffectAbs params r.expr) }) (go b)

matchBalancedSlabCall
  :: Array BalancedSlabPair
  -> String
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe { pair :: BalancedSlabPair, builderScalarArgs :: Array NeutralExpr, consumerOtherArgs :: Array NeutralExpr }
matchBalancedSlabCall pairs currentMod fn argsArr = do
  guard (not (Array.null pairs))
  consName <- directCallName currentMod fn
  Array.findMap (\pair -> do
    guard (pair.consumer == consName)
    guard (Array.length argsArr == Array.length pair.consumerOtherArgTypes + 1)
    treeArg <- Array.index argsArr pair.consumerTreeArgIdx
    case stripCodegenWrappers treeArg of
      NeutralExpr (App bFn bArgs) -> do
        bName <- directCallName currentMod bFn
        guard (bName == pair.builder)
        let bArgsArr = NonEmptyArray.toArray bArgs
        guard (Array.length bArgsArr == Array.length pair.builderScalarArgTypes + 1)
        initTree <- Array.index bArgsArr pair.builderTreeArgIdx
        let isEmpty = case stripCodegenWrappers initTree of
              NeutralExpr (CtorSaturated _ _ (ProperName tn) (Ident cn) []) ->
                tn == pair.treeTypeName && cn == pair.emptyCtorName
              NeutralExpr (Var (Qualified _ (Ident cn))) -> cn == pair.emptyCtorName
              _ -> false
        guard isEmpty
        let builderScalarArgs = Array.mapMaybe (\(Tuple i a) -> if i == pair.builderTreeArgIdx then Nothing else Just a) (Array.mapWithIndex Tuple bArgsArr)
            consumerOtherArgs = Array.mapMaybe (\(Tuple i a) -> if i == pair.consumerTreeArgIdx then Nothing else Just a) (Array.mapWithIndex Tuple argsArr)
        pure { pair, builderScalarArgs, consumerOtherArgs }
      _ -> Nothing
  ) pairs

data ArrayMonadKind = ArrayMonadMaybe | ArrayMonadEither | ArrayMonadEffect

data SortOrdKind = SortIntAsc | SortIntDesc | SortStrAsc | SortNumAsc

data ArrayIntrinsic
  = EnumFromToIntArray NeutralExpr NeutralExpr
  | UnzipArray NeutralExpr
  | TraverseArray { kind :: ArrayMonadKind, withIndex :: Boolean, fn :: NeutralExpr, arr :: NeutralExpr }
  | FoldMArray { kind :: ArrayMonadKind, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
  | FoldWithIndexArray { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
  | FoldWithIndexArrayPartial { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr }
  | FoldArray { isRight :: Boolean, fn :: NeutralExpr, init :: NeutralExpr, arr :: NeutralExpr }
  | SortArray { isST :: Boolean, ordKind :: Maybe SortOrdKind, cmp :: Maybe NeutralExpr, ordDict :: Maybe NeutralExpr, arr :: NeutralExpr }
  | SortWithArray { isST :: Boolean, ordKind :: Maybe SortOrdKind, ordDict :: NeutralExpr, keyFn :: NeutralExpr, arr :: NeutralExpr }

isEffectArrayIntrinsic :: String -> NeutralExpr -> Array NeutralExpr -> Boolean
isEffectArrayIntrinsic currentMod fn args = case arrayIntrinsicCall currentMod true fn args of
  Just (TraverseArray { kind: ArrayMonadEffect }) -> true
  Just (FoldMArray { kind: ArrayMonadEffect }) -> true
  Just (SortArray { isST: true }) -> true
  Just (SortWithArray { isST: true }) -> true
  _ -> false

classifyOrderingTag :: NeutralExpr -> Maybe String
classifyOrderingTag expr = case stripCodegenWrappers expr of
  NeutralExpr (CtorSaturated _ _ (ProperName "Ordering") (Ident tag) []) -> Just tag
  NeutralExpr (Var (Qualified (Just (ModuleName "Data.Ordering")) (Ident tag)))
    | tag == "LT" || tag == "EQ" || tag == "GT" -> Just tag
  _ -> Nothing

classifySortOrdDict :: String -> NeutralExpr -> Maybe SortOrdKind
classifySortOrdDict currentMod dict = case directCallName currentMod dict of
  Just "Data_Ord_ordInt" -> Just SortIntAsc
  Just "Data_Ord_ordString" -> Just SortStrAsc
  Just "Data_Ord_ordNumber" -> Just SortNumAsc
  _ -> Nothing

classifySortCompareFn :: String -> NeutralExpr -> Maybe SortOrdKind
classifySortCompareFn currentMod fn = case stripCodegenWrappers fn of
  NeutralExpr (Accessor dict (GetProp "compare")) -> classifySortOrdDict currentMod dict
  NeutralExpr (App f args) -> case directCallName currentMod f, NonEmptyArray.toArray args of
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortIntAsc
      Just "GT", Just "EQ", Just "LT" -> Just SortIntDesc
      _, _, _ -> Nothing
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortStrAsc
      _, _, _ -> Nothing
    Just "Data_Ord_ordNumberImpl", [ lt, eq, gt ] -> case classifyOrderingTag lt, classifyOrderingTag eq, classifyOrderingTag gt of
      Just "LT", Just "EQ", Just "GT" -> Just SortNumAsc
      _, _, _ -> Nothing
    _, _ -> Nothing
  _ -> Nothing

arrayIntrinsicCall :: String -> Boolean -> NeutralExpr -> Array NeutralExpr -> Maybe ArrayIntrinsic
arrayIntrinsicCall currentMod inEffectBlock fn args =
  let
    appKind dict = case directCallName currentMod dict of
      Just "Data_Maybe_applicativeMaybe" -> Just ArrayMonadMaybe
      Just "Data_Either_applicativeEither" -> Just ArrayMonadEither
      Just "Effect_applicativeEffect" | inEffectBlock -> Just ArrayMonadEffect
      _ -> Nothing
    monadKind dict = case directCallName currentMod dict of
      Just "Data_Maybe_monadMaybe" -> Just ArrayMonadMaybe
      Just "Data_Either_monadEither" -> Just ArrayMonadEither
      Just "Effect_monadEffect" | inEffectBlock -> Just ArrayMonadEffect
      Just "Control_Monad_ST_Internal_monadST" | inEffectBlock -> Just ArrayMonadEffect
      _ -> Nothing
  in case stripCodegenWrappers fn, args of
    NeutralExpr (Accessor dict (GetProp "traverse")), [ appDict, f, arr ]
      | directCallName currentMod dict == Just "Data_Traversable_traversableArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: false, fn: f, arr })
    NeutralExpr (Accessor dict (GetProp "traverseWithIndex")), [ appDict, f, arr ]
      | directCallName currentMod dict == Just "Data_TraversableWithIndex_traversableWithIndexArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: true, fn: f, arr })
    _, [ enumDict, unfoldDict, lo, hi ]
      | directCallName currentMod fn == Just "Data_Enum_enumFromTo"
      , directCallName currentMod enumDict == Just "Data_Enum_enumInt"
      , directCallName currentMod unfoldDict == Just "Data_Unfoldable1_unfoldable1Array" ->
          Just (EnumFromToIntArray lo hi)
    _, [ xs ]
      | directCallName currentMod fn == Just "Data_Array_unzip" ->
          Just (UnzipArray xs)
    _, [ travDict, appDict, f, arr ]
      | directCallName currentMod fn == Just "Data_Traversable_traverse"
      , directCallName currentMod travDict == Just "Data_Traversable_traversableArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: false, fn: f, arr })
    _, [ travDict, appDict, f, arr ]
      | (directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndex"
          || directCallName currentMod fn == Just "Data_TraversableWithIndex_traverseWithIndexDefault")
      , directCallName currentMod travDict == Just "Data_TraversableWithIndex_traversableWithIndexArray"
      , Just kind <- appKind appDict ->
          Just (TraverseArray { kind, withIndex: true, fn: f, arr })
    NeutralExpr (Accessor dict (GetProp "foldlWithIndex")), [ f, init, arr ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: false, fn: f, init, arr })
    NeutralExpr (Accessor dict (GetProp "foldrWithIndex")), [ f, init, arr ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: true, fn: f, init, arr })
    _, [ foldDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: false, fn: f, init, arr })
    _, [ foldDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldrWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArray { isRight: true, fn: f, init, arr })
    NeutralExpr (Accessor dict (GetProp "foldlWithIndex")), [ f, init ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: false, fn: f, init })
    NeutralExpr (Accessor dict (GetProp "foldrWithIndex")), [ f, init ]
      | directCallName currentMod dict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: true, fn: f, init })
    _, [ foldDict, f, init ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldlWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: false, fn: f, init })
    _, [ foldDict, f, init ]
      | directCallName currentMod fn == Just "Data_FoldableWithIndex_foldrWithIndex"
      , directCallName currentMod foldDict == Just "Data_FoldableWithIndex_foldableWithIndexArray" ->
          Just (FoldWithIndexArrayPartial { isRight: true, fn: f, init })
    _, [ f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldlArray"
      , isJust (extractFoldStep2 f) ->
          Just (FoldArray { isRight: false, fn: f, init, arr })
    _, [ f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldrArray"
      , isJust (extractFoldStep2 f) ->
          Just (FoldArray { isRight: true, fn: f, init, arr })
    _, [ foldDict, monDict, f, init, arr ]
      | directCallName currentMod fn == Just "Data_Foldable_foldM"
      , directCallName currentMod foldDict == Just "Data_Foldable_foldableArray"
      , Just kind <- monadKind monDict ->
          Just (FoldMArray { kind, fn: f, init, arr })
    _, [ cmp, arr ]
      | directCallName currentMod fn == Just "Data_Array_sortBy" ->
          Just (SortArray { isST: false, ordKind: classifySortCompareFn currentMod cmp, cmp: Just cmp, ordDict: Nothing, arr })
    _, [ ordDict, arr ]
      | directCallName currentMod fn == Just "Data_Array_sort" ->
          Just (SortArray { isST: false, ordKind: classifySortOrdDict currentMod ordDict, cmp: Nothing, ordDict: Just ordDict, arr })
    _, [ ordDict, keyFn, arr ]
      | directCallName currentMod fn == Just "Data_Array_sortWith" ->
          Just (SortWithArray { isST: false, ordKind: classifySortOrdDict currentMod ordDict, ordDict, keyFn, arr })
    _, [ cmp, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sortBy" ->
          Just (SortArray { isST: true, ordKind: classifySortCompareFn currentMod cmp, cmp: Just cmp, ordDict: Nothing, arr })
    _, [ ordDict, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sort" ->
          Just (SortArray { isST: true, ordKind: classifySortOrdDict currentMod ordDict, cmp: Nothing, ordDict: Just ordDict, arr })
    _, [ ordDict, keyFn, arr ]
      | inEffectBlock
      , directCallName currentMod fn == Just "Data_Array_ST_sortWith" ->
          Just (SortWithArray { isST: true, ordKind: classifySortOrdDict currentMod ordDict, ordDict, keyFn, arr })
    _, _ -> Nothing

emitArrayIntrinsic ::
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  ArrayIntrinsic ->
  String
emitArrayIntrinsic renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy spec =
  let
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
    tuplePrefix = if currentMod == "Data_Tuple" then "crate::" else "Purs_Data_Tuple::"
    maybeAdt = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
    eitherAdt = ADT "Either" [ "Data", "Either", "Either" ] []
    tupleAdt = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
    boxTo targetTy curBound expr =
      let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound alive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
    boxToWithAlive targetTy curBound curAlive expr =
      let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false expr
      in boxUnbox renames valueEnums globalClassFields currentMod targetTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound expr) raw
  in case spec of
    EnumFromToIntArray lo hi ->
      let loCode = boxToWithAlive Int bound (Set.union alive (freeVariables hi)) lo
          hiCode = boxToWithAlive Int bound alive hi
          code =
            "{\n" <>
            "    let __e_lo: i64 = " <> loCode <> ";\n" <>
            "    let __e_hi: i64 = " <> hiCode <> ";\n" <>
            "    if __e_lo <= __e_hi {\n" <>
            "        let mut __e_v = std::vec::Vec::with_capacity((__e_hi.wrapping_sub(__e_lo) as usize).saturating_add(1));\n" <>
            "        let mut __e_cur = __e_lo;\n" <>
            "        loop { __e_v.push(__e_cur); if __e_cur == __e_hi { break; } __e_cur += 1; }\n" <>
            "        crate::mk_int_array(__e_v)\n" <>
            "    } else {\n" <>
            "        let mut __e_v = std::vec::Vec::with_capacity((__e_lo.wrapping_sub(__e_hi) as usize).saturating_add(1));\n" <>
            "        let mut __e_cur = __e_lo;\n" <>
            "        loop { __e_v.push(__e_cur); if __e_cur == __e_hi { break; } __e_cur -= 1; }\n" <>
            "        crate::mk_int_array(__e_v)\n" <>
            "    }\n" <>
            "}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any code

    UnzipArray xs ->
      let xsCode = boxTo Any bound xs
          code =
            "{\n" <>
            "    let __u_arr = (" <> xsCode <> ").unwrap_array();\n" <>
            "    let __u_len = __u_arr.len();\n" <>
            "    let mut __u_fst_i: std::vec::Vec<i64> = std::vec::Vec::new();\n" <>
            "    let mut __u_snd_i: std::vec::Vec<i64> = std::vec::Vec::new();\n" <>
            "    let mut __u_fst_v: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n" <>
            "    let mut __u_snd_v: std::vec::Vec<crate::UnknownType> = std::vec::Vec::new();\n" <>
            "    let mut __u_fst_is_int = false;\n" <>
            "    let mut __u_snd_is_int = false;\n" <>
            "    if __u_len > 0 {\n" <>
            "        let __u_first = __u_arr[0].unwrap_class_shared::<" <> tuplePrefix <> "Tuple>();\n" <>
            "        let " <> tuplePrefix <> "Tuple::Tuple(__u_fa, __u_fb) = __u_first.as_ref();\n" <>
            "        __u_fst_is_int = matches!(__u_fa.resolve(), purust_core::Value::Int(_));\n" <>
            "        __u_snd_is_int = matches!(__u_fb.resolve(), purust_core::Value::Int(_));\n" <>
            "        if __u_fst_is_int { __u_fst_i.reserve(__u_len); } else { __u_fst_v.reserve(__u_len); }\n" <>
            "        if __u_snd_is_int { __u_snd_i.reserve(__u_len); } else { __u_snd_v.reserve(__u_len); }\n" <>
            "    }\n" <>
            "    for __u_item in __u_arr.iter() {\n" <>
            "        let __u_tup = __u_item.unwrap_class_shared::<" <> tuplePrefix <> "Tuple>();\n" <>
            "        let " <> tuplePrefix <> "Tuple::Tuple(__u_a, __u_b) = __u_tup.as_ref();\n" <>
            "        if __u_fst_is_int {\n" <>
            "            if let purust_core::Value::Int(__u_n) = __u_a.resolve() { __u_fst_i.push(*__u_n); }\n" <>
            "            else { __u_fst_is_int = false; __u_fst_v.reserve(__u_len); for __x in __u_fst_i.drain(..) { __u_fst_v.push(crate::mk_int(__x)); } __u_fst_v.push(__u_a.clone()); }\n" <>
            "        } else { __u_fst_v.push(__u_a.clone()); }\n" <>
            "        if __u_snd_is_int {\n" <>
            "            if let purust_core::Value::Int(__u_n) = __u_b.resolve() { __u_snd_i.push(*__u_n); }\n" <>
            "            else { __u_snd_is_int = false; __u_snd_v.reserve(__u_len); for __x in __u_snd_i.drain(..) { __u_snd_v.push(crate::mk_int(__x)); } __u_snd_v.push(__u_b.clone()); }\n" <>
            "        } else { __u_snd_v.push(__u_b.clone()); }\n" <>
            "    }\n" <>
            "    let __u_res_fst = if __u_fst_is_int { crate::mk_int_array(__u_fst_i) } else { crate::mk_array(__u_fst_v) };\n" <>
            "    let __u_res_snd = if __u_snd_is_int { crate::mk_int_array(__u_snd_i) } else { crate::mk_array(__u_snd_v) };\n" <>
            "    std::rc::Rc::new(" <> tuplePrefix <> "Tuple::Tuple(__u_res_fst, __u_res_snd))\n" <>
            "}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy tupleAdt code

    TraverseArray { kind, withIndex, fn: fExpr, arr } ->
      let
        arity = if withIndex then 2 else 1
        arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
        label = "'__purust_trav"
        genStep curBound curAlive stepExpr = case kind of
          ArrayMonadEffect ->
            let realEff = stripEffectLambda stepExpr
                effCode =
                  if executesInEffectBlock currentMod realEff then
                    codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive true realEff
                  else
                    evalEffectCode (boxToWithAlive Any curBound curAlive realEff)
            in "__trav_out.push(" <> effCode <> ");"
          ArrayMonadMaybe -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              "__trav_out.push(" <> boxToWithAlive Any curBound curAlive v <> ");"
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing);"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let mCode = boxToWithAlive maybeAdt curBound curAlive stepExpr
              in "{ let __tm: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __tm.as_ref() { " <> maybePrefix <> "Maybe::Just(__tv) => __trav_out.push(__tv.clone()), " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), } }"
          ArrayMonadEither -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              "__trav_out.push(" <> boxToWithAlive Any curBound curAlive v <> ");"
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ e ]) ->
              "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> boxToWithAlive Any curBound curAlive e <> "));"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let eCode = boxToWithAlive eitherAdt curBound curAlive stepExpr
              in "{ let __te: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __te.as_ref() { " <> eitherPrefix <> "Either::Right(__tv) => __trav_out.push(__tv.clone()), " <> eitherPrefix <> "Either::Left(__tl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__tl.clone())), } }"
        wrapResult bodyStmt = case kind of
          ArrayMonadMaybe ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy maybeAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_array(__trav_out)))\n}")
          ArrayMonadEither ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy eitherAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(crate::mk_array(__trav_out)))\n}")
          ArrayMonadEffect ->
            "{\n" <> bodyStmt <> "\n    crate::mk_array(__trav_out)\n}"
      in case extractAbsParams arity fExpr of
        Just (Tuple params body) ->
          let argTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
              idxParam = if withIndex then fromMaybe "_" (Array.index params 0) else "_"
              elParam = fromMaybe "_" (Array.index params (if withIndex then 1 else 0))
              elTy = fromMaybe Any (Array.index argTys (if withIndex then 1 else 0))
              loopBound0 = if withIndex && idxParam /= "_" then Map.insert idxParam Int bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy loopBound0 else loopBound0
              outerFree = Set.delete elParam (Set.delete idxParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete idxParam (Set.union alive outerFree))
              bindIdx = if withIndex && idxParam /= "_" then "        let mut " <> idxParam <> ": i64 = __trav_i as i64;\n" else ""
              bindEl = if elParam /= "_" then "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__trav_el" <> ";\n" else ""
              stepCode = genStep loopBound loopAlive body
              loopStmt =
                "    let __trav_arr = " <> arrCode <> ";\n" <>
                "    let mut __trav_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__trav_arr.array_len());\n" <>
                "    for (__trav_i, __trav_el) in __trav_arr.array_iter().enumerate() {\n" <>
                bindIdx <> bindEl <> "        " <> stepCode <> "\n    }"
          in wrapResult loopStmt
        Nothing ->
          let fnExpectedTy = if withIndex then Func [ Int, Any ] Any else Func [ Any ] Any
              fnCode = boxTo fnExpectedTy bound fExpr
              callExpr = if withIndex then "(__trav_fn)(__trav_i as i64, __trav_el)" else "(__trav_fn)(__trav_el)"
              stepStmt = case kind of
                ArrayMonadMaybe ->
                  "{ let __tm = (" <> callExpr <> ").unwrap_class_shared::<" <> maybePrefix <> "Maybe>(); match __tm.as_ref() { " <> maybePrefix <> "Maybe::Just(__tv) => __trav_out.push(__tv.clone()), " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), } }"
                ArrayMonadEither ->
                  "{ let __te = (" <> callExpr <> ").unwrap_class_shared::<" <> eitherPrefix <> "Either>(); match __te.as_ref() { " <> eitherPrefix <> "Either::Right(__tv) => __trav_out.push(__tv.clone()), " <> eitherPrefix <> "Either::Left(__tl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__tl.clone())), } }"
                ArrayMonadEffect ->
                  "__trav_out.push(" <> evalEffectCode callExpr <> ");"
              loopStmt =
                "    let __trav_arr = " <> arrCode <> ";\n" <>
                "    let __trav_fn = " <> fnCode <> ";\n" <>
                "    let mut __trav_out: std::vec::Vec<crate::UnknownType> = std::vec::Vec::with_capacity(__trav_arr.array_len());\n" <>
                "    for (__trav_i, __trav_el) in __trav_arr.array_iter().enumerate() {\n        " <> stepStmt <> "\n    }"
          in wrapResult loopStmt

    FoldMArray { kind, fn: fExpr, init, arr } ->
      let
        label = "'__purust_foldm"
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accTy = fromMaybe Any (Array.index fnArgTys 0)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        initCode = boxToWithAlive accTy bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
        arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
        genStep curBound curAlive stepExpr = case kind of
          ArrayMonadEffect ->
            let realEff = stripEffectLambda stepExpr
                effCode =
                  if executesInEffectBlock currentMod realEff then
                    codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive true realEff
                  else
                    evalEffectCode (boxToWithAlive Any curBound curAlive realEff)
            in "__fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any effCode <> ";"
          ArrayMonadMaybe -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ v ]) ->
              "__fm_acc = " <> boxToWithAlive accTy curBound curAlive v <> ";"
            NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing);"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let mCode = boxToWithAlive maybeAdt curBound curAlive stepExpr
              in "{ let __fm: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __fm.as_ref() { " <> maybePrefix <> "Maybe::Just(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), } }"
          ArrayMonadEither -> case stripCodegenWrappers stepExpr of
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ v ]) ->
              "__fm_acc = " <> boxToWithAlive accTy curBound curAlive v <> ";"
            NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ e ]) ->
              "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> boxToWithAlive Any curBound curAlive e <> "));"
            NeutralExpr (Branch bs def) ->
              let bsArr = NonEmptyArray.toArray bs
                  parts = Array.mapWithIndex (\i (Pair c b) ->
                    let rest = Array.drop (i + 1) bsArr
                        vRest = Array.foldl (\acc (Pair rc rb) -> Set.union acc (Set.union (freeVariables rc) (freeVariables rb))) (freeVariables def) rest
                        cCode = boxToWithAlive Boolean curBound (Set.union curAlive (Set.union (freeVariables b) vRest)) c
                    in "if " <> cCode <> " { " <> genStep curBound curAlive b <> " }"
                  ) bsArr
              in String.joinWith " else " parts <> " else { " <> genStep curBound curAlive def <> " }"
            NeutralExpr (Let mbId lvl v b) ->
              let nm = case mbId of
                    Just (Ident n) -> sanitizeIdent n
                    Nothing -> "lvl_" <> show (unwrap lvl)
                  bVars = freeVariables b
                  vCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive bVars) false v
                  vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound v
                  dead = if Set.member nm bVars then "" else "drop(" <> nm <> "); "
              in "{ let mut " <> nm <> " = " <> vCode <> "; " <> dead <> genStep (Map.insert nm vTy curBound) curAlive b <> " }"
            NeutralExpr (Fail _) -> "unimplemented!()"
            _ ->
              let eCode = boxToWithAlive eitherAdt curBound curAlive stepExpr
              in "{ let __fe: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __fe.as_ref() { " <> eitherPrefix <> "Either::Right(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> eitherPrefix <> "Either::Left(__fl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__fl.clone())), } }"
        boxedAcc = boxUnbox renames valueEnums globalClassFields currentMod Any accTy "__fm_acc"
        wrapResult bodyStmt = case kind of
          ArrayMonadMaybe ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy maybeAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> boxedAcc <> "))\n}")
          ArrayMonadEither ->
            boxUnbox renames valueEnums globalClassFields currentMod appTy eitherAdt
              (label <> ": {\n" <> bodyStmt <> "\n    std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> boxedAcc <> "))\n}")
          ArrayMonadEffect ->
            "{\n" <> bodyStmt <> "\n    " <> boxedAcc <> "\n}"
      in case extractFoldStep2 fExpr of
        Just (Tuple params body) ->
          let accParam = fromMaybe "_" (Array.index params 0)
              elParam = fromMaybe "_" (Array.index params 1)
              elTy = fromMaybe Any (Array.index fnArgTys 1)
              loopBound0 = if accParam /= "_" then Map.insert accParam accTy bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy loopBound0 else loopBound0
              outerFree = Set.delete elParam (Set.delete accParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete accParam (Set.union alive outerFree))
              bindAcc = if accParam /= "_" then "        let mut " <> accParam <> ": " <> accTyStr <> " = __fm_acc;\n" else "        drop(__fm_acc);\n"
              bindEl = if elParam /= "_" then "        let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fm_el" <> ";\n" else ""
              stepCode = genStep loopBound loopAlive body
              loopStmt =
                "    let mut __fm_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                "    let __fm_arr = " <> arrCode <> ";\n" <>
                "    for __fm_el in __fm_arr.array_iter() {\n" <>
                bindAcc <> bindEl <> "        " <> stepCode <> "\n    }"
          in wrapResult loopStmt
        Nothing ->
          let fnCode = boxTo (Func [ Any, Any ] Any) bound fExpr
              callExpr = "(__fm_fn)(" <> boxedAcc <> ", __fm_el)"
              stepStmt = case kind of
                ArrayMonadMaybe ->
                  "{ let __fm = (" <> callExpr <> ").unwrap_class_shared::<" <> maybePrefix <> "Maybe>(); match __fm.as_ref() { " <> maybePrefix <> "Maybe::Just(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), } }"
                ArrayMonadEither ->
                  "{ let __fe = (" <> callExpr <> ").unwrap_class_shared::<" <> eitherPrefix <> "Either>(); match __fe.as_ref() { " <> eitherPrefix <> "Either::Right(__fv) => __fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any "__fv.clone()" <> ", " <> eitherPrefix <> "Either::Left(__fl) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__fl.clone())), } }"
                ArrayMonadEffect ->
                  "__fm_acc = " <> boxUnbox renames valueEnums globalClassFields currentMod accTy Any (evalEffectCode callExpr) <> ";"
              loopStmt =
                "    let mut __fm_acc: " <> accTyStr <> " = " <> initCode <> ";\n" <>
                "    let __fm_arr = " <> arrCode <> ";\n" <>
                "    let __fm_fn = " <> fnCode <> ";\n" <>
                "    for __fm_el in __fm_arr.array_iter() {\n        " <> stepStmt <> "\n    }"
          in wrapResult loopStmt

    FoldWithIndexArray { isRight, fn: fExpr, init, arr } ->
      let
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accIdx = if isRight then 2 else 1
        elIdx = if isRight then 1 else 2
        accTy = fromMaybe Any (Array.index fnArgTys accIdx)
        elTy = fromMaybe Any (Array.index fnArgTys elIdx)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        initCode = boxToWithAlive accTy bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
        arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
      in case extractAbsParams 3 fExpr of
        Just (Tuple params body) ->
          let idxParam = fromMaybe "_" (Array.index params 0)
              accParam = fromMaybe "_" (Array.index params accIdx)
              elParam = fromMaybe "_" (Array.index params elIdx)
              b0 = if idxParam /= "_" then Map.insert idxParam Int bound else bound
              b1 = if accParam /= "_" then Map.insert accParam accTy b0 else b0
              loopBound = if elParam /= "_" then Map.insert elParam elTy b1 else b1
              outerFree = Set.delete elParam (Set.delete accParam (Set.delete idxParam (freeVariables body)))
              loopAlive = Set.delete elParam (Set.delete accParam (Set.delete idxParam (Set.union alive outerFree)))
              bindIdx = if idxParam /= "_" then "            let mut " <> idxParam <> ": i64 = __fl_i as i64;\n" else ""
              bindAcc = if accParam /= "_" then "            let mut " <> accParam <> ": " <> accTyStr <> " = __fl_acc;\n" else "            drop(__fl_acc);\n"
              stepBody = boxToWithAlive accTy loopBound loopAlive body
              boxedBindEl = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" else ""
              intBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fl_el;\n" else ""
              boxedIter =
                if isRight then
                  "        let __fl_len = __fl_arr.array_len();\n" <>
                  "        for __fl_i in (0..__fl_len).rev() {\n" <>
                  "            let __fl_el = __fl_arr.array_get(__fl_i);\n" <>
                  bindIdx <> bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              intIter =
                if isRight then
                  "        for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate().rev() {\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for (__fl_i, &__fl_el) in __fl_ints.iter().enumerate() {\n" <>
                  bindIdx <> bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              loopCode =
                if unwrapType elTy == Int then
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                  "        purust_core::IntItems::Ints(__fl_ints) => {\n" <> intIter <> "\n        }\n" <>
                  "        _ => {\n" <> boxedIter <> "\n        }\n    }\n    __fl_acc\n}"
                else
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  boxedIter <> "\n    __fl_acc\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode
        Nothing ->
          let fnCode = boxTo (Func [ Any, Any, Any ] Any) bound fExpr
              callCode =
                if isRight then "(__fl_fn)(crate::mk_int(__fl_i as i64), __fl_el, __fl_acc)"
                else "(__fl_fn)(crate::mk_int(__fl_i as i64), __fl_acc, __fl_el)"
              initAny = boxToWithAlive Any bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
              loopCode =
                if isRight then
                  "{\n    let mut __fl_acc: crate::UnknownType = " <> initAny <> ";\n    let __fl_arr = " <> arrCode <> ";\n    let __fl_fn = " <> fnCode <> ";\n    let __fl_len = __fl_arr.array_len();\n    for __fl_i in (0..__fl_len).rev() {\n        let __fl_el = __fl_arr.array_get(__fl_i);\n        __fl_acc = " <> callCode <> ";\n    }\n    __fl_acc\n}"
                else
                  "{\n    let mut __fl_acc: crate::UnknownType = " <> initAny <> ";\n    let __fl_arr = " <> arrCode <> ";\n    let __fl_fn = " <> fnCode <> ";\n    for (__fl_i, __fl_el) in __fl_arr.array_iter().enumerate() {\n        __fl_acc = " <> callCode <> ";\n    }\n    __fl_acc\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy Any loopCode

    FoldWithIndexArrayPartial { isRight, fn: fExpr, init } ->
      let
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accIdx = if isRight then 2 else 1
        accTy = fromMaybe Any (Array.index fnArgTys accIdx)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        arrLocal = NeutralExpr (Local (Just (Ident "__purust_pf_arr")) (Level (-1)))
        freeSet = Set.union (freeVariables fExpr) (freeVariables init)
        capVars = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable freeSet)
        innerBound = Map.insert "__purust_pf_arr" Any bound
        innerAlive = Set.fromFoldable capVars
        innerCode = emitArrayIntrinsic renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields innerBound innerAlive accTy
          (FoldWithIndexArray { isRight, fn: fExpr, init, arr: arrLocal })
        fnCode =
          if Array.null capVars then
            "purust_core::Func1::Static(|mut __purust_pf_arr: crate::UnknownType| -> " <> accTyStr <> " {\n    " <> innerCode <> "\n} as fn(crate::UnknownType) -> " <> accTyStr <> ")"
          else
            let toCloneOutside = Array.filter (\v -> Set.member v alive) capVars
                outClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toCloneOutside)
                inClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") capVars)
            in "{\n" <> outClones <> "    purust_core::Func1::Shared(std::rc::Rc::new(move |mut __purust_pf_arr: crate::UnknownType| -> " <> accTyStr <> " {\n" <> inClones <> "    " <> innerCode <> "\n}))\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Any ] accTy) fnCode

    FoldArray { isRight, fn: fExpr, init, arr } ->
      let
        fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound fExpr)
        accIdx = if isRight then 1 else 0
        elIdx = if isRight then 0 else 1
        accTy = fromMaybe Any (Array.index fnArgTys accIdx)
        elTy = fromMaybe Any (Array.index fnArgTys elIdx)
        accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
        initCode = boxToWithAlive accTy bound (Set.union alive (Set.union (freeVariables fExpr) (freeVariables arr))) init
        arrCode = boxToWithAlive Any bound (Set.union alive (freeVariables fExpr)) arr
      in case extractFoldStep2 fExpr of
        Just (Tuple params body) ->
          let accParam = fromMaybe "_" (Array.index params accIdx)
              elParam = fromMaybe "_" (Array.index params elIdx)
              b0 = if accParam /= "_" then Map.insert accParam accTy bound else bound
              loopBound = if elParam /= "_" then Map.insert elParam elTy b0 else b0
              outerFree = Set.delete elParam (Set.delete accParam (freeVariables body))
              loopAlive = Set.delete elParam (Set.delete accParam (Set.union alive outerFree))
              bindAcc = if accParam /= "_" then "            let mut " <> accParam <> ": " <> accTyStr <> " = __fl_acc;\n" else "            drop(__fl_acc);\n"
              stepBody = boxToWithAlive accTy loopBound loopAlive body
              boxedBindEl = if elParam /= "_" then "            let mut " <> elParam <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any "__fl_el" <> ";\n" else ""
              intBindEl = if elParam /= "_" then "            let mut " <> elParam <> ": i64 = __fl_el;\n" else ""
              boxedIter =
                if isRight then
                  "        let __fl_len = __fl_arr.array_len();\n" <>
                  "        for __fl_i in (0..__fl_len).rev() {\n" <>
                  "            let __fl_el = __fl_arr.array_get(__fl_i);\n" <>
                  bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for __fl_el in __fl_arr.array_iter() {\n" <>
                  bindAcc <> boxedBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              intIter =
                if isRight then
                  "        for &__fl_el in __fl_ints.iter().rev() {\n" <>
                  bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
                else
                  "        for &__fl_el in __fl_ints.iter() {\n" <>
                  bindAcc <> intBindEl <>
                  "            __fl_acc = " <> stepBody <> ";\n        }"
              loopCode =
                if unwrapType elTy == Int then
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  "    match purust_core::IntItems::from(&__fl_arr) {\n" <>
                  "        purust_core::IntItems::Ints(__fl_ints) => {\n" <> intIter <> "\n        }\n" <>
                  "        _ => {\n" <> boxedIter <> "\n        }\n    }\n    __fl_acc\n}"
                else
                  "{\n    let mut __fl_acc: " <> accTyStr <> " = " <> initCode <> ";\n    let __fl_arr = " <> arrCode <> ";\n" <>
                  boxedIter <> "\n    __fl_acc\n}"
          in boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode
        Nothing -> "unimplemented!()"

    SortArray { isST, ordKind, cmp, ordDict, arr } ->
      let
        arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
        orderingPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        orderingAdt = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
        ordAdt = ADT "Ord" [ "Data", "Ord", "Ord" ] []
        numCmpExpr a b =
          "{ let __a = " <> a <> "; let __b = " <> b <> "; if __a < __b { std::cmp::Ordering::Less } else if __a > __b { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal } }"
        ordMatchExpr ordCode =
          "match " <> ordCode <> " { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }"
        emitResult code = boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
      in case ordKind of
        Just SortIntAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(|__sa_l, __sa_r| __sa_l.unwrap_int().cmp(&__sa_r.unwrap_int()), " <> arrCode <> ")")
          else
            emitResult ("{\n    let __sa_xs = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__sa_xs) {\n        purust_core::IntItems::Ints(__sa_ints) => {\n            let mut __sa_out = __sa_ints.as_ref().clone();\n            __sa_out.sort_unstable();\n            crate::mk_int_array(__sa_out)\n        }\n        _ => {\n            let mut __sa_out = __sa_xs.unwrap_array().as_ref().clone();\n            __sa_out.sort_by(|__sa_l, __sa_r| __sa_l.unwrap_int().cmp(&__sa_r.unwrap_int()));\n            crate::mk_array(__sa_out)\n        }\n    }\n}")
        Just SortIntDesc ->
          let arrCode = boxToWithAlive Any bound alive arr
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(|__sa_l, __sa_r| __sa_r.unwrap_int().cmp(&__sa_l.unwrap_int()), " <> arrCode <> ")")
          else
            emitResult ("{\n    let __sa_xs = " <> arrCode <> ";\n    match purust_core::IntItems::from(&__sa_xs) {\n        purust_core::IntItems::Ints(__sa_ints) => {\n            let mut __sa_out = __sa_ints.as_ref().clone();\n            __sa_out.sort_unstable_by(|__sa_l, __sa_r| __sa_r.cmp(__sa_l));\n            crate::mk_int_array(__sa_out)\n        }\n        _ => {\n            let mut __sa_out = __sa_xs.unwrap_array().as_ref().clone();\n            __sa_out.sort_by(|__sa_l, __sa_r| __sa_r.unwrap_int().cmp(&__sa_l.unwrap_int()));\n            crate::mk_array(__sa_out)\n        }\n    }\n}")
        Just SortStrAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(|__sa_l, __sa_r| __sa_l.unwrap_string_ref().cmp(__sa_r.unwrap_string_ref()), " <> arrCode <> ")")
          else
            emitResult ("{\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(|__sa_l, __sa_r| __sa_l.unwrap_string_ref().cmp(__sa_r.unwrap_string_ref()));\n    crate::mk_array(__sa_out)\n}")
        Just SortNumAsc ->
          let arrCode = boxToWithAlive Any bound alive arr
              cmpBody = numCmpExpr "__sa_l.unwrap_number()" "__sa_r.unwrap_number()"
          in if isST then
            emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(|__sa_l, __sa_r| " <> cmpBody <> ", " <> arrCode <> ")")
          else
            emitResult ("{\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(|__sa_l, __sa_r| " <> cmpBody <> ");\n    crate::mk_array(__sa_out)\n}")
        Nothing ->
          case cmp of
            Just cmpExpr -> case extractAbsParams 2 cmpExpr of
              Just (Tuple params body) ->
                let p0 = fromMaybe "_" (Array.index params 0)
                    p1 = fromMaybe "_" (Array.index params 1)
                    fnArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound cmpExpr)
                    p0Ty = fromMaybe Any (Array.index fnArgTys 0)
                    p1Ty = fromMaybe Any (Array.index fnArgTys 1)
                    b0 = if p0 /= "_" then Map.insert p0 p0Ty bound else bound
                    cmpBound = if p1 /= "_" then Map.insert p1 p1Ty b0 else b0
                    outerFree = Set.delete p1 (Set.delete p0 (freeVariables body))
                    cmpAlive = Set.union alive outerFree
                    arrCode = boxToWithAlive Any bound (Set.union alive outerFree) arr
                    bindP0 = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p0Ty Any (if unwrapType p0Ty == Any then "__sa_l.clone()" else "__sa_l") <> "; " else ""
                    bindP1 = if p1 /= "_" then "let mut " <> p1 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod p1Ty Any (if unwrapType p1Ty == Any then "__sa_r.clone()" else "__sa_r") <> "; " else ""
                    bodyCode = boxToWithAlive orderingAdt cmpBound cmpAlive body
                    cmpClosure = "|__sa_l, __sa_r| { " <> bindP0 <> bindP1 <> ordMatchExpr bodyCode <> " }"
                in if isST then
                  emitResult (arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")")
                else
                  emitResult ("{\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")
              Nothing ->
                let cmpCode = boxToWithAlive (Func [ Any, Any ] orderingAdt) bound (Set.union alive (freeVariables arr)) cmpExpr
                    arrCode = boxToWithAlive Any bound alive arr
                    cmpClosure = "|__sa_l, __sa_r| " <> ordMatchExpr "__sa_cmp(__sa_l.clone(), __sa_r.clone())"
                in if isST then
                  emitResult ("{\n    let __sa_cmp = " <> cmpCode <> ";\n    " <> arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")\n}")
                else
                  emitResult ("{\n    let __sa_cmp = " <> cmpCode <> ";\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")
            Nothing ->
              let dictExpr = fromMaybe arr ordDict
                  dictCode = boxToWithAlive ordAdt bound (Set.union alive (freeVariables arr)) dictExpr
                  arrCode = boxToWithAlive Any bound alive arr
                  cmpClosure = "|__sa_l, __sa_r| " <> ordMatchExpr "__sa_cmp(__sa_l.clone(), __sa_r.clone())"
              in if isST then
                emitResult ("{\n    let __sa_cmp = (" <> dictCode <> ").compare.clone();\n    " <> arrStPrefix <> "Data_Array_ST_sort_by_inline(" <> cmpClosure <> ", " <> arrCode <> ")\n}")
              else
                emitResult ("{\n    let __sa_cmp = (" <> dictCode <> ").compare.clone();\n    let mut __sa_out = (" <> arrCode <> ").unwrap_array().as_ref().clone();\n    __sa_out.sort_by(" <> cmpClosure <> ");\n    crate::mk_array(__sa_out)\n}")

    SortWithArray { isST, ordKind, ordDict, keyFn, arr } ->
      let
        arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
        orderingPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        ordAdt = ADT "Ord" [ "Data", "Ord", "Ord" ] []
        keyTy = case ordKind of
          Just SortIntAsc -> Int
          Just SortIntDesc -> Int
          Just SortStrAsc -> String
          Just SortNumAsc -> Number
          Nothing -> Any
        keyTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true keyTy
        ordFree = if isNothing ordKind then freeVariables ordDict else Set.empty
        keyFree = freeVariables keyFn
        arrCode = boxToWithAlive Any bound (Set.union alive (Set.union keyFree ordFree)) arr
        dictBind = case ordKind of
          Just _ -> ""
          Nothing -> "    let __sw_cmp = (" <> boxToWithAlive ordAdt bound (Set.union alive keyFree) ordDict <> ").compare.clone();\n"
        Tuple fnBind keyExpr = case extractAbsParams 1 keyFn of
          Just (Tuple params body) ->
            let p0 = fromMaybe "_" (Array.index params 0)
                elTy = fromMaybe Any (Array.index (extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound keyFn)) 0)
                loopBound = if p0 /= "_" then Map.insert p0 elTy bound else bound
                outerFree = Set.delete p0 (freeVariables body)
                loopAlive = Set.delete p0 (Set.union alive outerFree)
                bindP0 = if p0 /= "_" then "let mut " <> p0 <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy Any (if unwrapType elTy == Any then "__sw_el.clone()" else "__sw_el") <> "; " else ""
                bodyCode = boxToWithAlive keyTy loopBound loopAlive body
            in Tuple "" ("{ " <> bindP0 <> bodyCode <> " }")
          Nothing ->
            let fnCode = boxToWithAlive (Func [ Any ] keyTy) bound alive keyFn
            in Tuple ("    let __sw_fn = " <> fnCode <> ";\n") "(__sw_fn)(__sw_el.clone())"
        emitResult code = boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
      in if isST then
        let cmpClosure = case ordKind of
              Just SortIntAsc -> "|__a: &i64, __b: &i64| __a.cmp(__b)"
              Just SortIntDesc -> "|__a: &i64, __b: &i64| __b.cmp(__a)"
              Just SortStrAsc -> "|__a: &String, __b: &String| __a.cmp(__b)"
              Just SortNumAsc -> "|__a: &f64, __b: &f64| if __a < __b { std::cmp::Ordering::Less } else if __a > __b { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }"
              Nothing -> "|__a: &crate::UnknownType, __b: &crate::UnknownType| match __sw_cmp(__a.clone(), __b.clone()) { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }"
        in emitResult ("{\n    let __sw_st = " <> arrCode <> ";\n" <> dictBind <> fnBind <> "    " <> arrStPrefix <> "Data_Array_ST_sort_with_inline(|__sw_el| " <> keyExpr <> ", " <> cmpClosure <> ", __sw_st)\n}")
      else
        let sortStmt = case ordKind of
              Just SortIntAsc -> "    __sw_pairs.sort_unstable();\n"
              Just SortIntDesc -> "    __sw_pairs.sort_unstable_by(|__a, __b| __b.0.cmp(&__a.0).then_with(|| __a.1.cmp(&__b.1)));\n"
              Just SortStrAsc -> "    __sw_pairs.sort_unstable();\n"
              Just SortNumAsc -> "    __sw_pairs.sort_unstable_by(|__a, __b| (if __a.0 < __b.0 { std::cmp::Ordering::Less } else if __a.0 > __b.0 { std::cmp::Ordering::Greater } else { std::cmp::Ordering::Equal }).then_with(|| __a.1.cmp(&__b.1)));\n"
              Nothing -> "    __sw_pairs.sort_unstable_by(|__a, __b| match __sw_cmp(__a.0.clone(), __b.0.clone()) { " <> orderingPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> orderingPrefix <> "Ordering::EQ => __a.1.cmp(&__b.1), " <> orderingPrefix <> "Ordering::GT => std::cmp::Ordering::Greater });\n"
        in emitResult ("{\n    let __sw_arr = (" <> arrCode <> ").unwrap_array();\n" <> dictBind <> fnBind <> "    let __sw_len = __sw_arr.len();\n    let mut __sw_pairs: Vec<(" <> keyTyStr <> ", usize)> = Vec::with_capacity(__sw_len);\n    for (__sw_i, __sw_el) in __sw_arr.iter().enumerate() {\n        __sw_pairs.push((" <> keyExpr <> ", __sw_i));\n    }\n" <> sortStmt <> "    let mut __sw_out = Vec::with_capacity(__sw_len);\n    for (_, __sw_i) in __sw_pairs {\n        __sw_out.push(__sw_arr[__sw_i].clone());\n    }\n    crate::mk_array(__sw_out)\n}")

data PureTailRecKind = TailRecEither | TailRecMaybe

tailRecPureCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { kind :: PureTailRecKind, callback :: NeutralExpr, seed :: NeutralExpr }
tailRecPureCall currentMod fn args =
  let kindOf dict = case directCallName currentMod dict of
        Just "Control_Monad_Rec_Class_monadRecEither" -> Just TailRecEither
        Just "Control_Monad_Rec_Class_monadRecMaybe" -> Just TailRecMaybe
        _ -> Nothing
  in case stripCodegenWrappers fn, args of
    NeutralExpr (Accessor dict (GetProp "tailRecM")), [ callback, seed ]
      | Just kind <- kindOf dict -> Just { kind, callback, seed }
    _, [ dict, callback, seed ]
      | directCallName currentMod fn == Just "Control_Monad_Rec_Class_tailRecM"
      , Just kind <- kindOf dict -> Just { kind, callback, seed }
    _, _ -> Nothing

emitTailRecPure ::
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  ExprType ->
  { kind :: PureTailRecKind, callback :: NeutralExpr, seed :: NeutralExpr } ->
  String
emitTailRecPure renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive appTy { kind, callback, seed } =
  let
    stepPrefix = if currentMod == "Control_Monad_Rec_Class" then "crate::" else "Purs_Control_Monad_Rec_Class::"
    eitherPrefix = if currentMod == "Data_Either" then "crate::" else "Purs_Data_Either::"
    maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
    eitherAdt = ADT "Either" [ "Data", "Either", "Either" ] []
    maybeAdt = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
  in case extractTailRecCallback currentMod aritiesMap globalClassFields bound callback of
    Nothing -> "unimplemented!()"
    Just { trParamName, paramTy, stepBody } ->
      let
        label = "'__purust_trp_" <> trParamName
        paramTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true paramTy
        outerFree = Set.delete trParamName (freeVariables stepBody)
        seedAlive = Set.union alive outerFree
        seedRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound seedAlive false seed
        seedCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy (inferTypeExpr currentMod aritiesMap globalClassFields bound seed) seedRaw
        loopBound = Map.insert trParamName paramTy bound
        loopAlive = Set.delete trParamName (Set.union alive outerFree)

        matchStepForDone stepValCode wrapDone =
          "{ let __tr_step = (" <> stepValCode <> ").unwrap_class_shared::<" <> stepPrefix <> "Step>(); match __tr_step.as_ref() { " <>
          stepPrefix <> "Step::Loop(__tr_next) => { " <> trParamName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod paramTy Any "__tr_next.clone()" <> "; continue " <> label <> "; } " <>
          stepPrefix <> "Step::Done(__tr_done) => break " <> label <> " " <> wrapDone "__tr_done.clone()" <> ", } }"

        genPureStep curBound curAlive e = case stripCodegenWrappers e of
          NeutralExpr (Branch branches def) ->
            let bsArr = NonEmptyArray.toArray branches
                parts = Array.mapWithIndex (\i (Pair cond armBody) ->
                  let rest = Array.drop (i + 1) bsArr
                      varsRest = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) rest
                      condRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive (Set.union (freeVariables armBody) varsRest)) false cond
                      condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean (inferTypeExpr currentMod aritiesMap globalClassFields curBound cond) condRaw
                  in "if " <> condCode <> " {\n        " <> genPureStep curBound curAlive armBody <> "\n    }"
                ) bsArr
            in String.joinWith " else " parts <> " else {\n        " <> genPureStep curBound curAlive def <> "\n    }"
          NeutralExpr (Let mbId lvl val body)
            | fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId) /= trParamName ->
                let bName = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                    bodyVars = freeVariables body
                    valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive bodyVars) false val
                    valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                    deadCode = if Set.member bName bodyVars then "" else "    drop(" <> bName <> ");\n"
                in "{\n    let mut " <> bName <> " = " <> valCode <> ";\n" <> deadCode <> "    " <> genPureStep (Map.insert bName valTy curBound) curAlive body <> "\n}"
          NeutralExpr (Fail _) -> "unimplemented!()"
          inner -> case kind, inner of
            TailRecEither, NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Left") [ Tuple _ errExpr ]) ->
              let errRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false errExpr
                  errCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound errExpr) errRaw
              in "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(" <> errCode <> "));"
            TailRecEither, NeutralExpr (CtorSaturated _ _ (ProperName "Either") (Ident "Right") [ Tuple _ stepVal ]) ->
              case stripCodegenWrappers stepVal of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
                  let nextRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false nextExpr
                      nextCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound nextExpr) nextRaw
                  in "{ " <> trParamName <> " = " <> nextCode <> "; continue " <> label <> "; }"
                NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
                  let doneRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
                      doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr) doneRaw
                  in "break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> doneCode <> "));"
                _ ->
                  let svRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false stepVal
                      svCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal) svRaw
                  in matchStepForDone svCode (\d -> "std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> d <> "))")
            TailRecMaybe, NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Nothing") []) ->
              "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing);"
            TailRecMaybe, NeutralExpr (CtorSaturated _ _ (ProperName "Maybe") (Ident "Just") [ Tuple _ stepVal ]) ->
              case stripCodegenWrappers stepVal of
                NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
                  let nextRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false nextExpr
                      nextCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy (inferTypeExpr currentMod aritiesMap globalClassFields curBound nextExpr) nextRaw
                  in "{ " <> trParamName <> " = " <> nextCode <> "; continue " <> label <> "; }"
                NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
                  let doneRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
                      doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr) doneRaw
                  in "break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> doneCode <> "));"
                _ ->
                  let svRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false stepVal
                      svCode = boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal) svRaw
                  in matchStepForDone svCode (\d -> "std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> d <> "))")
            TailRecEither, _ ->
              let eRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false inner
                  eCode = boxUnbox renames valueEnums globalClassFields currentMod eitherAdt (inferTypeExpr currentMod aritiesMap globalClassFields curBound inner) eRaw
              in "{ let __tr_e: std::rc::Rc<" <> eitherPrefix <> "Either> = " <> eCode <> "; match __tr_e.as_ref() { " <> eitherPrefix <> "Either::Left(__tr_l) => break " <> label <> " std::rc::Rc::new(" <> eitherPrefix <> "Either::Left(__tr_l.clone())), " <> eitherPrefix <> "Either::Right(__tr_r) => " <> matchStepForDone "__tr_r.clone()" (\d -> "std::rc::Rc::new(" <> eitherPrefix <> "Either::Right(" <> d <> "))") <> " } }"
            TailRecMaybe, _ ->
              let mRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false inner
                  mCode = boxUnbox renames valueEnums globalClassFields currentMod maybeAdt (inferTypeExpr currentMod aritiesMap globalClassFields curBound inner) mRaw
              in "{ let __tr_m: std::rc::Rc<" <> maybePrefix <> "Maybe> = " <> mCode <> "; match __tr_m.as_ref() { " <> maybePrefix <> "Maybe::Nothing => break " <> label <> " std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing), " <> maybePrefix <> "Maybe::Just(__tr_j) => " <> matchStepForDone "__tr_j.clone()" (\d -> "std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> d <> "))") <> " } }"

        retAdt = case kind of
          TailRecEither -> eitherAdt
          TailRecMaybe -> maybeAdt
        loopCode =
          "{\n    let mut " <> trParamName <> ": " <> paramTyStr <> " = " <> seedCode <> ";\n    " <>
          label <> ": loop {\n        " <> genPureStep loopBound loopAlive stepBody <> "\n    }\n}"
      in boxUnbox renames valueEnums globalClassFields currentMod appTy retAdt loopCode

evalEffectCode :: String -> String
evalEffectCode raw =
  "{\n" <>
  "        let _val_eval: purust_core::Value = " <> raw <> ";\n" <>
  "        if let purust_core::Value::Func1(f) = _val_eval.resolve() {\n" <>
  "            f(purust_core::Value::Unit)\n" <>
  "        } else if let purust_core::Value::Record_a(r) = _val_eval.resolve() {\n" <>
  "            if r.call.is_some() {\n" <>
  "                r.call.clone().unwrap()(purust_core::Value::Unit)\n" <>
  "            } else {\n" <>
  "                _val_eval\n" <>
  "            }\n" <>
  "        } else {\n" <>
  "            _val_eval\n" <>
  "        }\n" <>
  "    }"

localVarName :: NeutralExpr -> Maybe String
localVarName expr = case stripCodegenWrappers expr of
  NeutralExpr (Local (Just (Ident nm)) _) -> Just (sanitizeIdent nm)
  NeutralExpr (Local Nothing lvl) -> Just ("lvl_" <> show (unwrap lvl))
  _ -> Nothing

isKnownMonadRec :: String -> NeutralExpr -> Boolean
isKnownMonadRec currentMod expr = case directCallName currentMod expr of
  Just "Control_Monad_Rec_Class_monadRecEffect" -> true
  Just "Control_Monad_ST_Internal_monadRecST" -> true
  _ -> false

tailRecEffectCall :: String -> NeutralExpr -> Array NeutralExpr -> Maybe { callback :: NeutralExpr, seed :: NeutralExpr }
tailRecEffectCall currentMod fn args = case stripCodegenWrappers fn, args of
  NeutralExpr (Accessor dict (GetProp "tailRecM")), [ callback, seed ]
    | isKnownMonadRec currentMod dict -> Just { callback, seed }
  _, [ dict, callback, seed ]
    | directCallName currentMod fn == Just "Control_Monad_Rec_Class_tailRecM"
    , isKnownMonadRec currentMod dict -> Just { callback, seed }
  _, _ -> Nothing

extractTailRecCallback :: String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> NeutralExpr -> Maybe { trParamName :: String, paramTy :: ExprType, stepBody :: NeutralExpr }
extractTailRecCallback currentMod aritiesMap globalClassFields bound cbExpr =
  case stripCodegenWrappers cbExpr of
    NeutralExpr (Abs params stepBody)
      | [ Tuple mbId lvl ] <- NonEmptyArray.toArray params ->
          let trParamName = case mbId of
                Just (Ident nm) -> sanitizeIdent nm
                Nothing -> "lvl_" <> show (unwrap lvl)
              cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound cbExpr
              paramTy = case extractAllArgTypes cbTy of
                arr | Just t <- Array.head arr -> t
                _ -> Any
          in if trParamName == "_" then Nothing else Just { trParamName, paramTy, stepBody }
    _ -> Nothing

emitTailRecEffect ::
  Map.Map String String ->
  ValueEnums ->
  String ->
  Set.Set String ->
  ReuseContext ->
  Map.Map String ExprType ->
  Map.Map String (Array (Tuple String ExprType)) ->
  Map.Map String ExprType ->
  Set.Set String ->
  Boolean ->
  NeutralExpr ->
  NeutralExpr ->
  String
emitTailRecEffect renames valueEnums currentMod allZeroArity reuseContext aritiesMap globalClassFields bound alive inEffectBlock callback seed =
  let
    stepPrefix = if currentMod == "Control_Monad_Rec_Class" then "crate::" else "Purs_Control_Monad_Rec_Class::"
    stripDefer :: NeutralExpr -> NeutralExpr
    stripDefer e@(NeutralExpr syntax) = case syntax of
      EffectDefer inner -> stripDefer inner
      Typed _ inner -> stripDefer inner
      Syn.TypeApp inner _ -> stripDefer inner
      _ -> e
    stripBindDefer :: NeutralExpr -> NeutralExpr
    stripBindDefer e@(NeutralExpr effectSyntax) = case effectSyntax of
      EffectDefer inner -> stripBindDefer inner
      Abs _ inner -> stripBindDefer inner
      UncurriedEffectAbs _ inner -> stripBindDefer inner
      Let ident l v innerBody -> NeutralExpr (Let ident l v (stripBindDefer innerBody))
      LetRec l bindings innerBody -> NeutralExpr (LetRec l bindings (stripBindDefer innerBody))
      Typed ty inner -> NeutralExpr (Typed ty (stripBindDefer inner))
      _ -> e
  in case extractTailRecCallback currentMod aritiesMap globalClassFields bound callback of
    Just { trParamName, paramTy, stepBody } ->
      let
        label = "'__purust_tr_" <> trParamName
        paramTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true paramTy
        outerFree = Set.delete trParamName (freeVariables stepBody)
        seedAlive = Set.union alive outerFree
        seedRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound seedAlive false seed
        seedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound seed
        seedCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy seedTy seedRaw
        loopBound = Map.insert trParamName paramTy bound
        loopAlive = Set.delete trParamName (Set.union alive outerFree)

        matchStepExpr :: String -> String
        matchStepExpr stepBoxed =
          "{\n            let __tr_step = (" <> stepBoxed <> ").unwrap_class_shared::<" <> stepPrefix <> "Step>();\n" <>
          "            match __tr_step.as_ref() {\n" <>
          "                " <> stepPrefix <> "Step::Loop(__tr_next) => { " <> trParamName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod paramTy Any "__tr_next.clone()" <> "; continue " <> label <> "; }\n" <>
          "                " <> stepPrefix <> "Step::Done(__tr_done) => break " <> label <> " __tr_done.clone(),\n" <>
          "            }\n        }"

        genStepBody :: Map.Map String ExprType -> Set.Set String -> NeutralExpr -> String
        genStepBody curBound curAlive stepExpr = case stripDefer stepExpr of
          NeutralExpr (EffectPure stepVal) -> case stripCodegenWrappers stepVal of
            NeutralExpr (CtorSaturated _ _ _ (Ident "Loop") [ Tuple _ nextExpr ]) ->
              let nextRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false nextExpr
                  nextTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound nextExpr
                  nextCode = boxUnbox renames valueEnums globalClassFields currentMod paramTy nextTy nextRaw
              in "{ " <> trParamName <> " = " <> nextCode <> "; continue " <> label <> "; }"
            NeutralExpr (CtorSaturated _ _ _ (Ident "Done") [ Tuple _ doneExpr ]) ->
              let doneRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false doneExpr
                  doneTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound doneExpr
                  doneCode = boxUnbox renames valueEnums globalClassFields currentMod Any doneTy doneRaw
              in "break " <> label <> " " <> doneCode <> ";"
            _ ->
              let svRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false stepVal
                  svTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound stepVal
                  svBoxed = boxUnbox renames valueEnums globalClassFields currentMod Any svTy svRaw
              in matchStepExpr svBoxed
          NeutralExpr (EffectBind mbId lvl val cont) ->
            let bName = case mbId of
                  Just (Ident n) -> sanitizeIdent n
                  Nothing -> "lvl_" <> show (unwrap lvl)
                realVal = stripBindDefer val
                fusedPeek = do
                  peekCall <- extractPeekImplCall currentMod realVal
                  let fieldVar = "__purust_peek_" <> bName
                  branches <- extractFusedPeekBranch bName fieldVar cont
                  pure { peekCall, fieldVar, branches }
            in case fusedPeek of
              Just { peekCall, fieldVar, branches } ->
                let
                  arrPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
                  branchVars = Set.union (freeVariables branches.justArm) (freeVariables branches.nothingArm)
                  aliveForIdx = Set.union curAlive (Set.union (freeVariables peekCall.arr) branchVars)
                  idxRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aliveForIdx false peekCall.idx
                  idxCode = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.idx) idxRaw
                  arrRefCode = case localVarName peekCall.arr of
                    Just arrVar -> "&" <> arrVar
                    Nothing ->
                      let arrRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.union curAlive branchVars) false peekCall.arr
                      in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound peekCall.arr) arrRaw <> ")"
                  justBound = Map.insert fieldVar Any curBound
                in
                  "if let std::option::Option::Some(mut " <> fieldVar <> ") = " <> arrPrefix <> "Data_Array_ST_peek_now(" <> idxCode <> ", " <> arrRefCode <> ") {\n        " <>
                  genStepBody justBound curAlive branches.justArm <> "\n    } else {\n        " <>
                  genStepBody curBound curAlive branches.nothingArm <> "\n    }"
              Nothing ->
                let
                  valExecutesInline = executesInEffectBlock currentMod realVal
                  aliveForVal = Set.union curAlive (freeVariables cont)
                  rawValCode =
                    if valExecutesInline then
                      codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aliveForVal true realVal
                    else
                      boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound realVal)
                        (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aliveForVal true realVal)
                  valCode = if valExecutesInline then rawValCode else evalEffectCode rawValCode
                  contVars = freeVariables cont
                  valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                  boundTy = case unwrapType valTy of
                    ADT _ _ [t] -> t
                    _ -> Any
                  nextBound = Map.insert bName boundTy curBound
                  bindStmt =
                    if Set.member bName contVars
                      then "    let mut " <> bName <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod boundTy Any valCode <> ";\n"
                      else "    drop(" <> valCode <> ");\n"
                in "{\n" <> bindStmt <> "    " <> genStepBody nextBound curAlive cont <> "\n}"
          NeutralExpr (Branch branches def) ->
            let branchesArr = NonEmptyArray.toArray branches
                branchStrs = Array.mapWithIndex (\i (Pair cond armBody) ->
                  let rest = Array.drop (i + 1) branchesArr
                      varsRest = Array.foldl (\acc (Pair c b) -> Set.union acc (Set.union (freeVariables c) (freeVariables b))) (freeVariables def) rest
                      aliveCond = Set.union curAlive (Set.union (freeVariables armBody) varsRest)
                      condRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aliveCond false cond
                      condTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound cond
                      condCode = boxUnbox renames valueEnums globalClassFields currentMod Boolean condTy condRaw
                  in "if " <> condCode <> " {\n        " <> genStepBody curBound curAlive armBody <> "\n    }"
                ) branchesArr
            in String.joinWith " else " branchStrs <> " else {\n        " <> genStepBody curBound curAlive def <> "\n    }"
          NeutralExpr (Let mbId lvl val body)
            | fromMaybe ("lvl_" <> show (unwrap lvl)) (map (\(Ident n) -> sanitizeIdent n) mbId) /= trParamName ->
                let bName = case mbId of
                      Just (Ident n) -> sanitizeIdent n
                      Nothing -> "lvl_" <> show (unwrap lvl)
                in case inlineEffectLet currentMod bName val body of
                  Just inlinedEff -> genStepBody curBound curAlive inlinedEff
                  Nothing ->
                    let bodyVars = freeVariables body
                        aliveForVal = Set.union curAlive bodyVars
                        valCode = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aliveForVal false val
                        valTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                        nextBound = Map.insert bName valTy curBound
                        deadCode = if Set.member bName bodyVars then "" else "    drop(" <> bName <> ");\n"
                    in "{\n    let mut " <> bName <> " = " <> valCode <> ";\n" <> deadCode <> "    " <> genStepBody nextBound curAlive body <> "\n}"
          NeutralExpr (Fail _) -> "unimplemented!()"
          other ->
            let ran =
                  if executesInEffectBlock currentMod other then
                    codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive true other
                  else
                    evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields curBound other)
                      (codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound curAlive false other))
            in matchStepExpr ran

        loopBodyCode = genStepBody loopBound loopAlive stepBody
      in
        if inEffectBlock then
          "{\n    let mut " <> trParamName <> ": " <> paramTyStr <> " = " <> seedCode <> ";\n    " <> label <> ": loop {\n        " <> loopBodyCode <> "\n    }\n}"
        else
          let
            captureVars = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable outerFree)
            toCloneOutside = Array.filter (\v -> Set.member v alive) captureVars
            outsideClones = String.joinWith "" (map (\v -> "    let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") toCloneOutside)
            insideClones = String.joinWith "" (map (\v -> "        let mut " <> sanitizeIdent v <> " = " <> sanitizeIdent v <> ".clone();\n") captureVars)
          in
            "{\n    let __purust_tr_seed: " <> paramTyStr <> " = " <> seedCode <> ";\n" <>
            outsideClones <>
            "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
            insideClones <>
            "        let mut " <> trParamName <> ": " <> paramTyStr <> " = __purust_tr_seed.clone();\n" <>
            "        " <> label <> ": loop {\n            " <> loopBodyCode <> "\n        }\n" <>
            "    })))\n}"
    Nothing ->
      let
        cbAlive = Set.union alive (freeVariables seed)
        cbRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound cbAlive false callback
        cbTy = inferTypeExpr currentMod aritiesMap globalClassFields bound callback
        cbCode = boxUnbox renames valueEnums globalClassFields currentMod Any cbTy cbRaw
        seedRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false seed
        seedTy = inferTypeExpr currentMod aritiesMap globalClassFields bound seed
        seedCode = boxUnbox renames valueEnums globalClassFields currentMod Any seedTy seedRaw
        loopCore cbExpr seedExpr =
          "let __tr_cb = (" <> cbExpr <> ").unwrap_func1();\n" <>
          "        let mut __tr_state: purust_core::Value = " <> seedExpr <> ";\n" <>
          "        loop {\n" <>
          "            let __tr_eff: purust_core::Value = __tr_cb(__tr_state);\n" <>
          "            let __tr_val: purust_core::Value = " <> evalEffectCode "__tr_eff" <> ";\n" <>
          "            let __tr_step = __tr_val.unwrap_class_shared::<" <> stepPrefix <> "Step>();\n" <>
          "            match __tr_step.as_ref() {\n" <>
          "                " <> stepPrefix <> "Step::Loop(__tr_next) => { __tr_state = __tr_next.clone(); }\n" <>
          "                " <> stepPrefix <> "Step::Done(__tr_done) => break __tr_done.clone(),\n" <>
          "            }\n" <>
          "        }"
      in
        if inEffectBlock then
          "{\n        " <> loopCore cbCode seedCode <> "\n    }"
        else
          "{\n    let __purust_tr_cb: purust_core::Value = " <> cbCode <> ";\n" <>
          "    let __purust_tr_seed: purust_core::Value = " <> seedCode <> ";\n" <>
          "    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n" <>
          "        " <> loopCore "__purust_tr_cb.clone()" "__purust_tr_seed.clone()" <> "\n" <>
          "    })))\n}"

-- Only descend through forms whose printer preserves the worker context.
-- Closures, effects, aggregate literals and specialized traversals can reset
-- it. Those forms, partial applications and first-class references still need
-- a recursive Value binding, reconstructed for singleton function groups or
-- retained as a capture for other recursive groups.
directSelfCallsOnly :: String -> Int -> NeutralExpr -> Boolean
directSelfCallsOnly name arity = go
  where
  isSelf expr = case stripCodegenWrappers expr of
    NeutralExpr (Local (Just (Ident ident)) _) -> sanitizeIdent ident == name
    _ -> false

  go expr@(NeutralExpr syn)
    | isEffectNode expr = not (Set.member name (freeVariables expr))
    | otherwise = case syn of
    Typed _ inner -> go inner
    Syn.TypeApp inner _ -> go inner
    App fn args | isSelf fn && NonEmptyArray.length args == arity ->
      Array.all go (NonEmptyArray.toArray args)
    UncurriedApp fn args | isSelf fn && Array.length args == arity -> Array.all go args
    UncurriedApp fn args -> go fn && Array.all go args
    Branch _ _ -> Array.all go (Array.fromFoldable syn)
    Let _ _ value body -> go value && go body
    CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ v) -> go v) fs
    PrimOp (Op1 _ a) -> go a
    PrimOp (Op2 OpArrayIndex _ _) -> not (Set.member name (freeVariables expr))
    PrimOp (Op2 _ a b) -> go a && go b
    _ -> not (Set.member name (freeVariables expr))

extractLetRecAbs :: ExprType -> NeutralExpr -> Maybe { params :: Array String, argTypes :: Array ExprType, retType :: ExprType, body :: NeutralExpr, isUncurried :: Boolean }
extractLetRecAbs valTy val =
  let allArgTypes = extractAllArgTypes valTy
      retType = extractFinalRetType valTy
  in case stripCodegenWrappers val of
       NeutralExpr (UncurriedAbs params body) | not (Array.null params) ->
         let pNames = map (\(Tuple mbId lvl) -> case mbId of
               Just (Ident x) -> sanitizeIdent x
               Nothing -> "lvl_" <> show (unwrap lvl)) params
             uArgTys = if Array.length allArgTypes == Array.length pNames then allArgTypes else map (\_ -> Any) pNames
             uRetTy = if Array.length allArgTypes == Array.length pNames then retType else Any
         in Just { params: pNames, argTypes: uArgTys, retType: uRetTy, body, isUncurried: true }
       _ ->
         if Array.length allArgTypes > 0 then
           map (\(Tuple params body) -> { params, argTypes: allArgTypes, retType, body, isUncurried: false })
             (extractAbsParams (Array.length allArgTypes) val)
         else Nothing

emitInlineOrdImplCall
  :: Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitInlineOrdImplCall renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    ordPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
    ordAdt = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
    ordTyStr = ordPrefix <> "Ordering"
    tagCtor tag = ordPrefix <> "Ordering::" <> tag
    emitBoxed expectedTy argAlive expr =
      let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false expr
          actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
      in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
    -- Borrow a `&str` without cloning `String` for literals, live locals, or ctor field reads!
    emitStrRefBinding tagPrefix argAlive expr =
      let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          clean = stripCodegenWrappers expr
      in case clean of
        NeutralExpr (Lit (LitString s)) ->
          Tuple "" (rustStrLiteral s)
        NeutralExpr (Local (Just (Ident n)) _) ->
          let nSan = sanitizeIdent n
              localTy = fromMaybe actualTy (Map.lookup nSan bound)
          in if unwrapType localTy == String then Tuple "" (nSan <> ".as_str()")
             else Tuple "" (nSan <> ".unwrap_string_ref()")
        NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx)) ->
          let modName = case mbMod of
                Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                Nothing -> currentMod
              enumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
              cName = sanitizeIdent ctorName
              matchArgs = String.joinWith ", " (map (\i -> if i == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
              expectedBaseTy = ADT tyNameStr [ modName, tyNameStr ] []
              ctorFqn = modName <> "_" <> cName
              declaredFieldTy = case Map.lookup ctorFqn aritiesMap of
                Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) fieldIdx)
                Nothing -> Any
              baseVar = "__ord_b_" <> tagPrefix
              baseCode = emitBoxed expectedBaseTy argAlive base
              fieldBorrow = if unwrapType declaredFieldTy == String then "__f.as_str()" else "__f.unwrap_string_ref()"
          in Tuple ("let " <> baseVar <> " = " <> baseCode <> "; ")
                   ("{ match (" <> baseVar <> ").as_ref() { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fieldBorrow <> ", _ => unreachable!() } }")
        _ ->
          let tmpVar = "__ord_s_" <> tagPrefix
          in if unwrapType actualTy == String then
               Tuple ("let " <> tmpVar <> " = " <> emitBoxed String argAlive expr <> "; ") (tmpVar <> ".as_str()")
             else
               Tuple ("let " <> tmpVar <> " = " <> emitBoxed Any argAlive expr <> "; ") (tmpVar <> ".unwrap_string_ref()")
  in case directCallName currentMod fn, argsArr of
    -- Partial 3-arg comparators: zero-alloc Func2::Static!
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: i64, _a1: i64| -> " <> ordTyStr <> " { match _a0.cmp(&_a1) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } } as fn(i64, i64) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Int, Int ] ordAdt) staticFn)
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: String, _a1: String| -> " <> ordTyStr <> " { match _a0.as_str().cmp(_a1.as_str()) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } } as fn(String, String) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ String, String ] ordAdt) staticFn)
    Just "Data_Ord_ordNumberImpl", [ lt, eq, gt ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let staticFn = "purust_core::Func2::Static(|_a0: f64, _a1: f64| -> " <> ordTyStr <> " { if _a0 < _a1 { " <> tagCtor tLt <> " } else if _a0 > _a1 { " <> tagCtor tGt <> " } else { " <> tagCtor tEq <> " } } as fn(f64, f64) -> " <> ordTyStr <> ")"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy (Func [ Number, Number ] ordAdt) staticFn)
    -- Saturated 5-arg comparators: direct inline zero-clone comparison!
    Just "Data_Ord_ordIntImpl", [ lt, eq, gt, a, b ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let aCode = emitBoxed Int (Set.union alive (freeVariables b)) a
              bCode = emitBoxed Int alive b
              cmpCode = "match (" <> aCode <> ").cmp(&(" <> bCode <> ")) { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy ordAdt cmpCode)
    Just "Data_Ord_ordStringImpl", [ lt, eq, gt, a, b ]
      | Just tLt <- classifyOrderingTag lt, Just tEq <- classifyOrderingTag eq, Just tGt <- classifyOrderingTag gt ->
          let Tuple bindA refA = emitStrRefBinding "a" (Set.union alive (freeVariables b)) a
              Tuple bindB refB = emitStrRefBinding "b" alive b
              cmpCode = "{ " <> bindA <> bindB <> "match (" <> refA <> ").cmp(" <> refB <> ") { std::cmp::Ordering::Less => " <> tagCtor tLt <> ", std::cmp::Ordering::Equal => " <> tagCtor tEq <> ", std::cmp::Ordering::Greater => " <> tagCtor tGt <> " } }"
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy ordAdt cmpCode)
    _, _ -> Nothing

emitMapIntrinsicCall
  :: Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitMapIntrinsicCall renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    hasMapAdt = Map.member "Data_Map_Internal_Node" aritiesMap
      && Map.member "Data_Tuple_Tuple" aritiesMap
      && Map.member "Data_Maybe_Just" aritiesMap
      && Map.member "Data_Ord_ordInt" aritiesMap
    hasTupleAdt = Map.member "Data_Tuple_Tuple" aritiesMap
  in case MapIntrinsics.matchMapIntrinsicCall currentMod reuseContext.localOrdKinds hasMapAdt hasTupleAdt fn argsArr of
    Nothing -> Nothing
    Just call ->
      let
        mapPrefix = if currentMod == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
        tupleRust = if currentMod == "Data_Tuple" then "crate::Tuple" else "Purs_Data_Tuple::Tuple"
        mapTy = ADT "Map" [ "Data", "Map", "Internal", "Map" ] []
        maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
        ordTy = ADT "Ord" [ "Data", "Ord", "Ord" ] []
        tupleTy = ADT "Tuple" [ "Data", "Tuple", "Tuple" ] []
        orderingTy = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
        combineTy = Func [ Any, Any ] Any
        alterFnTy = Func [ maybeTy ] maybeTy
        predTy = Func [ Any, Any ] Boolean
        cmpFnTy = Func [ Any, Any ] orderingTy
        mapRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false mapTy
        emitBoxed expectedTy argAlive expr =
          let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
        emitBorrowedMap argAlive expr = case stripCodegenWrappers expr of
          NeutralExpr (Local (Just (Ident n)) _) ->
            let nSan = sanitizeIdent n
                localTy = fromMaybe Any (Map.lookup nSan bound)
            in if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == mapRustRepr then
                 Tuple "" (nSan <> ".as_ref()")
               else
                 Tuple ("let __mk_m = " <> emitBoxed mapTy argAlive expr <> "; ") "__mk_m.as_ref()"
          _ -> Tuple ("let __mk_m = " <> emitBoxed mapTy argAlive expr <> "; ") "__mk_m.as_ref()"
        emitBorrowedStr argAlive expr =
          let actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in case stripCodegenWrappers expr of
            NeutralExpr (Lit (LitString s)) -> Tuple "" (rustStrLiteral s)
            NeutralExpr (Local (Just (Ident n)) _) ->
              let nSan = sanitizeIdent n
                  localTy = fromMaybe Any (Map.lookup nSan bound)
              in if unwrapType localTy == String then Tuple "" (nSan <> ".as_str()")
                 else if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == "crate::UnknownType" then Tuple "" (nSan <> ".unwrap_string_ref()")
                 else Tuple ("let __mk_ks = " <> emitBoxed String argAlive expr <> "; ") "__mk_ks.as_str()"
            _ ->
              if unwrapType actualTy == String then
                Tuple ("let __mk_ks = " <> emitBoxed String argAlive expr <> "; ") "__mk_ks.as_str()"
              else
                Tuple ("let __mk_ks = " <> emitBoxed Any argAlive expr <> "; ") "__mk_ks.unwrap_string_ref()"
        valueCmpFor :: KeyOrd -> String
        valueCmpFor OrdInt = "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int())"
        valueCmpFor OrdString = "|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref())"
        valueCmpFor OrdNumber = "|__a: &crate::UnknownType, __b: &crate::UnknownType| { let __x = __a.unwrap_number(); let __y = __b.unwrap_number(); if __x < __y { std::cmp::Ordering::Less } else if __x == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }"
        valueCmpFor OrdTupleIntStr = "|__a: &crate::UnknownType, __b: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __a0, ref __a1) = *__a.unwrap_class::<" <> tupleRust <> ">(); let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__b.unwrap_class::<" <> tupleRust <> ">(); __a0.unwrap_int().cmp(&__b0.unwrap_int()).then_with(|| __a1.unwrap_string_ref().cmp(__b1.unwrap_string_ref())) }"
        emitOrdValueCmp :: Maybe KeyOrd -> NeutralExpr -> Set.Set String -> { bind :: String, ref :: String, keepExisting :: String }
        emitOrdValueCmp mbKind ordExpr restAlive = case mbKind of
          Just kind -> { bind: "let __mk_cmp = " <> valueCmpFor kind <> "; ", ref: "&__mk_cmp", keepExisting: "true" }
          Nothing ->
            let ordCode = emitBoxed ordTy restAlive ordExpr
            in { bind: "let __mk_ord = " <> ordCode <> "; let __mk_cmp = " <> mapPrefix <> "__purust_map_ord_cmp(&__mk_ord); ", ref: "&__mk_cmp", keepExisting: "false" }
        emitFnValueCmp :: Maybe KeyOrd -> NeutralExpr -> Set.Set String -> { bind :: String, ref :: String, keepExisting :: String }
        emitFnValueCmp mbKind cmpExpr restAlive = case mbKind of
          Just kind -> { bind: "let __mk_cmp = " <> valueCmpFor kind <> "; ", ref: "&__mk_cmp", keepExisting: "true" }
          Nothing ->
            let cmpCode = emitBoxed cmpFnTy restAlive cmpExpr
            in { bind: "let __mk_cmp = " <> mapPrefix <> "__purust_map_fn_cmp(" <> cmpCode <> "); ", ref: "&__mk_cmp", keepExisting: "false" }
        emitBorrowedKeyAndCmp :: Maybe KeyOrd -> NeutralExpr -> NeutralExpr -> Set.Set String -> { bind :: String, cmpExpr :: String, keyRef :: String }
        emitBorrowedKeyAndCmp mbKind ordExpr keyExpr afterKeyAlive = case mbKind of
          Just OrdInt ->
            let kCode = emitBoxed Int afterKeyAlive keyExpr
            in { bind: "let __mk_k: i64 = " <> kCode <> "; ", cmpExpr: "|__k: &i64, __mk: &crate::UnknownType| __k.cmp(&__mk.unwrap_int())", keyRef: "&__mk_k" }
          Just OrdString ->
            let Tuple kBind kRef = emitBorrowedStr afterKeyAlive keyExpr
            in { bind: kBind, cmpExpr: "|__k: &str, __mk: &crate::UnknownType| __k.cmp(__mk.unwrap_string_ref())", keyRef: kRef }
          Just OrdNumber ->
            let kCode = emitBoxed Number afterKeyAlive keyExpr
            in { bind: "let __mk_k: f64 = " <> kCode <> "; ", cmpExpr: "|__k: &f64, __mk: &crate::UnknownType| { let __y = __mk.unwrap_number(); if *__k < __y { std::cmp::Ordering::Less } else if *__k == __y { std::cmp::Ordering::Equal } else { std::cmp::Ordering::Greater } }", keyRef: "&__mk_k" }
          Just OrdTupleIntStr ->
            let kCode = emitBoxed tupleTy afterKeyAlive keyExpr
            in { bind: "let __mk_kt = " <> kCode <> "; ", cmpExpr: "|__k: &" <> tupleRust <> ", __mk: &crate::UnknownType| { let " <> tupleRust <> "::Tuple(ref __a0, ref __a1) = *__k; let " <> tupleRust <> "::Tuple(ref __b0, ref __b1) = *__mk.unwrap_class::<" <> tupleRust <> ">(); __a0.unwrap_int().cmp(&__b0.unwrap_int()).then_with(|| __a1.unwrap_string_ref().cmp(__b1.unwrap_string_ref())) }", keyRef: "__mk_kt.as_ref()" }
          Nothing ->
            let ordCode = emitBoxed ordTy (Set.union afterKeyAlive (freeVariables keyExpr)) ordExpr
                kCode = emitBoxed Any afterKeyAlive keyExpr
            in { bind: "let __mk_ord = " <> ordCode <> "; let __mk_cmp = " <> mapPrefix <> "__purust_map_ord_cmp(&__mk_ord); let __mk_k = " <> kCode <> "; ", cmpExpr: "__mk_cmp", keyRef: "&__mk_k" }
        retMap code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy mapTy code)
        retMaybe code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy maybeTy code)
        retBool code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Boolean code)
      in case call of
        MapLookup { ord, keyKind, key, map: mp } ->
          let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
              Tuple mBind mRef = emitBorrowedMap alive mp
          in retMaybe ("{ " <> kc.bind <> mBind <> mapPrefix <> "__purust_map_lookup_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ") }")
        MapMember { ord, keyKind, key, map: mp } ->
          let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
              Tuple mBind mRef = emitBorrowedMap alive mp
          in retBool ("{ " <> kc.bind <> mBind <> mapPrefix <> "__purust_map_member_by(" <> kc.cmpExpr <> ", " <> kc.keyRef <> ", " <> mRef <> ") }")
        MapDelete { ord, keyKind, key, map: mp } ->
          let kc = emitBorrowedKeyAndCmp keyKind ord key (Set.union alive (freeVariables mp))
              mCode = emitBoxed mapTy alive mp
          in retMap ("{ " <> kc.bind <> "let __mk_cmp_del = " <> kc.cmpExpr <> "; " <> mapPrefix <> "__purust_map_delete_by(&__mk_cmp_del, " <> kc.keyRef <> ", " <> mCode <> ") }")
        MapInsert { ord, keyKind, key, val, map: mp } ->
          let restAfterOrd = Set.unions [ alive, freeVariables key, freeVariables val, freeVariables mp ]
              cmp = emitOrdValueCmp keyKind ord restAfterOrd
              kCode = emitBoxed Any (Set.unions [ alive, freeVariables val, freeVariables mp ]) key
              vCode = emitBoxed Any (Set.union alive (freeVariables mp)) val
              mCode = emitBoxed mapTy alive mp
          in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_insert_by(" <> cmp.ref <> ", " <> kCode <> ", " <> vCode <> ", " <> mCode <> ") }")
        MapInsertWith { ord, keyKind, combine, key, val, map: mp } ->
          let restAfterOrd = Set.unions [ alive, freeVariables combine, freeVariables key, freeVariables val, freeVariables mp ]
              cmp = emitOrdValueCmp keyKind ord restAfterOrd
              fCode = emitBoxed combineTy (Set.unions [ alive, freeVariables key, freeVariables val, freeVariables mp ]) combine
              kCode = emitBoxed Any (Set.unions [ alive, freeVariables val, freeVariables mp ]) key
              vCode = emitBoxed Any (Set.union alive (freeVariables mp)) val
              mCode = emitBoxed mapTy alive mp
          in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_insert_with_by(" <> cmp.ref <> ", &|__a, __b| __mk_f(__a, __b), " <> kCode <> ", " <> vCode <> ", " <> mCode <> ") }")
        MapAlter { ord, keyKind, alterFn, key, map: mp } ->
          let restAfterOrd = Set.unions [ alive, freeVariables alterFn, freeVariables key, freeVariables mp ]
              cmp = emitOrdValueCmp keyKind ord restAfterOrd
              fCode = emitBoxed alterFnTy (Set.unions [ alive, freeVariables key, freeVariables mp ]) alterFn
              kCode = emitBoxed Any (Set.union alive (freeVariables mp)) key
              mCode = emitBoxed mapTy alive mp
          in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_alter_by(" <> cmp.ref <> ", &|__a| __mk_f(__a), " <> kCode <> ", " <> mCode <> ") }")
        MapUnion { ord, keyKind, left, right } ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
              lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
              rCode = emitBoxed mapTy alive right
          in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_union_by(" <> cmp.ref <> ", " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
        MapUnionWith { ord, keyKind, combine, left, right } ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
              fCode = emitBoxed combineTy (Set.unions [ alive, freeVariables left, freeVariables right ]) combine
              lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
              rCode = emitBoxed mapTy alive right
          in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", &|__a, __b| __mk_f(__a, __b), " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
        MapUnsafeUnionWith { cmpFn, keyKind, combine, left, right } ->
          let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
              fCode = emitBoxed combineTy (Set.unions [ alive, freeVariables left, freeVariables right ]) combine
              lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
              rCode = emitBoxed mapTy alive right
          in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_union_with_by(" <> cmp.ref <> ", &|__a, __b| __mk_f(__a, __b), " <> cmp.keepExisting <> ", " <> lCode <> ", " <> rCode <> ") }")
        MapIntersection { ord, keyKind, left, right } ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
              lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
              rCode = emitBoxed mapTy alive right
          in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_intersection_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
        MapIntersectionWith { ord, keyKind, combine, left, right } ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
              fCode = emitBoxed combineTy (Set.unions [ alive, freeVariables left, freeVariables right ]) combine
              lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
              rCode = emitBoxed mapTy alive right
          in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", &|__a, __b| __mk_f(__a, __b), " <> lCode <> ", " <> rCode <> ") }")
        MapUnsafeIntersectionWith { cmpFn, keyKind, combine, left, right } ->
          let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables combine, freeVariables left, freeVariables right ])
              fCode = emitBoxed combineTy (Set.unions [ alive, freeVariables left, freeVariables right ]) combine
              lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
              rCode = emitBoxed mapTy alive right
          in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; " <> mapPrefix <> "__purust_map_intersection_with_by(" <> cmp.ref <> ", &|__a, __b| __mk_f(__a, __b), " <> lCode <> ", " <> rCode <> ") }")
        MapDifference { ord, keyKind, left, right } ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables left, freeVariables right ])
              lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
              rCode = emitBoxed mapTy alive right
          in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_difference_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
        MapUnsafeDifference { cmpFn, keyKind, left, right } ->
          let cmp = emitFnValueCmp keyKind cmpFn (Set.unions [ alive, freeVariables left, freeVariables right ])
              lCode = emitBoxed mapTy (Set.union alive (freeVariables right)) left
              rCode = emitBoxed mapTy alive right
          in retMap ("{ " <> cmp.bind <> mapPrefix <> "__purust_map_difference_by(" <> cmp.ref <> ", " <> lCode <> ", " <> rCode <> ") }")
        MapFilterWithKey { pred, map: mp } ->
          let pCode = emitBoxed predTy (Set.union alive (freeVariables mp)) pred
              Tuple mBind mRef = emitBorrowedMap alive mp
          in retMap ("{ let __mk_p = " <> pCode <> "; " <> mBind <> mapPrefix <> "__purust_map_filter_with_key_by(&|__k: &crate::UnknownType, __v: &crate::UnknownType| __mk_p(__k.clone(), __v.clone()), " <> mRef <> ") }")
        MapFromFoldableArray { ord, keyKind, arr } ->
          let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables arr))
              aCode = emitBoxed Any alive arr
          in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")
        MapFromFoldableWithArray { ord, keyKind, combine, arr } ->
          let cmp = emitOrdValueCmp keyKind ord (Set.unions [ alive, freeVariables combine, freeVariables arr ])
              fCode = emitBoxed combineTy (Set.union alive (freeVariables arr)) combine
              aCode = emitBoxed Any alive arr
          in retMap ("{ " <> cmp.bind <> "let __mk_f = " <> fCode <> "; let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_map_from_array_with_by(" <> cmp.ref <> ", &|__a, __b| __mk_f(__a, __b), &__mk_arr) }")
        SetFromFoldableArray { ord, keyKind, arr } -> case keyKind of
          Just OrdInt ->
            let aCode = emitBoxed Any alive arr
            in retMap ("{ let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_int(&__mk_arr) }")
          _ ->
            let cmp = emitOrdValueCmp keyKind ord (Set.union alive (freeVariables arr))
                aCode = emitBoxed Any alive arr
            in retMap ("{ " <> cmp.bind <> "let __mk_arr = " <> aCode <> "; " <> mapPrefix <> "__purust_set_from_array_by(" <> cmp.ref <> ", &__mk_arr) }")

extractFoldStep2 :: NeutralExpr -> Maybe (Tuple (Array String) NeutralExpr)
extractFoldStep2 fExpr = case extractAbsParams 2 fExpr of
  Just res -> Just res
  Nothing -> case extractAbsParams 1 fExpr of
    Just (Tuple [ p0 ] body) -> case stripCodegenWrappers body of
      NeutralExpr (App g args) ->
        let eta = NeutralExpr (Local (Just (Ident "__fl_eta_1")) (Level (-1)))
        in Just (Tuple [ p0, "__fl_eta_1" ] (NeutralExpr (App g (NonEmptyArray.snoc args eta))))
      _ -> Nothing
    _ -> case stripCodegenWrappers fExpr of
      NeutralExpr (Var (Qualified _ _)) ->
        let eta0 = NeutralExpr (Local (Just (Ident "__fl_eta_0")) (Level (-1)))
            eta1 = NeutralExpr (Local (Just (Ident "__fl_eta_1")) (Level (-1)))
        in Just (Tuple [ "__fl_eta_0", "__fl_eta_1" ] (NeutralExpr (App fExpr (NonEmptyArray.cons' eta0 [ eta1 ]))))
      _ -> Nothing

emitListIntrinsicCall
  :: Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> ExprType
  -> NeutralExpr
  -> Array NeutralExpr
  -> Maybe String
emitListIntrinsicCall renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr =
  let
    hasListTypes = Map.member "Data_List_Types_Cons" aritiesMap
    hasListMod = hasListTypes && Map.member "Data_NonEmpty_NonEmpty" aritiesMap && Map.member "Data_List_length" aritiesMap
  in case ListIntrinsics.matchListIntrinsicCall currentMod hasListTypes hasListMod fn argsArr of
    Nothing -> Nothing
    Just call ->
      let
        listTypesPrefix = if currentMod == "Data_List_Types" then "crate::" else "Purs_Data_List_Types::"
        listModPrefix = if currentMod == "Data_List" then "crate::" else "Purs_Data_List::"
        ordPrefix = if currentMod == "Data_Ordering" then "crate::" else "Purs_Data_Ordering::"
        listTy = ADT "List" [ "Data", "List", "Types", "List" ] []
        orderingTy = ADT "Ordering" [ "Data", "Ordering", "Ordering" ] []
        listRustRepr = codegenExprTypeWithValueEnums valueEnums currentMod false listTy
        emitBoxed expectedTy argAlive expr =
          let raw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in boxUnbox renames valueEnums globalClassFields currentMod expectedTy actualTy raw
        emitBorrowedList tag argAlive expr = case stripCodegenWrappers expr of
          NeutralExpr (Local (Just (Ident n)) _) ->
            let nSan = sanitizeIdent n
                localTy = fromMaybe Any (Map.lookup nSan bound)
            in if codegenExprTypeWithValueEnums valueEnums currentMod false localTy == listRustRepr then
                 Tuple "" (nSan <> ".as_ref()")
               else
                 Tuple ("let __lk_" <> tag <> " = " <> emitBoxed listTy argAlive expr <> "; ") ("__lk_" <> tag <> ".as_ref()")
          _ -> Tuple ("let __lk_" <> tag <> " = " <> emitBoxed listTy argAlive expr <> "; ") ("__lk_" <> tag <> ".as_ref()")
        unboxBorrowedVal ty refExpr = case unwrapType ty of
          Int -> "(" <> refExpr <> ").unwrap_int()"
          Number -> "(" <> refExpr <> ").unwrap_number()"
          Boolean -> "(" <> refExpr <> ").unwrap_bool()"
          _ -> boxUnbox renames valueEnums globalClassFields currentMod ty Any ("(" <> refExpr <> ").clone()")
        retList code = Just (boxUnbox renames valueEnums globalClassFields currentMod appTy listTy code)
      in case call of
        ListLength { list } ->
          let Tuple lBind lRef = emitBorrowedList "len" alive list
          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("{ " <> lBind <> listModPrefix <> "__purust_list_length(" <> lRef <> ") }"))
        ListSortBy { cmpKind, cmp, list } ->
          let lCode = emitBoxed listTy alive list
          in case cmpKind of
            Just ListOrdInt ->
              retList (listModPrefix <> "__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int().cmp(&__b.unwrap_int()), " <> lCode <> ")")
            Just ListOrdString ->
              retList (listModPrefix <> "__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref().cmp(__b.unwrap_string_ref()), " <> lCode <> ")")
            Nothing ->
              let cmpCode = emitBoxed (Func [ Any, Any ] orderingTy) (Set.union alive (freeVariables list)) cmp
              in retList ("{ let __lc = " <> cmpCode <> "; " <> listModPrefix <> "__purust_list_sort_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| match __lc(__a.clone(), __b.clone()) { " <> ordPrefix <> "Ordering::LT => std::cmp::Ordering::Less, " <> ordPrefix <> "Ordering::EQ => std::cmp::Ordering::Equal, " <> ordPrefix <> "Ordering::GT => std::cmp::Ordering::Greater }, " <> lCode <> ") }")
        ListGroupBy { eqKind, eq, list } ->
          let Tuple lBind lRef = emitBorrowedList "grp" alive list
          in case eqKind of
            Just ListEqInt ->
              retList ("{ " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_int() == __b.unwrap_int(), " <> lRef <> ") }")
            Just ListEqString ->
              retList ("{ " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __a.unwrap_string_ref() == __b.unwrap_string_ref(), " <> lRef <> ") }")
            Nothing ->
              let eqCode = emitBoxed (Func [ Any, Any ] Boolean) (Set.union alive (freeVariables list)) eq
              in retList ("{ let __le = " <> eqCode <> "; " <> lBind <> listModPrefix <> "__purust_list_group_by(|__a: &crate::UnknownType, __b: &crate::UnknownType| __le(__a.clone(), __b.clone()), " <> lRef <> ") }")
        ListFoldl { foldFn, init, list } -> case extractAbsParams 2 foldFn of
          Just (Tuple [ accP, elP ] body) ->
            let fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn
                argTys = extractAllArgTypes fTy
                accTy = fromMaybe Any (Array.index argTys 0)
                elTy = fromMaybe Any (Array.index argTys 1)
                accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables list ]) init
                Tuple lBind lRef = emitBorrowedList "fl" (Set.union alive (freeVariables foldFn)) list
                b0 = if accP /= "_" then Map.insert accP accTy bound else bound
                loopBound = if elP /= "_" then Map.insert elP elTy b0 else b0
                outerFree = Set.delete elP (Set.delete accP (freeVariables body))
                loopAlive = Set.delete elP (Set.delete accP (Set.union alive outerFree))
                bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> unboxBorrowedVal elTy "__lf_h" <> "; " else ""
                stepRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields loopBound loopAlive false body
                stepTy = inferTypeExpr currentMod aritiesMap globalClassFields loopBound body
                stepCode = boxUnbox renames valueEnums globalClassFields currentMod accTy stepTy stepRaw
                loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                  "let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                  "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur {\n" <>
                  "        " <> bindAcc <> bindEl <> "__lf_acc = " <> stepCode <> ";\n" <>
                  "        __lf_cur = __lf_t.as_ref();\n    }\n    __lf_acc\n}"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
          _ -> Nothing
        ListFoldlZipReverseSelf { foldFn, init, zipFn, list } ->
          case extractAbsParams 2 foldFn, extractAbsParams 2 zipFn of
            Just (Tuple [ accP, elP ] fBody), Just (Tuple [ zaP, zbP ] zBody) ->
              let fArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn)
                  zTy = inferTypeExpr currentMod aritiesMap globalClassFields bound zipFn
                  zArgTys = extractAllArgTypes zTy
                  zRetTy = extractFinalRetType zTy
                  accTy = fromMaybe Any (Array.index fArgTys 0)
                  elTy = fromMaybe Any (Array.index fArgTys 1)
                  zaTy = fromMaybe Any (Array.index zArgTys 0)
                  zbTy = fromMaybe Any (Array.index zArgTys 1)
                  accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                  zRetTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true zRetTy
                  initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables list ]) init
                  Tuple lBind lRef = emitBorrowedList "flz" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn ]) list
                  zb0 = if zaP /= "_" then Map.insert zaP zaTy bound else bound
                  zBound = if zbP /= "_" then Map.insert zbP zbTy zb0 else zb0
                  zOuterFree = Set.delete zbP (Set.delete zaP (freeVariables zBody))
                  fOuterFree = Set.delete elP (Set.delete accP (freeVariables fBody))
                  zAlive = Set.delete zbP (Set.delete zaP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  fAlive = Set.delete elP (Set.delete accP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> unboxBorrowedVal zaTy "__lf_a" <> "; " else ""
                  bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> unboxBorrowedVal zbTy "__lf_b" <> "; " else ""
                  zRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields zBound zAlive false zBody
                  zActualTy = inferTypeExpr currentMod aritiesMap globalClassFields zBound zBody
                  zCode = boxUnbox renames valueEnums globalClassFields currentMod zRetTy zActualTy zRaw
                  fb0 = if accP /= "_" then Map.insert accP accTy bound else bound
                  fBound = if elP /= "_" then Map.insert elP elTy fb0 else fb0
                  bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                  bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy zRetTy "__lf_z" <> "; " else "drop(__lf_z); "
                  fRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields fBound fAlive false fBody
                  fActualTy = inferTypeExpr currentMod aritiesMap globalClassFields fBound fBody
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod accTy fActualTy fRaw
                  loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <>
                    "let mut __lf_vec: Vec<&crate::UnknownType> = Vec::new();\n" <>
                    "    let mut __lf_cur: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                    "    while let " <> listTypesPrefix <> "List::Cons(ref __lf_h, ref __lf_t) = *__lf_cur { __lf_vec.push(__lf_h); __lf_cur = __lf_t.as_ref(); }\n" <>
                    "    let __lf_n = __lf_vec.len();\n" <>
                    "    for __lf_i in 0..__lf_n {\n" <>
                    "        let __lf_a = __lf_vec[__lf_i];\n" <>
                    "        let __lf_b = __lf_vec[__lf_n - 1 - __lf_i];\n" <>
                    "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                    "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                    "    }\n    __lf_acc\n}"
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
            _, _ -> Nothing
        ListFoldlZip { foldFn, init, zipFn, left, right } ->
          case extractAbsParams 2 foldFn, extractAbsParams 2 zipFn of
            Just (Tuple [ accP, elP ] fBody), Just (Tuple [ zaP, zbP ] zBody) ->
              let fArgTys = extractAllArgTypes (inferTypeExpr currentMod aritiesMap globalClassFields bound foldFn)
                  zTy = inferTypeExpr currentMod aritiesMap globalClassFields bound zipFn
                  zArgTys = extractAllArgTypes zTy
                  zRetTy = extractFinalRetType zTy
                  accTy = fromMaybe Any (Array.index fArgTys 0)
                  elTy = fromMaybe Any (Array.index fArgTys 1)
                  zaTy = fromMaybe Any (Array.index zArgTys 0)
                  zbTy = fromMaybe Any (Array.index zArgTys 1)
                  accTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true accTy
                  zRetTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true zRetTy
                  initCode = emitBoxed accTy (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables left, freeVariables right ]) init
                  Tuple lBind lRef = emitBorrowedList "flzl" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn, freeVariables right ]) left
                  Tuple rBind rRef = emitBorrowedList "flzr" (Set.unions [ alive, freeVariables foldFn, freeVariables zipFn ]) right
                  zb0 = if zaP /= "_" then Map.insert zaP zaTy bound else bound
                  zBound = if zbP /= "_" then Map.insert zbP zbTy zb0 else zb0
                  zOuterFree = Set.delete zbP (Set.delete zaP (freeVariables zBody))
                  fOuterFree = Set.delete elP (Set.delete accP (freeVariables fBody))
                  zAlive = Set.delete zbP (Set.delete zaP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  fAlive = Set.delete elP (Set.delete accP (Set.unions [ alive, zOuterFree, fOuterFree ]))
                  bindZa = if zaP /= "_" then "let mut " <> zaP <> " = " <> unboxBorrowedVal zaTy "__lf_a" <> "; " else ""
                  bindZb = if zbP /= "_" then "let mut " <> zbP <> " = " <> unboxBorrowedVal zbTy "__lf_b" <> "; " else ""
                  zRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields zBound zAlive false zBody
                  zActualTy = inferTypeExpr currentMod aritiesMap globalClassFields zBound zBody
                  zCode = boxUnbox renames valueEnums globalClassFields currentMod zRetTy zActualTy zRaw
                  fb0 = if accP /= "_" then Map.insert accP accTy bound else bound
                  fBound = if elP /= "_" then Map.insert elP elTy fb0 else fb0
                  bindAcc = if accP /= "_" then "let mut " <> accP <> ": " <> accTyStr <> " = __lf_acc; " else "drop(__lf_acc); "
                  bindEl = if elP /= "_" then "let mut " <> elP <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod elTy zRetTy "__lf_z" <> "; " else "drop(__lf_z); "
                  fRaw = codegenExpr_ renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields fBound fAlive false fBody
                  fActualTy = inferTypeExpr currentMod aritiesMap globalClassFields fBound fBody
                  fCode = boxUnbox renames valueEnums globalClassFields currentMod accTy fActualTy fRaw
                  loopCode = "{\n    let mut __lf_acc: " <> accTyStr <> " = " <> initCode <> ";\n    " <> lBind <> rBind <>
                    "let mut __lf_cl: &" <> listTypesPrefix <> "List = " <> lRef <> ";\n" <>
                    "    let mut __lf_cr: &" <> listTypesPrefix <> "List = " <> rRef <> ";\n" <>
                    "    while let (" <> listTypesPrefix <> "List::Cons(ref __lf_a, ref __lf_ta), " <> listTypesPrefix <> "List::Cons(ref __lf_b, ref __lf_tb)) = (__lf_cl, __lf_cr) {\n" <>
                    "        let __lf_z: " <> zRetTyStr <> " = { " <> bindZa <> bindZb <> zCode <> " };\n" <>
                    "        " <> bindAcc <> bindEl <> "__lf_acc = " <> fCode <> ";\n" <>
                    "        __lf_cl = __lf_ta.as_ref();\n        __lf_cr = __lf_tb.as_ref();\n" <>
                    "    }\n    __lf_acc\n}"
              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy accTy loopCode)
            _, _ -> Nothing

-- | Replace whole identifiers only: `purs_local_6` must not match inside
-- | `purs_local_6_rec_0`. Used when a rewritten closure body must reference a
-- | pre-cloned capture binding.
replaceIdentifier :: String -> String -> String -> String
replaceIdentifier needle replacement = go
  where
  go input = case SCU.indexOf (Pattern needle) input of
    Nothing -> input
    Just index ->
      let
        before = SCU.take index input
        after = SCU.drop (index + SCU.length needle) input
        beforeChar = SCU.charAt (SCU.length before - 1) before
        afterChar = SCU.charAt 0 after
        isIdentChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
        boundaryOk = (case beforeChar of
          Just c -> not (isIdentChar c)
          Nothing -> true) && (case afterChar of
          Just c -> not (isIdentChar c)
          Nothing -> true)
      in if boundaryOk
           then before <> replacement <> go after
           else before <> needle <> go after

containsIdentifier :: String -> String -> Boolean
containsIdentifier needle = go
  where
  isIdentChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
  go input = case SCU.indexOf (Pattern needle) input of
    Nothing -> false
    Just index ->
      let
        before = SCU.take index input
        after = SCU.drop (index + SCU.length needle) input
        beforeChar = SCU.charAt (SCU.length before - 1) before
        afterChar = SCU.charAt 0 after
        boundaryOk = (case beforeChar of
          Just c -> not (isIdentChar c)
          Nothing -> true) && (case afterChar of
          Just c -> not (isIdentChar c)
          Nothing -> true)
      in if boundaryOk then true else go after

printAST :: NeutralExpr -> String
printAST (NeutralExpr expr) = case expr of
  Syn.TypeApp a _ -> "TypeApp(" <> printAST a <> ")"
  App fn _ -> "App(" <> printAST fn <> ")"
  Lit _ -> "Lit"
  Var _ -> "Var(...)"
  Let _ _ _ _ -> "Let(...)"
  Local _ _ -> "Local(...)"
  Abs _ inner -> "Abs(..., " <> printAST inner <> ")"
  Typed _ inner -> "Typed(" <> printAST inner <> ")"
  EffectBind _ _ _ _ -> "EffectBind"
  EffectPure _ -> "EffectPure"
  Update _ _ -> "Update"
  Accessor inner _ -> "Accessor(" <> printAST inner <> ")"
  UncurriedEffectApp fn _ -> "UncurriedEffectApp(" <> printAST fn <> ")"
  LetRec _ _ inner -> "LetRec(..., " <> printAST inner <> ")"
  Branch _ _ -> "Branch(...)"
  PrimOp _ -> "PrimOp(...)"
  UncurriedApp fn _ -> "UncurriedApp(" <> printAST fn <> ")"
  CtorSaturated _ _ _ _ _ -> "CtorSaturated(...)"
  UncurriedAbs _ inner -> "UncurriedAbs(..., " <> printAST inner <> ")"
  UncurriedEffectAbs _ inner -> "UncurriedEffectAbs(..., " <> printAST inner <> ")"
  CtorDef _ _ _ _ -> "CtorDef"
  EffectDefer inner -> "EffectDefer(" <> printAST inner <> ")"
  PrimEffect _ -> "PrimEffect(...)"
  PrimUndefined -> "PrimUndefined"
  Fail msg -> "Fail(" <> msg <> ")"

freeVariables :: NeutralExpr -> Set String
freeVariables (NeutralExpr expr) = case expr of
  Syn.TypeApp a _ -> freeVariables a
  -- Globals do not participate in lexical liveness or closure captures.
  Var _ -> Set.empty
  Local mbId lvl -> Set.singleton (case mbId of
      Just (Ident nameRaw) -> sanitizeIdent nameRaw
      Nothing -> "lvl_" <> show (unwrap lvl))
  App fn args -> 
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) (NonEmptyArray.toArray args)
  Let mbId lvl val body ->
    let name = case mbId of
          Just (Ident i) -> sanitizeIdent i
          Nothing -> "lvl_" <> show (unwrap lvl)
    in Set.union (freeVariables val) (Set.delete name (freeVariables body))
  Typed _ inner -> freeVariables inner
  Update base props ->
    Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) (freeVariables base) props
  Branch branches def ->
    let branchVars = Array.foldl (\acc (Pair cond body) -> Set.union acc (Set.union (freeVariables cond) (freeVariables body))) Set.empty (NonEmptyArray.toArray branches)
    in Set.union branchVars (freeVariables def)
  PrimOp (Op1 _ a) -> freeVariables a
  PrimOp (Op2 _ a b) -> Set.union (freeVariables a) (freeVariables b)
  PrimEffect operation -> foldMap freeVariables operation
  Accessor base _ -> freeVariables base
  EffectBind mbIdent lvl val body ->
    let name = case mbIdent of
          Just (Ident i) -> sanitizeIdent i
          Nothing -> "lvl_" <> show (unwrap lvl)
        bodyVars = Set.delete name (freeVariables body)
    in Set.union (freeVariables val) bodyVars
  EffectPure val -> freeVariables val
  LetRec _ binds body ->
    let bindsVars = Array.foldl (\acc (Tuple (Ident n) _) -> Set.insert (sanitizeIdent n) acc) Set.empty (NonEmptyArray.toArray binds)
        allValsVars = Array.foldl (\acc (Tuple _ v) -> Set.union acc (freeVariables v)) Set.empty (NonEmptyArray.toArray binds)
    in Set.difference (Set.union allValsVars (freeVariables body)) bindsVars
  Abs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdent n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty (NonEmptyArray.toArray params)
    in Set.difference (freeVariables body) paramsVars
  UncurriedAbs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdent n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty params
    in Set.difference (freeVariables body) paramsVars
  UncurriedEffectAbs params body ->
    let paramsVars = Array.foldl (\acc (Tuple mbId lvl) -> case mbId of
          Just (Ident n) -> Set.insert (sanitizeIdent n) acc
          Nothing -> Set.insert ("lvl_" <> show (unwrap lvl)) acc) Set.empty params
    in Set.difference (freeVariables body) paramsVars
  UncurriedApp fn args ->
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) args
  UncurriedEffectApp fn args ->
    Array.foldl (\acc a -> Set.union acc (freeVariables a)) (freeVariables fn) args
  Fail _ -> Set.empty
  EffectDefer inner -> freeVariables inner
  Lit (LitArray arr) -> Array.foldl (\acc a -> Set.union acc (freeVariables a)) Set.empty arr
  Lit (LitRecord props) -> Array.foldl (\acc (Prop _ v) -> Set.union acc (freeVariables v)) Set.empty props
  CtorSaturated _ _ _ _ fields -> Array.foldl (\acc (Tuple _ v) -> Set.union acc (freeVariables v)) Set.empty fields
  _ -> Set.empty

inferTypeExpr :: String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> NeutralExpr -> ExprType
inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr expr) = case expr of
  -- A type application carries a type argument, not the result type. It is
  -- erased by code generation, so keep the representation of its expression.
  Syn.TypeApp inner _ -> inferTypeExpr currentMod aritiesMap globalClassFields bound inner
  Accessor base (GetProp k) -> 
    let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
        findFieldTy (ADT _ fqn _) =
          let modStr = String.joinWith "_" (Array.dropEnd 1 fqn)
              nameStr = fromMaybe "" (Array.last fqn)
          in case Map.lookup (modStr <> "_" <> nameStr) globalClassFields of
               Just classFields -> case Array.find (\(Tuple fn _) -> fn == k) classFields of
                 Just (Tuple _ t) -> t
                 Nothing -> Any
               Nothing -> Any
        findFieldTy _ = Any
    in findFieldTy (unwrapType baseTy)
  Accessor _ (GetCtorField (Qualified mbMod _) _ _ (Ident ctorName) _ fieldIdx) ->
    let modStr = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        ctorFqn = modStr <> "_" <> sanitizeIdent ctorName
    in case Map.lookup ctorFqn aritiesMap of
         Just ctorTy -> 
           let args = extractAllArgTypes ctorTy
           in case Array.index args fieldIdx of
             Just t -> t
             Nothing -> Any
         Nothing -> Any
  


  App fn args -> applicationResultType (NonEmptyArray.length args)
    (inferTypeExpr currentMod aritiesMap globalClassFields bound fn)


  UncurriedApp fn uncurriedArgs -> case stripCodegenWrappers fn, uncurriedArgs of
    NeutralExpr (Var q@(Qualified _ (Ident name))), [ xs, _ ]
      | (getTyPrefix currentMod q <> sanitizeIdent name) == "Data_Array_unsafeIndexImpl"
      , unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs) == Array Int -> Int
    _, _ ->
      case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound fn) of
        Func _ retTy -> retTy
        ADT _ fqn typeArgs
          | Just n <- uncurriedFnArity fqn typeArgs
          , Array.length uncurriedArgs == n -> fromMaybe Any (Array.last typeArgs)
        _ -> Any
  UncurriedEffectApp fn _ ->
    case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound fn) of
      Func _ retTy -> retTy
      _ -> Any
  Abs params _ -> Func (map (\_ -> Any) (NonEmptyArray.toArray params)) Any
  UncurriedAbs params _ -> Func (map (\_ -> Any) params) Any
  UncurriedEffectAbs params _ -> Func (map (\_ -> Any) params) Any
  LetRec _ _ inner -> inferTypeExpr currentMod aritiesMap globalClassFields bound inner
  EffectBind _ _ _ _ -> Any
  EffectPure _ -> Any
  EffectDefer _ -> Any
  Branch branches def ->
    let defTy = inferTypeExpr currentMod aritiesMap globalClassFields bound def
    in case defTy of
      Any -> 
        let Pair _ body = NonEmptyArray.head branches
        in inferTypeExpr currentMod aritiesMap globalClassFields bound body
      _ -> defTy
  Typed ty inner ->
    -- Code generation also discards nested Typed wrappers. Infer from the same
    -- expression so an obsolete inner annotation cannot change its Rust shape.
    let stripTyped (NeutralExpr (Typed _ nested)) = stripTyped nested
        stripTyped (NeutralExpr (Syn.TypeApp nested _)) = stripTyped nested
        stripTyped other = other
    in case stripTyped inner of
      NeutralExpr (Let _ _ _ _) | unwrapType ty /= Any ->
        inferTypeExpr currentMod aritiesMap globalClassFields bound (annotateScopedResult ty (stripTyped inner))
      NeutralExpr (LetRec _ _ _) | unwrapType ty /= Any ->
        inferTypeExpr currentMod aritiesMap globalClassFields bound (annotateScopedResult ty (stripTyped inner))
      _ ->
        let innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (stripTyped inner)
        in case unwrapType ty, unwrapType innerTy of
          Any, _ -> innerTy
          _, Any -> ty
          Func _ _, Func _ _ -> case stripTyped inner of
            NeutralExpr (Abs _ _) -> ty
            NeutralExpr (UncurriedAbs _ _) -> ty
            NeutralExpr (UncurriedEffectAbs _ _) -> ty
            -- A global alias can instantiate a polymorphic result as another
            -- function. Keep its TAST signature so boxUnbox adapts the arity.
            NeutralExpr (Var _) -> ty
            _ | getArity ty /= getArity innerTy -> innerTy
            _ -> ty
          _, Func _ _ -> innerTy
          Func _ _, Boolean -> innerTy
          Func _ _, Int -> innerTy
          Func _ _, Number -> innerTy
          Func _ _, String -> innerTy
          Func _ _, Char -> innerTy
          Func _ _, ADT _ _ _ -> innerTy
          -- `unsafeCoerce` can carry a `Unit` annotation over a real payload
          -- (`VariantRep Unit` in Data.Variant.unvariant). The Rust shape must
          -- follow the value, not the obsolete annotation.
          Unit, _ | innerTy /= Unit -> innerTy
          _, _ -> ty
  CtorSaturated (Qualified mbMod _) _ (ProperName tyNameStr) _ _ -> 
    let modStr = case mbMod of
          Just (ModuleName mn) -> mn
          Nothing -> currentMod
    in ADT modStr [modStr, tyNameStr] []
  CtorDef _ _ (Ident ctorName) _ -> fromMaybe Any (Map.lookup (currentMod <> "_" <> sanitizeIdent ctorName) aritiesMap)
  Var (Qualified mbMod (Ident name)) -> 
        let modPrefix = case mbMod of
              Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
              Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_"
            fullName = modPrefix <> sanitizeIdent name
        in case Map.lookup fullName aritiesMap of
          Just ty -> ty
          Nothing -> Any
  Local mbName lvl ->
    let name = case mbName of
          Just (Ident n) -> sanitizeIdent n
          Nothing -> "lvl_" <> show (unwrap lvl)
    in case Map.lookup name bound of
      Just ty -> ty
      Nothing -> Any
  Let (Just (Ident i)) _ val body -> inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert (sanitizeIdent i) (inferTypeExpr currentMod aritiesMap globalClassFields bound val) bound) body
  Let Nothing _ _ inner -> inferTypeExpr currentMod aritiesMap globalClassFields bound inner

  PrimOp (Op2 OpArrayIndex xs _) ->
    if unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs) == Array Int then Int else Any
  Accessor base (GetIndex _) ->
    if unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound base) == Array Int then Int else Any
  PrimOp (Op1 op _) -> case op of
    OpBooleanNot -> Boolean
    OpIntBitNot -> Int
    OpIntNegate -> Int
    OpNumberNegate -> Number
    OpArrayLength -> Int
    OpIsTag _ -> Boolean
  PrimOp (Op2 op _ _) -> case op of
    OpIntNum _ -> Int
    OpIntBitAnd -> Int
    OpIntBitOr -> Int
    OpIntBitXor -> Int
    OpIntBitShiftLeft -> Int
    OpIntBitShiftRight -> Int
    OpIntBitZeroFillShiftRight -> Int
    OpNumberNum _ -> Number
    OpBooleanAnd -> Boolean
    OpBooleanOr -> Boolean
    OpBooleanOrd _ -> Boolean
    OpIntOrd _ -> Boolean
    OpNumberOrd _ -> Boolean
    OpStringOrd _ -> Boolean
    OpCharOrd _ -> Boolean
    OpStringAppend -> String
    _ -> Any
  Lit lit -> case lit of
    LitInt _ -> Int
    LitNumber _ -> Number
    LitString _ -> String
    LitChar _ -> Char
    LitBoolean _ -> Boolean
    _ -> Any
  _ -> Any

getArity :: ExprType -> Int
getArity (ForAll _ t) = getArity t
getArity (ConstrainedType cs t) = Array.length cs + getArity t
getArity (Func args t) = Array.length args + getArity t
getArity _ = 0



-- A raw field identifier cannot be spliced into Record_* or get_/set_* names.
-- Preserve public/FFI spellings and distinct fields such as match_kw. Raw
-- identifiers are used only at the actual struct field declaration/access.
-- sanitizeIdent already rewrites type, fn, break, mod, as, gen, use, pub, ref,
-- mut, move, let, if and loop to their *_kw names.
rawFieldKeywords :: Set.Set String
rawFieldKeywords = Set.fromFoldable
  [ "abstract", "async", "await", "become", "box", "const", "continue", "do"
  , "dyn", "else", "enum", "extern", "false", "final", "for", "impl", "in"
  , "macro", "match", "override", "priv", "return", "static", "struct"
  , "trait", "true", "try", "typeof", "unsafe", "unsized", "virtual"
  , "where", "while", "yield"
  ]

-- rustc rejects r#self, r#Self, r#super and r#crate, so these labels take the
-- same *_kw suffix as the sanitizeIdent rewrites; fieldRenames disambiguates a
-- literal self_kw twin instead of letting the two share one Rust field.
unrawableFieldKeywords :: Set.Set String
unrawableFieldKeywords = Set.fromFoldable [ "crate", "self", "Self", "super" ]

-- Labels that participate in the Rust field namespace. The CLI unions the
-- record row labels with the class dictionary fields before resolving names.
shapeLabels :: Set.Set String -> Set.Set String
shapeLabels shapes = Set.fromFoldable (Array.filter (not <<< String.null)
  (Array.concatMap (\shape -> String.split (Pattern ",") shape) (Array.fromFoldable shapes)))

-- Compilation-wide label -> Rust spelling. Labels that collide after the
-- per-label rewriting (a keyword and its literal *_kw twin) keep the canonical
-- spelling for the first label in sorted order and take _1, _2, ... after it,
-- so the mapping stays injective and stable across modules.
fieldRenames :: Set.Set String -> Map.Map String String
fieldRenames labels = (Array.foldl assign { renames: Map.empty, used: Set.empty } entries).renames
  where
  entries = Array.sortBy compare (Array.fromFoldable labels)

  assign acc label =
    let candidate = fresh (fieldBasePure label) 0 acc.used
    in { renames: Map.insert label candidate acc.renames, used: Set.insert candidate acc.used }

  fresh candidate suffix used =
    let name = if suffix == 0 then candidate else candidate <> "_" <> show suffix
    in if Set.member name used then fresh candidate (suffix + 1) used else name

-- Composite names (Record_* structs and get_/set_/borrow methods) cannot use
-- raw identifiers, so they read the safe spelling from the rename map.
fieldBase :: Map.Map String String -> String -> String
fieldBase = fieldBaseImpl fieldBaseReference

foreign import fieldBaseImpl
  :: (Map.Map String String -> String -> String)
  -> Map.Map String String -> String -> String

fieldBaseReference :: Map.Map String String -> String -> String
fieldBaseReference renames field = fromMaybe (fieldBasePure field) (Map.lookup field renames)

fieldBasePure :: String -> String
fieldBasePure field
  | Set.member field unrawableFieldKeywords = field <> "_kw"
  | otherwise = case sanitizeIdent field of
      -- Rust identifiers cannot start with a digit, and a lone underscore is
      -- a wildcard, not a name.
      "_" -> "_underscore"
      name | startsWithDigit name -> "_" <> name
      name -> name
  where
  startsWithDigit name = case SCU.charAt 0 name of
    Just c -> c >= '0' && c <= '9'
    Nothing -> false

recordFieldIdent :: Map.Map String String -> String -> String
recordFieldIdent = recordFieldIdentImpl recordFieldIdentReference

foreign import recordFieldIdentImpl
  :: (Map.Map String String -> String -> String)
  -> Map.Map String String -> String -> String

recordFieldIdentReference :: Map.Map String String -> String -> String
recordFieldIdentReference renames field
  | Set.member field rawFieldKeywords = "r#" <> field
  | otherwise = fieldBaseReference renames field

sanitizeIdent :: String -> String
sanitizeIdent s = sanitizeIdentImpl sanitizeIdentPure s

-- Keep the PureScript implementation as the JS reference. Native code can
-- reuse ordinary ASCII identifiers and write escaped names into one buffer.
foreign import sanitizeIdentImpl :: (String -> String) -> String -> String

sanitizeIdentPure :: String -> String
sanitizeIdentPure s =
  let s1 = String.replaceAll (Pattern "'") (Replacement "_prime") s
      s2 = String.replaceAll (Pattern "$") (Replacement "_dollar_") s1
      s3 = String.replaceAll (Pattern "-") (Replacement "_minus_") s2
      -- Anonymous instance dictionaries can contain quoted Symbol literals.
      s4 = String.replaceAll (Pattern "\"") (Replacement "_quote_")
        (String.replaceAll (Pattern ".") (Replacement "_dot_") s3)
      isIdentChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
      escapeChar c = if isIdentChar c then SCU.singleton c else "_u" <> show (toCharCode c) <> "_"
      -- Non-ASCII labels (a record field named with a Unicode symbol, for
      -- instance) are not Rust identifiers; escape every invalid character.
      s5 = String.joinWith "" (map escapeChar (SCU.toCharArray s4))
  in if s5 == "type" then "type_kw" 
     else if s5 == "fn" then "fn_kw" 
     else if s5 == "break" then "break_kw"
     else if s5 == "mod" then "mod_kw"
     else if s5 == "as" then "as_kw"
     else if s5 == "gen" then "gen_kw"
     else if s5 == "use" then "use_kw"
     else if s5 == "pub" then "pub_kw"
     else if s5 == "ref" then "ref_kw"
     else if s5 == "mut" then "mut_kw"
     else if s5 == "move" then "move_kw"
     else if s5 == "let" then "let_kw"
     else if s5 == "if" then "if_kw"
     else if s5 == "loop" then "loop_kw"
     else s5

dedupArgs :: Array String -> Array String
dedupArgs arr =
  let
    step acc item =
      let count = Map.lookup item acc.counts
      in case count of
        Nothing ->
          { result: Array.snoc acc.result item, counts: Map.insert item 1 acc.counts }
        Just c ->
          let newItem = item <> "_" <> show c
          in { result: Array.snoc acc.result newItem, counts: Map.insert item (c + 1) acc.counts }
  in (Array.foldl step { result: [], counts: Map.empty } arr).result
