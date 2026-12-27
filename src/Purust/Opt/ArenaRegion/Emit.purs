-- | Rust code emission for scoped bump-arena ADT enums, companions, calls, and regions.
module Purust.Opt.ArenaRegion.Emit
  ( emitArenaAdtDefs
  , emitArenaCompanions
  , emitArenaRcInRef
  , emitArenaValueArg
  , tryEmitArenaTopCall
  , tryEmitArenaRegion
  , tryEmitArenaRegionWithBuf
  ) where

import Prelude
import Data.Array as Array
import Data.Foldable (foldMap)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ModuleName(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..))
import Purust.CodeGen.Expr.AppBorrowArgs (BorrowArgEnv, emitBorrowedStrArg)
import Purust.CodeGen.Ir.Analysis (argLoopContext, continuesLoop, selectInt32LoopVars, wrapInt32LoopBodies)
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, hasTailSelfCall, inferTypeExpr, tcoLoopHead)
import Purust.CodeGen.Loop.Analysis (convertUnboxedRet)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, inlineLeadingJoins, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ActiveArenaSpec, ArenaAdtSpec, EmitExprFn, LoopContext, ReuseContext, ScopedEnvKeyKind(..), UnboxedRetKind)
import Purust.DataLayout (ValueEnums)
import Purust.Opt.ArenaRegion.Analysis (findRegionCandidate, isArenaValueExpr, isRcInExpr, unboxedRetRustTypeInArena)
import Purust.Opt.ScopedEnvMap (extractScopedInsertChain, scopedEnvNewExpr, scopedEnvRustType, scopedEnvValExprType)

emitArenaAdtDefs :: ValueEnums -> String -> Map.Map String ArenaAdtSpec -> String
emitArenaAdtDefs valueEnums modNameStr arenaAdts =
  foldMap emitOne (Map.values arenaAdts)
  where
  repr = codegenExprTypeWithValueEnums valueEnums modNameStr false
  emitOne adt =
    let
      enumName = adt.rustEnumName
      arenaName = adt.arenaEnumName
      ctors = map (\c ->
        let fields = Array.mapWithIndex (\i fTy ->
              if Set.member i c.recFieldIdxs then "&'__a crate::" <> arenaName <> "<'__a>"
              else if Set.member i c.strFieldIdxs then "&'__a str"
              else repr fTy
            ) c.fieldTys
        in "    " <> c.rustName <> if Array.null fields then "" else "(" <> String.joinWith ", " fields <> ")"
      ) adt.ctors
      nullaryConsts = foldMap (\c ->
        if Array.null c.fieldTys then
          "    pub const __PURUST_ARENA_" <> c.rustName <> ": crate::" <> arenaName <> "<'static> = crate::" <> arenaName <> "::" <> c.rustName <> ";\n"
        else ""
      ) adt.ctors
      nullaryImpl =
        if nullaryConsts == "" then ""
        else "impl<'__a> " <> arenaName <> "<'__a> {\n" <> nullaryConsts <> "}\n"
      toArenaArms = map (\c ->
        if Array.null c.fieldTys then
          "            crate::" <> enumName <> "::" <> c.rustName <> " => &crate::" <> arenaName <> "::__PURUST_ARENA_" <> c.rustName <> ","
        else
          let patVars = Array.mapWithIndex (\i _ -> "__f" <> show i) c.fieldTys
              convArgs = Array.mapWithIndex (\i _ ->
                if Set.member i c.recFieldIdxs then "__f" <> show i <> ".__purust_to_arena(__purust_arena)"
                else if Set.member i c.strFieldIdxs then "__purust_arena.alloc_str(__f" <> show i <> ".as_str())"
                else "__f" <> show i <> ".clone()"
              ) c.fieldTys
          in "            crate::" <> enumName <> "::" <> c.rustName <> "(" <> String.joinWith ", " patVars <> ") => __purust_arena.alloc(crate::" <> arenaName <> "::" <> c.rustName <> "(" <> String.joinWith ", " convArgs <> ")),"
      ) adt.ctors
      toArenaImpl =
        "impl crate::" <> enumName <> " {\n" <>
        "    pub fn __purust_to_arena<'__a>(&self, __purust_arena: &'__a purust_core::TypedArena<crate::" <> arenaName <> "<'__a>>) -> &'__a crate::" <> arenaName <> "<'__a> {\n" <>
        "        match self {\n" <>
        String.joinWith "\n" toArenaArms <> "\n" <>
        "        }\n" <>
        "    }\n" <>
        "}\n"
    in
      "pub enum " <> arenaName <> "<'__a> {\n" <>
      String.joinWith ",\n" ctors <> "\n}\n" <>
      nullaryImpl <>
      toArenaImpl <> "\n"

mkFnActiveArena :: ArenaAdtSpec -> Set.Set String -> Set.Set String -> ActiveArenaSpec
mkFnActiveArena adt localArenaVars rcInParams =
  { adt
  , arenaVar: "__purust_arena"
  , lifetime: "'__a"
  , arenaRefTy: "&'__a crate::" <> adt.arenaEnumName <> "<'__a>"
  , arenaParamTy: "&'__a purust_core::TypedArena<crate::" <> adt.arenaEnumName <> "<'__a>>"
  , rcInParams
  , localArenaVars
  }

emitArenaCompanions
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> String
emitArenaCompanions emitExpr renames valueEnums modNameStr allZeroArity reuseContext aritiesMap globalClassFields namedGroups =
  if Map.isEmpty reuseContext.arenaFns && Set.isEmpty reuseContext.arenaEqWorkers then ""
  else
    let
      eqCode = foldMap emitArenaEq (Array.fromFoldable reuseContext.arenaEqWorkers)
      fnCode = foldMap (\g ->
        let isSelfRec = g.recursive && Array.length g.bindings == 1
        in foldMap (emitArenaBinding isSelfRec) g.bindings
      ) namedGroups
    in eqCode <> fnCode
  where
  emitArenaEq dictFqn = case Map.lookup dictFqn reuseContext.localEqWorkers of
    Nothing -> ""
    Just eqW ->
      let adtKey = fromMaybe "" (String.stripPrefix (Pattern "crate::") eqW.enumName)
      in case Map.lookup adtKey reuseContext.arenaAdts of
        Nothing -> ""
        Just adt ->
          let eqBound = Map.fromFoldable [ Tuple eqW.param0 eqW.adtTy, Tuple eqW.param1 eqW.adtTy ]
              ar = mkFnActiveArena adt (Set.fromFoldable [ eqW.param0, eqW.param1 ]) Set.empty
              eqReuse = reuseContext { activeArena = Just ar }
              eqRaw = emitExpr renames valueEnums modNameStr allZeroArity eqReuse Nothing aritiesMap globalClassFields eqBound Set.empty false eqW.body
              eqTy = inferTypeExpr modNameStr aritiesMap globalClassFields eqBound eqW.body
              eqBodyFinal = boxUnbox renames valueEnums globalClassFields modNameStr Boolean eqTy eqRaw
              eqInline = if not (String.contains (Pattern (eqW.workerName <> "__arena(")) eqBodyFinal) && not (String.contains (Pattern (eqW.workerName <> "__arena__fast(")) eqBodyFinal) && exprSizeWithin 60 eqW.body then "#[inline]\n" else ""
              fastWrapper =
                if eqW.reflexive then
                  "#[inline(always)]\nfn " <> eqW.workerName <> "__arena__fast<'__a>(a: " <> ar.arenaRefTy <> ", b: " <> ar.arenaRefTy <> ") -> bool {\n    std::ptr::eq(a, b) || (std::mem::discriminant(a) == std::mem::discriminant(b) && " <> eqW.workerName <> "__arena(a, b))\n}\n\n"
                else ""
          in eqInline <> "fn " <> eqW.workerName <> "__arena<'__a>(mut " <> eqW.param0 <> ": " <> ar.arenaRefTy <> ", mut " <> eqW.param1 <> ": " <> ar.arenaRefTy <> ") -> bool {\n    " <> eqBodyFinal <> "\n}\n\n" <> fastWrapper

  emitArenaBinding isSelfRec (Tuple (Ident rawNm) bExpr) =
    let fullName = modNameStr <> "_" <> sanitizeIdent rawNm
    in case Map.lookup fullName aritiesMap of
      Nothing -> ""
      Just fnTy ->
        let argTypes = extractAllArgTypes fnTy
            retType = extractFinalRetType fnTy
            innerE = case bExpr of
              NeutralExpr (Typed _ inn) -> inn
              _ -> bExpr
            emitForAdt (Tuple adtName adtFns) = case Map.lookup fullName adtFns, Map.lookup adtName reuseContext.arenaAdts of
              Just sp, Just adt -> case extractAbsParams sp.arity innerE of
                Nothing -> ""
                Just (Tuple rawPs rawBody) ->
                  let body = inlineLeadingJoins rawBody
                      deduped = dedupArgs rawPs
                      paramPairs = Array.zip deduped argTypes
                      bound = Map.fromFoldable (Array.filter (\(Tuple k _) -> k /= "_") (map (\(Tuple p t) -> Tuple (sanitizeIdent p) t) paramPairs))
                      mainCompanion = emitOneArenaWorker false Nothing isSelfRec fullName sp adt deduped paramPairs retType bound body
                      rcInCompanion = case sp.rcInParamIdx of
                        Just rcIdx -> emitOneArenaWorker true (Just rcIdx) isSelfRec fullName sp adt deduped paramPairs retType bound body
                        Nothing -> ""
                  in mainCompanion <> rcInCompanion
              _, _ -> ""
        in foldMap emitForAdt (Map.toUnfoldable reuseContext.arenaFns :: Array (Tuple String _))

  emitOneArenaWorker isRcIn mbRcIdx isSelfRec fullName sp adt deduped paramPairs retType bound body =
    let
      arenaParamNames = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i p ->
        if Set.member i sp.arenaParamIdxs && p /= "_" && mbRcIdx /= Just i then Just (sanitizeIdent p) else Nothing
      ) deduped
      rcInParamNames = case mbRcIdx >>= Array.index deduped of
        Just p | p /= "_" -> Set.singleton (sanitizeIdent p)
        _ -> Set.empty
      strParamNames = Set.fromFoldable $ Array.catMaybes $ Array.mapWithIndex (\i p ->
        if Set.member i sp.strBorrowIdxs && p /= "_" then Just (sanitizeIdent p) else Nothing
      ) deduped
      asciiMap = Map.fromFoldable $ Array.mapMaybe (\i ->
        map (\p -> Tuple (sanitizeIdent p) ("__purust_ascii_" <> show i)) (Array.index deduped i)
      ) sp.asciiIdxs
      mbScopedSpec =
        if isRcIn || isJust sp.unboxedRet then Nothing
        else do
          seSpec <- Map.lookup fullName reuseContext.scopedEnvFns
          envRaw <- Array.index deduped seSpec.envIdx
          let envParam = sanitizeIdent envRaw
          if envParam == "_" || Set.member seSpec.envIdx sp.arenaParamIdxs || Set.member seSpec.envIdx sp.strBorrowIdxs then Nothing
          else Just { seSpec, envParam }
      ar = mkFnActiveArena adt arenaParamNames rcInParamNames
      workerReuse = reuseContext
        { activeArena = Just ar
        , borrowedStrVars = Set.union reuseContext.borrowedStrVars strParamNames
        , knownAsciiStrVars = Map.union asciiMap reuseContext.knownAsciiStrVars
        , targetUnboxedRet = sp.unboxedRet
        , activeScopedEnv = map (\s -> { fnName: fullName, envParam: s.envParam, envIdx: s.seSpec.envIdx, seVar: "__purust_se", keyKind: s.seSpec.keyKind, valKind: s.seSpec.valKind, isArena: true }) mbScopedSpec
        }
      mbLoop0 = if isSelfRec then Just { name: fullName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty } else Nothing
      hasTail = isSelfRec && hasTailSelfCall modNameStr mbLoop0 body
      effLoop = if hasTail then mbLoop0 else Nothing
      i32Names = if hasTail && not isRcIn && isNothing sp.unboxedRet then selectInt32LoopVars modNameStr fullName paramPairs [] body else []
      i32Set = Set.fromFoldable i32Names
      renderWith lCtx =
        let raw = emitExpr renames valueEnums modNameStr allZeroArity workerReuse lCtx aritiesMap globalClassFields bound Set.empty false body
            bTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound body
            res =
              if continuesLoop modNameStr lCtx body || isJust sp.unboxedRet || sp.returnsArena then raw
              else boxUnbox renames valueEnums globalClassFields modNameStr retType bTy raw
        in if hasTail then tcoLoopHead fullName res <> "\n        break " <> res <> ";\n    }" else res
      body64 = renderWith effLoop
      body32 = if Array.null i32Names then "" else renderWith (map (\l -> l { int32Vars = i32Set }) effLoop)
      bodyFinal = if Array.null i32Names then body64 else wrapInt32LoopBodies i32Names body32 body64
      hasStrBorrow = not (Set.isEmpty sp.strBorrowIdxs)
      ltParts = [ "'__a" ] <> (if isRcIn then [ "'__rc" ] else []) <> (if hasStrBorrow then [ "'__ps" ] else [])
      ltDecl = "<" <> String.joinWith ", " ltParts <> ">"
      arenaArgDecl = if sp.allocates then [ "__purust_arena: " <> ar.arenaParamTy ] else []
      valParamDecls = Array.mapWithIndex (\i (Tuple pRaw ty) ->
        let p = sanitizeIdent pRaw
            mutPfx = if p == "_" then "" else "mut "
            tyStr =
              if mbRcIdx == Just i then "&'__rc crate::" <> adt.rustEnumName
              else if Set.member i sp.arenaParamIdxs then ar.arenaRefTy
              else if Set.member i sp.strBorrowIdxs then "&'__ps str"
              else codegenExprTypeWithValueEnums valueEnums modNameStr true ty
        in mutPfx <> p <> ": " <> tyStr
      ) paramPairs
      asciiDecls = map (\i -> "__purust_ascii_" <> show i <> ": bool") sp.asciiIdxs
      paramsDecl = String.joinWith ", " (arenaArgDecl <> valParamDecls <> asciiDecls)
      retTyStr = case sp.unboxedRet of
        Just uk -> unboxedRetRustTypeInArena (Just ar) valueEnums modNameStr uk
        Nothing -> if sp.returnsArena then ar.arenaRefTy else codegenExprTypeWithValueEnums valueEnums modNameStr true retType
      arenaTag = "__arena_" <> adt.rustEnumName
      fnSuffix = if isRcIn then arenaTag <> "_rc_in" else arenaTag
      inlineAttr = if not isSelfRec && exprSizeWithin 60 body then "#[inline]\n" else ""
    in case mbScopedSpec of
      Just { seSpec, envParam } ->
        let mapPrefix = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
            seTyStr = scopedEnvRustType mapPrefix seSpec.keyKind seSpec.valKind
            scLtDecl = "<" <> String.joinWith ", " ([ "'__a", "'__se" ] <> (if hasStrBorrow then [ "'__ps" ] else [])) <> ">"
            nonEnvDecls = Array.catMaybes (Array.mapWithIndex (\i d -> if i == seSpec.envIdx then Nothing else Just d) valParamDecls)
            seParamDecl = "__purust_se: &mut " <> seTyStr
            scParamsDecl = String.joinWith ", " (arenaArgDecl <> nonEnvDecls <> asciiDecls <> [ seParamDecl ])
            scBody = "let __purust_se_mark = __purust_se.mark();\n    let __purust_se_res = {\n" <> bodyFinal <> "\n    };\n    __purust_se.truncate(__purust_se_mark);\n    __purust_se_res"
            arenaPass = if sp.allocates then [ "__purust_arena" ] else []
            nonEnvPass = Array.catMaybes (Array.mapWithIndex (\i p -> if i == seSpec.envIdx then Nothing else Just (sanitizeIdent p)) deduped)
            asciiPass = map (\i -> "__purust_ascii_" <> show i) sp.asciiIdxs
            wrapBody = "let mut __purust_se_owner = " <> scopedEnvNewExpr mapPrefix seSpec.keyKind seSpec.valKind (envParam <> ".as_ref()") <> ";\n    " <> fullName <> arenaTag <> "__scoped(" <> String.joinWith ", " (arenaPass <> nonEnvPass <> asciiPass <> [ "&mut __purust_se_owner" ]) <> ")"
        in "fn " <> fullName <> arenaTag <> "__scoped" <> scLtDecl <> "(" <> scParamsDecl <> ")" <> (if retTyStr == "" then "" else " -> " <> retTyStr) <> " {\n    " <> scBody <> "\n}\n\n" <>
           "#[inline]\nfn " <> fullName <> fnSuffix <> ltDecl <> "(" <> paramsDecl <> ")" <> (if retTyStr == "" then "" else " -> " <> retTyStr) <> " {\n    " <> wrapBody <> "\n}\n\n"
      Nothing ->
        inlineAttr <> "fn " <> fullName <> fnSuffix <> ltDecl <> "(" <> paramsDecl <> ")" <> (if retTyStr == "" then "" else " -> " <> retTyStr) <> " {\n    " <> bodyFinal <> "\n}\n\n"

-- | Emits a borrowed `&crate::<T>` expression for an `rcIn` or outer `Rc<T>`/`Any` expression.
emitArenaRcInRef
  :: ActiveArenaSpec
  -> ValueEnums
  -> String
  -> Map.Map String ExprType
  -> NeutralExpr
  -> Maybe String
emitArenaRcInRef ar valueEnums currentMod bound = go
  where
  repr = codegenExprTypeWithValueEnums valueEnums currentMod false
  go e = case stripCodegenWrappers e of
    NeutralExpr (Local _ _) -> case localVarName e of
      Just v
        | Set.member v ar.rcInParams -> Just v
        | not (Set.member v ar.localArenaVars) -> case Map.lookup v bound of
            Just ty ->
              let r = repr ty
              in if r == ar.adt.rcRepr then Just ("(" <> v <> ").as_ref()")
                 else if r == "crate::UnknownType" || r == "purust_core::Value" then
                   Just ("(&" <> v <> ").unwrap_class::<crate::" <> ar.adt.rustEnumName <> ">()")
                 else Nothing
            Nothing -> Nothing
      _ -> Nothing
    NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName tyNm) (Ident cn) _ fIdx)) ->
      let mStr = case mbM of
            Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
            Nothing -> currentMod
          cSan = sanitizeIdent cn
          recSet = fromMaybe Set.empty (Map.lookup cSan ar.adt.recFieldMap)
      in if mStr == currentMod && sanitizeIdent tyNm == ar.adt.rustEnumName && Set.member fIdx recSet then
           map (\baseRef ->
             let mArgs = String.joinWith ", " (map (\i -> if i == fIdx then "ref __bf" else "_") (Array.range 0 fIdx)) <> ", .."
             in "{ match " <> baseRef <> " { crate::" <> ar.adt.rustEnumName <> "::" <> cSan <> "(" <> mArgs <> ") => __bf.as_ref(), _ => unreachable!() } }"
           ) (go base)
         else Nothing
    _ -> Nothing

-- | Emits an expression guaranteed to produce `&'__a crate::<T>__Arena<'__a>`,
-- | bridging outer `Rc<T>` / `Any` / `rcIn` values via `.__purust_to_arena` when needed.
emitArenaValueArg
  :: ActiveArenaSpec
  -> EmitExprFn
  -> Map.Map String String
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
  -> String
emitArenaValueArg ar emitExpr renames valueEnums currentMod allZeroArity argBaseCtx mbLoop aritiesMap globalClassFields bound argAlive expectedTy argExpr =
  if isArenaValueExpr ar valueEnums currentMod argBaseCtx aritiesMap globalClassFields bound argExpr then
    emitExpr renames valueEnums currentMod allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
  else case emitArenaRcInRef ar valueEnums currentMod bound argExpr of
    Just rcRef -> rcRef <> ".__purust_to_arena(" <> ar.arenaVar <> ")"
    Nothing ->
      let nonArenaCtx = argBaseCtx { activeArena = Nothing }
          raw = emitExpr renames valueEnums currentMod allZeroArity nonArenaCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound argAlive false argExpr
          actTy = inferTypeExpr currentMod aritiesMap globalClassFields bound argExpr
          rcExpr = boxUnbox renames valueEnums globalClassFields currentMod expectedTy actTy raw
      in "(" <> rcExpr <> ").__purust_to_arena(" <> ar.arenaVar <> ")"

tryEmitArenaTopCall
  :: { emitExpr :: EmitExprFn
     , renames :: Map.Map String String
     , valueEnums :: ValueEnums
     , modNameStr :: String
     , allZeroArity :: Set.Set String
     , reuseContext :: ReuseContext
     , argBaseCtx :: ReuseContext
     , targetUnboxed :: Maybe UnboxedRetKind
     , mbLoop :: Maybe LoopContext
     , aritiesMap :: Map.Map String ExprType
     , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
     , bound :: Map.Map String ExprType
     , alive :: Set.Set String
     , appTy :: ExprType
     , fn :: NeutralExpr
     , argsArray :: Array NeutralExpr
     , argsFree :: Array (Set.Set String)
     , borrowEnv :: BorrowArgEnv
     , isAnyTcoCall :: Boolean
     }
  -> Maybe String
tryEmitArenaTopCall { emitExpr, renames, valueEnums, modNameStr, allZeroArity, reuseContext, argBaseCtx, targetUnboxed, mbLoop, aritiesMap, globalClassFields, bound, alive, appTy, fn, argsArray, argsFree, borrowEnv, isAnyTcoCall } =
  if isAnyTcoCall then Nothing
  else case reuseContext.activeArena, directCallName modNameStr fn of
    Just ar, Just fullName -> case Map.lookup ar.adt.rustEnumName reuseContext.arenaFns >>= Map.lookup fullName of
      Just sp | sp.adtName == ar.adt.rustEnumName && Array.length argsArray == sp.arity ->
        let
          fnTy = fromMaybe Any (Map.lookup fullName aritiesMap)
          expectedArgTys = extractAllArgTypes fnTy
          retTy = extractFinalRetType fnTy
          readOnlyOnOuterRc =
            not sp.allocates && not sp.returnsArena && isNothing sp.unboxedRet && Set.size sp.arenaParamIdxs == 1
              && case Array.head (Array.fromFoldable sp.arenaParamIdxs) >>= Array.index argsArray of
                   Just a0 ->
                     not (isArenaValueExpr ar valueEnums modNameStr argBaseCtx aritiesMap globalClassFields bound a0)
                       && not (isRcInExpr ar modNameStr a0)
                   Nothing -> false
          mbRcInUse = do
            rcIdx <- sp.rcInParamIdx
            argRc <- Array.index argsArray rcIdx
            if isArenaValueExpr ar valueEnums modNameStr argBaseCtx aritiesMap globalClassFields bound argRc then Nothing
            else map (\rcRef -> { rcIdx, rcRef }) (emitArenaRcInRef ar valueEnums modNameStr bound argRc)
          useRcIn = isJust mbRcInUse
          activeSeMb = case reuseContext.activeScopedEnv of
            Just ase | ase.isArena && ase.fnName == fullName && not useRcIn ->
              map (\inserts -> { ase, inserts }) (Array.index argsArray ase.envIdx >>= extractScopedInsertChain modNameStr reuseContext.localOrdKinds ase.keyKind ase.envParam)
            _ -> Nothing
          renderedArgs = Array.mapWithIndex (\i argExpr ->
            case activeSeMb of
              Just s | s.ase.envIdx == i -> ""
              _ ->
                let aAlive = Set.union alive (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                    expTy = fromMaybe Any (Array.index expectedArgTys i)
                in case mbRcInUse of
                  Just u | u.rcIdx == i -> u.rcRef
                  _ ->
                    if Set.member i sp.arenaParamIdxs then
                      emitArenaValueArg ar emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx mbLoop aritiesMap globalClassFields bound aAlive expTy argExpr
                    else if Set.member i sp.strBorrowIdxs then
                      emitBorrowedStrArg borrowEnv (Array.null sp.asciiIdxs) argExpr aAlive
                    else
                      let raw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aAlive false argExpr
                          actTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound argExpr
                      in boxUnbox renames valueEnums globalClassFields modNameStr expTy actTy raw
          ) argsArray
          arenaTag = "__arena_" <> ar.adt.rustEnumName
          calleeName = case activeSeMb of
            Just _ -> fullName <> arenaTag <> "__scoped"
            Nothing -> fullName <> (if useRcIn then arenaTag <> "_rc_in" else arenaTag)
          arenaLead = if sp.allocates then [ ar.arenaVar ] else []
          rawCall = case activeSeMb of
            Just { ase, inserts } ->
              let mapPrefix = if modNameStr == "Data_Map_Internal" then "crate::" else "Purs_Data_Map_Internal::"
                  nonEnvRendered = Array.catMaybes (Array.mapWithIndex (\i c -> if i == ase.envIdx then Nothing else Just (Tuple i c)) renderedArgs)
              in if Array.null inserts then
                   calleeName <> "(" <> String.joinWith ", " (arenaLead <> map (\(Tuple _ c) -> c) nonEnvRendered <> [ ase.seVar ]) <> ")"
                 else
                   let envRestFree = Array.foldl Set.union Set.empty (Array.drop (ase.envIdx + 1) argsFree)
                       insDecls = String.joinWith "" $ Array.mapWithIndex (\j ins ->
                         let afterIns = Array.foldl (\s x -> Set.union s (Set.union (freeVariables x.key) (freeVariables x.val))) Set.empty (Array.drop (j + 1) inserts)
                             vAlive = Set.union alive (Set.union envRestFree afterIns)
                             kAlive = Set.union vAlive (freeVariables ins.val)
                             kBind = case ase.keyKind of
                               ScopedKeyString -> "let __se_k_" <> show j <> " = " <> mapPrefix <> "__PurustScopedKey::from_str(" <> emitBorrowedStrArg borrowEnv true ins.key kAlive <> "); "
                               ScopedKeyInt ->
                                 let kRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound kAlive false ins.key
                                     kConv = boxUnbox renames valueEnums globalClassFields modNameStr Int (inferTypeExpr modNameStr aritiesMap globalClassFields bound ins.key) kRaw
                                 in "let __se_k_" <> show j <> ": i64 = " <> kConv <> "; "
                             vRaw = emitExpr renames valueEnums modNameStr allZeroArity argBaseCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound vAlive false ins.val
                             vTy = inferTypeExpr modNameStr aritiesMap globalClassFields bound ins.val
                             vConv = boxUnbox renames valueEnums globalClassFields modNameStr (scopedEnvValExprType ase.valKind) vTy vRaw
                         in kBind <> "let __se_v_" <> show j <> " = " <> vConv <> "; "
                       ) inserts
                       argBinds = String.joinWith "" (map (\(Tuple i c) -> "let __se_a_" <> show i <> " = " <> c <> "; ") nonEnvRendered)
                       argVars = map (\(Tuple i _) -> "__se_a_" <> show i) nonEnvRendered
                       pushStmts = String.joinWith "" (Array.mapWithIndex (\j _ -> ase.seVar <> ".push_key(__se_k_" <> show j <> ", __se_v_" <> show j <> "); ") inserts)
                   in "{ " <> insDecls <> argBinds <> "let __se_cm = " <> ase.seVar <> ".mark(); " <> pushStmts <> "let __se_r = " <> calleeName <> "(" <> String.joinWith ", " (arenaLead <> argVars <> [ ase.seVar ]) <> "); " <> ase.seVar <> ".truncate(__se_cm); __se_r }"
            Nothing ->
              if Array.null sp.asciiIdxs then
                calleeName <> "(" <> String.joinWith ", " (arenaLead <> renderedArgs) <> ")"
              else
                let prepared = Array.mapWithIndex (\i cArg ->
                      if Array.elem i sp.asciiIdxs then
                        case Array.index argsArray i >>= localVarName of
                          Just nm | Just av <- Map.lookup nm reuseContext.knownAsciiStrVars -> { pre: "", arg: cArg, asc: Just (Tuple i av) }
                          Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.packedStr7Vars) && not (Set.member nm reuseContext.stackStrAccParams) && not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String ->
                            { pre: "", arg: cArg, asc: Just (Tuple i ("(" <> nm <> ").is_ascii_fast()")) }
                          Just nm | not (Set.member nm reuseContext.borrowedStrVars) && not (Set.member nm reuseContext.stackStrVars) && not (Map.member nm reuseContext.unboxedVars) && map (codegenExprTypeWithValueEnums valueEnums modNameStr false) (Map.lookup nm bound) == Just "crate::UnknownType" ->
                            { pre: "", arg: cArg, asc: Just (Tuple i ("(" <> nm <> ").str_is_ascii_fast()")) }
                          _ ->
                            let tmp = "__purust_ar_as_" <> show i
                            in { pre: "let " <> tmp <> ": &str = " <> cArg <> "; ", arg: tmp, asc: Just (Tuple i (tmp <> ".is_ascii()")) }
                      else { pre: "", arg: cArg, asc: Nothing }
                    ) renderedArgs
                    preCode = String.joinWith "" (map _.pre prepared)
                    ascMap = Map.fromFoldable (Array.mapMaybe _.asc prepared)
                    ascArgs = map (\i -> fromMaybe "false" (Map.lookup i ascMap)) sp.asciiIdxs
                    allC = arenaLead <> map _.arg prepared <> ascArgs
                in if preCode == "" then calleeName <> "(" <> String.joinWith ", " allC <> ")"
                   else "{ " <> preCode <> calleeName <> "(" <> String.joinWith ", " allC <> ") }"
        in if readOnlyOnOuterRc then Nothing
           else case sp.unboxedRet, targetUnboxed of
          Just fnUk, Just uk ->
            if fnUk == uk then Just rawCall
            else Just (convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields modNameStr fnUk uk rawCall)
          Just _, Nothing -> Nothing
          Nothing, Just _ -> Nothing
          Nothing, Nothing ->
            if sp.returnsArena then Just rawCall
            else Just (boxUnbox renames valueEnums globalClassFields modNameStr appTy retTy rawCall)
      _ -> Nothing
    _, _ -> Nothing

tryEmitArenaRegionWithBuf
  :: Maybe String
  -> EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Maybe { bufDecl :: String, code :: String }
tryEmitArenaRegionWithBuf mbBufVar emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive expr =
  map (\{ adt, bridgeVars } ->
    let
      ar =
        { adt
        , arenaVar: "__purust_arena"
        , lifetime: "'_"
        , arenaRefTy: "&crate::" <> adt.arenaEnumName <> "<'_>"
        , arenaParamTy: "&purust_core::TypedArena<crate::" <> adt.arenaEnumName <> "<'_>>"
        , rcInParams: Set.empty
        , localArenaVars: bridgeVars
        }
      bridgeDecls = foldMap (\v ->
        let vRef = if Set.member v reuseContext.borrowedAdtVars then v else "(" <> v <> ").as_ref()"
        in "    let mut " <> v <> " = " <> vRef <> ".__purust_to_arena(__purust_arena);\n"
      ) (Array.fromFoldable bridgeVars)
      regionReuse = reuseContext
        { activeArena = Just ar
        , borrowedAdtVars = Set.difference reuseContext.borrowedAdtVars bridgeVars
        , borrowedRcAdtVars = Set.difference reuseContext.borrowedRcAdtVars bridgeVars
        , deadCellCandidates = Map.empty
        }
      bodyCode = emitExpr renames valueEnums currentMod allZeroArity regionReuse mbLoop aritiesMap globalClassFields bound alive false expr
      Tuple bufDecl ownerInit = case mbBufVar of
        Just bufNm ->
          Tuple
            ("    let mut " <> bufNm <> " = purust_core::ArenaReuseBuf::new::<crate::" <> adt.arenaEnumName <> "<'static>>();\n")
            ("    let __purust_arena_owner: purust_core::TypedArena<crate::" <> adt.arenaEnumName <> "<'_>> = purust_core::TypedArena::from_reuse(&mut " <> bufNm <> ");\n" <>
             "    let _purust_arena_recycle = purust_core::ArenaRecycleGuard::new(&__purust_arena_owner, &mut " <> bufNm <> ");\n")
        Nothing ->
          Tuple
            ""
            ("    let __purust_arena_owner: purust_core::TypedArena<crate::" <> adt.arenaEnumName <> "<'_>> = purust_core::TypedArena::new();\n")
    in
      { bufDecl
      , code:
          "{\n" <>
          ownerInit <>
          "    let __purust_arena = &__purust_arena_owner;\n" <>
          bridgeDecls <>
          "    " <> bodyCode <> "\n" <>
          "}"
      }
  ) (findRegionCandidate valueEnums currentMod reuseContext aritiesMap globalClassFields bound expr)

tryEmitArenaRegion
  :: EmitExprFn
  -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Maybe LoopContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> Set.Set String
  -> NeutralExpr
  -> Maybe String
tryEmitArenaRegion emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive expr =
  map _.code (tryEmitArenaRegionWithBuf Nothing emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive expr)
