-- | Automatic module-private `Arc` promotion for pure recursive ADTs used in
-- | divide-and-conquer `ForkJoinRec` functions in non-threaded builds.
module Purust.Opt.PrivateArcAdts
  ( PrivateArcConfig
  , computePrivateArcAdts
  , promotePrivateArcAdts
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl)
import Data.FunctorWithIndex (mapWithIndex)
import Data.List (List(..))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.Convert (BackendBindingGroup)
import PureScript.Backend.Optimizer.CoreFn (DataDecl, ExprType(..), Ident(..), Literal(..), Prop(..), ProperName(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import Purust.CodeGen.Array.AutoPar (PureFnInfo, isPureExprWith, isScalarCopyType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Loop.ForkJoinRec (hasAnyForkJoinSite)
import Purust.CodeGen.ReuseContextOps (emptyReuseContext)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, directCallName, exprChildren, extractAbsParams, extractAllArgTypes, extractFinalRetType, freeVariables, localIdentOf, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Types (ArenaAdtSpec, ArenaFnSpec, UnboxedRetKind)
import Purust.DataLayout (ValueEnums, isValueEnum)
import Purust.Opt.ArenaRegion.Analysis (findRegionCandidate)

type PrivateArcConfig =
  { autoPar :: Boolean
  , devMode :: Boolean
  , threaded :: Boolean
  , hasForeign :: Boolean
  , valueEnums :: ValueEnums
  , modNameStr :: String
  , modDotted :: String
  , exportedIdents :: Set Ident
  , dataDecls :: Array DataDecl
  , localUnboxedAdts :: Map String UnboxedRetKind
  , aritiesMap :: Map String ExprType
  , globalClassFields :: Map String (Array (Tuple String ExprType))
  , localPureFns :: Map String PureFnInfo
  , arenaAdts :: Map String ArenaAdtSpec
  , arenaFns :: Map String (Map String ArenaFnSpec)
  , namedGroups :: Array (BackendBindingGroup Ident NeutralExpr)
  }

computePrivateArcAdts :: PrivateArcConfig -> Set String
computePrivateArcAdts cfg
  | not cfg.autoPar || cfg.devMode || cfg.threaded || cfg.hasForeign || Array.null cfg.dataDecls = Set.empty
  | otherwise =
      let
        declByName = Map.fromFoldable (map (\d -> Tuple (sanitizeIdent d.name) d) cfg.dataDecls)
        modPrefix = cfg.modNameStr <> "_"

        adtNameOf :: ExprType -> Maybe String
        adtNameOf ty = case unwrapType ty of
          ADT className fqn [] ->
            let m = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                nm = sanitizeIdent (fromMaybe className (Array.last fqn))
            in if m == cfg.modNameStr && Map.member nm declByName then Just nm else Nothing
          _ -> Nothing

        mentionsAdts :: ExprType -> Set String
        mentionsAdts ty = case unwrapType ty of
          ADT className fqn args ->
            let m = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                nm = sanitizeIdent (fromMaybe className (Array.last fqn))
                s0 = if m == cfg.modNameStr && Map.member nm declByName then Set.singleton nm else Set.empty
            in foldl (\acc a -> Set.union acc (mentionsAdts a)) s0 args
          Func args ret -> foldl (\acc a -> Set.union acc (mentionsAdts a)) (mentionsAdts ret) args
          Array el -> mentionsAdts el
          Record (Row ps mbTail) ->
            let s0 = foldl (\acc (Tuple _ ft) -> Set.union acc (mentionsAdts ft)) Set.empty ps
            in maybe s0 (\t -> Set.union s0 (mentionsAdts t)) mbTail
          ForAll _ inner -> mentionsAdts inner
          ConstrainedType _ inner -> mentionsAdts inner
          _ -> Set.empty

        -- Collect all module ADTs visible in exported signatures or exported constructors.
        exportedCtorTypes = Set.fromFoldable $ Array.mapMaybe (\d ->
          if Array.any (\c -> Set.member (Ident c.name) cfg.exportedIdents) d.constructors
            then Just (sanitizeIdent d.name)
            else Nothing
        ) cfg.dataDecls

        exportedSigTypes = foldl (\acc g ->
          foldl (\acc2 (Tuple ident expr) ->
            if Set.member ident cfg.exportedIdents then
              let fqn = modPrefix <> sanitizeIdent (unwrap ident)
                  ty = fromMaybe (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields Map.empty expr) (Map.lookup fqn cfg.aritiesMap)
              in Set.union acc2 (mentionsAdts ty)
            else acc2
          ) acc g.bindings
        ) exportedCtorTypes cfg.namedGroups

        initCand = Set.fromFoldable $ Array.mapMaybe (\d ->
          let enumNm = sanitizeIdent d.name
              rcRepr = "std::rc::Rc<crate::" <> enumNm <> ">"
              adtTy = ADT d.name [ cfg.modDotted, d.name ] []
          in if not (Set.member enumNm exportedSigTypes)
                && not (isValueEnum cfg.valueEnums cfg.modNameStr d.name)
                && not (Map.member rcRepr cfg.localUnboxedAdts)
                && Array.any (\c -> not (Array.null c.fields)) d.constructors
                && codegenExprTypeWithValueEnums cfg.valueEnums cfg.modNameStr false adtTy == rcRepr
             then Just enumNm
             else Nothing
        ) cfg.dataDecls

        -- Fixed-point shrink: every constructor field must be Copy scalar or in `cur`.
        shrinkPayload cur =
          let next = Set.filter (\nm -> case Map.lookup nm declByName of
                Nothing -> false
                Just d -> Array.all (\c -> Array.all (\ft ->
                  isScalarCopyType cfg.valueEnums cfg.modNameStr ft
                    || maybe false (\u -> Set.member u cur) (adtNameOf ft)
                ) c.fields) d.constructors
              ) cur
          in if Set.size next == Set.size cur then cur else shrinkPayload next

        candPayload = shrinkPayload initCand

        -- Disqualify any candidate ADT nested inside Array/Record/foreign-ADT/closure or boxed to Any.
        nestedMentions :: ExprType -> Set String
        nestedMentions ty = case unwrapType ty of
          Array el -> mentionsAdts el
          Record (Row ps mbTail) ->
            let s0 = foldl (\acc (Tuple _ ft) -> Set.union acc (mentionsAdts ft)) Set.empty ps
            in maybe s0 (\t -> Set.union s0 (mentionsAdts t)) mbTail
          ADT className fqn args ->
            let m = String.replaceAll (Pattern ".") (Replacement "_") (String.joinWith "_" (Array.dropEnd 1 fqn))
                nm = sanitizeIdent (fromMaybe className (Array.last fqn))
                isCand = m == cfg.modNameStr && Set.member nm candPayload && Array.null args
            in if isCand then Set.empty else foldl (\acc a -> Set.union acc (mentionsAdts a)) Set.empty args
          Func args ret -> foldl (\acc a -> Set.union acc (nestedMentions a)) (nestedMentions ret) args
          ForAll _ inner -> nestedMentions inner
          ConstrainedType _ inner -> nestedMentions inner
          _ -> Set.empty

        peelApp e = case stripCodegenWrappers e of
          NeutralExpr (App f as) ->
            let r = peelApp f
            in { fn: r.fn, args: r.args <> NonEmptyArray.toArray as }
          NeutralExpr (UncurriedApp f as) -> { fn: f, args: as }
          other -> { fn: other, args: [] }

        unsafeFromExprs :: Set String -> Set String
        unsafeFromExprs cur =
          let
            sigUnsafe = foldl (\acc g ->
              foldl (\acc2 (Tuple (Ident rawNm) expr) ->
                let fqn = modPrefix <> sanitizeIdent rawNm
                    ty = fromMaybe (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields Map.empty expr) (Map.lookup fqn cfg.aritiesMap)
                in Set.union acc2 (Set.intersection cur (nestedMentions ty))
              ) acc g.bindings
            ) Set.empty cfg.namedGroups

            checkE :: Int -> Map String ExprType -> Set String -> NeutralExpr -> Set String
            checkE depth curB acc e =
              let hit ty = Set.intersection cur (mentionsAdts ty)
              in case stripCodegenWrappers e of
                NeutralExpr (Lit (LitArray xs)) ->
                  foldl (\s x ->
                    let s1 = Set.union s (hit (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields curB x))
                    in checkE depth curB s1 x
                  ) acc xs
                NeutralExpr (Lit (LitRecord ps)) ->
                  foldl (\s (Prop _ x) ->
                    let s1 = Set.union s (hit (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields curB x))
                    in checkE depth curB s1 x
                  ) acc ps
                NeutralExpr (Update base ps) ->
                  let s0 = checkE depth curB acc base
                  in foldl (\s (Prop _ x) ->
                    let s1 = Set.union s (hit (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields curB x))
                    in checkE depth curB s1 x
                  ) s0 ps
                NeutralExpr (CtorSaturated _ _ (ProperName tyNm) _ fields) ->
                  let ctorInCand = Set.member (sanitizeIdent tyNm) cur
                  in foldl (\s (Tuple _ fe) ->
                    let s1 = if ctorInCand then s else Set.union s (hit (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields curB fe))
                    in checkE depth curB s1 fe
                  ) acc fields
                NeutralExpr (App _ _) -> checkCall depth curB acc (peelApp e)
                NeutralExpr (UncurriedApp _ _) -> checkCall depth curB acc (peelApp e)
                NeutralExpr (Abs ps body) ->
                  let s0 = if depth > 0 then
                             foldl (\s fv -> maybe s (\t -> Set.union s (hit t)) (Map.lookup fv curB)) acc (Set.toUnfoldable (freeVariables e) :: Array String)
                           else acc
                      pArr = NonEmptyArray.toArray ps
                      eTy = inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields curB e
                      argTys = extractAllArgTypes eTy
                      curB' = foldl (\b (Tuple i (Tuple mbId lvl)) ->
                        let nm = localIdentOf mbId lvl
                            t = fromMaybe Any (Array.index argTys i)
                        in if nm == "_" then b else Map.insert nm t b
                      ) curB (Array.mapWithIndex Tuple pArr)
                  in checkE (depth + 1) curB' s0 body
                NeutralExpr (UncurriedAbs ps body) ->
                  let s0 = if depth > 0 then
                             foldl (\s fv -> maybe s (\t -> Set.union s (hit t)) (Map.lookup fv curB)) acc (Set.toUnfoldable (freeVariables e) :: Array String)
                           else acc
                      eTy = inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields curB e
                      argTys = extractAllArgTypes eTy
                      curB' = foldl (\b (Tuple i (Tuple mbId lvl)) ->
                        let nm = localIdentOf mbId lvl
                            t = fromMaybe Any (Array.index argTys i)
                        in if nm == "_" then b else Map.insert nm t b
                      ) curB (Array.mapWithIndex Tuple ps)
                  in checkE (depth + 1) curB' s0 body
                NeutralExpr (Let mbId lvl val inner) ->
                  let nm = localIdentOf mbId lvl
                      vTy = inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields curB val
                      s1 = checkE depth curB acc val
                      curB' = if nm == "_" then curB else Map.insert nm vTy curB
                  in checkE depth curB' s1 inner
                NeutralExpr (LetRec lvl bs inner) ->
                  let curB' = foldl (\b (Tuple (Ident raw) rhs) ->
                        let nm = localIdentOf (Just (Ident raw)) lvl
                            rTy = inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields b rhs
                        in Map.insert nm rTy b
                      ) curB (NonEmptyArray.toArray bs)
                      s1 = foldl (\s (Tuple _ rhs) -> checkE (depth + 1) curB' s rhs) acc (NonEmptyArray.toArray bs)
                  in checkE depth curB' s1 inner
                NeutralExpr (Branch bs def) ->
                  let s1 = foldl (\s (Pair c b) -> checkE depth curB (checkE depth curB s c) b) acc (NonEmptyArray.toArray bs)
                  in checkE depth curB s1 def
                _ -> foldl (checkE depth curB) acc (exprChildren e)

            checkCall depth curB acc { fn, args } =
              let mbCallee = directCallName cfg.modNameStr fn
                  isLocal = maybe false (\nm -> String.indexOf (Pattern modPrefix) nm == Just 0) mbCallee
                  expArgs = maybe [] extractAllArgTypes (mbCallee >>= \nm -> Map.lookup nm cfg.aritiesMap)
                  sFn = checkE depth curB acc fn
              in foldl (\s (Tuple i arg) ->
                let aTy = inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields curB arg
                    ms = Set.intersection cur (mentionsAdts aTy)
                    argOk =
                      Set.isEmpty ms
                        || (isLocal && maybe false (\et -> adtNameOf et == adtNameOf aTy) (Array.index expArgs i))
                    s1 = if argOk then s else Set.union s ms
                in checkE depth curB s1 arg
              ) sFn (Array.mapWithIndex Tuple args)
          in foldl (\acc g ->
            foldl (\acc2 (Tuple (Ident rawNm) expr) ->
              let fqn = modPrefix <> sanitizeIdent rawNm
                  ty = fromMaybe (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields Map.empty expr) (Map.lookup fqn cfg.aritiesMap)
                  argTys = extractAllArgTypes ty
              in case extractAbsParams (Array.length argTys) expr of
                Just (Tuple ps body) ->
                  let b0 = Map.fromFoldable (Array.filter (\(Tuple k _) -> k /= "_") (Array.zip (map sanitizeIdent ps) argTys))
                  in checkE 1 b0 acc2 body
                Nothing -> checkE 0 Map.empty acc2 expr
            ) acc g.bindings
          ) sigUnsafe cfg.namedGroups

        candSafe = shrinkPayload (Set.difference candPayload (unsafeFromExprs candPayload))

        -- Detect ADTs already consumed inside an outer data-parallel array/range loop
        -- (e.g. `foldl ... (range 0 n)` calling an ArenaRegion consumer like `roundRun`),
        -- so we preserve per-thread TypedArena speed instead of replacing it with Arc.
        outerParLoopExcluded =
          let
            directFnAdts = Map.fromFoldable $ Array.concatMap (\g ->
              map (\(Tuple (Ident rawNm) expr) ->
                let fqn = modPrefix <> sanitizeIdent rawNm
                    ty = fromMaybe Any (Map.lookup fqn cfg.aritiesMap)
                    goAdts e =
                      let s0 = case stripCodegenWrappers e of
                            NeutralExpr (CtorSaturated _ _ (ProperName tyNm) _ _) ->
                              let nm = sanitizeIdent tyNm
                              in if Set.member nm candSafe then Set.singleton nm else Set.empty
                            _ -> Set.empty
                      in foldl (\s c -> Set.union s (goAdts c)) s0 (exprChildren e)
                in Tuple fqn (Set.union (Set.intersection candSafe (mentionsAdts ty)) (goAdts expr))
              ) g.bindings
            ) cfg.namedGroups

            localCallsOf e =
              let s0 = case directCallName cfg.modNameStr e of
                    Just nm | String.indexOf (Pattern modPrefix) nm == Just 0 -> Set.singleton nm
                    _ -> Set.empty
              in foldl (\s c -> Set.union s (localCallsOf c)) s0 (exprChildren e)

            fnDirectCalls = Map.fromFoldable $ Array.concatMap (\g ->
              map (\(Tuple (Ident rawNm) expr) -> Tuple (modPrefix <> sanitizeIdent rawNm) (localCallsOf expr)) g.bindings
            ) cfg.namedGroups

            propagate :: Int -> Map String (Set String) -> Map String (Set String)
            propagate 0 mp = mp
            propagate n mp =
              let next = mapWithIndex (\fqn curSet ->
                    let callees = fromMaybe Set.empty (Map.lookup fqn fnDirectCalls)
                    in foldl (\s c -> Set.union s (fromMaybe Set.empty (Map.lookup c mp))) curSet (Set.toUnfoldable callees :: Array String)
                  ) mp
              in if next == mp then mp else propagate (n - 1) next

            transFnAdts = propagate 8 directFnAdts

            isOuterParPrim nm =
              nm == "Data_Array_range"
                || nm == "Data_Array_rangeImpl"
                || nm == "Data_Functor_arrayMap"
                || nm == "Data_Array_map"
                || nm == "Data_Array_mapWithIndex"
                || nm == "Data_Array_zipWith"
                || nm == "Data_Array_zipWithImpl"
                || nm == "Data_Array_filter"
                || nm == "Data_Array_filterImpl"
                || nm == "Data_Array_mapMaybe"
                || nm == "Data_Array_concatMap"
                || nm == "Data_Foldable_foldl"
                || nm == "Data_Foldable_foldlArray"
                || nm == "Data_Foldable_foldrArray"
                || nm == "Data_Foldable_foldMap"

            collectOuterPar e =
              let s0 = case stripCodegenWrappers e of
                    NeutralExpr (App _ _) -> matchParCall (peelApp e)
                    NeutralExpr (UncurriedApp _ _) -> matchParCall (peelApp e)
                    _ -> Set.empty
                  matchParCall p = case directCallName cfg.modNameStr p.fn of
                    Just nm | isOuterParPrim nm ->
                      let cs = foldl (\s a -> Set.union s (localCallsOf a)) Set.empty p.args
                      in foldl (\s c -> Set.union s (fromMaybe Set.empty (Map.lookup c transFnAdts))) Set.empty (Set.toUnfoldable cs :: Array String)
                    _ -> Set.empty
              in foldl (\s c -> Set.union s (collectOuterPar c)) s0 (exprChildren e)
          in foldl (\acc g -> foldl (\a (Tuple _ e) -> Set.union a (collectOuterPar e)) acc g.bindings) Set.empty cfg.namedGroups

        -- Exclude any ADT that already has an active scoped `TypedArena` region in `namedGroups`
        -- (bump-pointer allocation in TypedArena beats per-node Arc malloc/free on heavy allocation trees).
        activeArenaAdts =
          if Map.isEmpty cfg.arenaAdts || Map.isEmpty cfg.arenaFns then Set.empty
          else
            let
              probeCtx = emptyReuseContext { arenaAdts = cfg.arenaAdts, arenaFns = cfg.arenaFns }
              probeE curB e =
                let s0 = case findRegionCandidate cfg.valueEnums cfg.modNameStr probeCtx cfg.aritiesMap cfg.globalClassFields curB e of
                      Just cand -> Set.singleton cand.adt.rustEnumName
                      Nothing -> Set.empty
                in foldl (\s ch -> Set.union s (probeE curB ch)) s0 (exprChildren e)
            in foldl (\acc g ->
              if g.recursive then acc
              else foldl (\a (Tuple (Ident rawNm) expr) ->
                let fqn = modPrefix <> sanitizeIdent rawNm
                    ty = fromMaybe (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields Map.empty expr) (Map.lookup fqn cfg.aritiesMap)
                    argTys = extractAllArgTypes ty
                in case extractAbsParams (Array.length argTys) expr of
                  Just (Tuple ps body) ->
                    let b0 = Map.fromFoldable (Array.filter (\(Tuple k _) -> k /= "_") (Array.zip (map sanitizeIdent ps) argTys))
                    in Set.union a (probeE b0 body)
                  Nothing -> Set.union a (probeE Map.empty expr)
              ) acc g.bindings
            ) Set.empty cfg.namedGroups

        candAvail = Set.difference (Set.difference candSafe outerParLoopExcluded) activeArenaAdts

        -- Only promote ADTs that actually unlock at least one pure ForkJoinRec function!
        benefitedSeed = foldl (\acc g ->
          if not g.recursive || Array.length g.bindings /= 1 then acc
          else case Array.head g.bindings of
            Nothing -> acc
            Just (Tuple (Ident rawNm) expr) ->
              let fqn = modPrefix <> sanitizeIdent rawNm
                  ty = fromMaybe (inferTypeExpr cfg.modNameStr cfg.aritiesMap cfg.globalClassFields Map.empty expr) (Map.lookup fqn cfg.aritiesMap)
                  argTys = extractAllArgTypes ty
                  retTy = extractFinalRetType ty
                  arity = Array.length argTys
                  sigAdts = Set.intersection candAvail (mentionsAdts ty)
              in if Set.isEmpty sigAdts || arity == 0 then acc
                 else case extractAbsParams arity expr of
                   Nothing -> acc
                   Just (Tuple _ body) ->
                     let pureOk = isPureExprWith cfg.modNameStr cfg.localPureFns (Set.singleton fqn) body
                         hasSite = hasAnyForkJoinSite cfg.modNameStr fqn arity retTy body
                     in if pureOk && hasSite then Set.union acc sigAdts else acc
        ) Set.empty cfg.namedGroups

        -- Close under constructor field dependencies so sibling ADTs stay consistent.
        closeDeps cur =
          let next = foldl (\s nm -> case Map.lookup nm declByName of
                Nothing -> s
                Just d -> foldl (\s2 c -> foldl (\s3 ft -> maybe s3 (\u -> if Set.member u candAvail then Set.insert u s3 else s3) (adtNameOf ft)) s2 c.fields) s d.constructors
              ) cur (Set.toUnfoldable cur :: Array String)
          in if Set.size next == Set.size cur then cur else closeDeps next
      in if Set.isEmpty candAvail || Set.isEmpty benefitedSeed then Set.empty else closeDeps benefitedSeed

-- | Rewrite module-private recursive ADTs from `std::rc::Rc` to `std::sync::Arc`
-- | while preserving any non-promoted `std::rc::Rc` in the same module.
promotePrivateArcAdts :: Set String -> String -> String
promotePrivateArcAdts arcAdts src
  | Set.isEmpty arcAdts = src
  | otherwise =
      let
        adtArr = Set.toUnfoldable arcAdts :: Array String
        rewriteSegment :: String -> String
        rewriteSegment seg0 =
          let
            s1 = foldl (\s t ->
              s
                # String.replaceAll (Pattern ("std::rc::Rc<crate::" <> t <> ">")) (Replacement ("std::sync::Arc<crate::" <> t <> ">"))
                # String.replaceAll (Pattern ("std::rc::Rc<" <> t <> ">")) (Replacement ("std::sync::Arc<" <> t <> ">"))
                # String.replaceAll (Pattern ("std::rc::Rc::new(crate::" <> t <> "::")) (Replacement ("std::sync::Arc::new(crate::" <> t <> "::"))
                # String.replaceAll (Pattern ("std::rc::Rc::new(" <> t <> "::")) (Replacement ("std::sync::Arc::new(" <> t <> "::"))
                # rewriteFreezeImpl t
            ) seg0 adtArr
          in s1
            # String.replaceAll (Pattern "std::rc::Rc::new(_rebuilt)") (Replacement "__purust_arc_ops::PtrNew::new_ptr(_rebuilt)")
            # String.replaceAll (Pattern "std::rc::Rc::new(payload)") (Replacement "__purust_arc_ops::PtrNew::new_ptr(payload)")
            # String.replaceAll (Pattern ".with(std::rc::Rc::clone)") (Replacement ".with(__purust_arc_ops::PtrOps::clone_ptr)")
            # String.replaceAll (Pattern "std::rc::Rc::clone(") (Replacement "__purust_arc_ops::PtrOps::clone_ptr(")
            # String.replaceAll (Pattern "std::rc::Rc::get_mut(") (Replacement "__purust_arc_ops::PtrOps::get_mut(")
            # String.replaceAll (Pattern "std::rc::Rc::try_unwrap(") (Replacement "__purust_arc_ops::PtrOps::try_unwrap(")
            # String.replaceAll (Pattern "std::rc::Rc::unwrap_or_clone(") (Replacement "__purust_arc_ops::PtrOps::unwrap_or_clone(")
            # String.replaceAll (Pattern "std::rc::Rc::make_mut(") (Replacement "__purust_arc_ops::PtrOps::make_mut(")
            # String.replaceAll (Pattern "std::rc::Rc::strong_count(") (Replacement "__purust_arc_ops::PtrOps::strong_count(")
            # String.replaceAll (Pattern "std::rc::Rc::ptr_eq(") (Replacement "__purust_arc_ops::PtrOps::ptr_eq(")
      in arcOpsModCode <> "\n" <> mapRustCode rewriteSegment src

-- | Replace generated `impl purust_core::PurustFreeze for T { ... }` with no-op impl
-- | (matching `Rc<T>`'s default no-op freeze in non-threaded builds).
rewriteFreezeImpl :: String -> String -> String
rewriteFreezeImpl t s =
  let prefix = "impl purust_core::PurustFreeze for " <> t <> " {"
  in case String.indexOf (Pattern prefix) s of
    Nothing -> s
    Just idx ->
      let before = SCU.take idx s
          rest = SCU.drop idx s
      in case String.indexOf (Pattern "\n") rest of
        Nothing -> before <> "impl purust_core::PurustFreeze for " <> t <> " {}"
        Just nl -> before <> "impl purust_core::PurustFreeze for " <> t <> " {}" <> SCU.drop nl rest

-- | Apply `transform` strictly to Rust code segments, skipping comments and string/char literals.
mapRustCode :: (String -> String) -> String -> String
mapRustCode transform src =
  let
    len = SCU.length src
    sliceAt a b = SCU.slice a b src
    startsWithAt i p = SCU.slice i (i + SCU.length p) src == p

    skipLineComment i =
      if i >= len then len
      else if SCU.charAt i src == Just '\n' then i + 1
      else skipLineComment (i + 1)

    skipBlockComment i depth =
      if i >= len || depth <= 0 then i
      else if startsWithAt i "/*" then skipBlockComment (i + 2) (depth + 1)
      else if startsWithAt i "*/" then skipBlockComment (i + 2) (depth - 1)
      else skipBlockComment (i + 1) depth

    skipString i =
      if i >= len then len
      else case SCU.charAt i src of
        Just '\\' -> skipString (i + 2)
        Just '"' -> i + 1
        _ -> skipString (i + 1)

    -- Match `r#*"` / `br#*"` / `cr#*"` raw string opener at `i`.
    matchRawString i =
      let prevOk = i == 0 || case SCU.charAt (i - 1) src of
            Just c -> not (isIdentChar c)
            Nothing -> true
      in if not prevOk then Nothing
         else
           let rPos =
                 if startsWithAt i "br" || startsWithAt i "cr" then Just (i + 2)
                 else if SCU.charAt i src == Just 'r' then Just (i + 1)
                 else Nothing
           in rPos >>= \p -> countHashes p 0
      where
      countHashes p h = case SCU.charAt p src of
        Just '#' -> countHashes (p + 1) (h + 1)
        Just '"' -> Just { start: p + 1, hashes: h }
        _ -> Nothing

    skipRawString i hashes =
      let close = "\"" <> SCU.fromCharArray (Array.replicate hashes '#')
          cLen = SCU.length close
          scan p =
            if p >= len then len
            else if startsWithAt p close then p + cLen
            else scan (p + 1)
      in scan i

    matchCharLit i =
      if SCU.charAt i src /= Just '\'' then Nothing
      else case SCU.charAt (i + 1) src of
        Just '\\' ->
          let scan p =
                if p >= len || p > i + 12 then Nothing
                else case SCU.charAt p src of
                  Just '\'' -> Just (p + 1)
                  Just '\n' -> Nothing
                  Just '\r' -> Nothing
                  _ -> scan (p + 1)
          in scan (i + 2)
        Just c | c /= '\'' && c /= '\n' && c /= '\r' ->
          if SCU.charAt (i + 2) src == Just '\'' then Just (i + 3) else Nothing
        _ -> Nothing

    isIdentChar c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'

    loop start i acc =
      if i >= len then
        let tailChunk = if start < len then Cons (transform (sliceAt start len)) acc else acc
        in String.joinWith "" (Array.reverse (List.toUnfoldable tailChunk))
      else if startsWithAt i "//" then
        let end = skipLineComment (i + 2)
            acc1 = Cons (sliceAt i end) (Cons (transform (sliceAt start i)) acc)
        in loop end end acc1
      else if startsWithAt i "/*" then
        let end = skipBlockComment (i + 2) 1
            acc1 = Cons (sliceAt i end) (Cons (transform (sliceAt start i)) acc)
        in loop end end acc1
      else case matchRawString i of
        Just { start: rs, hashes } ->
          let end = skipRawString rs hashes
              acc1 = Cons (sliceAt i end) (Cons (transform (sliceAt start i)) acc)
          in loop end end acc1
        Nothing ->
          if SCU.charAt i src == Just '"' then
            let end = skipString (i + 1)
                acc1 = Cons (sliceAt i end) (Cons (transform (sliceAt start i)) acc)
            in loop end end acc1
          else case matchCharLit i of
            Just end ->
              let acc1 = Cons (sliceAt i end) (Cons (transform (sliceAt start i)) acc)
              in loop end end acc1
            Nothing -> loop start (i + 1) acc
  in loop 0 0 Nil

arcOpsModCode :: String
arcOpsModCode =
  "mod __purust_arc_ops {\n" <>
  "    pub trait PtrOps: Sized {\n" <>
  "        type Inner: ?Sized;\n" <>
  "        fn clone_ptr(p: &Self) -> Self;\n" <>
  "        fn get_mut(p: &mut Self) -> std::option::Option<&mut Self::Inner>;\n" <>
  "        fn try_unwrap(p: Self) -> std::result::Result<Self::Inner, Self> where Self::Inner: Sized;\n" <>
  "        fn unwrap_or_clone(p: Self) -> Self::Inner where Self::Inner: Sized + Clone;\n" <>
  "        fn make_mut(p: &mut Self) -> &mut Self::Inner where Self::Inner: Sized + Clone;\n" <>
  "        fn strong_count(p: &Self) -> usize;\n" <>
  "        fn ptr_eq(a: &Self, b: &Self) -> bool;\n" <>
  "    }\n" <>
  "    impl<T: ?Sized> PtrOps for std::rc::Rc<T> {\n" <>
  "        type Inner = T;\n" <>
  "        #[inline(always)] fn clone_ptr(p: &Self) -> Self { std::rc::Rc::clone(p) }\n" <>
  "        #[inline(always)] fn get_mut(p: &mut Self) -> std::option::Option<&mut T> { std::rc::Rc::get_mut(p) }\n" <>
  "        #[inline(always)] fn try_unwrap(p: Self) -> std::result::Result<T, Self> where T: Sized { std::rc::Rc::try_unwrap(p) }\n" <>
  "        #[inline(always)] fn unwrap_or_clone(p: Self) -> T where T: Sized + Clone { std::rc::Rc::unwrap_or_clone(p) }\n" <>
  "        #[inline(always)] fn make_mut(p: &mut Self) -> &mut T where T: Sized + Clone { std::rc::Rc::make_mut(p) }\n" <>
  "        #[inline(always)] fn strong_count(p: &Self) -> usize { std::rc::Rc::strong_count(p) }\n" <>
  "        #[inline(always)] fn ptr_eq(a: &Self, b: &Self) -> bool { std::rc::Rc::ptr_eq(a, b) }\n" <>
  "    }\n" <>
  "    impl<T: ?Sized> PtrOps for std::sync::Arc<T> {\n" <>
  "        type Inner = T;\n" <>
  "        #[inline(always)] fn clone_ptr(p: &Self) -> Self { std::sync::Arc::clone(p) }\n" <>
  "        #[inline(always)] fn get_mut(p: &mut Self) -> std::option::Option<&mut T> {\n" <>
  "            if std::sync::Arc::strong_count(p) != 1 { return std::option::Option::None; }\n" <>
  "            std::sync::Arc::get_mut(p)\n" <>
  "        }\n" <>
  "        #[inline(always)] fn try_unwrap(p: Self) -> std::result::Result<T, Self> where T: Sized {\n" <>
  "            if std::sync::Arc::strong_count(&p) != 1 { return std::result::Result::Err(p); }\n" <>
  "            std::sync::Arc::try_unwrap(p)\n" <>
  "        }\n" <>
  "        #[inline(always)] fn unwrap_or_clone(p: Self) -> T where T: Sized + Clone {\n" <>
  "            if std::sync::Arc::strong_count(&p) != 1 { return (*p).clone(); }\n" <>
  "            std::sync::Arc::unwrap_or_clone(p)\n" <>
  "        }\n" <>
  "        #[inline(always)] fn make_mut(p: &mut Self) -> &mut T where T: Sized + Clone { std::sync::Arc::make_mut(p) }\n" <>
  "        #[inline(always)] fn strong_count(p: &Self) -> usize { std::sync::Arc::strong_count(p) }\n" <>
  "        #[inline(always)] fn ptr_eq(a: &Self, b: &Self) -> bool { std::sync::Arc::ptr_eq(a, b) }\n" <>
  "    }\n" <>
  "    pub trait PtrNew<T> { fn new_ptr(v: T) -> Self; }\n" <>
  "    impl<T> PtrNew<T> for std::rc::Rc<T> { #[inline(always)] fn new_ptr(v: T) -> Self { std::rc::Rc::new(v) } }\n" <>
  "    impl<T> PtrNew<T> for std::sync::Arc<T> { #[inline(always)] fn new_ptr(v: T) -> Self { std::sync::Arc::new(v) } }\n" <>
  "}\n"
