-- | Per-module escape analysis, monomorphic ADT declaration synthesis, and CoreFn rewriting.
module Purust.Opt.AdtMonomorph.Rewrite
  ( monomorphizeModule
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Newtype (unwrap)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ann(..), Bind(..), Binder(..), Binding(..), CaseAlternative(..), CaseGuard(..), DataConstructor, DataDecl, Expr(..), ExprType(..), Guard(..), Ident(..), Import(..), Meta(..), Module(..), Prop(..), ProperName(..), Qualified(..), emptySpan)
import PureScript.Backend.Optimizer.CoreFn.Usage (invalidateSourceUsageModule)
import PureScript.Backend.Optimizer.FfiSupport (hashString)
import Purust.Opt.AdtMonomorph.Collect (ExternalRefs, InstKey, MonoInfo, PolyAdtInfo, ScanState, adtKeyOf, binderNames, bindingDeclType, bindingHasNonGroundPolyAdt, emptyScan, finalReturnType, hasNonGroundPolyAdt, hasTypeVars, instKeyOf, isExcludedAdt, isGroundType, isIntrinsicStdlibModule, peelTypeApps, rustReferencedTypeModules, showTypeKey, substituteTypeVars)

monomorphizeModule
  :: Map String PolyAdtInfo
  -> Map String String
  -> Map String ExprType
  -> ExternalRefs
  -> Module Ann
  -> Module Ann
monomorphizeModule polyDecls ctorToAdt globalTypes ext mod@(Module m) =
  let
    modName = unwrap m.name
  in
    if isIntrinsicStdlibModule modName then mod
    else
      let
        baseImportMods = Set.fromFoldable (map (\(Import _ mn) -> unwrap mn) m.imports)
        reExportInternalMods = Set.fromFoldable $ Array.concatMap (\im -> case im of
          "Data.Map" -> [ "Data.Map.Internal" ]
          "Data.Set" -> [ "Data.Map.Internal" ]
          "Data.List" -> [ "Data.List.Types" ]
          "Data.Array.NonEmpty" -> [ "Data.Array.NonEmpty.Internal" ]
          _ -> []
        ) (Array.fromFoldable baseImportMods)
        allowedMods = Set.insert modName $ Set.insert "Prim" $
          Set.union baseImportMods reExportInternalMods

        -- Module-private polymorphic ADTs defined in `modName` that never appear
        -- in any external module's types or value references. External polymorphic
        -- functions (e.g. `Either.Right`, `Control.Bind.bind`, `Foldable.foldl`,
        -- `Array.snoc`) can only pass values of these ADTs opaquely as boxed `Value`
        -- without ever naming or unboxing their concrete Rust enum type.
        privatePolyKeys :: Set String
        privatePolyKeys = Set.fromFoldable $ Array.mapMaybe (\decl ->
          let k = modName <> "." <> decl.name
          in if Map.member k polyDecls
                && not (Set.member k ext.typeRefs)
                && not (Array.any (\c -> Set.member (modName <> "." <> c.name) ext.valRefs) decl.constructors)
             then Just k
             else Nothing
        ) m.dataDecls

        isUnsafeExternalMod :: String -> Boolean
        isUnsafeExternalMod tm =
          Array.elem tm
            [ "Unsafe.Coerce"
            , "Foreign"
            , "Effect.Unsafe"
            , "Effect.Ref"
            , "Effect.Aff"
            , "Control.Monad.ST"
            , "Control.Monad.ST.Internal"
            , "Data.Exists"
            , "Data.Variant"
            , "Data.Functor.Variant"
            , "Control.Monad.Free"
            , "Debug"
            ]
            || Array.any (\p -> String.indexOf (Pattern p) tm == Just 0)
                 [ "Foreign.", "Effect.Aff.", "Control.Monad.ST.", "Data.Variant.", "Data.Functor.Variant.", "Debug." ]

        allBindings = Array.concatMap (\b -> case b of
          NonRec x -> [ x ]
          Rec xs -> xs
        ) m.decls

        -- Original polymorphic ADT constructors in this module stay untouched.
        localPolyCtorNames = Set.fromFoldable $ Array.concatMap (\decl ->
          if Map.member (modName <> "." <> decl.name) polyDecls
            then map _.name decl.constructors
            else []
        ) m.dataDecls

        -- Externalized monomorphic data decls of M cannot have their field types changed.
        externalMonoDecls = Set.fromFoldable $ Array.mapMaybe (\decl ->
          if Array.null decl.vars
            && (Set.member (modName <> "." <> decl.name) ext.typeRefs
                || Array.any (\c -> Set.member (modName <> "." <> c.name) ext.valRefs) decl.constructors)
          then Just decl.name
          else Nothing
        ) m.dataDecls

        externalMonoCtorNames = Set.fromFoldable $ Array.concatMap (\decl ->
          if Set.member decl.name externalMonoDecls then map _.name decl.constructors else []
        ) m.dataDecls

        untouchedBindings = Set.unions
          [ localPolyCtorNames
          , externalMonoCtorNames
          , Set.fromFoldable $ Array.mapMaybe (\b@(Binding _ (Ident nm) _) ->
              let polyDeclTy = case bindingDeclType b of
                    Just t -> hasTypeVars t
                    Nothing -> false
              in if polyDeclTy || bindingHasNonGroundPolyAdt polyDecls b then Just nm else Nothing
            ) allBindings
          ]

        markTypeEscaped :: ExprType -> ScanState -> ScanState
        markTypeEscaped ty st = case ty of
          ADT nm fqn args ->
            let
              k = adtKeyOf nm fqn
              st1 = case Map.lookup k polyDecls of
                Just info ->
                  if Array.length args == Array.length info.decl.vars && Array.all isGroundType args
                    then st { escapedInsts = Set.insert (instKeyOf k args) st.escapedInsts }
                    else st { escapedKeys = Set.insert k st.escapedKeys }
                Nothing -> st
            in
              Array.foldl (flip markTypeEscaped) st1 args
          TypeApp c args ->
            let
              st1 = case c of
                ADT nm fqn _ | Map.member (adtKeyOf nm fqn) polyDecls ->
                  st { escapedKeys = Set.insert (adtKeyOf nm fqn) st.escapedKeys }
                _ -> st
            in
              Array.foldl (flip markTypeEscaped) (markTypeEscaped c st1) args
          Array t -> markTypeEscaped t st
          Func args ret -> markTypeEscaped ret (Array.foldl (flip markTypeEscaped) st args)
          Record row -> markTypeEscaped row st
          Row props tail ->
            let st1 = Array.foldl (\s (Tuple _ t) -> markTypeEscaped t s) st props
            in case tail of
              Just t -> markTypeEscaped t st1
              Nothing -> st1
          ForAll _ body -> markTypeEscaped body st
          ConstrainedType cs body ->
            markTypeEscaped body (Array.foldl (\s (Tuple _ as) -> Array.foldl (flip markTypeEscaped) s as) st cs)
          _ -> st

        -- Variant of `markTypeEscaped` for safe parametric external calls:
        -- strictly module-private polymorphic ADTs in `privatePolyKeys` are
        -- passed opaquely as boxed `Value` across polymorphic stdlib/external
        -- boundaries (e.g. `Either`, `Maybe`, `Array`, `Foldable.foldl`, `bind`),
        -- so ground instantiations are recorded as candidates rather than escaped.
        markNonPrivateEscaped :: ExprType -> ScanState -> ScanState
        markNonPrivateEscaped ty st = case ty of
          ADT nm fqn args ->
            let
              k = adtKeyOf nm fqn
              st1 = case Map.lookup k polyDecls of
                Just info ->
                  if Set.member k privatePolyKeys then
                    recordCandidate k args st
                  else if Array.length args == Array.length info.decl.vars && Array.all isGroundType args
                    then st { escapedInsts = Set.insert (instKeyOf k args) st.escapedInsts }
                    else st { escapedKeys = Set.insert k st.escapedKeys }
                Nothing -> st
            in
              Array.foldl (flip markNonPrivateEscaped) st1 args
          TypeApp c args ->
            let
              st1 = case c of
                ADT nm fqn _ | Map.member (adtKeyOf nm fqn) polyDecls ->
                  st { escapedKeys = Set.insert (adtKeyOf nm fqn) st.escapedKeys }
                _ -> st
            in
              Array.foldl (flip markNonPrivateEscaped) (markNonPrivateEscaped c st1) args
          Array t -> markNonPrivateEscaped t st
          Func args ret -> markNonPrivateEscaped ret (Array.foldl (flip markNonPrivateEscaped) st args)
          Record row -> markNonPrivateEscaped row st
          Row props tail ->
            let st1 = Array.foldl (\s (Tuple _ t) -> markNonPrivateEscaped t s) st props
            in case tail of
              Just t -> markNonPrivateEscaped t st1
              Nothing -> st1
          ForAll _ body -> markNonPrivateEscaped body st
          ConstrainedType cs body ->
            markNonPrivateEscaped body (Array.foldl (\s (Tuple _ as) -> Array.foldl (flip markNonPrivateEscaped) s as) st cs)
          _ -> st

        recordCandidate :: String -> Array ExprType -> ScanState -> ScanState
        recordCandidate k args st = case Map.lookup k polyDecls of
          Nothing -> st
          Just info ->
            if Array.length args == Array.length info.decl.vars && Array.all isGroundType args then
              let
                varSubst = Map.fromFoldable (Array.zip info.decl.vars args)
                subFields = Array.concatMap (\c -> map (substituteTypeVars varSubst) c.fields) info.decl.constructors
                modsOk = Array.all (\fTy -> Set.subset (rustReferencedTypeModules fTy) allowedMods) subFields
              in
                if modsOk then st { candidates = Set.insert (instKeyOf k args) st.candidates }
                else st { escapedInsts = Set.insert (instKeyOf k args) st.escapedInsts }
            else
              st { escapedKeys = Set.insert k st.escapedKeys }

        -- 1. Escape types in foreign imports.
        stForeign = foldl (\st mbTy -> case mbTy of
          Just ty -> markTypeEscaped ty st
          Nothing -> st { abortModule = true }
        ) emptyScan (Map.values m.foreign)

        -- 2. Escape types in externally-referenced / entry-point top-level signatures.
        stExports = Array.foldl (\st b@(Binding _ (Ident nm) _) ->
          if Set.member nm untouchedBindings then st
          else if Set.member (modName <> "." <> nm) ext.valRefs
                || nm == "main"
          then case bindingDeclType b of
            Just ty -> markTypeEscaped ty st
            Nothing -> st { abortModule = true }
          else st
        ) stForeign allBindings

        -- 3. Escape types in externally-referenced monomorphic data decls.
        stMonoDecls = Array.foldl (\st decl ->
          if Set.member decl.name externalMonoDecls then
            Array.foldl (\s c -> Array.foldl (flip markTypeEscaped) s c.fields) st decl.constructors
          else st
        ) stExports m.dataDecls

        binderAnnType :: Binder Ann -> Maybe ExprType
        binderAnnType = case _ of
          BinderNull (Ann a) -> a.type
          BinderVar (Ann a) _ -> a.type
          BinderNamed (Ann a) _ _ -> a.type
          BinderLit (Ann a) _ -> a.type
          BinderConstructor (Ann a) _ _ _ -> a.type

        -- 4. Scan all rewritable bindings for candidates and escaping calls/binders.
        scanBinder :: Binder Ann -> ScanState -> ScanState
        scanBinder b st = case b of
          BinderNull _ -> st
          BinderVar _ _ -> st
          BinderNamed _ _ sub -> scanBinder sub st
          BinderLit _ lit -> foldl (flip scanBinder) st lit
          BinderConstructor (Ann bAnn) (Qualified mbTyM (ProperName tyNm)) (Qualified mbCM (Ident cNm)) sub ->
            let
              tyMod = fromMaybe modName (map unwrap mbTyM)
              k = tyMod <> "." <> tyNm
              cMod = fromMaybe modName (map unwrap mbCM)
              cKey = cMod <> "." <> cNm
              markSubTypes s =
                let
                  s0 = case Map.lookup cKey globalTypes of
                    Just cTy -> markTypeEscaped cTy s
                    Nothing -> s
                in
                  Array.foldl (\acc sb -> case binderAnnType sb of
                    Just t -> markTypeEscaped t acc
                    Nothing -> acc
                  ) s0 sub
              st1 = if Map.member k polyDecls then
                case bAnn.type of
                  Just (ADT _ _ args) -> recordCandidate k args st
                  _ -> st { escapedKeys = Set.insert k st.escapedKeys }
                else if not (isExcludedAdt k) && (tyMod /= modName || Set.member tyNm externalMonoDecls) then
                  markSubTypes st
                else st
            in
              Array.foldl (flip scanBinder) st1 sub

        scanExpr :: Set String -> Expr Ann -> ScanState -> ScanState
        scanExpr locals expr st =
          if st.abortModule then st
          else case expr of
            ExprTypeApp _ _ _ ->
              let spine = peelTypeApps expr
              in case spine.inner of
                ExprVar _ q -> scanGlobalOrLocal locals spine.outerAnn spine.tyArgs q st
                other -> scanExpr locals other st
            ExprVar ann q -> scanGlobalOrLocal locals ann [] q st
            ExprLit _ lit -> foldl (flip (scanExpr locals)) st lit
            ExprConstructor _ _ _ _ -> st
            ExprAccessor _ base _ -> scanExpr locals base st
            ExprUpdate _ base props ->
              Array.foldl (\s (Prop _ v) -> scanExpr locals v s) (scanExpr locals base st) props
            ExprAbs _ (Ident p) body -> scanExpr (Set.insert p locals) body st
            ExprApp _ fn arg -> scanExpr locals arg (scanExpr locals fn st)
            ExprCase _ scruts alts ->
              let st1 = Array.foldl (flip (scanExpr locals)) st scruts
              in Array.foldl (\s (CaseAlternative bs g) ->
                   let
                     s2 = Array.foldl (flip scanBinder) s bs
                     locals' = Set.union locals (foldMap binderNames bs)
                   in case g of
                     Unconditional body -> scanExpr locals' body s2
                     Guarded gs -> Array.foldl (\sg (Guard c body) -> scanExpr locals' body (scanExpr locals' c sg)) s2 gs
                 ) st1 alts
            ExprLet _ binds body ->
              let
                bindNames = foldMap (\bn -> case bn of
                  NonRec (Binding _ (Ident nm) _) -> Set.singleton nm
                  Rec bs -> foldMap (\(Binding _ (Ident nm) _) -> Set.singleton nm) bs
                ) binds
                locals' = Set.union locals bindNames
                st1 = Array.foldl (\s bn -> case bn of
                  NonRec (Binding _ _ rhs) -> scanExpr locals rhs s
                  Rec bs -> Array.foldl (\sr (Binding _ _ rhs) -> scanExpr locals' rhs sr) s bs
                ) st binds
              in
                scanExpr locals' body st1

        scanGlobalOrLocal :: Set String -> Ann -> Array ExprType -> Qualified Ident -> ScanState -> ScanState
        scanGlobalOrLocal locals (Ann outerAnn) tyArgs (Qualified mbMod (Ident nm)) st =
          if mbMod == Nothing && Set.member nm locals then st
          else
            let
              targetMod = fromMaybe modName (map unwrap mbMod)
              fqnKey = targetMod <> "." <> nm
            in
              case Map.lookup fqnKey ctorToAdt of
                -- Reference to a constructor of an eligible polymorphic ADT:
                Just adtKey ->
                  case outerAnn.type of
                    Just fullTy ->
                      if hasNonGroundPolyAdt polyDecls fullTy then
                        st { escapedKeys = Set.insert adtKey st.escapedKeys }
                      else case finalReturnType fullTy of
                        ADT _ _ args -> recordCandidate adtKey args st
                        _ -> st { escapedKeys = Set.insert adtKey st.escapedKeys }
                    Nothing -> st { escapedKeys = Set.insert adtKey st.escapedKeys }
                Nothing ->
                  -- Same-module rewritable binding: internal call, no escape.
                  if targetMod == modName
                    && not (Set.member nm untouchedBindings)
                    && not (Map.member (Ident nm) m.foreign)
                  then st
                  else
                    -- External call, foreign import, or untouched polymorphic binding: boundary!
                    let
                      isSafeParametricExternal =
                        targetMod /= modName
                          && not (Map.member (Ident nm) m.foreign)
                          && not (isUnsafeExternalMod targetMod)
                          && not (Set.isEmpty privatePolyKeys)
                          && case Map.lookup fqnKey globalTypes of
                               Just gTy -> hasTypeVars gTy
                               Nothing -> false
                      markFn = if isSafeParametricExternal then markNonPrivateEscaped else markTypeEscaped
                      st1 = Array.foldl (flip markFn) st tyArgs
                    in case outerAnn.type of
                      Just Any -> case Map.lookup fqnKey globalTypes of
                        Just gTy ->
                          if hasTypeVars gTy then st1 { abortModule = true }
                          else markFn gTy st1
                        Nothing -> st1 { abortModule = true }
                      Just ty -> markFn ty st1
                      Nothing -> case Map.lookup fqnKey globalTypes of
                        Just gTy ->
                          if hasTypeVars gTy then st1 { abortModule = true }
                          else markFn gTy st1
                        Nothing -> st1 { abortModule = true }

        rewritableBindingTypes :: Map String (Maybe ExprType)
        rewritableBindingTypes = Map.fromFoldable $ Array.mapMaybe (\b@(Binding _ (Ident nm) _) ->
          if Set.member nm untouchedBindings then Nothing
          else Just (Tuple nm (bindingDeclType b))
        ) allBindings

        localMonoDeclMap = Map.fromFoldable $ Array.mapMaybe (\decl ->
          if Array.null decl.vars && not (Set.member decl.name externalMonoDecls)
            then Just (Tuple decl.name decl)
            else Nothing
        ) m.dataDecls

        localMonoCtorToDecl = Map.fromFoldable $ Array.concatMap (\decl ->
          if Array.null decl.vars && not (Set.member decl.name externalMonoDecls)
            then map (\c -> Tuple c.name decl) decl.constructors
            else []
        ) m.dataDecls

        escapeMonoDecl decl st =
          Array.foldl (\s c -> Array.foldl (flip markTypeEscaped) s c.fields) st decl.constructors

        scanUntouchedBinder :: Binder Ann -> ScanState -> ScanState
        scanUntouchedBinder b st = case b of
          BinderNull _ -> st
          BinderVar _ _ -> st
          BinderNamed _ _ sub -> scanUntouchedBinder sub st
          BinderLit _ lit -> foldl (flip scanUntouchedBinder) st lit
          BinderConstructor _ (Qualified mbTyM (ProperName tyNm)) _ sub ->
            let
              tyMod = fromMaybe modName (map unwrap mbTyM)
              st1 = if tyMod == modName then
                case Map.lookup tyNm localMonoDeclMap of
                  Just decl -> escapeMonoDecl decl st
                  Nothing -> st
                else st
            in Array.foldl (flip scanUntouchedBinder) st1 sub

        -- An untouched binding keeps original polymorphic ADT representations,
        -- so any reference from it to a rewritable binding or local monomorphic
        -- ADT is an escape boundary for that binding/ADT's types.
        scanUntouchedExpr :: Set String -> Expr Ann -> ScanState -> ScanState
        scanUntouchedExpr locals expr st =
          if st.abortModule then st
          else case expr of
            ExprVar (Ann vAnn) (Qualified mbMod (Ident nm)) ->
              if mbMod == Nothing && Set.member nm locals then st
              else
                let targetMod = fromMaybe modName (map unwrap mbMod)
                in if targetMod /= modName then st
                   else
                     let
                       st1 = case Map.lookup nm rewritableBindingTypes of
                         Just (Just fTy) -> markTypeEscaped fTy st
                         Just Nothing -> st { abortModule = true }
                         Nothing -> st
                       st2 = case Map.lookup nm localMonoCtorToDecl of
                         Just decl -> escapeMonoDecl decl st1
                         Nothing -> st1
                     in case vAnn.type of
                       Just ty | Map.member nm rewritableBindingTypes -> markTypeEscaped ty st2
                       _ -> st2
            ExprTypeApp _ inner _ -> scanUntouchedExpr locals inner st
            ExprLit _ lit -> foldl (flip (scanUntouchedExpr locals)) st lit
            ExprConstructor _ _ _ _ -> st
            ExprAccessor _ base _ -> scanUntouchedExpr locals base st
            ExprUpdate _ base props ->
              Array.foldl (\s (Prop _ v) -> scanUntouchedExpr locals v s) (scanUntouchedExpr locals base st) props
            ExprAbs _ (Ident p) body -> scanUntouchedExpr (Set.insert p locals) body st
            ExprApp _ fn arg -> scanUntouchedExpr locals arg (scanUntouchedExpr locals fn st)
            ExprCase _ scruts alts ->
              let st1 = Array.foldl (flip (scanUntouchedExpr locals)) st scruts
              in Array.foldl (\s (CaseAlternative bs g) ->
                   let
                     s2 = Array.foldl (flip scanUntouchedBinder) s bs
                     locals' = Set.union locals (foldMap binderNames bs)
                   in case g of
                     Unconditional body -> scanUntouchedExpr locals' body s2
                     Guarded gs -> Array.foldl (\sg (Guard c body) -> scanUntouchedExpr locals' body (scanUntouchedExpr locals' c sg)) s2 gs
                 ) st1 alts
            ExprLet _ binds body ->
              let
                bindNames = foldMap (\bn -> case bn of
                  NonRec (Binding _ (Ident nm) _) -> Set.singleton nm
                  Rec bs -> foldMap (\(Binding _ (Ident nm) _) -> Set.singleton nm) bs
                ) binds
                locals' = Set.union locals bindNames
                st1 = Array.foldl (\s bn -> case bn of
                  NonRec (Binding _ _ rhs) -> scanUntouchedExpr locals rhs s
                  Rec bs -> Array.foldl (\sr (Binding _ _ rhs) -> scanUntouchedExpr locals' rhs sr) s bs
                ) st binds
              in scanUntouchedExpr locals' body st1

        stScanned0 = Array.foldl (\st (Binding _ (Ident nm) rhs) ->
          if Set.member nm untouchedBindings then scanUntouchedExpr Set.empty rhs st
          else scanExpr Set.empty rhs st
        ) stMonoDecls allBindings

        -- Transitive closure of escaped polymorphic ADTs: if a poly ADT P is not
        -- monomorphized (escaped at `args` or at all instantiations), every poly
        -- ADT referenced in P's constructor fields is also exposed unmonomorphized.
        closeEscapedPoly st =
          let
            st1 = foldl (\s k -> case Map.lookup k polyDecls of
              Nothing -> s
              Just info ->
                Array.foldl (\s2 c -> Array.foldl (flip markTypeEscaped) s2 c.fields) s info.decl.constructors
            ) st st.escapedKeys
            st2 = foldl (\s (Tuple k args) -> case Map.lookup k polyDecls of
              Nothing -> s
              Just info ->
                let varSubst = Map.fromFoldable (Array.zip info.decl.vars args)
                in Array.foldl (\s2 c ->
                  Array.foldl (\s3 fTy -> markTypeEscaped (substituteTypeVars varSubst fTy) s3) s2 c.fields
                ) s info.decl.constructors
            ) st1 st1.escapedInsts
          in
            if Set.size st2.escapedKeys == Set.size st.escapedKeys
              && Set.size st2.escapedInsts == Set.size st.escapedInsts
            then st2
            else closeEscapedPoly st2

        stScanned = closeEscapedPoly stScanned0

        -- Filter surviving candidates and propagate field-level escapes to a fixed point.
        initialKept = Array.filter (\(Tuple k args) ->
          not (Set.member k stScanned.escapedKeys)
            && not (Set.member (Tuple k args) stScanned.escapedInsts)
        ) (Array.fromFoldable stScanned.candidates)

        pruneEscaped currentSet =
          let
            nextSet = Set.filter (\(Tuple k args) -> case Map.lookup k polyDecls of
              Nothing -> false
              Just info ->
                let
                  varSubst = Map.fromFoldable (Array.zip info.decl.vars args)
                  subFields = Array.concatMap (\c -> map (substituteTypeVars varSubst) c.fields) info.decl.constructors
                in
                  Array.all (fieldRefsSafe currentSet) subFields
            ) currentSet
          in
            if Set.size nextSet == Set.size currentSet then nextSet else pruneEscaped nextSet

        fieldRefsSafe _ = go
          where
          go = case _ of
            ADT nm fqn args ->
              let
                k = adtKeyOf nm fqn
                okHere = case Map.lookup k polyDecls of
                  Nothing -> true
                  Just _ ->
                    not (Set.member k stScanned.escapedKeys)
                      && not (Set.member (instKeyOf k args) stScanned.escapedInsts)
              in
                okHere && Array.all go args
            Array t -> go t
            Func args ret -> Array.all go args && go ret
            Record row -> go row
            Row props tail -> Array.all (\(Tuple _ t) -> go t) props && fromMaybe true (map go tail)
            TypeApp c args -> go c && Array.all go args
            ForAll _ body -> go body
            ConstrainedType cs body -> Array.all (\(Tuple _ as) -> Array.all go as) cs && go body
            _ -> true

        keptSet = if stScanned.abortModule then Set.empty else pruneEscaped (Set.fromFoldable initialKept)
      in
        if Set.isEmpty keptSet then mod
        else
          let
            modParts = String.split (Pattern ".") modName
            keptMap :: Map InstKey MonoInfo
            keptMap = Map.fromFoldable $ Array.mapMaybe (\inst@(Tuple k args) ->
              Map.lookup k polyDecls <#> \info ->
                let
                  keyStr = k <> ":" <> String.joinWith "," (map showTypeKey args)
                  suffix = String.take 8 (hashString keyStr)
                  monoName = "Mono_" <> info.decl.name <> "_" <> suffix
                  monoFqn = Array.snoc modParts monoName
                  monoTy = ADT monoName monoFqn []
                  ctorNames = Map.fromFoldable (map (\c -> Tuple c.name (monoName <> "_" <> c.name)) info.decl.constructors)
                in
                  Tuple inst { key: k, args, monoName, monoFqn, monoTy, ctorNames, polyInfo: info }
            ) (Array.fromFoldable keptSet)

            -- Top-down type rewriting so nested instantiations like `List (List Int)`
            -- match their exact outer entry in `keptMap` before descending into args.
            rewriteType :: ExprType -> ExprType
            rewriteType = case _ of
              ADT nm fqn args ->
                let k = adtKeyOf nm fqn
                in case Map.lookup (instKeyOf k args) keptMap of
                  Just mi -> mi.monoTy
                  Nothing -> ADT nm fqn (map rewriteType args)
              Array t -> Array (rewriteType t)
              Func args ret -> Func (map rewriteType args) (rewriteType ret)
              Record row -> Record (rewriteType row)
              Row props tail -> Row (map (\(Tuple l t) -> Tuple l (rewriteType t)) props) (map rewriteType tail)
              TypeApp c args -> TypeApp (rewriteType c) (map rewriteType args)
              ForAll vs body -> ForAll vs (rewriteType body)
              TypeLam vs body -> TypeLam vs (rewriteType body)
              ConstrainedType cs body ->
                ConstrainedType (map (\(Tuple c as) -> Tuple c (map rewriteType as)) cs) (rewriteType body)
              other -> other

            rewriteAnn :: Ann -> Ann
            rewriteAnn (Ann a) = Ann (a { type = map rewriteType a.type, sourceUsage = Nothing })

            -- Build the new monomorphic DataDecls and ExprConstructor bindings.
            newDataDecls :: Array DataDecl
            newDataDecls = map (\mi ->
              let
                varSubst = Map.fromFoldable (Array.zip mi.polyInfo.decl.vars mi.args)
                newCtors :: Array DataConstructor
                newCtors = map (\c ->
                  { name: fromMaybe (mi.monoName <> "_" <> c.name) (Map.lookup c.name mi.ctorNames)
                  , fields: map (rewriteType <<< substituteTypeVars varSubst) c.fields
                  }
                ) mi.polyInfo.decl.constructors
              in
                { name: mi.monoName, vars: [], constructors: newCtors }
            ) (Array.fromFoldable (Map.values keptMap))

            newCtorDecls :: Array (Bind Ann)
            newCtorDecls = Array.concatMap (\mi ->
              let
                varSubst = Map.fromFoldable (Array.zip mi.polyInfo.decl.vars mi.args)
              in
                map (\c ->
                  let
                    monoCtor = fromMaybe (mi.monoName <> "_" <> c.name) (Map.lookup c.name mi.ctorNames)
                    subFields = map (rewriteType <<< substituteTypeVars varSubst) c.fields
                    fieldNames = fromMaybe (Array.mapWithIndex (\i _ -> "value" <> show i) subFields) (Map.lookup c.name mi.polyInfo.ctorFields)
                    ctorTy = if Array.null subFields then mi.monoTy else Func subFields mi.monoTy
                    bindAnn = Ann
                      { span: emptySpan
                      , meta: Just (IsConstructor mi.polyInfo.conType (map Ident fieldNames))
                      , type: Just ctorTy
                      , sourceUsage: Nothing
                      }
                    exprAnn = Ann { span: emptySpan, meta: Nothing, type: Just ctorTy, sourceUsage: Nothing }
                  in
                    NonRec (Binding bindAnn (Ident monoCtor) (ExprConstructor exprAnn (ProperName mi.monoName) (Ident monoCtor) fieldNames))
                ) mi.polyInfo.decl.constructors
            ) (Array.fromFoldable (Map.values keptMap))

            -- Rewrite local monomorphic DataDecls that are not externally visible (e.g. ContStack).
            rewrittenDataDecls = map (\decl ->
              if Array.null decl.vars && not (Set.member decl.name externalMonoDecls) then
                decl { constructors = map (\c -> c { fields = map rewriteType c.fields }) decl.constructors }
              else decl
            ) m.dataDecls

            rewriteBinder :: Binder Ann -> Binder Ann
            rewriteBinder = case _ of
              BinderNull ann -> BinderNull (rewriteAnn ann)
              BinderVar ann ident -> BinderVar (rewriteAnn ann) ident
              BinderNamed ann ident sub -> BinderNamed (rewriteAnn ann) ident (rewriteBinder sub)
              BinderLit ann lit -> BinderLit (rewriteAnn ann) (map rewriteBinder lit)
              BinderConstructor ann@(Ann bAnn) qTy@(Qualified mbTyM (ProperName tyNm)) qCtor@(Qualified _ (Ident cNm)) sub ->
                let
                  tyMod = fromMaybe modName (map unwrap mbTyM)
                  k = tyMod <> "." <> tyNm
                  sub' = map rewriteBinder sub
                in case bAnn.type of
                  Just (ADT _ _ args) | Just mi <- Map.lookup (instKeyOf k args) keptMap ->
                    let monoCtor = fromMaybe (mi.monoName <> "_" <> cNm) (Map.lookup cNm mi.ctorNames)
                    in BinderConstructor (rewriteAnn ann) (Qualified (Just m.name) (ProperName mi.monoName)) (Qualified (Just m.name) (Ident monoCtor)) sub'
                  _ -> BinderConstructor (rewriteAnn ann) qTy qCtor sub'

            rewriteCtorRef :: Ann -> Ann -> Qualified Ident -> Maybe (Expr Ann)
            rewriteCtorRef (Ann outerAnn) (Ann innerAnn) (Qualified mbMod (Ident cNm)) = do
              let targetMod = fromMaybe modName (map unwrap mbMod)
              adtKey <- Map.lookup (targetMod <> "." <> cNm) ctorToAdt
              fullTy <- outerAnn.type
              case finalReturnType fullTy of
                ADT _ _ args -> do
                  mi <- Map.lookup (instKeyOf adtKey args) keptMap
                  let monoCtor = fromMaybe (mi.monoName <> "_" <> cNm) (Map.lookup cNm mi.ctorNames)
                      newAnn = Ann
                        { span: outerAnn.span
                        , meta: if isJust innerAnn.meta then innerAnn.meta else outerAnn.meta
                        , type: Just (rewriteType fullTy)
                        , sourceUsage: Nothing
                        }
                  pure (ExprVar newAnn (Qualified (Just m.name) (Ident monoCtor)))
                _ -> Nothing

            rewriteExpr :: Set String -> Expr Ann -> Expr Ann
            rewriteExpr locals expr = case expr of
              ExprTypeApp ann inner tyArg ->
                let spine = peelTypeApps expr
                in case spine.inner of
                  ExprVar innerAnn q@(Qualified mbMod (Ident nm))
                    | not (mbMod == Nothing && Set.member nm locals)
                    , Just replaced <- rewriteCtorRef spine.outerAnn innerAnn q ->
                        replaced
                  _ -> ExprTypeApp (rewriteAnn ann) (rewriteExpr locals inner) (rewriteType tyArg)
              ExprVar ann q@(Qualified mbMod (Ident nm))
                | not (mbMod == Nothing && Set.member nm locals)
                , Just replaced <- rewriteCtorRef ann ann q ->
                    replaced
                | otherwise -> ExprVar (rewriteAnn ann) q
              ExprLit ann lit -> ExprLit (rewriteAnn ann) (map (rewriteExpr locals) lit)
              ExprConstructor ann tyNm cNm fields -> ExprConstructor (rewriteAnn ann) tyNm cNm fields
              ExprAccessor ann base prop -> ExprAccessor (rewriteAnn ann) (rewriteExpr locals base) prop
              ExprUpdate ann base props ->
                ExprUpdate (rewriteAnn ann) (rewriteExpr locals base) (map (\(Prop k v) -> Prop k (rewriteExpr locals v)) props)
              ExprAbs ann p@(Ident pn) body -> ExprAbs (rewriteAnn ann) p (rewriteExpr (Set.insert pn locals) body)
              ExprApp ann fn arg -> ExprApp (rewriteAnn ann) (rewriteExpr locals fn) (rewriteExpr locals arg)
              ExprCase ann scruts alts ->
                ExprCase (rewriteAnn ann) (map (rewriteExpr locals) scruts) (map (\(CaseAlternative bs g) ->
                  let locals' = Set.union locals (foldMap binderNames bs)
                  in CaseAlternative (map rewriteBinder bs) (case g of
                    Unconditional body -> Unconditional (rewriteExpr locals' body)
                    Guarded gs -> Guarded (map (\(Guard c body) -> Guard (rewriteExpr locals' c) (rewriteExpr locals' body)) gs))
                ) alts)
              ExprLet ann binds body ->
                let
                  bindNames = foldMap (\bn -> case bn of
                    NonRec (Binding _ (Ident nm) _) -> Set.singleton nm
                    Rec bs -> foldMap (\(Binding _ (Ident nm) _) -> Set.singleton nm) bs
                  ) binds
                  locals' = Set.union locals bindNames
                  binds' = map (\bn -> case bn of
                    NonRec (Binding bAnn nm rhs) -> NonRec (Binding (rewriteAnn bAnn) nm (rewriteExpr locals rhs))
                    Rec bs -> Rec (map (\(Binding bAnn nm rhs) -> Binding (rewriteAnn bAnn) nm (rewriteExpr locals' rhs)) bs)
                  ) binds
                in
                  ExprLet (rewriteAnn ann) binds' (rewriteExpr locals' body)

            rewriteBinding :: Binding Ann -> Binding Ann
            rewriteBinding b@(Binding ann ident@(Ident nm) rhs) =
              if Set.member nm untouchedBindings then b
              else Binding (rewriteAnn ann) ident (rewriteExpr Set.empty rhs)

            rewrittenDecls = map (\bn -> case bn of
              NonRec b -> NonRec (rewriteBinding b)
              Rec bs -> Rec (map rewriteBinding bs)
            ) m.decls
          in
            invalidateSourceUsageModule $ Module $ m
              { dataDecls = rewrittenDataDecls <> newDataDecls
              , decls = newCtorDecls <> rewrittenDecls
              }
