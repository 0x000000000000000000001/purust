-- | Function, uncurried, and uncurried-effect application arms for expression emission.
module Purust.CodeGen.Expr.Apps
  ( emitAppArm
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.Analysis.ReturnCells (reuseNestedConstructor)
import Purust.Analysis.OwnedFields (projectionChain)
import Purust.Analysis.ChildUpdates (childUpdate)
import Purust.Opt.StateIdentityOps as StateIdentityOps
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.CodeGen.Types (ArrayIntrinsic(..), ArrayMonadKind(..), ExprCtx, STArrElemKind(..), UnboxedRetKind(..))
import Purust.CodeGen.TypeRepr (arrayIntrinsicCallWithArities, boxUnbox, boxUnboxedRet, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, extractDirectAbsParams, extractFinalRetType, freeVariables, getTyPrefix, localVarName, recordFieldIdent, sanitizeIdent, stArrElemRustType, stArrElemType, stArrStoreVal, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (alwaysDiverges, boxedTyForUnboxed, hasTailSelfCall, inferTypeExpr, isClassDictType, isPureClosedExpr, matchBalancedSlabCall, shadowReuseVars, unboxRet)
import Purust.CodeGen.Ir.Analysis (activeInt32Vars, argLoopContext, bindOwnedFields, continuesLoop, copyScalarType, directNowEffectCall, evalEffectCode, extractTailRecCallback, inlineLocalNonEscapingEffectLets, matchFusedOptCall, ownedFieldsPattern, tailRecEffectCall)
import Purust.CodeGen.Ir.Simplify (betaReduceApp, expandLocalFnCaptures, inlineEffectLoopCall, inlineRefModifyCall, rewriteLazyDictApp, rewriteLazyForceApp)
import Purust.CodeGen.Array.Analysis (executesInEffectBlockWith)
import Purust.CodeGen.Loop.Analysis (ownedFieldSources, rewriteOwnedFields, tailRecPureCall, convertUnboxedRet)
import Purust.CodeGen.Expr.AbsEmit (emitInt32Expr)
import Purust.CodeGen.Expr.PrimEmit (emitBoxedFusedOptCall, emitForeignObjectIntrinsicCall, emitInlineOrdImplCall, emitRecordIntrinsicCall, emitStringIntrinsicCall, emitUnboxedFusedOptCall)
import Purust.CodeGen.Effect.ExceptionEmit (emitInlineCatchException)
import Purust.CodeGen.List.Emit (emitListIntrinsicCall, emitStackListUpdate, emitTwoListQueueUpdate)
import Purust.CodeGen.Map.Emit (emitMapIntrinsicCall, emitMapIntrinsicUnboxed)
import Purust.CodeGen.Map.BatchEmit (emitLinearMapUpdate)
import Purust.CodeGen.Array.AutoGpuHist (tryEmitSTHistogram)
import Purust.CodeGen.Array.Emit (emitArrayIntrinsic, emitPartialArrayIntrinsic)
import Purust.CodeGen.Array.EmitConstTraverse (emitConstArrayTraverse)
import Purust.CodeGen.Effect.Emit (emitInlineRefModify, emitInlineEffectLoop, emitTailRecPure, emitTailRecEffect, emitDirectStateIdTraverse, emitSTArrPokeExpr, emitValRefApp, tryEmitSTWorkerCall)
import Purust.CodeGen.Expr.AppBorrowArgs (emitBorrowedAdtArgWith, emitBorrowedRefValArg)
import Purust.CodeGen.Expr.AppEmit (genApp)

emitAppArm :: ExprCtx -> NeutralExpr -> NonEmptyArray.NonEmptyArray NeutralExpr -> String
emitAppArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } fn args =
    let appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
        candidates =
          if reuseContext.devMode then []
          else
            let rawCands = ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.stackListParams, Map.keys reuseContext.unboxedVars, Map.keys reuseContext.borrowedTupleVars ]) (Array.concatMap projectionChain (NonEmptyArray.toArray args))
            in case reuseContext.activeArena of
              Just ar -> Array.filter (\f -> f.nativeType /= "crate::" <> ar.adt.rustEnumName) rawCands
              Nothing -> rawCands
        transfer fields = do
          rewritten <- rewriteOwnedFields valueEnums currentMod aritiesMap globalClassFields bound fields expr
          -- Calls move whole nodes when every non-Copy field is used. Unused
          -- Copy scalar fields (tags, ints, etc.) cost nothing on the shared path.
          let rewrittenFvs = freeVariables rewritten
          if Array.any (\name -> Set.member name rewrittenFvs) fields.names
            && Array.all (\(Tuple name ty) -> Set.member name rewrittenFvs || copyScalarType valueEnums currentMod ty) (Array.zip fields.names fields.types)
            then Just { fields, rewritten } else Nothing
    in case Array.head (Array.mapMaybe transfer candidates) of
      Just { fields, rewritten } ->
        let movedBound = bindOwnedFields fields bound
            rcellVar = "__purust_rcell_" <> fields.source
            rcellBound = case Map.lookup fields.source bound of
              Just srcTy -> Map.insert rcellVar srcTy movedBound
              Nothing -> movedBound
            emitRewritten _ = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields movedBound alive inEffectBlock rewritten
            fallbackWithCode cellName rwCode = "{ let " <> ownedFieldsPattern fields <> " = std::rc::Rc::unwrap_or_clone(" <> cellName <> ") else { unreachable!() }; " <> rwCode <> " }"
            fallbackFor cellName = fallbackWithCode cellName (emitRewritten unit)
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
                      cell = NeutralExpr (Local (Just (Ident rcellVar)) (Level (-1)))
                  in Just (genApp emitExpr false renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields rcellBound alive appTy worker (Array.snoc movedArgs cell))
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
            mkChildPlan _ = do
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
                      code = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing
                        aritiesMap globalClassFields bound (Set.insert fields.source alive) false test
                  pure (if condition.matches then "(" <> code <> ")" else "!(" <> code <> ")")) branch.guards
                pure { update, guards }) cases)
            mkPostChildPlan _ = do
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
            reuseCallWith fbRcell call = "{ let mut " <> rcellVar <> " = " <> fields.source <> "; " <>
              "let _taken = std::rc::Rc::get_mut(&mut " <> rcellVar <> ").and_then(|node| node.__purust_take()); " <>
              "match _taken { std::option::Option::Some(" <> ownedFieldsPattern fields <> ") => " <> call <> ", " <>
              "std::option::Option::None => " <> fbRcell <> ", _ => unreachable!() } }"
            reuseCall call = reuseCallWith (fallbackFor rcellVar) call
            -- TCO self-call Perceus reuse: when a tail-recursive step destructures
            -- an owned `Rc<Adt>` and constructs a single same-ADT `CtorSaturated`
            -- as one of the next loop arguments (e.g. `go (Cons h acc) t`), reuse
            -- the unique `Rc<Adt>` allocation in place instead of `unwrap_or_clone`
            -- followed by `Rc::new`.
            hasSpecialTcoParam = isJust reuseContext.activeScopedEnv || isJust reuseContext.activeArena || not (Map.isEmpty reuseContext.unboxedRecStateVars) || not (Map.isEmpty reuseContext.worklistTupleParams) || not (Map.isEmpty reuseContext.snocVecParams) || not (Map.isEmpty reuseContext.snocStrParams) || not (Set.isEmpty reuseContext.stackStrAccParams) || not (Set.isEmpty reuseContext.borrowedStrVars) || not (Set.isEmpty reuseContext.borrowedAdtVars) || not (Set.isEmpty reuseContext.borrowedRcAdtVars)
            mkTcoReuseCode _ = if hasSpecialTcoParam then Nothing else case mbLoop, rewritten of
              Just loop@{ tco: true }, NeutralExpr (App rFn rArgsNea)
                | not (Set.member fields.source (freeVariables rewritten))
                , Just rFnName <- case localVarName rFn of
                    Just n -> Just n
                    Nothing -> directCallName currentMod rFn
                , rFnName == loop.name
                , rArgs <- NonEmptyArray.toArray rArgsNea
                , Array.length rArgs == Array.length loop.params ->
                  let
                    expectedAdtRepr = "std::rc::Rc<" <> fields.nativeType <> ">"
                    isSameAdtCtor argExpr = case stripCodegenWrappers argExpr of
                      NeutralExpr (CtorSaturated _ _ _ _ ctorFields)
                        | not (Array.null ctorFields) ->
                            let ctorTy = inferTypeExpr currentMod aritiesMap globalClassFields movedBound argExpr
                            in codegenExprTypeWithValueEnums valueEnums currentMod false ctorTy == expectedAdtRepr
                      _ -> false
                    matchingIndices = Array.mapMaybe (\(Tuple idx a) -> if isSameAdtCtor a then Just idx else Nothing) (Array.mapWithIndex Tuple rArgs)
                  in case matchingIndices of
                    [ reuseIdx ] ->
                      let
                        argsFree = map freeVariables rArgs
                        isInvariantReuseArg i = i /= reuseIdx && case Array.index loop.params i, Array.index rArgs i of
                          Just pName, Just argExpr -> let sp = sanitizeIdent pName in sp /= "_" && not (Map.member sp reuseContext.linearLoopMaps) && not (Map.member sp reuseContext.stackListParams) && not (Map.member sp reuseContext.twoListQueues) && localVarName argExpr == Just sp
                          _, _ -> false
                        invariantReuseVars = Set.fromFoldable $ Array.mapMaybe (\i -> if isInvariantReuseArg i then map sanitizeIdent (Array.index loop.params i) else Nothing) (Array.range 0 (Array.length loop.params - 1))
                        tcoTemps = Array.mapWithIndex (\i argExpr ->
                          if isInvariantReuseArg i then ""
                          else
                            let
                              subsequent = Array.drop (i + 1) argsFree
                              aliveForArg = Set.union invariantReuseVars (Set.union alive (Array.foldl Set.union Set.empty subsequent))
                              paramNameMb = Array.index loop.params i
                              argTy = inferTypeExpr currentMod aritiesMap globalClassFields movedBound argExpr
                              paramTy = case paramNameMb of
                                Just nm -> fromMaybe argTy (Map.lookup (sanitizeIdent nm) movedBound)
                                Nothing -> argTy
                              isInt32Param = case paramNameMb of
                                Just nm -> Set.member (sanitizeIdent nm) (activeInt32Vars reuseContext mbLoop) && unwrapType paramTy == Int
                                Nothing -> false
                              linearMapMb = paramNameMb >>= \nm -> Map.lookup (sanitizeIdent nm) reuseContext.linearLoopMaps
                              stackListMb = paramNameMb >>= \nm -> Map.lookup (sanitizeIdent nm) reuseContext.stackListParams
                              twoListQueueMb = paramNameMb >>= \nm -> Map.lookup (sanitizeIdent nm) reuseContext.twoListQueues
                          in case linearMapMb, stackListMb, twoListQueueMb of
                            Just lm, _, _ ->
                              case emitLinearMapUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg lm ("tcor_" <> show i) argExpr of
                                Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                                Nothing -> ""
                            _, Just sl, _ ->
                              case emitStackListUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg sl ("tcor_" <> show i) argExpr of
                                Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                                Nothing -> ""
                            _, _, Just ql ->
                              case emitTwoListQueueUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg ql ("tcor_" <> show i) argExpr of
                                Just upd -> if upd.prep == "" then "" else "        " <> upd.prep <> "\n"
                                Nothing -> ""
                            _, _, _ -> if i == reuseIdx then
                               case stripCodegenWrappers argExpr of
                                 NeutralExpr (CtorSaturated q _ _ ctorIdent ctorFields) ->
                                   let
                                     rustCtor = fields.nativeType <> "::" <> sanitizeIdent (unwrap ctorIdent)
                                     ctorFullName = getTyPrefix currentMod q <> sanitizeIdent (unwrap ctorIdent)
                                     ctorArgTys = case Map.lookup ctorFullName aritiesMap of
                                       Just ty -> extractAllArgTypes ty
                                       Nothing -> []
                                     fieldExprs = map (\(Tuple _ v) -> v) ctorFields
                                     fieldFrees = map freeVariables fieldExprs
                                     fieldCodes = Array.mapWithIndex (\fi fExpr ->
                                       let subF = Array.drop (fi + 1) fieldFrees
                                           fAlive = Set.union aliveForArg (Array.foldl Set.union Set.empty subF)
                                           fRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound fAlive false fExpr
                                           fTy = inferTypeExpr currentMod aritiesMap globalClassFields movedBound fExpr
                                           expFTy = fromMaybe Any (Array.index ctorArgTys fi)
                                       in boxUnbox renames valueEnums globalClassFields currentMod expFTy fTy fRaw
                                     ) fieldExprs
                                   in "        let _tco_temp_" <> show i <> " = { let _rebuilt = " <> rustCtor <> "(" <> String.joinWith ", " fieldCodes <> "); std::mem::forget(std::mem::replace(std::rc::Rc::get_mut(&mut __purust_tco_cell).unwrap(), _rebuilt)); __purust_tco_cell };\n"
                                 _ -> ""
                             else case paramNameMb >>= \nm -> Map.lookup (sanitizeIdent nm) reuseContext.unboxedVars of
                               Just targetUk ->
                                 case localVarName argExpr >>= \aNm -> Map.lookup aNm reuseContext.unboxedVars <#> Tuple aNm of
                                   Just (Tuple aNm srcUk) ->
                                     let rawA = if Set.member aNm aliveForArg then aNm <> ".clone()" else aNm
                                         convA = if srcUk == targetUk then rawA else convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod srcUk targetUk rawA
                                     in "        let _tco_temp_" <> show i <> " = " <> convA <> ";\n"
                                   Nothing ->
                                     let uCode = emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just targetUk }) (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg false argExpr
                                     in "        let _tco_temp_" <> show i <> " = " <> uCode <> ";\n"
                               Nothing -> if isInt32Param then
                                 let i32Code = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields movedBound aliveForArg argExpr
                                 in "        let _tco_temp_" <> show i <> ": i32 = " <> i32Code <> ";\n"
                               else
                                 let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg false argExpr
                                     converted = boxUnbox renames valueEnums globalClassFields currentMod paramTy argTy aRaw
                                 in "        let _tco_temp_" <> show i <> " = " <> converted <> ";\n"
                        ) rArgs
                        assignsCode = Array.mapWithIndex (\i pName ->
                          if isInvariantReuseArg i then ""
                          else case Map.lookup (sanitizeIdent pName) reuseContext.linearLoopMaps, Map.lookup (sanitizeIdent pName) reuseContext.stackListParams, Map.lookup (sanitizeIdent pName) reuseContext.twoListQueues, Array.index rArgs i of
                            Just lm, _, _, Just argExpr ->
                              let subsequent = Array.drop (i + 1) argsFree
                                  aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                              in case emitLinearMapUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg lm ("tcor_" <> show i) argExpr of
                                Just upd -> if upd.apply == "" then "" else "        " <> upd.apply <> "\n"
                                Nothing -> ""
                            _, Just sl, _, Just argExpr ->
                              let subsequent = Array.drop (i + 1) argsFree
                                  aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                              in case emitStackListUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg sl ("tcor_" <> show i) argExpr of
                                Just upd -> if upd.apply == "" then "" else "        " <> upd.apply <> "\n"
                                Nothing -> ""
                            _, _, Just ql, Just argExpr ->
                              let subsequent = Array.drop (i + 1) argsFree
                                  aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                              in case emitTwoListQueueUpdate emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg ql ("tcor_" <> show i) argExpr of
                                Just upd -> if upd.apply == "" then "" else "        " <> upd.apply <> "\n"
                                Nothing -> ""
                            _, _, _, _ -> "        " <> sanitizeIdent pName <> " = _tco_temp_" <> show i <> ";\n"
                        ) loop.params
                        contStmt = case reuseContext.altFailJoin of
                          Just aj -> "continue " <> aj.loopLabel <> ";"
                          Nothing -> case reuseContext.tcoLoopLabel of
                            Just lbl -> "continue " <> lbl <> ";"
                            Nothing -> "continue;"
                        tcoBody = "{\n" <> String.joinWith "" tcoTemps <> String.joinWith "" assignsCode <> "        " <> contStmt <> "\n    }"
                        fallbackCell = "{ let " <> ownedFieldsPattern fields <> " = std::rc::Rc::unwrap_or_clone(__purust_tco_cell) else { unreachable!() }; " <>
                          emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields movedBound alive inEffectBlock rewritten <> " }"
                      in Just ("{ let mut __purust_tco_cell = " <> fields.source <> "; let _taken = std::rc::Rc::get_mut(&mut __purust_tco_cell).and_then(|node| node.__purust_take()); match _taken { std::option::Option::Some(" <> ownedFieldsPattern fields <> ") => " <> tcoBody <> ", std::option::Option::None => " <> fallbackCell <> ", _ => unreachable!() } }")
                    _ -> Nothing
              _, _ -> Nothing
        in case workerCall of
          Nothing -> case mkTcoReuseCode unit of
            Just tc -> tc
            Nothing ->
              let appHelperFor qualified@(Qualified _ (Ident ctor)) (ProperName typeName) = do
                    helper <- Map.lookup (getTyPrefix currentMod qualified <> ctor) reuseContext.constructors
                    if helper.typeName == typeName then Just { name: helper.name, resultType: helper.resultType } else Nothing
                  appIsBuilder qualified = Array.any (\helper -> helper.name == qualified) (Array.fromFoldable (Map.values reuseContext.constructors))
                  nestedBuilderReuse =
                    if hasTailSelfCall currentMod mbLoop expr then Nothing
                    else do
                      reused <- reuseNestedConstructor typeRepresentation appHelperFor appIsBuilder ("std::rc::Rc<" <> fields.nativeType <> ">") rcellVar rewritten
                      pure (reuseCall (emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields rcellBound alive inEffectBlock reused))
              in case nestedBuilderReuse of
                   Just nb -> nb
                   Nothing -> fallbackFor fields.source
          Just call ->
            let fbRcell = fallbackFor rcellVar
                mkPostNormal _ = case mkPostChildPlan unit of
                  Nothing -> reuseCallWith fbRcell call
                  Just post ->
                    let replacement = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing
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
                          Just name -> " else if " <> name <> "(_purust_post_slot) { " <> rcellVar <> " }"
                          Nothing -> ""
                    in "{ /* purust child call: post-call fields */ let mut " <> rcellVar <> " = " <> fields.source <> "; " <>
                      "if let std::option::Option::Some(_purust_post_slot) = std::rc::Rc::get_mut(&mut " <> rcellVar <> ") { " <>
                      "let " <> pattern <> " = _purust_post_slot else { unreachable!() }; " <> copiedScalars <> " " <>
                      "let mut " <> childName <> " = std::mem::replace(" <> reference post.update.index <> ", (*" <> reference post.update.sibling <> ").clone()); " <>
                      "let _purust_post_child = " <> replacement <> "; *" <> reference post.update.index <> " = _purust_post_child; " <>
                      "if " <> predicate <> " { " <> rcellVar <> " }" <> permutation <> " else { " <>
                      "let std::option::Option::Some(" <> ownedFieldsPattern fields <> ") = _purust_post_slot.__purust_take() else { unreachable!() }; " <>
                      post.afterCall <> " } } else " <> fbRcell <> " }"
            in case mkChildPlan unit of
              Nothing -> mkPostNormal unit
              Just { update, guards } ->
                let replacement = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing
                      aritiesMap globalClassFields movedBound alive false update.replacement
                    reference i = "_purust_child_field_" <> show i
                    references = Array.mapWithIndex (\i _ -> reference i) fields.names
                    pattern = fields.constructor <> "(" <> String.joinWith ", " references <> ")"
                    copiedScalars = String.joinWith " " (Array.mapMaybe (\(Tuple i ty) ->
                      if copyScalarType valueEnums currentMod ty then
                        map (\name -> "let mut " <> name <> " = (*" <> reference i <> ").clone();") (Array.index fields.names i)
                      else Nothing) (Array.mapWithIndex Tuple fields.types))
                    childName = fromMaybe "_purust_owned_child" (Array.index fields.names update.index)
                    fast = "{ /* purust child call: retained fields */ let mut " <> rcellVar <> " = " <> fields.source <> "; " <>
                      "if let std::option::Option::Some(_purust_child_slot) = std::rc::Rc::get_mut(&mut " <> rcellVar <> ") { " <>
                      "let " <> pattern <> " = _purust_child_slot else { unreachable!() }; " <> copiedScalars <> " " <>
                      "let mut " <> childName <> " = std::mem::replace(" <> reference update.index <> ", (*" <> reference update.sibling <> ").clone()); " <>
                      "let _purust_new_child = " <> replacement <> "; *" <> reference update.index <> " = _purust_new_child; " <>
                      rcellVar <> " } else " <> fbRcell <> " }"
                in if Array.null guards then fast else
                  "if " <> String.joinWith " && " guards <> " { " <> fast <> " } else { " <> mkPostNormal unit <> " }"
      Nothing ->
        let argsArr = NonEmptyArray.toArray args
            mbDirectFn = directCallName currentMod fn
            isDirectOrDictFn = isJust mbDirectFn || case stripCodegenWrappers fn of
              NeutralExpr (Accessor _ (GetProp _)) -> true
              _ -> false
            isDev = reuseContext.devMode
            wrapUnboxedApp code = case reuseContext.targetUnboxedRet of
              Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) appTy code)
              Nothing -> code
        in case (if isDirectOrDictFn then tailRecEffectCall currentMod fn argsArr else Nothing) of
          Just trCall -> wrapUnboxedApp (emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive inEffectBlock trCall.callback trCall.seed)
          Nothing -> case (if not isDev && isDirectOrDictFn then tailRecPureCall currentMod fn argsArr else Nothing) of
            Just trPure | isJust (extractTailRecCallback currentMod Map.empty aritiesMap globalClassFields bound trPure.callback) -> wrapUnboxedApp (emitTailRecPure emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive appTy trPure)
            _ -> case mbDirectFn, argsArr of
              Just "Control_Monad_ST_Internal_run", [ action ] | not isDev && executesInEffectBlockWith reuseContext currentMod action ->
                let optAction = inlineLocalNonEscapingEffectLets currentMod action
                in wrapUnboxedApp (boxUnbox renames valueEnums globalClassFields currentMod appTy Any (fromMaybe (emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive true optAction) (tryEmitSTHistogram emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive optAction)))
              Just "Foreign_Object_runST", [ action ] | not isDev && executesInEffectBlockWith reuseContext currentMod action ->
                case emitForeignObjectIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr of
                  Just foCode -> wrapUnboxedApp foCode
                  Nothing -> wrapUnboxedApp (boxUnbox renames valueEnums globalClassFields currentMod appTy (ADT "Object" [ "Foreign", "Object", "Object" ] []) ("(" <> emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive true action <> ").__purust_foreign_object_into()"))
              _, _ ->
                let
                  emitBalancedSlab _ =
                    if isDev || Array.null reuseContext.balancedSlabPairs || isNothing mbDirectFn then Nothing
                    else case matchBalancedSlabCall reuseContext.balancedSlabPairs currentMod fn argsArr of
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
                                    aCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound restAlive false aExpr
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
                  mbUnboxedTraverseTarget = case reuseContext.targetUnboxedRet of
                    Just (UnboxedTuple t0 t1) -> Just (Tuple t0 t1)
                    _ -> Nothing
                  emitStateIdTraverse _ = if isDev || Map.isEmpty reuseContext.localTraversables then Nothing else emitDirectStateIdTraverse emitExpr mbUnboxedTraverseTarget renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive appTy fn argsArr
                  emitArrWith ctx arrSpec = Just (emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity ctx mbLoop aritiesMap globalClassFields bound alive appTy arrSpec)
                  emitArrIntrinsic _ =
                    if not isDirectOrDictFn || (isDev && not inEffectBlock) then Nothing
                    else case arrayIntrinsicCallWithArities aritiesMap currentMod inEffectBlock fn argsArr of
                      Just arrSpec -> emitArrWith (boxCtx { targetArrayPush = reuseContext.targetArrayPush }) arrSpec
                      Nothing -> if isDev then Nothing else case emitPartialArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr of
                        Just code -> Just code
                        Nothing -> emitConstArrayTraverse emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetArrayPush = reuseContext.targetArrayPush }) mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
                  emitArrDirectUnboxed _ =
                    if isDev || isNothing reuseContext.targetUnboxedRet || not isDirectOrDictFn then Nothing
                    else
                      let uCtx = boxCtx { targetArrayPush = reuseContext.targetArrayPush, targetUnboxedRet = reuseContext.targetUnboxedRet }
                      in case arrayIntrinsicCallWithArities aritiesMap currentMod inEffectBlock fn argsArr, reuseContext.targetUnboxedRet of
                        Just s@(TraverseArray { kind: ArrayMonadMaybe }), Just (UnboxedMaybe Any) -> emitArrWith uCtx s
                        Just s@(TraverseArray { kind: ArrayMonadEither }), Just (UnboxedEither Any Any) -> emitArrWith uCtx s
                        Just s@(SnocArray { arr }), Just UnboxedStrArray | isJust (localVarName arr >>= \nm -> Map.lookup nm reuseContext.snocStrParams) -> emitArrWith uCtx s
                        _, _ -> Nothing
                  emitLoopIntCell _ =
                    if not inEffectBlock || isNothing mbDirectFn || (Map.isEmpty reuseContext.intRefVars && Map.isEmpty reuseContext.valRefVars && Map.isEmpty reuseContext.intSTArrVars) then Nothing
                    else case mbDirectFn, argsArr of
                      Just "Control_Monad_ST_Internal_read", [ refE ]
                        | Just nm <- localVarName refE
                        , Just h <- Map.lookup nm reuseContext.intRefVars
                        , h.isST ->
                            Just ("crate::mk_int(" <> h.valVar <> ")")
                      Just "Effect_Ref_read", [ refE ]
                        | Just nm <- localVarName refE
                        , Just h <- Map.lookup nm reuseContext.intRefVars
                        , not h.isST ->
                            Just ("crate::mk_int(" <> h.valVar <> ")")
                      Just "Control_Monad_ST_Internal_write", [ valE, refE ]
                        | Just nm <- localVarName refE
                        , Just h <- Map.lookup nm reuseContext.intRefVars
                        , h.isST ->
                            let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                                valInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
                                markWr = case h.trackWritten of
                                  Just wv -> wv <> " = true; "
                                  Nothing -> ""
                            in Just ("{ let __rw_v: i64 = " <> valInt <> "; " <> h.valVar <> " = __rw_v; " <> markWr <> "crate::mk_int(__rw_v) }")
                      Just "Effect_Ref_write", [ valE, refE ]
                        | Just nm <- localVarName refE
                        , Just h <- Map.lookup nm reuseContext.intRefVars
                        , not h.isST ->
                            let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                                valInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
                                markWr = case h.trackWritten of
                                  Just wv -> wv <> " = true; "
                                  Nothing -> ""
                            in Just ("{ let __rw_v: i64 = " <> valInt <> "; " <> h.valVar <> " = __rw_v; " <> markWr <> "crate::mk_int(__rw_v) }")
                      Just "Data_Array_ST_poke", [ idxE, valE, arrE ]
                        | Just nm <- localVarName arrE
                        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
                        , not stInfo.readOnly ->
                            Just (emitSTArrPokeExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive true stInfo nm idxE valE)
                      Just "Data_Array_ST_push", [ valE, arrE ]
                        | Just nm <- localVarName arrE
                        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
                        , not stInfo.readOnly ->
                            let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                                valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
                            in Just ("{ let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> stArrStoreVal stInfo.elemKind valConv <> "; " <> stInfo.vecVar <> ".push(__st_v); crate::mk_int(" <> stInfo.vecVar <> ".len() as i64) }")
                      Just "Data_Array_ST_length", [ arrE ]
                        | Just nm <- localVarName arrE
                        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars ->
                            Just ("crate::mk_int(" <> stInfo.vecVar <> ".len() as i64)")
                      Just fnNm, [ arrE ]
                        | (fnNm == "Data_Array_ST_unsafeFreeze" || fnNm == "Data_Array_ST_freeze")
                        , Just nm <- localVarName arrE
                        , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars ->
                            let hasLiveBorrow = Array.any (\(Tuple fzNm fzInfo) -> fzInfo.vecVar == stInfo.vecVar && Set.member fzNm alive) (Map.toUnfoldable reuseContext.borrowedFrozenSTArrs :: Array _)
                                canMove = not stInfo.readOnly && not (Set.member nm alive) && not hasLiveBorrow
                                vecExpr = if canMove then "std::mem::take(&mut *" <> stInfo.vecVar <> ")" else stInfo.vecVar <> ".clone()"
                            in Just $ case stInfo.elemKind of
                              STArrInt -> "crate::mk_int32_array(" <> vecExpr <> ")"
                              STArrNumber -> "crate::mk_number_array(" <> vecExpr <> ")"
                              STArrBool -> "crate::mk_array(" <> stInfo.vecVar <> ".iter().map(|&__b| crate::mk_bool(__b)).collect())"
                              STArrAdt _ _ _ ->
                                if canMove then "crate::mk_array(std::mem::take(&mut *" <> stInfo.vecVar <> ").into_iter().map(purust_core::Value::box_shared).collect())"
                                else "crate::mk_array(" <> stInfo.vecVar <> ".iter().map(|__x| purust_core::Value::box_shared(__x.clone())).collect())"
                              STArrBoxed -> "crate::mk_array(" <> vecExpr <> ")"
                      _, _ -> emitValRefApp emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive mbDirectFn argsArr
                  emitRefMod _ = if inEffectBlock && isJust mbDirectFn then map (\modSpec -> emitInlineRefModify emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedEffScalar = reuseContext.targetUnboxedEffScalar }) aritiesMap globalClassFields bound alive modSpec) (inlineRefModifyCall currentMod fn argsArr) else Nothing
                  isSelfTcoCall = case mbLoop of
                    Just { name: ln, params: lp, tco: true } ->
                      Array.length argsArr == Array.length lp
                        && (localVarName fn == Just ln || mbDirectFn == Just ln)
                    _ -> false
                  emitDirectEff _ =
                    if not inEffectBlock || isSelfTcoCall || Map.isEmpty reuseContext.directEffFns then Nothing
                    else do
                      nm <- mbDirectFn
                      effInfo <- Map.lookup nm reuseContext.directEffFns
                      if Array.length argsArr /= Array.length effInfo.argTypes then Nothing
                      else case Map.lookup nm reuseContext.stWorkerSpecs >>= \stSpec ->
                        tryEmitSTWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive stSpec [] effInfo.argTypes argsArr of
                        Just stRes -> Just stRes
                        Nothing ->
                          let argsFree = map freeVariables argsArr
                              mbIrefArg = do
                                irp <- effInfo.intRefParam
                                argE <- Array.index argsArr irp.paramIdx
                                argNm <- localVarName argE
                                rv <- Map.lookup argNm reuseContext.intRefVars
                                if rv.isST == irp.isST then Just { paramIdx: irp.paramIdx, valVar: rv.valVar } else Nothing
                              argCodes = Array.mapWithIndex (\i arg ->
                                case mbIrefArg of
                                  Just ia | i == ia.paramIdx -> "&mut " <> ia.valVar
                                  _ ->
                                    let subsequent = Array.drop (i + 1) argsFree
                                        aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                                        argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                                        argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                        expectedArgTy = fromMaybe Any (Array.index effInfo.argTypes i)
                                    in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                              ) argsArr
                              calleeEffName = case mbIrefArg of
                                Just _ -> effInfo.effName <> "_iref"
                                Nothing -> effInfo.effName
                          in Just { code: calleeEffName <> "(" <> String.joinWith ", " argCodes <> ")", alreadyUnboxed: false }
                  emitLocalDirectFn _ =
                    if isSelfTcoCall || Map.isEmpty reuseContext.localDirectFns then Nothing
                    else do
                      lNm <- localVarName fn
                      lInfo <- Map.lookup lNm reuseContext.localDirectFns
                      if Array.length argsArr < Array.length lInfo.paramTypes then
                        let arity = Array.length lInfo.paramTypes
                            passedCount = Array.length argsArr
                            missingCount = arity - passedCount
                        in if lInfo.isEffect || isJust lInfo.unboxedRet || not (Map.isEmpty lInfo.directRecParams) || not (Map.isEmpty lInfo.borrowedRcParams) || not (Set.isEmpty lInfo.borrowedRefParams) || not (Set.isEmpty lInfo.intSliceCaps) || not (Set.isEmpty lInfo.numSliceCaps) || not (Set.isEmpty lInfo.f32SliceCaps) || not (Set.isEmpty lInfo.boxedSliceCaps) || passedCount == 0 || missingCount > maxNativeFunctionArity then Nothing
                           else
                             let argsFree = map freeVariables argsArr
                                 argCodes = Array.mapWithIndex (\i arg ->
                                   let subsequent = Array.drop (i + 1) argsFree
                                       aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                                       argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                                       argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                       expectedArgTy = fromMaybe Any (Array.index lInfo.paramTypes i)
                                   in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                                 ) argsArr
                                 capBinds = Array.mapWithIndex (\i c ->
                                   "let mut __ldf_c_" <> show i <> " = " <>
                                   (if Set.member c (activeInt32Vars reuseContext mbLoop) then "(" <> c <> " as i64)"
                                    else if Set.member c reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> c <> ")"
                                    else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars then "(*" <> c <> ").clone()"
                                    else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> c <> ")"
                                    else c <> ".clone()") <> ";") lInfo.captures
                                 argBinds = Array.mapWithIndex (\i a -> "let mut __ldf_a_" <> show i <> " = " <> a <> ";") argCodes
                                 capPass = Array.mapWithIndex (\i c ->
                                   if Set.member c lInfo.borrowedStrCaps then "__ldf_c_" <> show i <> ".as_str()"
                                   else if Set.member c lInfo.borrowedRefCaps || Set.member c lInfo.borrowedRcCaps || Set.member c lInfo.borrowedFuncCaps then "&__ldf_c_" <> show i
                                   else "__ldf_c_" <> show i <> ".clone()"
                                 ) lInfo.captures
                                 passedPass = Array.mapWithIndex (\i _ -> "__ldf_a_" <> show i <> ".clone()") argCodes
                                 missingParamTys = Array.drop passedCount lInfo.paramTypes
                                 etaDecls = Array.mapWithIndex (\i ty -> "mut __ldf_e_" <> show i <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false ty) missingParamTys
                                 etaArgs = Array.mapWithIndex (\i _ -> "__ldf_e_" <> show i) missingParamTys
                                 retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true lInfo.retType
                                 closCode = "{\n    " <> String.joinWith "\n    " (capBinds <> argBinds) <>
                                   "\n    purust_core::Func" <> show missingCount <> "::Shared(std::rc::Rc::new(move |" <> String.joinWith ", " etaDecls <> "| -> " <> retTyStr <> " {\n        " <>
                                   lInfo.fnName <> "(" <> String.joinWith ", " (capPass <> passedPass <> etaArgs) <> ")\n    }))\n}"
                             in Just { code: boxUnbox renames valueEnums globalClassFields currentMod appTy (Func missingParamTys lInfo.retType) closCode, alreadyUnboxed: false }
                      else if Array.length argsArr /= Array.length lInfo.paramTypes then Nothing
                      else
                        let argsFree = map freeVariables argsArr
                            capExpr mbBorrowedRefs c =
                              if Set.member c lInfo.intSliceCaps then fromMaybe c (Map.lookup c reuseContext.intArraySliceVars)
                              else if Set.member c lInfo.numSliceCaps then fromMaybe c (Map.lookup c reuseContext.numArraySliceVars)
                              else if Set.member c lInfo.f32SliceCaps then fromMaybe c (Map.lookup c reuseContext.f32ArraySliceVars)
                              else if Set.member c lInfo.boxedSliceCaps then fromMaybe c (Map.lookup c reuseContext.boxedArraySliceVars)
                              else if isJust mbBorrowedRefs && fromMaybe false (map (Set.member c) mbBorrowedRefs) then if Set.member c reuseContext.borrowedRefValVars then c else "&" <> c
                              else if isNothing mbBorrowedRefs && Set.member c lInfo.borrowedRefCaps then if Set.member c reuseContext.borrowedRefValVars then c else "&" <> c
                              else if isNothing mbBorrowedRefs && Set.member c lInfo.borrowedRcCaps then if Set.member c reuseContext.borrowedRcAdtVars then c else "&" <> c
                              else if isNothing mbBorrowedRefs && Set.member c lInfo.borrowedFuncCaps then if Set.member c reuseContext.borrowedFuncVars then c else "&" <> c
                              else if Set.member c (activeInt32Vars reuseContext mbLoop) then "(" <> c <> " as i64)"
                              else if Set.member c lInfo.borrowedStrCaps then if Set.member c reuseContext.borrowedStrVars then c else c <> ".as_str()"
                              else if Set.member c reuseContext.borrowedStrVars then c
                              else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars then "(*" <> c <> ").clone()"
                              else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> c <> ")"
                              else c <> ".clone()"
                            capCodes = map (capExpr Nothing) lInfo.captures
                            mbStCall =
                              if lInfo.isEffect && inEffectBlock then
                                Map.lookup lNm reuseContext.stWorkerSpecs >>= \stSpec ->
                                  tryEmitSTWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive stSpec (map (capExpr (Just stSpec.borrowedRefCaps)) lInfo.captures) lInfo.paramTypes argsArr
                              else Nothing
                        in case mbStCall of
                          Just stRes -> Just stRes
                          Nothing ->
                            let lInfoCaps = Set.fromFoldable lInfo.captures
                                lBorrowEnv = { emitExpr, renames, valueEnums, modNameStr: currentMod, allZeroArity, reuseContext, argBaseCtx: boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive: Set.union alive lInfoCaps, calleeDefArgs: lInfo.paramTypes, argsArray: argsArr, argsFree, isTco: false }
                                argCodes = Array.mapWithIndex (\i arg ->
                                  let aliveForArg = Set.union (Set.union alive lInfoCaps) (Array.foldl Set.union Set.empty (Array.drop (i + 1) argsFree))
                                  in case Map.lookup i lInfo.directRecParams of
                                    Just rp -> case localVarName arg >>= flip Map.lookup reuseContext.directRecPtrVars of
                                      Just dr | dr.structName == rp.structName -> dr.ptrVar
                                      _ -> "&(" <> emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedClosedRecord rp.structName) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg <> ")"
                                    Nothing -> case Map.lookup i lInfo.borrowedRcParams of
                                      Just rcRepr ->
                                        emitBorrowedAdtArgWith lBorrowEnv true { paramIdx: i, adtRepr: rcRepr, innerAdt: SCU.dropRight 1 (SCU.drop 12 rcRepr), rcBorrow: true } arg aliveForArg
                                      Nothing ->
                                        if Set.member i lInfo.borrowedRefParams then
                                          emitBorrowedRefValArg lBorrowEnv arg aliveForArg
                                        else
                                          boxUnbox renames valueEnums globalClassFields currentMod (fromMaybe Any (Array.index lInfo.paramTypes i)) (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) (emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg)
                                ) argsArr
                                directCall = lInfo.fnName <> "(" <> String.joinWith ", " (capCodes <> argCodes) <> ")"
                            in if not lInfo.isEffect then
                                 case lInfo.unboxedRet, reuseContext.targetUnboxedRet of
                                   Just lk, Just tk ->
                                     Just { code: convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod lk tk directCall, alreadyUnboxed: true }
                                   Just lk, Nothing ->
                                     Just { code: boxUnbox renames valueEnums globalClassFields currentMod appTy lInfo.retType (boxUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod lk directCall), alreadyUnboxed: false }
                                   Nothing, _ ->
                                     Just { code: boxUnbox renames valueEnums globalClassFields currentMod appTy lInfo.retType directCall, alreadyUnboxed: false }
                               else if inEffectBlock then
                                 Just { code: directCall, alreadyUnboxed: false }
                               else
                                 let capBinds = Array.mapWithIndex (\i c ->
                                       "let mut __ldf_c_" <> show i <> " = " <>
                                       (if Set.member c (activeInt32Vars reuseContext mbLoop) then "(" <> c <> " as i64)"
                                        else if Set.member c reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> c <> ")"
                                        else if Set.member c reuseContext.borrowedRefValVars || Set.member c reuseContext.borrowedFuncVars then "(*" <> c <> ").clone()"
                                        else if Set.member c reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> c <> ")"
                                        else c <> ".clone()") <> ";") lInfo.captures
                                     argBinds = Array.mapWithIndex (\i a -> "let mut __ldf_a_" <> show i <> " = " <> a <> ";") argCodes
                                     thunkCallArgs =
                                       Array.mapWithIndex (\i c ->
                                         if Set.member c lInfo.borrowedStrCaps then "__ldf_c_" <> show i <> ".as_str()"
                                         else if Set.member c lInfo.borrowedRefCaps || Set.member c lInfo.borrowedRcCaps || Set.member c lInfo.borrowedFuncCaps then "&__ldf_c_" <> show i
                                         else "__ldf_c_" <> show i <> ".clone()"
                                       ) lInfo.captures
                                         <> Array.mapWithIndex (\i _ -> "__ldf_a_" <> show i <> ".clone()") argCodes
                                 in Just { code: "{\n    " <> String.joinWith "\n    " (capBinds <> argBinds) <>
                                          "\n    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n        _u.drop_fast();\n        " <>
                                          lInfo.fnName <> "(" <> String.joinWith ", " thunkCallArgs <> ")\n    })))\n}", alreadyUnboxed: false }
                  emitDirectNow _ = if inEffectBlock && isJust mbDirectFn then map (\nowFn ->
                    let argsFree = map freeVariables argsArr
                        lastIdx = Array.length argsArr - 1
                        argCodes = Array.mapWithIndex (\i arg ->
                          if nowFn.borrowLast && i == lastIdx then
                            case nowFn.hoistedCell of
                              Just cellVar -> "&" <> cellVar
                              Nothing -> case localVarName arg of
                                Just arrVar | codegenExprTypeWithValueEnums valueEnums currentMod false (inferTypeExpr currentMod aritiesMap globalClassFields bound arg) == "crate::UnknownType" ->
                                  "&" <> arrVar
                                _ ->
                                  let argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false arg
                                      argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                  in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any argTy argCode <> ")"
                          else
                            let subsequent = Array.drop (i + 1) argsFree
                                aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                                argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound aliveForArg false arg
                                argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                expectedArgTy = case nowFn.paramTypes of
                                  Just tys -> fromMaybe Any (Array.index tys i)
                                  Nothing -> Any
                            in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                        ) argsArr
                    in nowFn.target <> "(" <> String.joinWith ", " argCodes <> ")") (directNowEffectCall reuseContext.hoistedRefs currentMod fn argsArr) else Nothing
                  orElse :: forall a. Maybe a -> (Unit -> Maybe a) -> Maybe a
                  orElse Nothing f = f unit
                  orElse j _ = j
                  emitLazyOpt _ =
                    if isDev || inEffectBlock then Nothing
                    else case rewriteLazyForceApp currentMod aritiesMap globalClassFields bound expr `orElse` (\_ -> rewriteLazyDictApp currentMod aritiesMap globalClassFields bound expr) of
                      Just rewritten ->
                        let rewrittenCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock rewritten
                            rewrittenTy = inferTypeExpr currentMod aritiesMap globalClassFields bound rewritten
                        in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy rewrittenTy rewrittenCode)
                      Nothing -> case directCallName currentMod fn, argsArr of
                        Just "Data_Lazy_defer", [ fnArg ]
                          | Just (Tuple [ p0 ] body) <- extractDirectAbsParams 1 fnArg ->
                              let prefix = if currentMod == "Data_Lazy" then "crate::" else "Purs_Data_Lazy::"
                                  bodyFvs = freeVariables body
                                  capturedVars = expandLocalFnCaptures reuseContext.localDirectFns (Set.delete p0 bodyFvs)
                                  newBound = if p0 == "_" then bound else Map.insert (sanitizeIdent p0) Unit bound
                                  absReuse = (shadowReuseVars [ p0 ] reuseContext)
                                    { hoistedCtorFields = Map.empty, intArraySliceVars = Map.empty, int32SliceVars = Set.empty, numArraySliceVars = Map.empty, f32ArraySliceVars = Map.empty, boxedArraySliceVars = Map.empty, borrowedFrozenSTArrs = Map.empty, flatRecSliceVars = Map.empty, sliceOnlyIntVars = Set.empty, adtArraySliceVars = Map.empty, countedLoopBounds = Nothing, provenIntCtorVars = Map.empty, altFailJoin = Nothing, activeArena = Nothing
                                    , localArenaRecLoops = Map.empty, localInt32Vars = Set.empty, smallMulIntVars = Set.empty, smallMulMaybeIntVars = Set.empty, activeScopedEnv = Nothing, linearLoopMaps = Map.empty, borrowedRefValVars = Set.empty, borrowedRcAdtVars = Set.empty, borrowedFuncVars = Set.empty, borrowedStrVars = Set.empty, lazySelfVars = Map.empty }
                                  bodyRaw = emitExpr renames valueEnums currentMod allZeroArity absReuse Nothing aritiesMap globalClassFields newBound capturedVars false body
                                  bodyTy = inferTypeExpr currentMod aritiesMap globalClassFields newBound body
                                  boxedBody = boxUnbox renames valueEnums globalClassFields currentMod Any bodyTy bodyRaw
                                  pBind = if p0 /= "_" && Set.member p0 bodyFvs then "let mut " <> sanitizeIdent p0 <> ": () = (); " else ""
                                  mustCloneLazy = Set.unions [ alive, Map.keys reuseContext.intArraySliceVars, Map.keys reuseContext.numArraySliceVars, Map.keys reuseContext.f32ArraySliceVars, Map.keys reuseContext.boxedArraySliceVars, Map.keys reuseContext.linearLoopMaps, reuseContext.borrowedRefValVars, reuseContext.borrowedRcAdtVars, reuseContext.borrowedFuncVars, reuseContext.borrowedStrVars ]
                                  toCloneOutside = Array.filter (\v -> not (Map.member v aritiesMap) && not (Set.member v allZeroArity)) (Array.fromFoldable (Set.intersection capturedVars mustCloneLazy))
                                  outsideClones = String.joinWith "" (map (\v ->
                                    let sv = sanitizeIdent v
                                        rhs = if Set.member v reuseContext.borrowedRefValVars || Set.member v reuseContext.borrowedFuncVars then "(*" <> sv <> ").clone()"
                                              else if Set.member v reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> sv <> ")"
                                              else if Set.member v reuseContext.borrowedStrVars then "purust_core::PursString::from_str_slice(" <> sv <> ")"
                                              else sv <> ".clone()"
                                    in "let mut " <> sv <> " = " <> rhs <> "; ") toCloneOutside)
                                  callCode = prefix <> "Data_Lazy_defer_fn(move || -> crate::UnknownType { " <> pBind <> boxedBody <> " })"
                                  rawDefer = if Array.null toCloneOutside then callCode else "{ " <> outsideClones <> callCode <> " }"
                                  lazyAdt = ADT "Lazy" [ "Data", "Lazy", "Lazy" ] []
                              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy lazyAdt rawDefer)
                        Just "Data_Array_length", [ a0 ]
                          | Just aNm <- localVarName a0
                          , Just sv <- Array.head (Array.catMaybes [ Map.lookup aNm reuseContext.intArraySliceVars, Map.lookup aNm reuseContext.f32ArraySliceVars, Map.lookup aNm reuseContext.boxedArraySliceVars, map _.vecVar (Map.lookup aNm reuseContext.borrowedFrozenSTArrs), map _.sliceVar (Map.lookup aNm reuseContext.flatRecSliceVars), Map.lookup aNm reuseContext.numArraySliceVars ]) ->
                              Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Int ("(" <> sv <> ".len() as i64)"))
                        Just "Data_Lazy_force", [ lArg ]
                          | Just lNm <- localVarName lArg, Just lTy <- Map.lookup lNm bound
                          , lazyTyStr <- (if currentMod == "Data_Lazy" then "std::rc::Rc<crate::Lazy>" else "std::rc::Rc<Purs_Data_Lazy::Lazy>")
                          , codegenExprTypeWithValueEnums valueEnums currentMod false lTy == lazyTyStr ->
                              let prefix = if currentMod == "Data_Lazy" then "crate::" else "Purs_Data_Lazy::"
                                  forceCall = if not (Set.member lNm alive) && not (Set.member lNm reuseContext.borrowedAdtVars) && not (Set.member lNm reuseContext.borrowedRcAdtVars) then prefix <> "Data_Lazy_force(" <> lNm <> ")" else prefix <> "Data_Lazy_force_ref(" <> lNm <> ".as_ref())"
                              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any forceCall)
                        Just "Data_Lazy_force", [ lArg ]
                          | NeutralExpr (Accessor base (GetProp prop)) <- stripCodegenWrappers lArg, Just baseNm <- localVarName base ->
                              let prefix = if currentMod == "Data_Lazy" then "crate::" else "Purs_Data_Lazy::"
                                  forceCall = prefix <> "Data_Lazy_force_ref((&*(" <> baseNm <> ").__purust_borrow_" <> recordFieldIdent renames prop <> "()).unwrap_class::<" <> prefix <> "Lazy>())"
                              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any forceCall)
                        _, _ -> Nothing
                  emitCoerceErase _ =
                    if isDev || inEffectBlock then Nothing
                    else case mbDirectFn of
                      Just "Safe_Coerce_coerce" -> case argsArr of
                        [ _, xArg ] ->
                          let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive false xArg
                              xTy = inferTypeExpr currentMod aritiesMap globalClassFields bound xArg
                          in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy xTy raw)
                        _ | Just xArg <- Array.index argsArr 1
                          , Just restNe <- NonEmptyArray.fromArray (Array.drop 2 argsArr) ->
                            let rewritten = NeutralExpr (App xArg restNe)
                                raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive false rewritten
                                rTy = inferTypeExpr currentMod aritiesMap globalClassFields bound rewritten
                            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy rTy raw)
                        _ -> Nothing
                      _ -> Nothing
                  boxedSpec :: Maybe String -> Maybe { code :: String, alreadyUnboxed :: Boolean }
                  boxedSpec = map (\code -> { code, alreadyUnboxed: false })
                  specialized _ =
                    boxedSpec (if isDev || isNothing mbDirectFn then Nothing else emitInlineOrdImplCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr)
                      `orElse` (\_ -> boxedSpec (emitCoerceErase unit))
                      `orElse` (\_ -> boxedSpec (emitLazyOpt unit))
                      `orElse` (\_ -> boxedSpec (emitBalancedSlab unit))
                      `orElse` (\_ -> boxedSpec (if isDev || isNothing mbDirectFn then Nothing else map (\s -> boxUnbox renames valueEnums globalClassFields currentMod appTy s.retType s.helper) (StateIdentityOps.matchStateIdentityCall currentMod aritiesMap globalClassFields fn argsArr)))
                      `orElse` (\_ -> boxedSpec (if isJust reuseContext.targetArrayPush || (isDev && Map.isEmpty boxCtx.linearLoopMaps && Map.isEmpty boxCtx.flatMapVars && isNothing boxCtx.activeScopedEnv) || not isDirectOrDictFn then Nothing else emitMapIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr))
                      `orElse` (\_ -> boxedSpec (if isDev || not isDirectOrDictFn then Nothing else emitListIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr))
                      `orElse` (\_ -> boxedSpec (emitArrIntrinsic unit))
                      `orElse` (\_ -> if isJust mbUnboxedTraverseTarget then Nothing else boxedSpec (emitStateIdTraverse unit))
                      `orElse` (\_ -> boxedSpec (if isDev || isNothing mbDirectFn then Nothing else emitForeignObjectIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr))
                      `orElse` (\_ -> boxedSpec (if isDev || not isDirectOrDictFn then Nothing else emitRecordIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr))
                      `orElse` (\_ -> boxedSpec (if isDev || isNothing mbDirectFn then Nothing else emitStringIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity (if reuseContext.targetCowStr then boxCtx { targetCowStr = true } else boxCtx) mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr))
                      `orElse` (\_ -> boxedSpec (if isDev || isNothing mbDirectFn || not (Map.member "Data_Maybe_Just" aritiesMap) then Nothing else map (emitBoxedFusedOptCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy) (matchFusedOptCall currentMod (NeutralExpr (App fn args)))))
                      `orElse` (\_ -> boxedSpec (if inEffectBlock && isJust mbDirectFn then map (emitInlineEffectLoop emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive) (inlineEffectLoopCall currentMod fn argsArr) else Nothing))
                      `orElse` (\_ -> boxedSpec (if inEffectBlock && isJust mbDirectFn then emitInlineCatchException emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive fn argsArr else Nothing))
                      `orElse` (\_ -> boxedSpec (emitLoopIntCell unit))
                      `orElse` (\_ -> boxedSpec (emitRefMod unit))
                      `orElse` (\_ -> boxedSpec (emitDirectNow unit))
                      `orElse` emitDirectEff
                      `orElse` emitLocalDirectFn
                  directUnboxedMap _ =
                    if isDev || isJust reuseContext.targetArrayPush || not isDirectOrDictFn then Nothing
                    else reuseContext.targetUnboxedRet >>= \uk ->
                      emitMapIntrinsicUnboxed emitExpr uk renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
                  directUnboxedOpt _ = if isDev || not (Map.member "Data_Maybe_Just" aritiesMap) then Nothing else do
                    uk <- reuseContext.targetUnboxedRet
                    optCall <- matchFusedOptCall currentMod (NeutralExpr (App fn args))
                    emitUnboxedFusedOptCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive uk optCall
                  directUnboxedEarly _ = (if isJust mbUnboxedTraverseTarget then emitStateIdTraverse unit else Nothing) `orElse` directUnboxedMap `orElse` emitArrDirectUnboxed `orElse` directUnboxedOpt
                in case directUnboxedEarly unit of
                  Just uCode -> uCode
                  Nothing -> case specialized unit of
                    Just { code, alreadyUnboxed } ->
                      if alreadyUnboxed then code
                      else case reuseContext.targetUnboxedRet of
                        Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) appTy code)
                        Nothing -> code
                    Nothing -> case betaReduceApp currentMod reuseContext mbLoop aritiesMap globalClassFields bound fn argsArr of
                      Just reduced ->
                        if inEffectBlock then
                          if executesInEffectBlockWith reuseContext currentMod reduced then
                            emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive true reduced
                          else
                            let rawCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive false reduced
                            in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound reduced) rawCode)
                        else if continuesLoop currentMod mbLoop reduced || alwaysDiverges reduced || isJust reuseContext.targetUnboxedRet then
                          emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock reduced
                        else if unwrapType appTy /= Any then
                          emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock (NeutralExpr (Typed appTy reduced))
                        else
                          let rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock reduced
                          in boxUnbox renames valueEnums globalClassFields currentMod Any (inferTypeExpr currentMod aritiesMap globalClassFields bound reduced) rawCode
                      Nothing ->
                        let dictTyStr = if isDev then "" else codegenExprTypeWithValueEnums valueEnums currentMod true appTy
                        in if not isDev && not (Map.isEmpty bound) && not inEffectBlock && isNothing reuseContext.targetUnboxedRet && SCU.take 12 dictTyStr == "std::rc::Rc<" && isClassDictType globalClassFields appTy && isJust mbDirectFn && isPureClosedExpr aritiesMap allZeroArity bound expr then
                             let innerDict = genApp emitExpr false renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields Map.empty Set.empty appTy fn argsArr
                             in "{ std::thread_local! { static __PURUST_DICT: std::cell::OnceCell<" <> dictTyStr <> "> = const { std::cell::OnceCell::new() }; } __PURUST_DICT.with(|slot| slot.get_or_init(|| { " <> innerDict <> " }).clone()) }"
                           else genApp emitExpr false renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr

