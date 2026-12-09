-- | Function, uncurried, and uncurried-effect application arms for expression emission.
module Purust.CodeGen.Expr.Apps
  ( emitAppArm
  , emitUncurriedAppArm
  , emitUncurriedEffectAppArm
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..), BackendOperator(..), BackendOperator1(..), Level(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.ReturnCells (reuseNestedConstructor)
import Purust.OwnedFields (projectionChain)
import Purust.ChildUpdates (childUpdate)
import Purust.StateIdentityOps as StateIdentityOps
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
import Purust.CodeGen.Types (UnboxedRetKind(..), STArrElemKind(..), FusedOptCall(..), ExprCtx)
import Purust.CodeGen.TypeRepr (stArrElemType, stArrElemRustType, stArrStoreVal, stArrBoxElem, stArrGetOpt, unwrapType, codegenExprTypeWithValueEnums, boxUnbox, extractAllArgTypes, extractFinalRetType, getTyPrefix, stripCodegenWrappers, directCallName, arrayIntrinsicCall, localVarName, freeVariables, sanitizeIdent)
import Purust.CodeGen.IrCore (alwaysDiverges, hasTailSelfCall, extractPeekImplCall, extractPopImplCall, isClassDictType, isPureClosedExpr, matchBalancedSlabCall, inferTypeExpr, boxedTyForUnboxed, unboxRet)
import Purust.CodeGen.IrAnalysis (continuesLoop, loopInt32Vars, argLoopContext, bindOwnedFields, ownedFieldsPattern, copyScalarType, directNowEffectCall, directUncurriedEffectCall, evalEffectCode, tailRecEffectCall, extractTailRecCallback, matchFusedOptCall)
import Purust.CodeGen.IrSimplify (inlineEffectLoopCall, inlineRefModifyCall, rewriteLazyDictApp, rewriteLazyForceApp)
import Purust.CodeGen.ArrayAnalysis (executesInEffectBlockWith)
import Purust.CodeGen.LoopAnalysis (ownedFieldSources, rewriteOwnedFields, tailRecPureCall, convertUnboxedRet)
import Purust.CodeGen.AbsEmit (emitInt32Expr)
import Purust.CodeGen.PrimEmit (emitInlineCatchException, emitForeignObjectIntrinsicCall, emitRecordIntrinsicCall, emitInlineOrdImplCall, emitFusedOptExpr, emitStringIntrinsicCall)
import Purust.CodeGen.ListEmit (emitListIntrinsicCall, emitStackListUpdate, emitTwoListQueueUpdate)
import Purust.CodeGen.MapEmit (emitMapIntrinsicCall, emitLinearMapUpdate)
import Purust.CodeGen.ArrayEmit (emitArrayIntrinsic)
import Purust.CodeGen.EffectEmit (emitInlineRefModify, emitInlineEffectLoop, emitTailRecPure, emitTailRecEffect, emitDirectStateIdTraverse, emitSTArrPokeExpr, tryEmitSTWorkerCall)
import Purust.CodeGen.AppEmit (genApp)

emitAppArm :: ExprCtx -> NeutralExpr -> NonEmptyArray.NonEmptyArray NeutralExpr -> String
emitAppArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } fn args =
    let appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
        candidates = ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.stackListParams, Map.keys reuseContext.unboxedVars ]) (Array.concatMap projectionChain (NonEmptyArray.toArray args))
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
            fallbackFor cellName = "{ let " <> ownedFieldsPattern fields <> " = std::rc::Rc::unwrap_or_clone(" <> cellName <> ") else { unreachable!() }; " <>
              emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields movedBound alive inEffectBlock rewritten <> " }"
            fallback = fallbackFor fields.source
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
                      code = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing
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
            reuseCall call = "{ let mut " <> rcellVar <> " = " <> fields.source <> "; " <>
              "let _taken = std::rc::Rc::get_mut(&mut " <> rcellVar <> ").and_then(|node| node.__purust_take()); " <>
              "match _taken { std::option::Option::Some(" <> ownedFieldsPattern fields <> ") => " <> call <> ", " <>
              "std::option::Option::None => " <> fallbackFor rcellVar <> ", _ => unreachable!() } }"
            -- TCO self-call Perceus reuse: when a tail-recursive step destructures
            -- an owned `Rc<Adt>` and constructs a single same-ADT `CtorSaturated`
            -- as one of the next loop arguments (e.g. `go (Cons h acc) t`), reuse
            -- the unique `Rc<Adt>` allocation in place instead of `unwrap_or_clone`
            -- followed by `Rc::new`.
            tcoReuseCode = case mbLoop, rewritten of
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
                        tcoTemps = Array.mapWithIndex (\i argExpr ->
                          let subsequent = Array.drop (i + 1) argsFree
                              aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                              paramNameMb = Array.index loop.params i
                              argTy = inferTypeExpr currentMod aritiesMap globalClassFields movedBound argExpr
                              paramTy = case paramNameMb of
                                Just nm -> fromMaybe argTy (Map.lookup (sanitizeIdent nm) movedBound)
                                Nothing -> argTy
                              isInt32Param = case paramNameMb of
                                Just nm -> Set.member (sanitizeIdent nm) (loopInt32Vars mbLoop) && unwrapType paramTy == Int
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
                                   in "        let _tco_temp_" <> show i <> " = { let _rebuilt = " <> rustCtor <> "(" <> String.joinWith ", " fieldCodes <> "); *std::rc::Rc::get_mut(&mut __purust_tco_cell).unwrap() = _rebuilt; __purust_tco_cell };\n"
                                 _ -> ""
                             else if isInt32Param then
                               let i32Code = emitInt32Expr emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields movedBound aliveForArg argExpr
                               in "        let _tco_temp_" <> show i <> ": i32 = " <> i32Code <> ";\n"
                             else
                               let aRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields movedBound aliveForArg false argExpr
                                   converted = boxUnbox renames valueEnums globalClassFields currentMod paramTy argTy aRaw
                               in "        let _tco_temp_" <> show i <> " = " <> converted <> ";\n"
                        ) rArgs
                        assignsCode = Array.mapWithIndex (\i pName ->
                          case Map.lookup (sanitizeIdent pName) reuseContext.linearLoopMaps, Map.lookup (sanitizeIdent pName) reuseContext.stackListParams, Map.lookup (sanitizeIdent pName) reuseContext.twoListQueues, Array.index rArgs i of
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
                          Nothing -> "continue;"
                        tcoBody = "{\n" <> String.joinWith "" tcoTemps <> String.joinWith "" assignsCode <> "        " <> contStmt <> "\n    }"
                        fallbackCell = "{ let " <> ownedFieldsPattern fields <> " = std::rc::Rc::unwrap_or_clone(__purust_tco_cell) else { unreachable!() }; " <>
                          emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields movedBound alive inEffectBlock rewritten <> " }"
                      in Just ("{ let mut __purust_tco_cell = " <> fields.source <> "; let _taken = std::rc::Rc::get_mut(&mut __purust_tco_cell).and_then(|node| node.__purust_take()); match _taken { std::option::Option::Some(" <> ownedFieldsPattern fields <> ") => " <> tcoBody <> ", std::option::Option::None => " <> fallbackCell <> ", _ => unreachable!() } }")
                    _ -> Nothing
              _, _ -> Nothing
        in case workerCall of
          Nothing -> case tcoReuseCode of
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
              in fromMaybe fallback nestedBuilderReuse
          Just call ->
            let normal = reuseCall call
                postNormal = case postChildPlan of
                  Nothing -> normal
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
                      post.afterCall <> " } } else " <> fallbackFor rcellVar <> " }"
            in case childPlan of
              Nothing -> postNormal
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
                      rcellVar <> " } else " <> fallbackFor rcellVar <> " }"
                in if Array.null guards then fast else
                  "if " <> String.joinWith " && " guards <> " { " <> fast <> " } else { " <> postNormal <> " }"
      Nothing ->
        let argsArr = NonEmptyArray.toArray args
            wrapUnboxedApp code = case reuseContext.targetUnboxedRet of
              Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) appTy code)
              Nothing -> code
        in case tailRecEffectCall currentMod fn argsArr of
          Just trCall ->
            wrapUnboxedApp (emitTailRecEffect emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive inEffectBlock trCall.callback trCall.seed)
          Nothing -> case tailRecPureCall currentMod fn argsArr of
            Just trPure | isJust (extractTailRecCallback currentMod Map.empty aritiesMap globalClassFields bound trPure.callback) ->
              wrapUnboxedApp (emitTailRecPure emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive appTy trPure)
            _ -> case directCallName currentMod fn, argsArr of
              Just "Control_Monad_ST_Internal_run", [ action ] | executesInEffectBlockWith reuseContext currentMod action ->
                let ran = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive true action
                in wrapUnboxedApp (boxUnbox renames valueEnums globalClassFields currentMod appTy Any ran)
              Just "Foreign_Object_runST", [ action ] | executesInEffectBlockWith reuseContext currentMod action ->
                let ran = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive true action
                    objTy = ADT "Object" [ "Foreign", "Object", "Object" ] []
                in wrapUnboxedApp (boxUnbox renames valueEnums globalClassFields currentMod appTy objTy ("(" <> ran <> ").__purust_foreign_object_into()"))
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
                  emitStateIdTraverse = emitDirectStateIdTraverse emitExpr mbUnboxedTraverseTarget renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive appTy fn argsArr
                  emitStateId = map (\stSpec -> boxUnbox renames valueEnums globalClassFields currentMod appTy stSpec.retType stSpec.helper)
                    (StateIdentityOps.matchStateIdentityCall currentMod aritiesMap globalClassFields fn argsArr)
                  emitArrIntrinsic = map (\arrSpec -> emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetArrayPush = reuseContext.targetArrayPush }) mbLoop aritiesMap globalClassFields bound alive appTy arrSpec)
                    (arrayIntrinsicCall currentMod inEffectBlock fn argsArr)
                  emitEffLoop = if inEffectBlock then map (\loopSpec -> emitInlineEffectLoop emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive loopSpec) (inlineEffectLoopCall currentMod fn argsArr) else Nothing
                  emitCatchExn = if inEffectBlock then emitInlineCatchException emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive fn argsArr else Nothing
                  emitForeignObj = emitForeignObjectIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
                  emitRecordIntrinsic = emitRecordIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
                  emitStringIntrinsic = emitStringIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
                  emitLoopIntCell =
                    if not inEffectBlock then Nothing
                    else case directCallName currentMod fn, argsArr of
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
                      _, _ -> Nothing
                  emitRefMod = if inEffectBlock then map (\modSpec -> emitInlineRefModify emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedEffScalar = reuseContext.targetUnboxedEffScalar }) aritiesMap globalClassFields bound alive modSpec) (inlineRefModifyCall currentMod fn argsArr) else Nothing
                  isSelfTcoCall = case mbLoop of
                    Just { name: ln, params: lp, tco: true } ->
                      Array.length argsArr == Array.length lp
                        && (localVarName fn == Just ln || directCallName currentMod fn == Just ln)
                    _ -> false
                  emitDirectEff =
                    if not inEffectBlock || isSelfTcoCall then Nothing
                    else do
                      nm <- directCallName currentMod fn
                      effInfo <- Map.lookup nm reuseContext.directEffFns
                      if Array.length argsArr /= Array.length effInfo.argTypes then Nothing
                      else case Map.lookup nm reuseContext.stWorkerSpecs >>= \stSpec ->
                        tryEmitSTWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive stSpec [] effInfo.argTypes argsArr of
                        Just stRes -> Just stRes
                        Nothing ->
                          let argsFree = map freeVariables argsArr
                              argCodes = Array.mapWithIndex (\i arg ->
                                let subsequent = Array.drop (i + 1) argsFree
                                    aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                                    argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                                    argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                    expectedArgTy = fromMaybe Any (Array.index effInfo.argTypes i)
                                in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                              ) argsArr
                          in Just { code: effInfo.effName <> "(" <> String.joinWith ", " argCodes <> ")", alreadyUnboxed: false }
                  emitLocalDirectFn =
                    if isSelfTcoCall then Nothing
                    else do
                      lNm <- localVarName fn
                      lInfo <- Map.lookup lNm reuseContext.localDirectFns
                      if Array.length argsArr /= Array.length lInfo.paramTypes then Nothing
                      else
                        let argsFree = map freeVariables argsArr
                            capCodes = map (\c ->
                              if Set.member c (loopInt32Vars mbLoop) then "(" <> c <> " as i64)"
                              else if Set.member c reuseContext.borrowedStrVars then c
                              else c <> ".clone()"
                            ) lInfo.captures
                            mbStCall =
                              if lInfo.isEffect && inEffectBlock then
                                Map.lookup lNm reuseContext.stWorkerSpecs >>= \stSpec ->
                                  let stCapCodes = map (\c ->
                                        if Set.member c stSpec.borrowedRefCaps then
                                          if Set.member c reuseContext.borrowedRefValVars then c else "&" <> c
                                        else if Set.member c (loopInt32Vars mbLoop) then "(" <> c <> " as i64)"
                                        else if Set.member c reuseContext.borrowedStrVars then c
                                        else c <> ".clone()"
                                      ) lInfo.captures
                                  in tryEmitSTWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive stSpec stCapCodes lInfo.paramTypes argsArr
                              else Nothing
                        in case mbStCall of
                          Just stRes -> Just stRes
                          Nothing ->
                            let argCodes = Array.mapWithIndex (\i arg ->
                                  let subsequent = Array.drop (i + 1) argsFree
                                      aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                                      argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                                      argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                                      expectedArgTy = fromMaybe Any (Array.index lInfo.paramTypes i)
                                  in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                                ) argsArr
                                directCall = lInfo.fnName <> "(" <> String.joinWith ", " (capCodes <> argCodes) <> ")"
                            in if not lInfo.isEffect then
                                 Just { code: boxUnbox renames valueEnums globalClassFields currentMod appTy lInfo.retType directCall, alreadyUnboxed: false }
                               else if inEffectBlock then
                                 Just { code: directCall, alreadyUnboxed: false }
                               else
                                 let capBinds = Array.mapWithIndex (\i c ->
                                       "let mut __ldf_c_" <> show i <> " = " <>
                                       (if Set.member c (loopInt32Vars mbLoop) then "(" <> c <> " as i64)"
                                        else if Set.member c reuseContext.borrowedStrVars then c <> ".to_owned()"
                                        else c <> ".clone()") <> ";") lInfo.captures
                                     argBinds = Array.mapWithIndex (\i a -> "let mut __ldf_a_" <> show i <> " = " <> a <> ";") argCodes
                                     thunkCallArgs =
                                       Array.mapWithIndex (\i _ -> "__ldf_c_" <> show i <> ".clone()") lInfo.captures
                                         <> Array.mapWithIndex (\i _ -> "__ldf_a_" <> show i <> ".clone()") argCodes
                                 in Just { code: "{\n    " <> String.joinWith "\n    " (capBinds <> argBinds) <>
                                          "\n    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n        drop(_u);\n        " <>
                                          lInfo.fnName <> "(" <> String.joinWith ", " thunkCallArgs <> ")\n    })))\n}", alreadyUnboxed: false }
                  emitDirectNow = if inEffectBlock then map (\nowFn ->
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
                  emitLazyOpt =
                    if inEffectBlock then Nothing
                    else case rewriteLazyForceApp currentMod aritiesMap globalClassFields bound expr `orElse` (\_ -> rewriteLazyDictApp currentMod aritiesMap globalClassFields bound expr) of
                      Just rewritten ->
                        let rewrittenCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock rewritten
                            rewrittenTy = inferTypeExpr currentMod aritiesMap globalClassFields bound rewritten
                        in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy rewrittenTy rewrittenCode)
                      Nothing -> case directCallName currentMod fn, argsArr of
                        Just "Data_Lazy_force", [ lArg ]
                          | Just lNm <- localVarName lArg
                          , Just lTy <- Map.lookup lNm bound
                          , lazyTyStr <- (if currentMod == "Data_Lazy" then "std::rc::Rc<crate::Lazy>" else "std::rc::Rc<Purs_Data_Lazy::Lazy>")
                          , codegenExprTypeWithValueEnums valueEnums currentMod false lTy == lazyTyStr ->
                              let prefix = if currentMod == "Data_Lazy" then "crate::" else "Purs_Data_Lazy::"
                              in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy Any (prefix <> "Data_Lazy_force_ref(" <> lNm <> ".as_ref())"))
                        _, _ -> Nothing
                  emitCoerceErase =
                    if inEffectBlock then Nothing
                    else case directCallName currentMod fn of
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
                  specialized =
                    emitInlineOrdImplCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr
                      `orElse` (\_ -> emitCoerceErase)
                      `orElse` (\_ -> emitLazyOpt)
                      `orElse` (\_ -> emitBalancedSlab)
                      `orElse` (\_ -> emitStateId)
                      `orElse` (\_ -> emitMapIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr)
                      `orElse` (\_ -> emitListIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr)
                      `orElse` (\_ -> emitArrIntrinsic)
                      `orElse` (\_ -> emitStateIdTraverse)
                      `orElse` (\_ -> emitForeignObj)
                      `orElse` (\_ -> emitRecordIntrinsic)
                      `orElse` (\_ -> emitStringIntrinsic)
                      `orElse` (\_ -> emitEffLoop)
                      `orElse` (\_ -> emitCatchExn)
                      `orElse` (\_ -> emitLoopIntCell)
                      `orElse` (\_ -> emitRefMod)
                      `orElse` (\_ -> emitDirectNow)
                      `orElse` (\_ -> map _.code emitDirectEff)
                      `orElse` (\_ -> map _.code emitLocalDirectFn)
                  directUnboxedST = case emitDirectEff of
                    Just r | r.alreadyUnboxed -> Just r.code
                    _ -> case emitLocalDirectFn of
                      Just r | r.alreadyUnboxed -> Just r.code
                      _ -> Nothing
                in case emitStateIdTraverse, reuseContext.targetUnboxedRet, directUnboxedST of
                  Just stCode, Just (UnboxedTuple _ _), _ -> stCode
                  _, _, Just stUCode -> stUCode
                  _, _, _ -> case specialized of
                    Just code -> case reuseContext.targetUnboxedRet of
                      Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) appTy code)
                      Nothing -> code
                    Nothing ->
                      let
                        betaReduced =
                          let
                            argsFree = Array.foldl (\s a -> Set.union s (freeVariables a)) Set.empty argsArr
                            isBlockedName nm =
                              nm /= "_"
                                && (Set.member nm argsFree
                                  || Set.member nm reuseContext.borrowedStrVars
                                  || Set.member nm reuseContext.borrowedAdtVars
                                  || Set.member nm reuseContext.borrowedRcAdtVars
                                  || Map.member nm reuseContext.intSTArrVars
                                  || Map.member nm reuseContext.intRefVars
                                  || case mbLoop of
                                       Just l -> nm == l.name || Array.elem nm l.params
                                       Nothing -> false)
                            peelBeta curBound curFn = case stripCodegenWrappers curFn of
                              NeutralExpr (Let mbId lvl val inner) ->
                                let lName = case mbId of
                                      Just (Ident n) -> sanitizeIdent n
                                      Nothing -> "lvl_" <> show (unwrap lvl)
                                in if isBlockedName lName then Nothing
                                   else
                                     let vTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound val
                                     in map (\r -> NeutralExpr (Let mbId lvl val r)) (peelBeta (Map.insert lName vTy curBound) inner)
                              NeutralExpr (Abs params body) ->
                                let paramArr = NonEmptyArray.toArray params
                                    pLen = Array.length paramArr
                                    paramNames = map (\(Tuple mbId lvl) -> case mbId of
                                      Just (Ident n) -> sanitizeIdent n
                                      Nothing -> "lvl_" <> show (unwrap lvl)) paramArr
                                    nonWild = Array.filter (_ /= "_") paramNames
                                    okParams = pLen > 0
                                      && Array.length argsArr >= pLen
                                      && Array.length (Array.nub nonWild) == Array.length nonWild
                                      && not (Array.any isBlockedName nonWild)
                                in if not okParams then Nothing
                                   else
                                     let fnTy = inferTypeExpr currentMod aritiesMap globalClassFields curBound curFn
                                         paramTys = extractAllArgTypes fnTy
                                         usedArgs = Array.take pLen argsArr
                                         restArgs = Array.drop pLen argsArr
                                         applied = case NonEmptyArray.fromArray restArgs of
                                           Just nea -> NeutralExpr (App body nea)
                                           Nothing -> body
                                         boundBody = Array.foldr (\(Tuple idx (Tuple (Tuple mbId lvl) arg)) acc ->
                                           let expTy = fromMaybe Any (Array.index paramTys idx)
                                               typedArg = case expTy of
                                                 Any -> arg
                                                 _ -> NeutralExpr (Typed expTy arg)
                                           in case mbId of
                                                Just (Ident "_") -> NeutralExpr (Let (Just (Ident "__purust_beta_discard")) (Level (-1)) typedArg acc)
                                                _ -> NeutralExpr (Let mbId lvl typedArg acc)
                                         ) applied (Array.mapWithIndex Tuple (Array.zip paramArr usedArgs))
                                     in Just boundBody
                              _ -> Nothing
                          in peelBeta bound fn
                      in case betaReduced of
                        Just reduced ->
                          if inEffectBlock then
                            if executesInEffectBlockWith reuseContext currentMod reduced then
                              emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive true reduced
                            else
                              let rawCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive false reduced
                                  redTy = inferTypeExpr currentMod aritiesMap globalClassFields bound reduced
                              in evalEffectCode (boxUnbox renames valueEnums globalClassFields currentMod Any redTy rawCode)
                          else if continuesLoop currentMod mbLoop reduced || alwaysDiverges reduced || isJust reuseContext.targetUnboxedRet then
                            emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock reduced
                          else if unwrapType appTy /= Any then
                            emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock (NeutralExpr (Typed appTy reduced))
                          else
                            let rawCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock reduced
                                redTy = inferTypeExpr currentMod aritiesMap globalClassFields bound reduced
                            in boxUnbox renames valueEnums globalClassFields currentMod Any redTy rawCode
                        Nothing ->
                          let dictTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true appTy
                          in if not (Map.isEmpty bound)
                              && not inEffectBlock
                              && isNothing reuseContext.targetUnboxedRet
                              && SCU.take 12 dictTyStr == "std::rc::Rc<"
                              && isClassDictType globalClassFields appTy
                              && isJust (directCallName currentMod fn)
                              && isPureClosedExpr aritiesMap allZeroArity bound expr then
                               let innerDict = genApp emitExpr false renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields Map.empty Set.empty appTy fn argsArr
                               in "{ std::thread_local! { static __PURUST_DICT: std::cell::OnceCell<" <> dictTyStr <> "> = const { std::cell::OnceCell::new() }; } __PURUST_DICT.with(|slot| slot.get_or_init(|| { " <> innerDict <> " }).clone()) }"
                             else
                               genApp emitExpr false renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn argsArr

emitUncurriedAppArm :: ExprCtx -> NeutralExpr -> Array NeutralExpr -> String
emitUncurriedAppArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock } fn args =
    let appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (UncurriedApp fn args))
        wrapUa code = case reuseContext.targetUnboxedRet of
          Just uk -> unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) appTy code)
          Nothing -> code
        mbArrCode = map (\arrSpec -> emitArrayIntrinsic emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetArrayPush = reuseContext.targetArrayPush }) mbLoop aritiesMap globalClassFields bound alive appTy arrSpec)
          (arrayIntrinsicCall currentMod inEffectBlock fn args)
        mbRecCode = emitRecordIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn args
        mbFoCode = emitForeignObjectIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn args
        mbOptCode = case matchFusedOptCall currentMod (NeutralExpr (UncurriedApp fn args)) of
          Just optCall | Map.member "Data_Maybe_Just" aritiesMap ->
            let maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                maybeTy = ADT "Maybe" [ "Data", "Maybe", "Maybe" ] []
                Tuple optBind optExpr = emitFusedOptExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive optCall
                optToMaybe = case optCall of
                  OptFromString _ -> "match " <> optExpr <> " { std::option::Option::Some(__n) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_number(__n))), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) }"
                  OptIntFromString _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_int(__i))), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) }"
                  OptStrIndexOf _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__i) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(crate::mk_int(__i))), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) }"
                  OptCharToEnum _ -> "match " <> optExpr <> " { std::option::Option::Some(__c) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(purust_core::Value::Char(__c))), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) }"
                  OptCharAt _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__c) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(purust_core::Value::Char(__c))), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) }"
                  OptArrayIndex _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(__v)), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) }"
                  OptForeignObjectLookup _ _ -> "match " <> optExpr <> " { std::option::Option::Some(__v) => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(__v)), std::option::Option::None => std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing) }"
                rawOpt = if optBind == "" then optToMaybe else "{ " <> optBind <> optToMaybe <> " }"
            in Just (boxUnbox renames valueEnums globalClassFields currentMod appTy maybeTy rawOpt)
          _ -> Nothing
        isUaSelfTco = case mbLoop of
          Just { name: ln, params: lp, tco: true } ->
            Array.length args == Array.length lp && localVarName fn == Just ln
          _ -> false
        mbLocalDirectUa =
          if isUaSelfTco then Nothing
          else do
            lNm <- localVarName fn
            lInfo <- Map.lookup lNm reuseContext.localDirectFns
            if Array.length args /= Array.length lInfo.paramTypes then Nothing
            else
              let argsFree = map freeVariables args
                  capCodes = map (\c ->
                    if Set.member c (loopInt32Vars mbLoop) then "(" <> c <> " as i64)"
                    else if Set.member c reuseContext.borrowedStrVars then c
                    else c <> ".clone()"
                  ) lInfo.captures
                  mbStCall =
                    if lInfo.isEffect && inEffectBlock then
                      Map.lookup lNm reuseContext.stWorkerSpecs >>= \stSpec ->
                        let stCapCodes = map (\c ->
                              if Set.member c stSpec.borrowedRefCaps then
                                if Set.member c reuseContext.borrowedRefValVars then c else "&" <> c
                              else if Set.member c (loopInt32Vars mbLoop) then "(" <> c <> " as i64)"
                              else if Set.member c reuseContext.borrowedStrVars then c
                              else c <> ".clone()"
                            ) lInfo.captures
                        in tryEmitSTWorkerCall emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive stSpec stCapCodes lInfo.paramTypes args
                    else Nothing
              in case mbStCall of
                Just stRes -> Just stRes
                Nothing ->
                  let argCodes = Array.mapWithIndex (\i arg ->
                        let subsequent = Array.drop (i + 1) argsFree
                            aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                            argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                            argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                            expectedArgTy = fromMaybe Any (Array.index lInfo.paramTypes i)
                        in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                      ) args
                      directCall = lInfo.fnName <> "(" <> String.joinWith ", " (capCodes <> argCodes) <> ")"
                  in if not lInfo.isEffect then
                       Just { code: boxUnbox renames valueEnums globalClassFields currentMod appTy lInfo.retType directCall, alreadyUnboxed: false }
                     else if inEffectBlock then
                       Just { code: directCall, alreadyUnboxed: false }
                     else
                       let capBinds = Array.mapWithIndex (\i c ->
                             "let mut __ldf_c_" <> show i <> " = " <>
                             (if Set.member c (loopInt32Vars mbLoop) then "(" <> c <> " as i64)"
                              else if Set.member c reuseContext.borrowedStrVars then c <> ".to_owned()"
                              else c <> ".clone()") <> ";") lInfo.captures
                           argBinds = Array.mapWithIndex (\i a -> "let mut __ldf_a_" <> show i <> " = " <> a <> ";") argCodes
                           thunkCallArgs =
                             Array.mapWithIndex (\i _ -> "__ldf_c_" <> show i <> ".clone()") lInfo.captures
                               <> Array.mapWithIndex (\i _ -> "__ldf_a_" <> show i <> ".clone()") argCodes
                       in Just { code: "{\n    " <> String.joinWith "\n    " (capBinds <> argBinds) <>
                                "\n    purust_core::Value::Func1(purust_core::Func1::Shared(std::rc::Rc::new(move |mut _u: crate::UnknownType| -> crate::UnknownType {\n        drop(_u);\n        " <>
                                lInfo.fnName <> "(" <> String.joinWith ", " thunkCallArgs <> ")\n    })))\n}", alreadyUnboxed: false }
    in case mbLocalDirectUa, emitMapIntrinsicCall emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive appTy fn args, mbArrCode, mbFoCode, mbRecCode, mbOptCode, directCallName currentMod fn of
      Just ldRes, _, _, _, _, _, _ -> if ldRes.alreadyUnboxed then ldRes.code else wrapUa ldRes.code
      Nothing, Just mapCode, _, _, _, _, _ -> wrapUa mapCode
      Nothing, Nothing, Just arrCode, _, _, _, _ -> wrapUa arrCode
      Nothing, Nothing, Nothing, Just foCode, _, _, _ -> wrapUa foCode
      Nothing, Nothing, Nothing, Nothing, Just recCode, _, _ -> wrapUa recCode
      Nothing, Nothing, Nothing, Nothing, Nothing, Just optCode, _ -> wrapUa optCode
      Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Just fullName
        | Just sig <- Map.lookup fullName reuseContext.uncurriedFns
        , Array.length args == Array.length sig.argTypes ->
            let argsFree = map freeVariables args
                argCodes = Array.mapWithIndex (\i arg ->
                  let subsequent = Array.drop (i + 1) argsFree
                      aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                      argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                      argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                      expectedArgTy = fromMaybe Any (Array.index sig.argTypes i)
                  in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                ) args
                callCode = fullName <> "__purust_fn(" <> String.joinWith ", " argCodes <> ")"
            in wrapUa (boxUnbox renames valueEnums globalClassFields currentMod appTy sig.retType callCode)
      Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, _ ->
        case localVarName fn >>= \nm -> map (Tuple nm) (Map.lookup nm reuseContext.unwrappedUncurriedVars) of
          Just (Tuple fnNm ufn) | Array.length args == Array.length ufn.argTypes ->
            let n = Array.length args
                argsFree = map freeVariables args
                argBinds = Array.mapWithIndex (\i arg ->
                  let subsequent = Array.drop (i + 1) argsFree
                      aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                      argCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForArg false arg
                      argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                      expectedArgTy = fromMaybe Any (Array.index ufn.argTypes i)
                      expectedArgTyStr = codegenExprTypeWithValueEnums valueEnums currentMod false expectedArgTy
                  in "let __ua_" <> show i <> ": " <> expectedArgTyStr <> " = " <> boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode <> "; "
                ) args
                fastArgs = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__ua_" <> show i) args)
                slowArgs = String.joinWith ", " (Array.mapWithIndex (\i expectedArgTy -> boxUnbox renames valueEnums globalClassFields currentMod Any expectedArgTy ("__ua_" <> show i)) ufn.argTypes)
                slowCall = boxUnbox renames valueEnums globalClassFields currentMod ufn.retType Any ("(" <> fnNm <> ").call_func" <> show n <> "(" <> slowArgs <> ")")
                callCode = "{ " <> String.joinWith "" argBinds <> "if let std::option::Option::Some(ref __ufn) = " <> ufn.varName <> " { __ufn.invoke(" <> fastArgs <> ") } else { " <> slowCall <> " } }"
            in wrapUa (boxUnbox renames valueEnums globalClassFields currentMod appTy ufn.retType callCode)
          _ -> genApp emitExpr true renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args

emitUncurriedEffectAppArm :: ExprCtx -> NeutralExpr -> Array NeutralExpr -> String
emitUncurriedEffectAppArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive } fn args =
    case fn of
      NeutralExpr (Typed _ (NeutralExpr (Accessor _ (GetProp "logRecord")))) -> 
        let arg0 = Array.head args
        in case arg0 of
             Just a0 -> "println!(\"{}\", " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false a0 <> ".a);"
             Nothing -> "// Unsupported UncurriedEffectApp without args\n"
      NeutralExpr (Accessor _ (GetProp "logRecord")) -> 
        let arg0 = Array.head args
        in case arg0 of
             Just a0 -> "println!(\"{}\", " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false a0 <> ".a);"
             Nothing -> "// Unsupported UncurriedEffectApp without args\n"
      NeutralExpr (Typed _ (NeutralExpr (Var (Qualified _ (Ident "logRecord"))))) -> 
        let arg0 = Array.head args
        in case arg0 of
             Just a0 -> "println!(\"{}\", " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false a0 <> ".a);"
             Nothing -> "// Unsupported UncurriedEffectApp without args\n"
      NeutralExpr (Var (Qualified _ (Ident "logRecord"))) -> 
        let arg0 = Array.head args
        in case arg0 of
             Just a0 -> "println!(\"{}\", " <> emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false a0 <> ".a);"
             Nothing -> "// Unsupported UncurriedEffectApp without args\n"
      _ -> 
        let appTy = inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr (UncurriedEffectApp fn args))
            intSTArrCode = case directCallName currentMod fn, args of
              Just "Data_Array_ST_pokeImpl", [ idxE, valE, arrE ]
                | Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
                , not stInfo.readOnly ->
                    Just (emitSTArrPokeExpr emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound alive true stInfo nm idxE valE)
              Just "Data_Array_ST_pushImpl", [ valE, arrE ]
                | Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars
                , not stInfo.readOnly ->
                    let valRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false valE
                        valConv = boxUnbox renames valueEnums globalClassFields currentMod (stArrElemType stInfo.elemKind) (inferTypeExpr currentMod aritiesMap globalClassFields bound valE) valRaw
                    in Just ("{ let __st_v: " <> stArrElemRustType stInfo.elemKind <> " = " <> stArrStoreVal stInfo.elemKind valConv <> "; " <> stInfo.vecVar <> ".push(__st_v); crate::mk_int(" <> stInfo.vecVar <> ".len() as i64) }")
              Just "Data_Array_ST_lengthImpl", [ arrE ]
                | Just nm <- localVarName arrE
                , Just stInfo <- Map.lookup nm reuseContext.intSTArrVars ->
                    Just ("crate::mk_int(" <> stInfo.vecVar <> ".len() as i64)")
              _, _ -> Nothing
            directOptSTCode =
              let arrStPrefix = if currentMod == "Data_Array_ST" then "crate::" else "Purs_Data_Array_ST::"
                  maybePrefix = if currentMod == "Data_Maybe" then "crate::" else "Purs_Data_Maybe::"
                  hasMaybe = Map.member "Data_Maybe_Just" aritiesMap && Map.member "Data_Maybe_Nothing" aritiesMap
                  emitArrRef arrE arrAlive = case localVarName arrE of
                    Just arrVar -> "&" <> arrVar
                    Nothing ->
                      let raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound arrAlive false arrE
                          ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arrE
                      in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any ty raw <> ")"
                  wrapOptResult optExpr elemKind = case reuseContext.targetUnboxedRet of
                    Just uk ->
                      convertUnboxedRet reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod (UnboxedMaybe (stArrElemType elemKind)) uk optExpr
                    Nothing ->
                      let valArm = stArrBoxElem elemKind "__v"
                          mbBoxed = "{ match " <> optExpr <> " { std::option::Option::Some(__v) => purust_core::Value::ClassShared(std::rc::Rc::new(" <> maybePrefix <> "Maybe::Just(" <> valArm <> "))), std::option::Option::None => purust_core::Value::ClassShared(std::rc::Rc::new(" <> maybePrefix <> "Maybe::Nothing)) } }"
                      in boxUnbox renames valueEnums globalClassFields currentMod appTy Any mbBoxed
              in if not hasMaybe then Nothing
                 else case extractPeekImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                   Just pc ->
                     let idxAlive = Set.union alive (freeVariables pc.arr)
                         idxRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound idxAlive false pc.idx
                         idxInt = boxUnbox renames valueEnums globalClassFields currentMod Int (inferTypeExpr currentMod aritiesMap globalClassFields bound pc.idx) idxRaw
                     in case localVarName pc.arr >>= \nm -> Map.lookup nm reuseContext.intSTArrVars of
                       Just stInfo ->
                         Just (wrapOptResult (stArrGetOpt stInfo idxInt) stInfo.elemKind)
                       Nothing ->
                         Just (wrapOptResult (arrStPrefix <> "Data_Array_ST_peek_now(" <> idxInt <> ", " <> emitArrRef pc.arr alive <> ")") STArrBoxed)
                   Nothing -> case extractPopImplCall currentMod (NeutralExpr (UncurriedEffectApp fn args)) of
                     Just popc ->
                       case localVarName popc.arr >>= \nm -> Map.lookup nm reuseContext.intSTArrVars of
                         Just stInfo | not stInfo.readOnly ->
                           Just (wrapOptResult (stInfo.vecVar <> ".pop()" <> (if stInfo.elemKind == STArrInt then ".map(|__x| __x as i64)" else "")) stInfo.elemKind)
                         _ ->
                           Just (wrapOptResult (arrStPrefix <> "Data_Array_ST_pop_now(" <> emitArrRef popc.arr alive <> ")") STArrBoxed)
                     Nothing -> Nothing
        in case intSTArrCode, directOptSTCode of
          Just code, _ -> boxUnbox renames valueEnums globalClassFields currentMod appTy Any code
          Nothing, Just optCode -> optCode
          Nothing, Nothing -> case directUncurriedEffectCall currentMod fn args of
            Just nowFn ->
              let argsFree = map freeVariables args
                  lastIdx = Array.length args - 1
                  argCodes = Array.mapWithIndex (\i arg ->
                    if nowFn.borrowLast && i == lastIdx then
                      case localVarName arg of
                        Just arrVar -> "&" <> arrVar
                        Nothing ->
                          let argCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound alive false arg
                              argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                          in "&(" <> boxUnbox renames valueEnums globalClassFields currentMod Any argTy argCode <> ")"
                    else
                      let subsequent = Array.drop (i + 1) argsFree
                          aliveForArg = Set.union alive (Array.foldl Set.union Set.empty subsequent)
                          argCode = emitExpr renames valueEnums currentMod allZeroArity reuseContext Nothing aritiesMap globalClassFields bound aliveForArg false arg
                          argTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                          expectedArgTy = case nowFn.paramTypes of
                            Just tys -> fromMaybe Any (Array.index tys i)
                            Nothing -> Any
                      in boxUnbox renames valueEnums globalClassFields currentMod expectedArgTy argTy argCode
                  ) args
                  callCode = nowFn.target <> "(" <> String.joinWith ", " argCodes <> ")"
              in boxUnbox renames valueEnums globalClassFields currentMod appTy Any callCode
            Nothing -> genApp emitExpr true renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive appTy fn args
