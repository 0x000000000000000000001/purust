-- | Constructor saturation (`CtorSaturated`) and constructor function (`CtorDef`) emission arms.
module Purust.CodeGen.Expr.Ctors
  ( emitCtorSaturatedArm
  , emitCtorDefArm
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), BackendAccessor(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.CodeGen.Prelude (maxNativeFunctionArity)
import Purust.Analysis.ShareNullaries (shareNullaries)
import Purust.Analysis.OwnedFields (projectionChain)
import Purust.Analysis.ReuseFields (scalarFieldUpdate, valueFieldUpdate)
import Purust.DataLayout (isValueEnum)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Purust.CodeGen.Types (UnboxedRetKind(..), ExprCtx)
import Purust.Analysis.RecordLayouts (matchesTargetRecordStruct)
import Purust.CodeGen.EnumFields (EnumFieldKind(..), EnumMaybeInner(..), enumFieldMaybeInnerBoxedStore, enumFieldMaybeInnerUnboxedTy, enumFieldStoreFromAbi, lookupEnumFieldKindCtx, ownedFieldsHasUnboxed)
import Purust.CodeGen.TypeRepr (unwrapType, codegenExprTypeWithValueEnums, boxUnbox, directCallName, extractAllArgTypes, extractFinalRetType, getTyPrefix, recordStructName, stripCodegenWrappers, localVarName, freeVariables, recordFieldIdent, sanitizeIdent)
import Purust.CodeGen.Ir.Core (nullaryValue, inferTypeExpr, boxedTyForUnboxed, unboxRet)
import Purust.CodeGen.Ir.Analysis (argLoopContext, bindOwnedFields, ownedFieldsPattern, copyScalarType, disjointTupleMoveVars)
import Purust.CodeGen.Loop.Analysis (consumedConstructorSource, ownedFieldSources, rewriteOwnedFields, emitUnboxedVarAs)
import Purust.Opt.MapCowHelpers (isStandardMapReprIn)
import Purust.Opt.ArenaRegion.Emit (emitArenaValueArg)
import Purust.Opt.ArenaRegion.Analysis (isArenaValueExpr)
import Purust.Utf16 (rustStrLiteral)
import Purust.CodeGen.Expr.AbsEmit (tryEmitAdaptedAbs)

emitCtorSaturatedArm :: ExprCtx -> Maybe ModuleName -> String -> String -> Array (Tuple String NeutralExpr) -> String
emitCtorSaturatedArm { emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, boxCtx, mbLoop, aritiesMap, globalClassFields, bound, alive, inEffectBlock, expr } mbMod tyNameStr ctorName fields =
    let
      ctorModStr = case mbMod of
        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
        Nothing -> currentMod
      altFailJoinCode = case reuseContext.altFailJoin of
        Just aj ->
          let expectedMod = if aj.okCtor == "Right" then "Data_Either" else "Data_Maybe"
              cClean = sanitizeIdent ctorName
          in if ctorModStr == expectedMod && cClean == aj.failCtor then
               Just ("break " <> aj.label <> ";")
             else if ctorModStr == expectedMod && cClean == aj.okCtor then
               let normalOk = emitExpr renames valueEnums currentMod allZeroArity (reuseContext { altFailJoin = Nothing }) mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
                   finalOk = case aj.okRetTy of
                     Just rTy -> boxUnbox renames valueEnums globalClassFields currentMod rTy (inferTypeExpr currentMod aritiesMap globalClassFields bound expr) normalOk
                     Nothing -> normalOk
               in Just ("return " <> finalOk <> ";")
             else Nothing
        Nothing -> Nothing
      emitFieldTy expectedFTy fAlive fExpr =
        case emitUnboxedVarAs renames valueEnums currentMod globalClassFields reuseContext.unboxedVars fAlive expectedFTy fExpr of
          Just uCode -> uCode
          Nothing -> case reuseContext.activeArena of
            Just ar | codegenExprTypeWithValueEnums valueEnums currentMod false expectedFTy == ar.adt.rcRepr ->
              emitArenaValueArg ar emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound fAlive expectedFTy fExpr
            _ ->
              let unwrappedFExpr = case unwrapType expectedFTy of
                    Int -> case fExpr of
                      NeutralExpr (Typed Any inner) -> inner
                      _ -> fExpr
                    Number -> case fExpr of
                      NeutralExpr (Typed Any inner) -> inner
                      _ -> fExpr
                    Boolean -> case fExpr of
                      NeutralExpr (Typed Any inner) -> inner
                      _ -> fExpr
                    Char -> case fExpr of
                      NeutralExpr (Typed Any inner) -> inner
                      _ -> fExpr
                    _ -> fExpr
                  raw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound fAlive false unwrappedFExpr
                  fTy = inferTypeExpr currentMod aritiesMap globalClassFields bound unwrappedFExpr
              in boxUnbox renames valueEnums globalClassFields currentMod expectedFTy fTy raw
      unboxedCtorCode = case reuseContext.targetUnboxedRet of
        Just (UnboxedTuple t0 t1)
          | ctorModStr == "Data_Tuple" && sanitizeIdent ctorName == "Tuple"
          , [ Tuple _ f0, Tuple _ f1 ] <- fields ->
              let disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars alive f0 [ f1 ]
                  f0Alive = Set.difference (Set.union alive (freeVariables f1)) disjointTup
                  emitCowOrField fTy fAl fEx =
                    if reuseContext.targetCowStr && unwrapType fTy == String then
                      case stripCodegenWrappers fEx of
                        NeutralExpr (Lit (LitString s)) -> "std::borrow::Cow::Borrowed(" <> rustStrLiteral s <> ")"
                        NeutralExpr (App sFn sAs) | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice" && NonEmptyArray.length sAs == 3 ->
                          emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetCowStr = true }) (argLoopContext mbLoop) aritiesMap globalClassFields bound fAl false (stripCodegenWrappers fEx)
                        NeutralExpr (UncurriedApp sFn sAs) | directCallName currentMod sFn == Just "Data_String_CodeUnits_slice" && Array.length sAs == 3 ->
                          emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetCowStr = true }) (argLoopContext mbLoop) aritiesMap globalClassFields bound fAl false (stripCodegenWrappers fEx)
                        _ -> case localVarName fEx of
                          Just v | Set.member v reuseContext.borrowedStrVars -> "std::borrow::Cow::Borrowed(" <> v <> ")"
                          _ -> "std::borrow::Cow::Owned(" <> emitFieldTy String fAl fEx <> ")"
                    else emitFieldTy fTy fAl fEx
                  f0Code = emitCowOrField t0 f0Alive f0
                  f1Code = emitCowOrField t1 alive f1
              in Just ("(" <> f0Code <> ", " <> f1Code <> ")")
        Just (UnboxedEither lTy _)
          | ctorModStr == "Data_Either" && sanitizeIdent ctorName == "Left"
          , [ Tuple _ f0 ] <- fields ->
              if unwrapType lTy == Unit then
                case stripCodegenWrappers f0 of
                  NeutralExpr (Local _ _) -> Just "std::result::Result::Err(())"
                  NeutralExpr (Lit _) -> Just "std::result::Result::Err(())"
                  NeutralExpr (Var _) -> Just "std::result::Result::Err(())"
                  NeutralExpr (Accessor base _) | isJust (localVarName base) -> Just "std::result::Result::Err(())"
                  _ -> Just ("{ drop(" <> emitFieldTy Any alive f0 <> "); std::result::Result::Err(()) }")
              else Just ("std::result::Result::Err(" <> emitFieldTy lTy alive f0 <> ")")
        Just (UnboxedEitherTuple lTy _ _)
          | ctorModStr == "Data_Either" && sanitizeIdent ctorName == "Left"
          , [ Tuple _ f0 ] <- fields ->
              if unwrapType lTy == Unit then
                case stripCodegenWrappers f0 of
                  NeutralExpr (Local _ _) -> Just "std::result::Result::Err(())"
                  NeutralExpr (Lit _) -> Just "std::result::Result::Err(())"
                  NeutralExpr (Var _) -> Just "std::result::Result::Err(())"
                  NeutralExpr (Accessor base _) | isJust (localVarName base) -> Just "std::result::Result::Err(())"
                  _ -> Just ("{ drop(" <> emitFieldTy Any alive f0 <> "); std::result::Result::Err(()) }")
              else Just ("std::result::Result::Err(" <> emitFieldTy lTy alive f0 <> ")")
        Just (UnboxedEither _ rTy)
          | ctorModStr == "Data_Either" && sanitizeIdent ctorName == "Right"
          , [ Tuple _ f0 ] <- fields ->
              Just ("std::result::Result::Ok(" <> emitFieldTy rTy alive f0 <> ")")
        Just (UnboxedEitherTuple _ t0 t1)
          | ctorModStr == "Data_Either" && sanitizeIdent ctorName == "Right"
          , [ Tuple _ f0 ] <- fields ->
              Just ("std::result::Result::Ok(" <> emitExpr renames valueEnums currentMod allZeroArity (boxCtx { targetUnboxedRet = Just (UnboxedTuple t0 t1) }) (argLoopContext mbLoop) aritiesMap globalClassFields bound alive false f0 <> ")")
        Just (UnboxedMaybe t)
          | ctorModStr == "Data_Maybe" && sanitizeIdent ctorName == "Just"
          , [ Tuple _ f0 ] <- fields ->
              Just ("std::option::Option::Some(" <> emitFieldTy t alive f0 <> ")")
        Just uk
          | (case uk of
               UnboxedMaybe _ -> true
               UnboxedMaybeRef -> true
               UnboxedMaybeStrRef -> true
               UnboxedMaybeAdtRef _ -> true
               _ -> false)
          , ctorModStr == "Data_Maybe" && sanitizeIdent ctorName == "Nothing"
          , Array.null fields ->
              Just "std::option::Option::None"
        Just (UnboxedAdt u)
          | ctorModStr == u.modName
          , Just fieldTys <- Map.lookup (sanitizeIdent ctorName) u.ctors
          , Array.length fieldTys == Array.length fields ->
              let cClean = sanitizeIdent ctorName
              in if Array.null fields then
                   Just ("crate::" <> u.tyName <> "::" <> cClean)
                 else
                   let values = map (\(Tuple _ v) -> v) fields
                       rendered = Array.mapWithIndex (\i val ->
                         let subsequent = Array.drop (i + 1) values
                             disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars alive val subsequent
                             aliveForV = Set.difference (Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))) disjointTup
                             expectedFieldTy = fromMaybe Any (Array.index fieldTys i)
                         in emitFieldTy expectedFieldTy aliveForV val
                       ) values
                   in Just ("crate::" <> u.tyName <> "::" <> cClean <> "(" <> String.joinWith ", " rendered <> ")")
        Just uk ->
          let boxed = emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound alive inEffectBlock expr
              actualTy = inferTypeExpr currentMod aritiesMap globalClassFields bound expr
          in Just (unboxRet renames valueEnums globalClassFields currentMod uk (boxUnbox renames valueEnums globalClassFields currentMod (boxedTyForUnboxed uk) actualTy boxed))
        Nothing -> Nothing
      arenaCtorCode = case reuseContext.activeArena of
        Just ar | ctorModStr == currentMod && sanitizeIdent tyNameStr == ar.adt.rustEnumName ->
          let ctorClean = sanitizeIdent ctorName
              values = map (\(Tuple _ v) -> v) fields
              recSet = fromMaybe Set.empty (Map.lookup ctorClean ar.adt.recFieldMap)
              strSet = fromMaybe Set.empty (Map.lookup ctorClean ar.adt.strFieldMap)
              emitArenaStrField aliveForV val = case stripCodegenWrappers val of
                NeutralExpr (Lit (LitString s)) -> rustStrLiteral s
                NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ (ProperName bTy) (Ident bCn) _ fIdx)) ->
                  let bMod = case mbM of
                        Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                        Nothing -> currentMod
                      bCtor = sanitizeIdent bCn
                      bStrSet = fromMaybe Set.empty (Map.lookup bCtor ar.adt.strFieldMap)
                  in case localVarName base of
                    Just bNm | bMod == currentMod && sanitizeIdent bTy == ar.adt.rustEnumName && Set.member fIdx bStrSet && Set.member bNm ar.localArenaVars ->
                      let mArgs = String.joinWith ", " (map (\j -> if j == fIdx then "ref __sf" else "_") (Array.range 0 fIdx)) <> ", .."
                      in "{ match " <> bNm <> " { crate::" <> ar.adt.arenaEnumName <> "::" <> bCtor <> "(" <> mArgs <> ") => *__sf, _ => unreachable!() } }"
                    Just bNm
                      | bMod == "Data_Tuple" && sanitizeIdent bTy == "Tuple" && bCtor == "Tuple" && (fIdx == 0 || fIdx == 1)
                      , Just (UnboxedTuple t0 t1) <- Map.lookup bNm reuseContext.unboxedVars
                      , unwrapType (if fIdx == 0 then t0 else t1) == String ->
                          ar.arenaVar <> ".alloc_str(&*(" <> bNm <> ")." <> show fIdx <> ")"
                    _ ->
                      if bMod == currentMod && sanitizeIdent bTy == ar.adt.rustEnumName && Set.member fIdx bStrSet && isArenaValueExpr ar valueEnums currentMod reuseContext aritiesMap globalClassFields bound base then
                        let mArgs = String.joinWith ", " (map (\j -> if j == fIdx then "ref __sf" else "_") (Array.range 0 fIdx)) <> ", .."
                            baseCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForV false base
                        in "{ match " <> baseCode <> " { crate::" <> ar.adt.arenaEnumName <> "::" <> bCtor <> "(" <> mArgs <> ") => *__sf, _ => unreachable!() } }"
                      else
                        ar.arenaVar <> ".alloc_str((" <> emitFieldTy String aliveForV val <> ").as_str())"
                _ -> case localVarName val of
                  Just v | Set.member v reuseContext.borrowedStrVars -> ar.arenaVar <> ".alloc_str(" <> v <> ")"
                  Just v | Set.member v reuseContext.stackStrVars -> ar.arenaVar <> ".alloc_str(" <> v <> ".as_str())"
                  Just v | not (Map.member v reuseContext.unboxedVars) && map unwrapType (Map.lookup v bound) == Just String -> ar.arenaVar <> ".alloc_str(" <> v <> ".as_str())"
                  _ -> ar.arenaVar <> ".alloc_str((" <> emitFieldTy String aliveForV val <> ").as_str())"
              provenArenaHit = case map stripCodegenWrappers values of
                [ NeutralExpr (Lit (LitInt k)) ] ->
                  case Map.lookup (Tuple (ctorModStr <> "_" <> ctorClean) k) reuseContext.provenIntCtorVars of
                    Just hit | Set.member hit.varName ar.localArenaVars -> Just hit.varName
                    _ -> Nothing
                _ -> Nothing
              arenaIdentity =
                if Array.null values then Nothing
                else
                  let chk i v = case stripCodegenWrappers v of
                        NeutralExpr (Accessor base (GetCtorField _ _ (ProperName fTy) (Ident fCn) _ fIdx))
                          | fTy == tyNameStr && fCn == ctorName && fIdx == i ->
                              localVarName base >>= \nm -> if Set.member nm ar.localArenaVars then Just nm else Nothing
                        _ -> Nothing
                      ms = Array.mapWithIndex chk values
                  in case Array.head ms of
                    Just (Just first) | Array.all (_ == Just first) ms -> Just first
                    _ -> Nothing
          in if Array.null fields then
               Just ("&crate::" <> ar.adt.arenaEnumName <> "::__PURUST_ARENA_" <> ctorClean)
             else case arenaIdentity, provenArenaHit of
               Just nm, _ -> Just nm
               Nothing, Just nm -> Just nm
               Nothing, Nothing ->
                 let ctorFqn = ctorModStr <> "_" <> ctorClean
                     rendered = Array.mapWithIndex (\i val ->
                       let subsequent = Array.drop (i + 1) values
                           disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars alive val subsequent
                           aliveForV = Set.difference (Set.union alive (Array.foldl Set.union Set.empty (map freeVariables subsequent))) disjointTup
                           expectedFieldTy = case Map.lookup ctorFqn aritiesMap of
                             Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) i)
                             Nothing -> Any
                       in if Set.member i recSet then
                            case emitUnboxedVarAs renames valueEnums currentMod globalClassFields reuseContext.unboxedVars aliveForV expectedFieldTy val of
                              Just uVal -> uVal
                              Nothing -> emitArenaValueArg ar emitExpr renames valueEnums currentMod allZeroArity boxCtx mbLoop aritiesMap globalClassFields bound aliveForV expectedFieldTy val
                          else if Set.member i strSet then
                            emitArenaStrField aliveForV val
                          else emitFieldTy expectedFieldTy aliveForV val
                     ) values
                 in Just (ar.arenaVar <> ".alloc(crate::" <> ar.adt.arenaEnumName <> "::" <> ctorClean <> "(" <> String.joinWith ", " rendered <> "))")
        _ -> Nothing
    in case altFailJoinCode, unboxedCtorCode, arenaCtorCode of
      Just ajCode, _, _ -> ajCode
      Nothing, Just uCode, _ -> uCode
      Nothing, Nothing, Just arCode -> arCode
      Nothing, Nothing, Nothing ->
        case shareNullaries (nullaryValue valueEnums currentMod aritiesMap globalClassFields bound)
          (Set.union alive (Set.union (freeVariables expr) (Set.fromFoldable (Map.keys bound)))) expr of
          Just shared -> emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive inEffectBlock shared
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
                        resCode = case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity boxCtx aritiesMap globalClassFields bound aliveForV expectedTy val of
                          Just adapted -> adapted
                          Nothing ->
                            let valCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForV false val
                                valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                            in boxUnbox renames valueEnums globalClassFields currentMod expectedTy valTy valCode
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
                   ctorRcType = "std::rc::Rc<" <> enumPrefix <> enumName <> ">"
                   deadCellFallback = case Map.lookup ctorRcType reuseContext.deadCellCandidates of
                     Just cand
                       | not (Set.member cand alive)
                       , not (Set.member cand (freeVariables expr))
                       , not (Set.member cand reuseContext.borrowedAdtVars)
                       , not (Set.member cand reuseContext.borrowedRcAdtVars)
                       , not (Map.member cand reuseContext.unboxedVars)
                       , not (Map.member cand reuseContext.stackListParams) -> Just cand
                     _ -> Nothing
                   source = if isStandardMapReprIn aritiesMap currentMod ctorRcType then Nothing
                     else case consumedConstructorSource operandType
                       ctorRcType ctorName (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.stackListParams, Map.keys reuseContext.unboxedVars, Map.keys reuseContext.borrowedTupleVars ])
                       (map (\(Tuple _ val) -> val) fields) of
                       Just s -> Just s
                       Nothing -> deadCellFallback
                   values = map (\(Tuple _ val) -> val) fields
                   candidates = Array.filter (not <<< ownedFieldsHasUnboxed reuseContext renames valueEnums aritiesMap globalClassFields currentMod) (ownedFieldSources valueEnums currentMod aritiesMap globalClassFields bound (Set.unions [ alive, reuseContext.borrowedAdtVars, reuseContext.borrowedRcAdtVars, Map.keys reuseContext.stackListParams, Map.keys reuseContext.unboxedVars, Map.keys reuseContext.borrowedTupleVars ]) (Array.concatMap projectionChain values))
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

                   emitInlineRecVal fieldBoxCtx fieldBound aliveForV sn val = case stripCodegenWrappers val of
                     NeutralExpr (Lit (LitRecord props))
                       | matchesTargetRecordStruct (recordStructName renames) reuseContext.typedRecordLayouts sn (map (\(Prop k _) -> k) props) ->
                           emitExpr renames valueEnums currentMod allZeroArity (fieldBoxCtx { targetUnboxedRet = Just (UnboxedClosedRecord sn) }) (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound aliveForV false (stripCodegenWrappers val)
                     _ -> case localVarName val of
                       Just vNm | Map.lookup vNm fieldBoxCtx.unboxedVars == Just (UnboxedClosedRecord sn) -> vNm
                       Just vNm | Just dr <- Map.lookup vNm fieldBoxCtx.directRecPtrVars, dr.structName == sn -> "*" <> dr.ptrVar
                       _ ->
                         let valCode = emitExpr renames valueEnums currentMod allZeroArity fieldBoxCtx (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound aliveForV false val
                             valTy = inferTypeExpr currentMod aritiesMap globalClassFields fieldBound val
                         in enumFieldStoreFromAbi renames valueEnums globalClassFields currentMod (EnumFieldInlineRecord sn) (boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode)

                   emitBoxedRecVal fieldBoxCtx fieldBound aliveForV sn val = case stripCodegenWrappers val of
                     NeutralExpr (Lit (LitRecord props))
                       | matchesTargetRecordStruct (recordStructName renames) reuseContext.typedRecordLayouts sn (map (\(Prop k _) -> k) props) ->
                           "purust_core::" <> sn <> "::new_perceus(" <> emitExpr renames valueEnums currentMod allZeroArity (fieldBoxCtx { targetUnboxedRet = Just (UnboxedClosedRecord sn) }) (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound aliveForV false (stripCodegenWrappers val) <> ")"
                     _ -> case localVarName val of
                       Just vNm | Map.lookup vNm fieldBoxCtx.unboxedVars == Just (UnboxedClosedRecord sn) ->
                         "purust_core::" <> sn <> "::new_perceus(" <> (if Set.member vNm aliveForV then vNm <> ".clone()" else vNm) <> ")"
                       _ ->
                         let valCode = emitExpr renames valueEnums currentMod allZeroArity fieldBoxCtx (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound aliveForV false val
                             valTy = inferTypeExpr currentMod aritiesMap globalClassFields fieldBound val
                         in enumFieldStoreFromAbi renames valueEnums globalClassFields currentMod (EnumFieldBoxedRecord sn) (boxUnbox renames valueEnums globalClassFields currentMod Any valTy valCode)

                   emitDefaultVal fieldBoxCtx fieldBound aliveForV expectedFieldTy val =
                     case tryEmitAdaptedAbs emitExpr renames valueEnums currentMod allZeroArity fieldBoxCtx aritiesMap globalClassFields fieldBound aliveForV expectedFieldTy val of
                       Just adapted -> adapted
                       Nothing -> case emitUnboxedVarAs renames valueEnums currentMod globalClassFields fieldBoxCtx.unboxedVars aliveForV expectedFieldTy val of
                         Just uVal -> uVal
                         Nothing ->
                           let valCode = emitExpr renames valueEnums currentMod allZeroArity fieldBoxCtx (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound aliveForV false val
                               valTy = inferTypeExpr currentMod aritiesMap globalClassFields fieldBound val
                           in boxUnbox renames valueEnums globalClassFields currentMod expectedFieldTy valTy valCode

                   emitEnumFieldVal fieldBoxCtx fieldBound aliveForV fieldKind expectedFieldTy val =
                     let isMaybeMod mbM = mbM == Just (ModuleName "Data.Maybe") || (mbM == Nothing && currentMod == "Data_Maybe")
                         callReturnsUnboxedMaybe fn argsLen =
                           if isJust fieldBoxCtx.activeArena then false
                           else case directCallName currentMod fn >>= flip Map.lookup fieldBoxCtx.unboxedRetFns of
                             Just (UnboxedMaybe _) -> case directCallName currentMod fn >>= flip Map.lookup aritiesMap of
                               Just fnTy -> Array.length (extractAllArgTypes fnTy) == argsLen
                               Nothing -> false
                             _ -> case localVarName fn >>= flip Map.lookup fieldBoxCtx.unboxedLocalRecs of
                               Just (UnboxedMaybe _) -> true
                               _ -> case localVarName fn >>= flip Map.lookup fieldBoxCtx.localDirectFns of
                                 Just lf -> not lf.isEffect && Array.length lf.paramTypes == argsLen && case lf.unboxedRet of
                                   Just (UnboxedMaybe _) -> true
                                   _ -> false
                                 _ -> false
                         isUnboxedMaybeCall e = case stripCodegenWrappers e of
                           NeutralExpr (App fn as) -> callReturnsUnboxedMaybe fn (NonEmptyArray.length as)
                           NeutralExpr (UncurriedApp fn as) -> callReturnsUnboxedMaybe fn (Array.length as)
                           _ -> false
                     in case fieldKind of
                       EnumFieldDefault -> emitDefaultVal fieldBoxCtx fieldBound aliveForV expectedFieldTy val
                       EnumFieldInlineRecord sn -> emitInlineRecVal fieldBoxCtx fieldBound aliveForV sn val
                       EnumFieldBoxedRecord sn -> emitBoxedRecVal fieldBoxCtx fieldBound aliveForV sn val
                       EnumFieldBoxedArray -> case stripCodegenWrappers val of
                         NeutralExpr (Lit (LitArray [])) -> "std::option::Option::None"
                         NeutralExpr (Lit (LitArray elems)) ->
                           let elCodes = Array.mapWithIndex (\ei el ->
                                 let restFvs = Array.foldl Set.union Set.empty (map freeVariables (Array.drop (ei + 1) elems))
                                     alEl = Set.union aliveForV restFvs
                                     ec = emitExpr renames valueEnums currentMod allZeroArity fieldBoxCtx (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound alEl false el
                                     et = inferTypeExpr currentMod aritiesMap globalClassFields fieldBound el
                                 in boxUnbox renames valueEnums globalClassFields currentMod Any et ec
                               ) elems
                           in "std::option::Option::Some(perceus_ptr::PerceusPtr::new(vec![" <> String.joinWith ", " elCodes <> "]))"
                         _ -> enumFieldStoreFromAbi renames valueEnums globalClassFields currentMod EnumFieldBoxedArray (emitDefaultVal fieldBoxCtx fieldBound aliveForV Any val)
                       EnumFieldMaybe inner -> case stripCodegenWrappers val of
                         NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [])
                           | isMaybeMod mbM && sanitizeIdent cn == "Nothing" -> "std::option::Option::None"
                         NeutralExpr (CtorSaturated (Qualified mbM _) _ _ (Ident cn) [ Tuple _ innerVal ])
                           | isMaybeMod mbM && sanitizeIdent cn == "Just" ->
                               let innerCode = case inner of
                                     MaybeInnerNative innerTy -> emitDefaultVal fieldBoxCtx fieldBound aliveForV innerTy innerVal
                                     MaybeInnerInlineRecord sn -> emitInlineRecVal fieldBoxCtx fieldBound aliveForV sn innerVal
                                     MaybeInnerBoxedRecord sn -> emitBoxedRecVal fieldBoxCtx fieldBound aliveForV sn innerVal
                                     MaybeInnerValue -> emitDefaultVal fieldBoxCtx fieldBound aliveForV Any innerVal
                               in "std::option::Option::Some(" <> innerCode <> ")"
                         _ ->
                           let mapOptToInner optExpr = case inner of
                                 MaybeInnerNative _ -> optExpr
                                 MaybeInnerValue -> optExpr
                                 _ -> "(" <> optExpr <> ").map(|__ef_mv| " <> enumFieldMaybeInnerBoxedStore renames valueEnums globalClassFields currentMod inner "__ef_mv" <> ")"
                               targetInnerTy = enumFieldMaybeInnerUnboxedTy inner
                           in case localVarName val >>= \vNm -> map (Tuple vNm) (Map.lookup vNm fieldBoxCtx.unboxedVars) of
                             Just (Tuple vNm (UnboxedMaybe srcTy)) ->
                               let srcRepr = codegenExprTypeWithValueEnums valueEnums currentMod true srcTy
                                   dstRepr = codegenExprTypeWithValueEnums valueEnums currentMod true targetInnerTy
                                   isAl = Set.member vNm aliveForV
                                   isCopySrc = copyScalarType valueEnums currentMod srcTy
                                   optCode =
                                     if srcRepr == dstRepr then
                                       if isCopySrc || not isAl then vNm else vNm <> ".clone()"
                                     else if not isAl then
                                       "(" <> vNm <> ").map(|__ef_u| " <> boxUnbox renames valueEnums globalClassFields currentMod targetInnerTy srcTy "__ef_u" <> ")"
                                     else
                                       let vRef = if isCopySrc then "*__ef_u" else "__ef_u.clone()"
                                       in "(" <> vNm <> ").as_ref().map(|__ef_u| " <> boxUnbox renames valueEnums globalClassFields currentMod targetInnerTy srcTy vRef <> ")"
                               in mapOptToInner optCode
                             Just (Tuple vNm UnboxedMaybeRef) ->
                               mapOptToInner ("(" <> vNm <> ").map(|__ef_u| " <> boxUnbox renames valueEnums globalClassFields currentMod targetInnerTy Any "(*__ef_u).clone()" <> ")")
                             Just (Tuple vNm UnboxedMaybeStrRef) ->
                               mapOptToInner ("(" <> vNm <> ").map(|__ef_u| " <> boxUnbox renames valueEnums globalClassFields currentMod targetInnerTy String "purust_core::PursString::from_str_slice(__ef_u)" <> ")")
                             _ | isUnboxedMaybeCall val ->
                                 let optCode = emitExpr renames valueEnums currentMod allZeroArity (fieldBoxCtx { targetUnboxedRet = Just (UnboxedMaybe targetInnerTy) }) (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound aliveForV false val
                                 in mapOptToInner optCode
                             _ -> enumFieldStoreFromAbi renames valueEnums globalClassFields currentMod (EnumFieldMaybe inner) (emitDefaultVal fieldBoxCtx fieldBound aliveForV expectedFieldTy val)

                   renderFields fieldBound fieldAlive fieldValues = if Array.null fieldValues then "" else
                       "(" <> String.joinWith ", " (Array.mapWithIndex (\i val ->
                         let subsequent = Array.drop (i + 1) fieldValues
                             disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars fieldAlive val subsequent
                             aliveForV = Set.difference (Set.union fieldAlive (Array.foldl Set.union Set.empty (map freeVariables subsequent))) disjointTup
                             ctorFqn = (case mbMod of
                               Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                               Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_") <> sanitizeIdent ctorName
                             expectedFieldTy = case Map.lookup ctorFqn aritiesMap of
                               Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) i)
                               Nothing -> Any
                             fieldKind = lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields ctorModStr tyNameStr ctorName i
                         in emitEnumFieldVal boxCtx fieldBound aliveForV fieldKind expectedFieldTy val
                       ) fieldValues) <> ")"
                   ctorModule = case mbMod of
                     Just (ModuleName mn) -> mn
                     Nothing -> currentMod
                   mkConstructed _ = enumPrefix <> enumName <> "::" <> ctorClean <> renderFields bound aliveForFields values
                   identitySource =
                     if Array.null values then Nothing
                     else
                       let expectedRepr = "std::rc::Rc<" <> enumPrefix <> enumName <> ">"
                           ctorTarget i val = case stripCodegenWrappers val of
                             NeutralExpr (Accessor base (GetCtorField _ _ (ProperName fTy) (Ident fCn) _ fIdx))
                               | fTy == tyNameStr && fCn == ctorName && fIdx == i ->
                                   localVarName base >>= \nm ->
                                     let r = operandType base
                                     in if not (Set.member nm reuseContext.borrowedAdtVars) && not (Set.member nm reuseContext.borrowedRcAdtVars) && not (Map.member nm reuseContext.unboxedVars) && not (Map.member nm reuseContext.borrowedTupleVars) && not (Map.member nm reuseContext.stackListParams) && not (Map.member nm reuseContext.worklistTupleParams) && (r == expectedRepr || r == "crate::UnknownType" || r == "purust_core::Value")
                                        then Just { nm, isAny: r /= expectedRepr }
                                        else Nothing
                             _ -> Nothing
                           matched = Array.mapWithIndex ctorTarget values
                       in case Array.head matched of
                         Just (Just first) | Array.all (\m -> map _.nm m == Just first.nm) matched -> Just first
                         _ -> Nothing
                   ctorFqnBase = (case mbMod of
                     Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                     Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_") <> sanitizeIdent ctorName
                   ctorArgTysBase = case Map.lookup ctorFqnBase aritiesMap of
                     Just ctorTy -> extractAllArgTypes ctorTy
                     Nothing -> []
                   scalarValTag ty = case unwrapType ty of
                     Int -> Just { ty: Int, pat: "purust_core::Value::Int", mk: "crate::mk_int" }
                     Number -> Just { ty: Number, pat: "purust_core::Value::Number", mk: "crate::mk_number" }
                     Boolean -> Just { ty: Boolean, pat: "purust_core::Value::Bool", mk: "crate::mk_bool" }
                     Char -> Just { ty: Char, pat: "purust_core::Value::Char", mk: "crate::mk_char" }
                     _ -> Nothing
                   isPureConstArg (NeutralExpr syn') = case syn' of
                     Typed _ inner -> isPureConstArg inner
                     Syn.TypeApp inner _ -> isPureConstArg inner
                     Lit (LitInt _) -> true
                     Lit (LitNumber _) -> true
                     Lit (LitString _) -> true
                     Lit (LitChar _) -> true
                     Lit (LitBoolean _) -> true
                     Lit (LitArray xs) -> Array.all isPureConstArg xs
                     Lit (LitRecord ps) -> Array.all (\(Prop _ pv) -> isPureConstArg pv) ps
                     CtorSaturated _ _ _ _ fs -> Array.all (\(Tuple _ fv) -> isPureConstArg fv) fs
                     CtorDef _ _ _ _ -> true
                     _ -> false
                   isPureConstCtor = not (Array.null values)
                     && not (Map.isEmpty bound)
                     && Set.isEmpty (freeVariables expr)
                     && Array.all isPureConstArg values
                   cleanConstBoxCtx = boxCtx { provenIntCtorVars = Map.empty, deadCellCandidates = Map.empty, activeArena = Nothing }
                   mkRenderConstFields _ =
                     "(" <> String.joinWith ", " (Array.mapWithIndex (\i val ->
                       let ctorFqn = (case mbMod of
                             Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn <> "_"
                             Nothing -> String.replaceAll (Pattern ".") (Replacement "_") currentMod <> "_") <> sanitizeIdent ctorName
                           expectedFieldTy = case Map.lookup ctorFqn aritiesMap of
                             Just ctorTy -> fromMaybe Any (Array.index (extractAllArgTypes ctorTy) i)
                             Nothing -> Any
                           fieldKind = lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields ctorModStr tyNameStr ctorName i
                       in emitEnumFieldVal cleanConstBoxCtx Map.empty Set.empty fieldKind expectedFieldTy val
                     ) values) <> ")"
                   mkFallback _ = case source of
                     Nothing ->
                       if isPureConstCtor then
                         "{ std::thread_local! { static __PURUST_CONST_CTOR: std::cell::OnceCell<" <> ctorRcType <> "> = const { std::cell::OnceCell::new() }; } __PURUST_CONST_CTOR.with(|__slot| __slot.get_or_init(|| { std::rc::Rc::new(" <> enumPrefix <> enumName <> "::" <> ctorClean <> mkRenderConstFields unit <> ") }).clone()) }"
                       else
                         "std::rc::Rc::new(" <> mkConstructed unit <> ")"
                     Just name ->
                       let hasValField = not (Array.null values) && Array.any (\i ->
                             let eTy = fromMaybe Any (Array.index ctorArgTysBase i)
                                 eRepr = codegenExprTypeWithValueEnums valueEnums currentMod false eTy
                                 fKind = lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields ctorModStr tyNameStr ctorName i
                             in fKind == EnumFieldDefault && (eRepr == "crate::UnknownType" || eRepr == "purust_core::Value")
                           ) (Array.range 0 (Array.length values - 1))
                       in if hasValField then
                            let staged = Array.mapWithIndex (\i val ->
                                  let subsequent = Array.drop (i + 1) values
                                      disjointTup = disjointTupleMoveVars valueEnums currentMod reuseContext.unboxedVars aliveForFields val subsequent
                                      aliveForV = Set.difference (Set.union aliveForFields (Array.foldl Set.union Set.empty (map freeVariables subsequent))) disjointTup
                                      eTy = fromMaybe Any (Array.index ctorArgTysBase i)
                                      eRepr = codegenExprTypeWithValueEnums valueEnums currentMod false eTy
                                      fKind = lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields ctorModStr tyNameStr ctorName i
                                      isValF = fKind == EnumFieldDefault && (eRepr == "crate::UnknownType" || eRepr == "purust_core::Value")
                                      valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound val
                                      sTag = if isValF then scalarValTag valTy else Nothing
                                      stageTy = case sTag of
                                        Just st -> st.ty
                                        Nothing -> eTy
                                      fCode =
                                        if fKind /= EnumFieldDefault then
                                          emitEnumFieldVal boxCtx bound aliveForV fKind eTy val
                                        else emitDefaultVal boxCtx bound aliveForV stageTy val
                                      tmp = "__ct_v_" <> show i
                                      slotVar = "__ct_sf_" <> show i
                                      ctorArg = case sTag of
                                        Just st -> st.mk <> "(" <> tmp <> ")"
                                        Nothing -> tmp
                                      assignStmt = case sTag of
                                        Just st -> "if let " <> st.pat <> "(ref mut __sn) = *" <> slotVar <> " { *__sn = " <> tmp <> "; } else { std::mem::replace(" <> slotVar <> ", " <> st.mk <> "(" <> tmp <> ")).drop_fast(); } "
                                        Nothing ->
                                          if isValF then "std::mem::replace(" <> slotVar <> ", " <> tmp <> ").drop_fast(); "
                                          else "*" <> slotVar <> " = " <> tmp <> "; "
                                  in { decl: "let " <> tmp <> " = " <> fCode <> "; ", ctorArg, slotVar, assignStmt }
                                ) values
                                ctorExpr = enumPrefix <> enumName <> "::" <> ctorClean <> "(" <> String.joinWith ", " (map _.ctorArg staged) <> ")"
                            in "{ " <> String.joinWith "" (map _.decl staged) <> "let mut _reused = " <> name <> "; " <>
                               "if let std::option::Option::Some(_slot) = std::rc::Rc::get_mut(&mut _reused) { " <>
                               "if let " <> enumPrefix <> enumName <> "::" <> ctorClean <> "(" <> String.joinWith ", " (map _.slotVar staged) <> ") = _slot { " <>
                               String.joinWith "" (map _.assignStmt staged) <> "} else { *_slot = " <> ctorExpr <> "; } _reused } else { std::rc::Rc::new(" <> ctorExpr <> ") } }"
                          else
                            "{ let _rebuilt = " <> mkConstructed unit <> "; let mut _reused = " <> name <> "; " <>
                            "if let std::option::Option::Some(_slot) = std::rc::Rc::get_mut(&mut _reused) { " <>
                            "*_slot = _rebuilt; _reused } else { std::rc::Rc::new(_rebuilt) } }"
                in if isValueEnum valueEnums ctorModule tyNameStr then mkConstructed unit
                   else if Array.null fields then enumPrefix <> enumName <> "::__purust_ctor_" <> ctorClean <> "()"
                   else case identitySource of
                     Just { nm, isAny: false } ->
                       if Set.member nm reuseContext.borrowedRcAdtVars then "std::rc::Rc::clone(" <> nm <> ")"
                       else if Set.member nm alive then nm <> ".clone()" else nm
                     Just { nm, isAny: true } -> "(" <> nm <> ").unwrap_class_shared::<" <> enumPrefix <> enumName <> ">()"
                     Nothing ->
                       let provenIntHit = case map stripCodegenWrappers values of
                             [ NeutralExpr (Lit (LitInt k)) ] -> Map.lookup (Tuple (ctorModStr <> "_" <> ctorClean) k) reuseContext.provenIntCtorVars
                             _ -> Nothing
                       in case provenIntHit, transfer of
                       Just hit, _ ->
                         if hit.isBorrowedRc then "std::rc::Rc::clone(" <> hit.varName <> ")"
                         else if Set.member hit.varName alive then hit.varName <> ".clone()" else hit.varName
                       Nothing, Nothing -> mkFallback unit
                       Nothing, Just { owned, rewritten } ->
                         let fieldBound = bindOwnedFields owned bound
                             representation value = codegenExprTypeWithValueEnums valueEnums currentMod false
                               (inferTypeExpr currentMod aritiesMap globalClassFields fieldBound value)
                             update = do
                               index <- scalarFieldUpdate valueEnums
                                 (codegenExprTypeWithValueEnums valueEnums currentMod false) representation owned rewritten
                               value <- Array.index values index
                               pure { index, value, isValueField: false }
                             valUpdate = do
                               index <- valueFieldUpdate
                                 (codegenExprTypeWithValueEnums valueEnums currentMod false) representation owned rewritten
                               value <- Array.index values index
                               pure { index, value, isValueField: true }
                             chosenUpdate = case update of
                               Just u -> Just u
                               Nothing -> valUpdate
                             mkRebuilt _ = enumPrefix <> enumName <> "::" <> ctorClean <>
                               renderFields fieldBound alive rewritten
                             singleChildUpdate =
                               if not (Set.member ("std::rc::Rc<" <> owned.nativeType <> ">") reuseContext.plainTrees)
                                 || Array.length rewritten /= Array.length owned.types then Nothing
                               else
                                 let
                                   typeRepr = codegenExprTypeWithValueEnums valueEnums currentMod false
                                   isSameSlotLocal nm e = case stripCodegenWrappers e of
                                     NeutralExpr (Local (Just (Ident ln)) _) -> ln == nm
                                     _ -> false
                                   isPureCopyAtom e = case stripCodegenWrappers e of
                                     NeutralExpr (Lit (LitInt _)) -> true
                                     NeutralExpr (Lit (LitNumber _)) -> true
                                     NeutralExpr (Lit (LitBoolean _)) -> true
                                     NeutralExpr (Lit (LitChar _)) -> true
                                     NeutralExpr (CtorSaturated _ _ _ _ fs) -> Array.null fs
                                     NeutralExpr (CtorDef _ _ _ fs) -> Array.null fs
                                     _ -> false
                                   slotKinds = Array.mapWithIndex (\i rw ->
                                     let ty = fromMaybe Any (Array.index owned.types i)
                                         nm = fromMaybe "" (Array.index owned.names i)
                                         tyR = typeRepr ty
                                     in if isSameSlotLocal nm rw && representation rw == tyR then
                                          { i, kind: "same", rw, ty, tyR }
                                        else if copyScalarType valueEnums currentMod ty && isPureCopyAtom rw && representation rw == tyR then
                                          { i, kind: "copy", rw, ty, tyR }
                                        else
                                          { i, kind: "child", rw, ty, tyR }
                                   ) rewritten
                                   childSlots = Array.filter (\s -> s.kind == "child") slotKinds
                                 in case childSlots of
                                   [ cs ]
                                     | String.indexOf (Pattern "std::rc::Rc<") cs.tyR == Just 0
                                     , representation cs.rw == cs.tyR
                                     , Just sib <- Array.find (\s -> s.kind == "same" && s.tyR == cs.tyR) slotKinds ->
                                         let childFvs = freeVariables cs.rw
                                             nonCopyOthersUsed = Array.any (\(Tuple j ty) ->
                                               j /= cs.i
                                                 && not (copyScalarType valueEnums currentMod ty)
                                                 && fromMaybe false (map (\nm -> Set.member nm childFvs) (Array.index owned.names j))
                                             ) (Array.mapWithIndex Tuple owned.types)
                                         in if nonCopyOthersUsed || Set.member owned.source childFvs then Nothing
                                            else Just { childIdx: cs.i, sibIdx: sib.i, childRw: cs.rw, childTy: cs.ty, copyUpdates: Array.filter (\s -> s.kind == "copy") slotKinds }
                                   _ -> Nothing
                             mkElseAfterOwnedFail _ =
                               if source == Just owned.source then "{ std::rc::Rc::new(" <> mkConstructed unit <> ") }"
                               else mkFallback unit
                         in case chosenUpdate of
                           Just { index, value, isValueField: false } ->
                             let valueCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop)
                                   aritiesMap globalClassFields bound aliveForFields false value
                                 pattern = owned.constructor <> "(" <> String.joinWith ", "
                                   (Array.mapWithIndex (\i _ -> if i == index then "_updated_field" else "_") owned.names) <> ")"
                             in "{ let _new_field = " <> valueCode <> "; let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                                "if let std::option::Option::Some(" <> pattern <> ") = std::rc::Rc::get_mut(&mut " <> owned.source <> ") { " <>
                                "*_updated_field = _new_field; " <> owned.source <> " } else " <> mkElseAfterOwnedFail unit <> " }"
                           Just { index, value, isValueField: true } ->
                             let valTy = inferTypeExpr currentMod aritiesMap globalClassFields bound value
                                 sTag = scalarValTag valTy
                                 stageTy = case sTag of
                                   Just st -> st.ty
                                   Nothing -> Any
                                 rawCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop)
                                   aritiesMap globalClassFields bound alive false value
                                 valueCode = boxUnbox renames valueEnums globalClassFields currentMod stageTy valTy rawCode
                                 pattern = owned.constructor <> "(" <> String.joinWith ", "
                                   (Array.mapWithIndex (\i _ -> if i == index then "_updated_field" else "_") owned.names) <> ")"
                                 assignCode = case sTag of
                                   Just st -> "if let " <> st.pat <> "(ref mut __sn) = *_updated_field { *__sn = _new_field; } else { std::mem::replace(_updated_field, " <> st.mk <> "(_new_field)).drop_fast(); }"
                                   Nothing -> "std::mem::replace(_updated_field, _new_field).drop_fast();"
                             in "{ let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                                "if let std::option::Option::Some(" <> pattern <> ") = std::rc::Rc::get_mut(&mut " <> owned.source <> ") { " <>
                                "let _new_field = " <> valueCode <> "; " <> assignCode <> " " <> owned.source <> " } else " <> mkElseAfterOwnedFail unit <> " }"
                           Nothing -> case singleChildUpdate of
                             Just sc ->
                               let fRef i = "_purust_sc_f_" <> show i
                                   pat = owned.constructor <> "(" <> String.joinWith ", " (Array.mapWithIndex (\i _ -> fRef i) owned.names) <> ")"
                                   childFvs = freeVariables sc.childRw
                                   copiedScalars = String.joinWith " " (Array.mapMaybe (\(Tuple i ty) ->
                                     if copyScalarType valueEnums currentMod ty then
                                       Array.index owned.names i >>= \nm ->
                                         if Set.member nm childFvs
                                           then Just ("let mut " <> nm <> " = (*" <> fRef i <> ").clone();")
                                           else Nothing
                                     else Nothing) (Array.mapWithIndex Tuple owned.types))
                                   childNm = fromMaybe "_purust_sc_child" (Array.index owned.names sc.childIdx)
                                   childCodeRaw = emitExpr renames valueEnums currentMod allZeroArity boxCtx (argLoopContext mbLoop) aritiesMap globalClassFields fieldBound alive false sc.childRw
                                   childCode = boxUnbox renames valueEnums globalClassFields currentMod sc.childTy (inferTypeExpr currentMod aritiesMap globalClassFields fieldBound sc.childRw) childCodeRaw
                                   copyAssigns = String.joinWith " " (map (\cu ->
                                     let cCode = emitExpr renames valueEnums currentMod allZeroArity boxCtx Nothing aritiesMap globalClassFields bound alive false cu.rw
                                     in "*" <> fRef cu.i <> " = " <> cCode <> ";") sc.copyUpdates)
                               in "{ let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                                  "if let std::option::Option::Some(" <> pat <> ") = std::rc::Rc::get_mut(&mut " <> owned.source <> ") { " <>
                                  copiedScalars <> " let mut " <> childNm <> " = std::mem::replace(" <> fRef sc.childIdx <> ", (*" <> fRef sc.sibIdx <> ").clone()); " <>
                                  "let _purust_sc_new = " <> childCode <> "; *" <> fRef sc.childIdx <> " = _purust_sc_new; " <> copyAssigns <> " " <> owned.source <> " } else " <> mkElseAfterOwnedFail unit <> " }"
                             Nothing -> "{ let mut " <> owned.source <> " = " <> owned.source <> "; " <>
                               "let _taken = std::rc::Rc::get_mut(&mut " <> owned.source <> ").and_then(|node| node.__purust_take()); " <>
                               "match _taken { std::option::Option::Some(" <> ownedFieldsPattern owned <> ") => { let _rebuilt = " <> mkRebuilt unit <> "; " <>
                               "std::mem::forget(std::mem::replace(std::rc::Rc::get_mut(&mut " <> owned.source <> ").unwrap(), _rebuilt)); " <> owned.source <> " }, " <>
                               "std::option::Option::None => " <> mkFallback unit <> ", _ => unreachable!() } }"

emitCtorDefArm :: ExprCtx -> String -> String -> Array String -> String
emitCtorDefArm { renames, valueEnums, currentMod, reuseContext, aritiesMap, globalClassFields } tyNameStr ctorName fields =
      let rustCtor = "crate::" <> sanitizeIdent tyNameStr <> "::" <> sanitizeIdent ctorName
          len = Array.length fields
          ctorTy = fromMaybe Any (Map.lookup (currentMod <> "_" <> sanitizeIdent ctorName) aritiesMap)
          argTys = extractAllArgTypes ctorTy
          retTy = extractFinalRetType ctorTy
          retTyStr = codegenExprTypeWithValueEnums valueEnums currentMod true retTy
          argNames = Array.mapWithIndex (\i _ -> "a" <> show i) fields
          argsCode = String.joinWith ", " (Array.mapWithIndex (\i a -> "mut " <> a <> ": " <> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index argTys i))) argNames)
          storedArgs = Array.mapWithIndex (\i a ->
            let fk = lookupEnumFieldKindCtx reuseContext renames valueEnums aritiesMap globalClassFields currentMod tyNameStr ctorName i
            in enumFieldStoreFromAbi renames valueEnums globalClassFields currentMod fk a
          ) argNames
          innerCall = if isValueEnum valueEnums currentMod tyNameStr
            then rustCtor <> "(" <> String.joinWith ", " storedArgs <> ")"
            else "std::rc::Rc::new(" <> rustCtor <> "(" <> String.joinWith ", " storedArgs <> "))"
      in if len == 0 then
           if isValueEnum valueEnums currentMod tyNameStr then rustCtor
           else "crate::" <> sanitizeIdent tyNameStr <> "::__purust_ctor_" <> sanitizeIdent ctorName <> "()"
         else if len <= maxNativeFunctionArity then "purust_core::Func" <> show len <> "::Static(|" <> argsCode <> "| -> " <> retTyStr <> " { " <> innerCall <> " } as fn(" <> String.joinWith ", " (map (\i -> codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Array.index argTys i))) (Array.range 0 (len - 1))) <> ") -> " <> retTyStr <> ")"
         else "/* ERROR: Ctor with > 12 fields */ std::rc::Rc::new(" <> rustCtor <> ")"
