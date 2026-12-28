-- | Pre-sized String and StackStr concatenation chain emission.
module Purust.CodeGen.Expr.StringAppendEmit
  ( emitStringAppendChain
  , tryEmitStackStrAppend
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.StringLiteralEmit (emitPushLitIntoStackStr, emitPushLitIntoString)
import Purust.Utf16 (rustStrLiteral)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (ArrayIntrinsic(..), EmitExprFn, LoopContext, ReuseContext, UnboxedRetKind(..), WorklistSlotKind(..))
import Purust.CodeGen.ReuseContextOps (arenaEnumForVar, borrowValueLocalExpr, isArenaLocalVar, isArenaRcInVar, isDirectValueLocal)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, boxUnbox, codegenExprTypeWithValueEnums, directCallName, extractAllArgTypes, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Expr.StringIntoCall (tryEmitStringIntoCall)
import Purust.CodeGen.Array.EmitSort (emitArraySort)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (argLoopContext)

emitStringAppendChain ::
  EmitExprFn ->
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
emitStringAppendChain emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive lhs rhs =
  let
    flatten e = case stripCodegenWrappers e of
      NeutralExpr (PrimOp (Op2 OpStringAppend x y)) -> flatten x <> flatten y
      NeutralExpr (Lit (LitString "")) -> []
      _ -> [ e ]
    parts = flatten lhs <> flatten rhs
  in case parts of
    [] -> "purust_core::PursString::new()"
    [ single ] ->
      let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive false single
      in boxUnbox renames valueEnums globalClassFields currentMod String (inferTypeExpr currentMod aritiesMap globalClassFields bound single) raw
    _ ->
      let
        partsFree = map freeVariables parts
        matchShowCall e = case stripCodegenWrappers e of
          NeutralExpr (App f as) -> case directCallName currentMod f, NonEmptyArray.toArray as of
            Just "Data_Show_showIntImpl", [ a ] -> Just { kind: "int", arg: a }
            Just "Data_Show_showNumberImpl", [ a ] -> Just { kind: "num", arg: a }
            Just "Data_Show_showCharImpl", [ a ] -> Just { kind: "char", arg: a }
            Just "Data_Show_showStringImpl", [ a ] -> Just { kind: "str", arg: a }
            Just "Data_String_CodeUnits_singleton", [ a ] -> Just { kind: "raw_char", arg: a }
            _, _ -> Nothing
          _ -> Nothing
        matchLitStrBranch e = case stripCodegenWrappers e of
          NeutralExpr (Branch pairs def) ->
            let extractLit arm = case stripCodegenWrappers arm of
                  NeutralExpr (Lit (LitString s)) -> Just s
                  _ -> Nothing
            in do
              pLits <- traverse (\(Pair c b) -> map (Tuple c) (extractLit b)) pairs
              dLit <- extractLit def
              pure { pairs: pLits, def: dLit }
          _ -> Nothing
        isSpecialLocal nm =
          Map.member nm reuseContext.unboxedVars
            || Map.member nm reuseContext.borrowedTupleVars
            || Map.member nm reuseContext.stackListParams
            || Map.member nm reuseContext.twoListQueues
            || Map.member nm reuseContext.snocVecParams
            || Map.member nm reuseContext.snocStrParams
            || Map.member nm reuseContext.worklistTupleParams
            || Map.member nm reuseContext.linearLoopMaps
            || Map.member nm reuseContext.unboxedRecStateVars
            || Map.member nm reuseContext.directRecPtrVars
            || Map.member nm reuseContext.scalarizedRecExitVars
            || Map.member nm reuseContext.unboxedTupleElemVars
        unboxedFieldStrBorrow fTy refVar =
          let fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
          in if fRepr == "purust_core::PursString" || fRepr == "String" then Just (refVar <> ".as_str()")
             else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then Just (refVar <> ".unwrap_string_ref()")
             else Nothing
        matchCtorStrField sArg = case stripCodegenWrappers sArg of
          NeutralExpr (Accessor base (GetCtorField (Qualified mbMod _) _ (ProperName tyNameStr) (Ident ctorName) _ fieldIdx))
            | Just bNm <- localVarName base ->
                let modName = case mbMod of
                      Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                      Nothing -> currentMod
                    cName = sanitizeIdent ctorName
                in case Map.lookup bNm reuseContext.unboxedTupleElemVars of
                  Just wlEl | modName == "Data_Tuple" && cName == "Tuple" && fieldIdx == 0 && wlEl.fstKind == WlString ->
                    Just { baseVar: bNm, borrowExpr: wlEl.fstVar <> ".as_str()" }
                  Just wlEl | modName == "Data_Tuple" && cName == "Tuple" && fieldIdx == 1 && wlEl.sndKind == WlString ->
                    Just { baseVar: bNm, borrowExpr: wlEl.sndVar <> ".as_str()" }
                  Just _ -> Nothing
                  Nothing -> case Map.lookup bNm reuseContext.borrowedTupleVars of
                    Just tv | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                      if fieldIdx == 0 && tv.kIsStr then Just { baseVar: bNm, borrowExpr: tv.kVar }
                      else Just { baseVar: bNm, borrowExpr: "(" <> (if fieldIdx == 0 then tv.kVar else tv.vVar) <> ").unwrap_string_ref()" }
                    Just _ -> Nothing
                    Nothing -> case Map.lookup bNm reuseContext.unboxedVars of
                      Just (UnboxedMaybe fTy) | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                        map (\fb -> { baseVar: bNm, borrowExpr: "{ match &" <> bNm <> " { std::option::Option::Some(ref __f) => " <> fb <> ", _ => unreachable!() } }" }) (unboxedFieldStrBorrow fTy "__f")
                      Just UnboxedMaybeRef | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                        Just { baseVar: bNm, borrowExpr: "{ match " <> bNm <> " { std::option::Option::Some(__f) => __f.unwrap_string_ref(), _ => unreachable!() } }" }
                      Just UnboxedMaybeStrRef | modName == "Data_Maybe" && cName == "Just" && fieldIdx == 0 ->
                        Just { baseVar: bNm, borrowExpr: "{ match " <> bNm <> " { std::option::Option::Some(__f) => __f, _ => unreachable!() } }" }
                      Just (UnboxedEither _ rTy) | modName == "Data_Either" && cName == "Right" && fieldIdx == 0 ->
                        map (\fb -> { baseVar: bNm, borrowExpr: "{ match &" <> bNm <> " { std::result::Result::Ok(ref __f) => " <> fb <> ", _ => unreachable!() } }" }) (unboxedFieldStrBorrow rTy "__f")
                      Just (UnboxedEither lTy _) | modName == "Data_Either" && cName == "Left" && fieldIdx == 0 ->
                        map (\fb -> { baseVar: bNm, borrowExpr: "{ match &" <> bNm <> " { std::result::Result::Err(ref __f) => " <> fb <> ", _ => unreachable!() } }" }) (unboxedFieldStrBorrow lTy "__f")
                      Just (UnboxedEitherTuple lTy _ _) | modName == "Data_Either" && cName == "Left" && fieldIdx == 0 ->
                        map (\fb -> { baseVar: bNm, borrowExpr: "{ match &" <> bNm <> " { std::result::Result::Err(ref __f) => " <> fb <> ", _ => unreachable!() } }" }) (unboxedFieldStrBorrow lTy "__f")
                      Just (UnboxedTuple t0 t1) | modName == "Data_Tuple" && cName == "Tuple" && (fieldIdx == 0 || fieldIdx == 1) ->
                        let fTy = if fieldIdx == 0 then t0 else t1
                            fRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fTy
                        in if fRepr == "purust_core::PursString" || fRepr == "String" then
                             Just { baseVar: bNm, borrowExpr: "(" <> bNm <> ")." <> show fieldIdx <> ".as_str()" }
                           else if fRepr == "crate::UnknownType" || fRepr == "purust_core::Value" then
                             Just { baseVar: bNm, borrowExpr: "(" <> bNm <> ")." <> show fieldIdx <> ".unwrap_string_ref()" }
                           else Nothing
                      Just (UnboxedAdt u) | modName == u.modName, Just fs <- Map.lookup cName u.ctors, Just fTy <- Array.index fs fieldIdx ->
                        let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                        in map (\fb -> { baseVar: bNm, borrowExpr: "{ match &" <> bNm <> " { crate::" <> u.tyName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fb <> ", _ => unreachable!() } }" }) (unboxedFieldStrBorrow fTy "__f")
                      Just _ -> Nothing
                      Nothing ->
                        if isSpecialLocal bNm then Nothing
                        else case Map.lookup bNm bound of
                          Nothing -> Nothing
                          Just bTy ->
                            let baseEnumName = if modName == currentMod then "crate::" <> sanitizeIdent tyNameStr else "Purs_" <> modName <> "::" <> sanitizeIdent tyNameStr
                                enumName = arenaEnumForVar reuseContext.activeArena bNm baseEnumName
                                ctorFqn = modName <> "_" <> cName
                                fieldTy = case Map.lookup ctorFqn aritiesMap of
                                  Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fieldIdx)
                                  Nothing -> Any
                                fieldRepr = codegenExprTypeWithValueEnums valueEnums currentMod false fieldTy
                                bRepr = codegenExprTypeWithValueEnums valueEnums currentMod false bTy
                                isRc = bRepr == ("std::rc::Rc<" <> baseEnumName <> ">")
                                isBorrowed = Set.member bNm reuseContext.borrowedAdtVars || isArenaLocalVar reuseContext.activeArena bNm || isArenaRcInVar reuseContext.activeArena bNm
                                fExpr = if fieldRepr == "purust_core::PursString" || fieldRepr == "String" then "(&**__f)"
                                        else if fieldRepr == "crate::UnknownType" || fieldRepr == "purust_core::Value" then "__f.unwrap_string_ref()"
                                        else ""
                            in if fExpr /= "" && not (modName == "Data_Map_Internal" && tyNameStr == "Map") && (isRc || isBorrowed) then
                                 let matchArgs = String.joinWith ", " (map (\idx -> if idx == fieldIdx then "ref __f" else "_") (Array.range 0 fieldIdx)) <> ", .."
                                     baseRef = if isBorrowed then bNm else "(" <> bNm <> ").as_ref()"
                                 in Just { baseVar: bNm, borrowExpr: "{ match " <> baseRef <> " { " <> enumName <> "::" <> cName <> "(" <> matchArgs <> ") => " <> fExpr <> ", _ => unreachable!() } }" }
                               else Nothing
          _ -> Nothing
        -- Variables borrowed directly in `pushes` must stay alive through all `decls`.
        pushBorrowVars = Array.foldl (\acc p -> case matchShowCall p of
          Just { kind: "str", arg } -> case localVarName arg of
            Just nm -> Set.insert nm acc
            Nothing -> case matchCtorStrField arg of
              Just cf -> Set.insert cf.baseVar acc
              Nothing -> acc
          _ -> case stripCodegenWrappers p of
            NeutralExpr (App f as)
              | Just fNm <- directCallName currentMod f
              , Just spec <- Map.lookup fNm reuseContext.stringIntoFns
              , NonEmptyArray.length as == spec.arity ->
                  Set.union acc (freeVariables p)
            NeutralExpr (App f as)
              | Just (FoldMapStringArray _) <- arrayIntrinsicCall currentMod false f (NonEmptyArray.toArray as) ->
                  Set.union acc (freeVariables p)
            NeutralExpr (App f as)
              | Just (JoinWithMapArray _) <- arrayIntrinsicCall currentMod false f (NonEmptyArray.toArray as) ->
                  Set.union acc (freeVariables p)
            NeutralExpr (App f as)
              | Just "Data_String_Common_joinWith" <- directCallName currentMod f
              , [ sepE, arrE ] <- NonEmptyArray.toArray as ->
                  let sepV = fromMaybe Set.empty (map Set.singleton (localVarName sepE))
                      arrV = fromMaybe Set.empty (map Set.singleton (localVarName arrE))
                  in Set.unions [ acc, sepV, arrV ]
            NeutralExpr (App f as)
              | Just arrE <- (case directCallName currentMod f, NonEmptyArray.toArray as of
                  Just "Data_String_CodePoints_fromCodePointArray", [ a ] -> Just a
                  Just "Data_String_CodePoints__fromCodePointArray", [ _, a ] -> Just a
                  _, _ -> Nothing) ->
                  fromMaybe acc (map (\nm -> Set.insert nm acc) (localVarName arrE))
            _ -> case localVarName p of
              Just nm | Set.member nm reuseContext.borrowedStrVars || (not (isSpecialLocal nm) && map unwrapType (Map.lookup nm bound) == Just String) -> Set.insert nm acc
              _ -> acc
        ) Set.empty parts
        aliveBase = Set.union alive pushBorrowVars
        partInfos = Array.mapWithIndex (\i p ->
          let subsequent = Array.drop (i + 1) partsFree
              subVars = Array.foldl Set.union Set.empty subsequent
              aliveForP = Set.union aliveBase subVars
              varName = "__sp_" <> show i
          in case stripCodegenWrappers p of
            NeutralExpr (Lit (LitString s)) ->
              let lit = rustStrLiteral s
              in { decl: "", cap: lit <> ".len()", push: "    " <> emitPushLitIntoString "__sb" "&mut *__sb" s <> "\n" }
            _ -> case matchShowCall p of
              Just { kind: "int", arg } ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Int ty raw
                in { decl: "    let " <> varName <> ": i64 = " <> valCode <> ";\n"
                   , cap: "12"
                   , push: "    purust_core::purust_show_int_into(&mut *__sb, " <> varName <> ");\n"
                   }
              Just { kind: "num", arg } ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Number ty raw
                in { decl: "    let " <> varName <> ": f64 = " <> valCode <> ";\n"
                   , cap: "24"
                   , push: "    purust_core::purust_show_number_into(&mut *__sb, " <> varName <> ");\n"
                   }
              Just { kind: "char", arg } ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Char ty raw
                in { decl: "    let " <> varName <> ": char = " <> valCode <> ";\n"
                   , cap: "6"
                   , push: "    purust_core::purust_show_char_into(&mut *__sb, " <> varName <> ");\n"
                   }
              Just { kind: "raw_char", arg } ->
                let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                    ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                    valCode = boxUnbox renames valueEnums globalClassFields currentMod Char ty raw
                in { decl: "    let " <> varName <> ": char = " <> valCode <> ";\n"
                   , cap: "4"
                   , push: "    __sb.push(" <> varName <> ");\n"
                   }
              Just { kind: "str", arg } ->
                case stripCodegenWrappers arg of
                  NeutralExpr (Lit (LitString s)) ->
                    let lit = rustStrLiteral s
                    in { decl: "", cap: "(" <> lit <> ".len() + 2)", push: "    purust_core::purust_show_string_into(&mut *__sb, " <> lit <> ");\n" }
                  _ -> case localVarName arg of
                    Just nm | Set.member nm reuseContext.borrowedStrVars ->
                      { decl: "", cap: "(" <> nm <> ".len() + 2)", push: "    purust_core::purust_show_string_into(&mut *__sb, " <> nm <> ");\n" }
                    Just nm | not (isSpecialLocal nm) && map unwrapType (Map.lookup nm bound) == Just String ->
                      { decl: "", cap: "(" <> nm <> ".len() + 2)", push: "    purust_core::purust_show_string_into(&mut *__sb, " <> nm <> ".as_str());\n" }
                    Just nm | not (isSpecialLocal nm) && map unwrapType (Map.lookup nm bound) == Just Any ->
                      { decl: "", cap: "(" <> nm <> ".unwrap_string_ref().len() + 2)", push: "    purust_core::purust_show_string_into(&mut *__sb, " <> nm <> ".unwrap_string_ref());\n" }
                    _ -> case matchCtorStrField arg of
                      Just cf ->
                        { decl: "    let " <> varName <> ": &str = " <> cf.borrowExpr <> ";\n"
                        , cap: "(" <> varName <> ".len() + 2)"
                        , push: "    purust_core::purust_show_string_into(&mut *__sb, " <> varName <> ");\n"
                        }
                      Nothing ->
                        let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                            ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                            strCode = boxUnbox renames valueEnums globalClassFields currentMod String ty raw
                        in { decl: "    let " <> varName <> ": purust_core::PursString = " <> strCode <> ";\n"
                           , cap: "(" <> varName <> ".len() + 2)"
                           , push: "    purust_core::purust_show_string_into(&mut *__sb, " <> varName <> ".as_str());\n"
                           }
              _ -> case matchLitStrBranch p of
                Just br ->
                  let pairArr = NonEmptyArray.toArray br.pairs
                      condFvs = map (\(Tuple c _) -> freeVariables c) pairArr
                      conds = Array.mapWithIndex (\ci (Tuple c s) ->
                        let restCondVars = Array.foldl Set.union Set.empty (Array.drop (ci + 1) condFvs)
                            cRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound (Set.union aliveForP restCondVars) false c
                            cTy = inferTypeExpr currentMod aritiesMap globalClassFields bound c
                            cBool = boxUnbox renames valueEnums globalClassFields currentMod Boolean cTy cRaw
                        in "if " <> cBool <> " { " <> rustStrLiteral s <> " }") pairArr
                      brExpr = String.joinWith " else " conds <> " else { " <> rustStrLiteral br.def <> " }"
                  in { decl: "    let " <> varName <> ": &str = " <> brExpr <> ";\n"
                     , cap: varName <> ".len()"
                     , push: "    __sb.push_str(" <> varName <> ");\n"
                     }
                Nothing -> case stripCodegenWrappers p of
                  NeutralExpr (App f as)
                    | Just intr@(FoldMapStringArray _) <- arrayIntrinsicCall currentMod false f (NonEmptyArray.toArray as) ->
                        let pushCode = emitArraySort emitExpr renames valueEnums currentMod allZeroArity (reuseContext { targetStrOut = Just "&mut *__sb" }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP String intr
                        in { decl: "", cap: "32", push: "    " <> pushCode <> ";\n" }
                  NeutralExpr (App f as)
                    | Just intr@(JoinWithMapArray _) <- arrayIntrinsicCall currentMod false f (NonEmptyArray.toArray as) ->
                        let pushCode = emitArraySort emitExpr renames valueEnums currentMod allZeroArity (reuseContext { targetStrOut = Just "&mut *__sb" }) (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP String intr
                        in { decl: "", cap: "32", push: "    " <> pushCode <> ";\n" }
                  NeutralExpr (App f as)
                    | Just "Data_String_Common_joinWith" <- directCallName currentMod f
                    , [ sepE, arrE ] <- NonEmptyArray.toArray as ->
                        case localVarName arrE >>= \fnm -> Map.lookup fnm reuseContext.strBuilderFrozenVars of
                          Just fb ->
                            { decl: "", cap: fb.sbVar <> ".len()", push: if fb.isDirectOut then "" else "    __sb.push_str(" <> fb.sbVar <> ".as_str());\n" }
                          Nothing ->
                            let sepAlive = Set.union aliveForP (freeVariables arrE)
                                sepInfo = case stripCodegenWrappers sepE of
                                  NeutralExpr (Lit (LitString s)) -> { decl: "", ref: rustStrLiteral s }
                                  _ -> case localVarName sepE of
                                    Just nm | Set.member nm reuseContext.borrowedStrVars -> { decl: "", ref: nm }
                                    Just nm | not (isSpecialLocal nm) && map unwrapType (Map.lookup nm bound) == Just String -> { decl: "", ref: nm <> ".as_str()" }
                                    _ ->
                                      let sRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound sepAlive false sepE
                                          sTy = inferTypeExpr currentMod aritiesMap globalClassFields bound sepE
                                          sOwned = boxUnbox renames valueEnums globalClassFields currentMod String sTy sRaw
                                          sVar = varName <> "_sep"
                                      in { decl: "    let " <> sVar <> ": purust_core::PursString = " <> sOwned <> ";\n", ref: sVar <> ".as_str()" }
                                arrInfo = case localVarName arrE of
                                  Just nm | isDirectValueLocal reuseContext nm && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup nm bound) == Just "crate::UnknownType" ->
                                    { decl: "", ref: borrowValueLocalExpr reuseContext nm }
                                  _ ->
                                    let aRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arrE
                                        aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arrE
                                        aVal = boxUnbox renames valueEnums globalClassFields currentMod Any aTy aRaw
                                        aVar = varName <> "_arr"
                                    in { decl: "    let " <> aVar <> ": crate::UnknownType = " <> aVal <> ";\n", ref: "&" <> aVar }
                            in { decl: sepInfo.decl <> arrInfo.decl
                               , cap: "32"
                               , push: "    purust_core::purust_str_join_with_into(&mut *__sb, " <> sepInfo.ref <> ", " <> arrInfo.ref <> ");\n"
                               }
                  NeutralExpr (App f as)
                    | Just arrE <- (case directCallName currentMod f, NonEmptyArray.toArray as of
                        Just "Data_String_CodePoints_fromCodePointArray", [ a ] -> Just a
                        Just "Data_String_CodePoints__fromCodePointArray", [ _, a ] -> Just a
                        _, _ -> Nothing) ->
                        case localVarName arrE >>= \fnm -> Map.lookup fnm reuseContext.cpBuilderFrozenVars of
                          Just cpVar ->
                            { decl: "", cap: "32", push: "    (" <> cpVar <> ").finish_into(&mut *__sb);\n" }
                          Nothing ->
                            let arrInfo = case localVarName arrE of
                                  Just nm | isDirectValueLocal reuseContext nm && map (codegenExprTypeWithValueEnums valueEnums currentMod false) (Map.lookup nm bound) == Just "crate::UnknownType" ->
                                    { decl: "", ref: borrowValueLocalExpr reuseContext nm }
                                  _ ->
                                    let aRaw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arrE
                                        aTy = inferTypeExpr currentMod aritiesMap globalClassFields bound arrE
                                        aVal = boxUnbox renames valueEnums globalClassFields currentMod Any aTy aRaw
                                        aVar = varName <> "_cps"
                                    in { decl: "    let " <> aVar <> ": crate::UnknownType = " <> aVal <> ";\n", ref: "&" <> aVar }
                            in { decl: arrInfo.decl
                               , cap: "32"
                               , push: "    purust_core::purust_from_code_point_array_into(&mut *__sb, " <> arrInfo.ref <> ");\n"
                               }
                  NeutralExpr (App f as)
                    | Just fNm <- directCallName currentMod f
                    , asArr <- NonEmptyArray.toArray as
                    , calleeDefArgs <- fromMaybe [] (map extractAllArgTypes (Map.lookup fNm aritiesMap))
                    , Just intoStmt <- tryEmitStringIntoCall
                        { emitExpr, renames, valueEnums, modNameStr: currentMod, allZeroArity
                        , reuseContext, argBaseCtx: reuseContext { targetArrayPush = Nothing, targetUnboxedRet = Nothing, targetStrOut = Nothing }
                        , mbLoop: argLoopContext mbLoop, aritiesMap, globalClassFields, bound, alive: aliveForP
                        , calleeDefArgs, argsArray: asArr, argsFree: map freeVariables asArr, isTco: false
                        } "&mut *__sb" fNm ->
                        { decl: "", cap: "32", push: "    " <> intoStmt <> "\n" }
                  _ -> case localVarName p of
                    Just nm | Set.member nm reuseContext.borrowedStrVars ->
                      { decl: "", cap: nm <> ".len()", push: "    __sb.push_str(" <> nm <> ");\n" }
                    Just nm | not (isSpecialLocal nm) && map unwrapType (Map.lookup nm bound) == Just String ->
                      { decl: "", cap: nm <> ".len()", push: "    __sb.push_str(" <> nm <> ".as_str());\n" }
                    _ ->
                      let pTy = inferTypeExpr currentMod aritiesMap globalClassFields bound p
                          raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false p
                          strCode = boxUnbox renames valueEnums globalClassFields currentMod String pTy raw
                      in { decl: "    let " <> varName <> ": purust_core::PursString = " <> strCode <> ";\n"
                         , cap: varName <> ".len()"
                         , push: "    __sb.push_str(" <> varName <> ".as_str());\n"
                         }
        ) parts
        inPlaceOwner = case Array.uncons parts of
          Just { head: p0, tail: restParts }
            | Just v0 <- localVarName p0
            , not (isSpecialLocal v0)
            , map unwrapType (Map.lookup v0 bound) == Just String
            , not (Set.member v0 reuseContext.borrowedStrVars)
            , not (Set.member v0 reuseContext.stackStrVars)
            , not (Set.member v0 alive)
            , not (Array.any (\rp -> Set.member v0 (freeVariables rp)) restParts) -> Just v0
          _ -> Nothing
        decls = case inPlaceOwner of
          Just _ -> String.joinWith "" (map _.decl (Array.drop 1 partInfos))
          Nothing -> String.joinWith "" (map _.decl partInfos)
        capSum = String.joinWith " + " (map _.cap partInfos)
        pushes = case inPlaceOwner of
          Just _ -> String.joinWith "" (map _.push (Array.drop 1 partInfos))
          Nothing -> String.joinWith "" (map _.push partInfos)
      in case inPlaceOwner of
        Just v0 -> "{\n" <> decls <> "    (" <> v0 <> ").with_append(|__sb| {\n" <> pushes <> "    })\n}"
        Nothing -> "{\n" <> decls <> "    purust_core::PursString::with_build_cap(" <> capSum <> ", |__sb| {\n" <> pushes <> "    })\n}"

tryEmitStackStrAppend ::
  EmitExprFn ->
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
  Maybe String
tryEmitStackStrAppend emitExpr renames valueEnums currentMod allZeroArity reuseContext mbLoop aritiesMap globalClassFields bound alive valExpr =
  case stripCodegenWrappers valExpr of
    NeutralExpr (PrimOp (Op2 OpStringAppend lhs rhs)) ->
      let
        flatten e = case stripCodegenWrappers e of
          NeutralExpr (PrimOp (Op2 OpStringAppend x y)) -> flatten x <> flatten y
          NeutralExpr (Lit (LitString "")) -> []
          _ -> [ e ]
        parts = flatten lhs <> flatten rhs
        hasInPlaceOwner = case Array.uncons parts of
          Just { head: p0, tail: restParts }
            | Just v0 <- localVarName p0
            , map unwrapType (Map.lookup v0 bound) == Just String
            , not (Set.member v0 reuseContext.borrowedStrVars)
            , not (Set.member v0 reuseContext.stackStrVars)
            , not (Set.member v0 alive)
            , not (Array.any (\rp -> Set.member v0 (freeVariables rp)) restParts) -> true
          _ -> false
      in if Array.length parts < 2 || hasInPlaceOwner then Nothing
         else
           let
             partsFree = map freeVariables parts
             matchRawChar e = case stripCodegenWrappers e of
               NeutralExpr (App f as) -> case directCallName currentMod f, NonEmptyArray.toArray as of
                 Just "Data_String_CodeUnits_singleton", [ a ] -> Just a
                 _, _ -> Nothing
               _ -> Nothing
             pushBorrowVars = Array.foldl (\acc p -> case localVarName p of
               Just nm | Set.member nm reuseContext.borrowedStrVars || Set.member nm reuseContext.stackStrVars || (not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String) -> Set.insert nm acc
               _ -> acc) Set.empty parts
             aliveBase = Set.union alive pushBorrowVars
             partInfos = Array.mapWithIndex (\i p ->
               let subsequent = Array.drop (i + 1) partsFree
                   subVars = Array.foldl Set.union Set.empty subsequent
                   aliveForP = Set.union aliveBase subVars
                   varName = "__sp_" <> show i
               in case stripCodegenWrappers p of
                 NeutralExpr (Lit (LitString s)) ->
                   { decl: "", push: "    " <> emitPushLitIntoStackStr "__sb" s <> "\n", sliceExpr: Just (rustStrLiteral s), charExpr: Nothing }
                 _ -> case matchRawChar p of
                   Just arg ->
                     let raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false arg
                         ty = inferTypeExpr currentMod aritiesMap globalClassFields bound arg
                         valCode = boxUnbox renames valueEnums globalClassFields currentMod Char ty raw
                     in { decl: "    let " <> varName <> ": char = " <> valCode <> ";\n"
                        , push: "    __sb.push(" <> varName <> ");\n"
                        , sliceExpr: Nothing
                        , charExpr: Just varName
                        }
                   Nothing -> case localVarName p of
                     Just nm | Set.member nm reuseContext.borrowedStrVars ->
                       { decl: "", push: "    __sb.push_str(" <> nm <> ");\n", sliceExpr: Just nm, charExpr: Nothing }
                     Just nm | Set.member nm reuseContext.stackStrVars || (not (Map.member nm reuseContext.unboxedVars) && map unwrapType (Map.lookup nm bound) == Just String) ->
                       { decl: "", push: "    __sb.push_str(" <> nm <> ".as_str());\n", sliceExpr: Just (nm <> ".as_str()"), charExpr: Nothing }
                     _ ->
                       let pTy = inferTypeExpr currentMod aritiesMap globalClassFields bound p
                           raw = emitExpr renames valueEnums currentMod allZeroArity reuseContext (argLoopContext mbLoop) aritiesMap globalClassFields bound aliveForP false p
                           strCode = boxUnbox renames valueEnums globalClassFields currentMod String pTy raw
                       in { decl: "    let " <> varName <> ": purust_core::PursString = " <> strCode <> ";\n"
                          , push: "    __sb.push_str(" <> varName <> ".as_str());\n"
                          , sliceExpr: Just (varName <> ".as_str()")
                          , charExpr: Nothing
                          }
             ) parts
             decls = String.joinWith "" (map _.decl partInfos)
             pushes = String.joinWith "" (map _.push partInfos)
           in case partInfos of
             [ p0, p1, p2 ]
               | Just s0 <- p0.sliceExpr
               , Just c1 <- p1.charExpr
               , Just s2 <- p2.sliceExpr ->
                   Just ("{\n" <> decls <> "    purust_core::StackStr::<64>::from_str_char_str(" <> s0 <> ", " <> c1 <> ", " <> s2 <> ")\n}")
             _ ->
               Just ("{\n" <> decls <> "    let mut __sb = purust_core::StackStr::<64>::new();\n" <> pushes <> "    __sb\n}")
    _ -> Nothing
