-- | Neutral-IR type inference, identifier renaming helpers, argument deduplication, and AST printer.
module Purust.CodeGen.Ir.TypeInfer
  ( applicationResultType
  , replaceIdentifier
  , containsIdentifier
  , printAST
  , inferTypeExpr
  , dedupArgs
  ) where

import Prelude
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), ModuleName(..), Prop(..), ProperName(..), Qualified(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.CodeGen.Ir.AltJoin (annotateScopedResult)
import Purust.CodeGen.TypeRepr (extractAllArgTypes, extractFinalRetType, getTyPrefix, sanitizeIdent, stageNeutralFuncType, stripCodegenWrappers, uncurriedFnArity, unwrapType)

-- A single App can supply parameters of both a function and its result.
applicationResultType :: Int -> ExprType -> ExprType
applicationResultType 0 ty = ty
applicationResultType count ty = case unwrapType ty of
  Func args result ->
    if count < Array.length args then Func (Array.drop count args) result
    else applicationResultType (count - Array.length args) result
  _ -> Any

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

inferTypeExpr :: String -> Map.Map String ExprType -> Map.Map String (Array (Tuple String ExprType)) -> Map.Map String ExprType -> NeutralExpr -> ExprType
inferTypeExpr currentMod aritiesMap globalClassFields bound (NeutralExpr expr) = case expr of
  -- A type application carries a type argument, not the result type. Preserve
  -- closed-record or Effect-inner instantiations when applying a ForAll so
  -- downstream record projections and EffectBind keep concrete shapes without
  -- altering polymorphic Rust value ABIs.
  Syn.TypeApp inner tyArg ->
    let innerTy = inferTypeExpr currentMod aritiesMap globalClassFields bound inner
        substTv tv repl = go
          where
          go = case _ of
            TypeVar v | v == tv -> repl
            ForAll vs b -> if Array.elem tv vs then ForAll vs b else ForAll vs (go b)
            Func ps r -> Func (map go ps) (go r)
            ADT n fqn args -> ADT n fqn (map go args)
            Array a -> Array (go a)
            Record (Row fs tail) -> Record (Row (map (\(Tuple k v) -> Tuple k (go v)) fs) (map go tail))
            other -> other
    in case innerTy of
      ForAll tvs body -> case Array.uncons tvs, unwrapType tyArg of
        Just { head: tv, tail: rest }, Record (Row _ Nothing) ->
          let instBody = substTv tv tyArg body
              inst = if Array.null rest then instBody else ForAll rest instBody
          in case extractFinalRetType inst of
               ADT _ [ "Effect", "Effect" ] _ -> inst
               Record (Row _ Nothing) -> inst
               _ -> innerTy
        _, _ -> innerTy
      _ -> innerTy
  Accessor base (GetProp k) -> 
    let baseTy = inferTypeExpr currentMod aritiesMap globalClassFields bound base
        isUnknownReprRefinement t = case unwrapType t of
          Record (Row _ Nothing) -> true
          Array el | Record (Row _ Nothing) <- unwrapType el -> true
          ADT nm fqn _ ->
            nm == "STRef" || nm == "Ref"
              || nm == "Control.Monad.ST.Internal.STRef"
              || nm == "Control.Monad.ST.Ref.STRef"
              || nm == "Effect.Ref.Ref"
              || fqn == [ "Control", "Monad", "ST", "Internal", "STRef" ]
              || fqn == [ "Control", "Monad", "ST", "Ref", "STRef" ]
              || fqn == [ "Effect", "Ref", "Ref" ]
          _ -> false
        findFieldTy (ADT _ fqn _) =
          let modStr = String.joinWith "_" (Array.dropEnd 1 fqn)
              nameStr = fromMaybe "" (Array.last fqn)
          in case Map.lookup (modStr <> "_" <> nameStr) globalClassFields of
               Just classFields -> case Array.find (\(Tuple fn _) -> fn == k) classFields of
                 Just (Tuple _ t) -> t
                 Nothing -> Any
               Nothing -> Any
        findFieldTy (Record (Row fields Nothing)) =
          case Array.find (\(Tuple fn _) -> fn == k) fields of
            Just (Tuple _ t) | isUnknownReprRefinement t -> t
            _ -> Any
        findFieldTy _ = Any
    in findFieldTy (unwrapType baseTy)
  Accessor base (GetCtorField (Qualified mbMod _) _ _ (Ident ctorName) _ fieldIdx) ->
    let modStr = case mbMod of
          Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
          Nothing -> currentMod
        ctorFqn = modStr <> "_" <> sanitizeIdent ctorName
        fromBaseClosedRec =
          let refineClosed t = case unwrapType t of
                Record (Row _ Nothing) -> t
                _ -> Any
          in case ctorFqn, fieldIdx, unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound base) of
            "Data_Maybe_Just", 0, ADT _ _ [ t ] -> refineClosed t
            "Data_Either_Left", 0, ADT _ _ [ l, _ ] -> refineClosed l
            "Data_Either_Right", 0, ADT _ _ [ _, r ] -> refineClosed r
            "Data_Tuple_Tuple", 0, ADT _ _ [ a, _ ] -> refineClosed a
            "Data_Tuple_Tuple", 1, ADT _ _ [ _, b ] -> refineClosed b
            "Data_List_Types_Cons", 0, ADT _ _ [ a ] -> refineClosed a
            _, _, _ -> Any
    in case Map.lookup ctorFqn aritiesMap of
         Just ctorTy -> 
           let args = extractAllArgTypes ctorTy
           in case Array.index args fieldIdx of
             Just t | unwrapType t /= Any -> t
             _ -> fromBaseClosedRec
         Nothing -> fromBaseClosedRec
  

  App fn args ->
    let baseRes = applicationResultType (NonEmptyArray.length args)
          (inferTypeExpr currentMod aritiesMap globalClassFields bound fn)
    in case stripCodegenWrappers fn, NonEmptyArray.toArray args of
      NeutralExpr (Var q@(Qualified _ (Ident name))), [ _, xs ]
        | (getTyPrefix currentMod q <> sanitizeIdent name) == "Data_Array_sortBy"
        , Array elemTy <- unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs)
        , Record (Row _ Nothing) <- unwrapType elemTy ->
            Array elemTy
      _, _ -> baseRes

  UncurriedApp fn uncurriedArgs -> case stripCodegenWrappers fn, uncurriedArgs of
    NeutralExpr (Var q@(Qualified _ (Ident name))), [ _, _ ]
      | (getTyPrefix currentMod q <> sanitizeIdent name) == "Data_Array_rangeImpl" -> Array Int
    NeutralExpr (Var q@(Qualified _ (Ident name))), [ xs, _ ]
      | (getTyPrefix currentMod q <> sanitizeIdent name) == "Data_Array_unsafeIndexImpl" ->
          case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs) of
            Array Int -> Int
            Array elTy | isPreservableUnknownElem elTy -> elTy
            _ -> Any
    NeutralExpr (Var q@(Qualified _ (Ident name))), [ _, _, xs, _ ]
      | (getTyPrefix currentMod q <> sanitizeIdent name) == "Data_Array_indexImpl"
      , Array elemTy <- unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs)
      , Record (Row _ Nothing) <- unwrapType elemTy ->
          ADT "Maybe" [ "Data", "Maybe", "Maybe" ] [ elemTy ]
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
      ADT _ [ "Control", "Monad", "ST", "Uncurried", nm ] typeArgs
        | SCU.indexOf (Pattern "STFn") nm == Just 0
        , Just retTy <- Array.last typeArgs
        , Just regTy <- Array.index typeArgs (Array.length typeArgs - 2) ->
            ADT "ST" [ "Control", "Monad", "ST", "Internal", "ST" ] [ regTy, retTy ]
      ADT _ [ "Effect", "Uncurried", nm ] typeArgs
        | SCU.indexOf (Pattern "EffectFn") nm == Just 0
        , Just retTy <- Array.last typeArgs ->
            ADT "Effect" [ "Effect", "Effect" ] [ retTy ]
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
        isDiverging e = case stripCodegenWrappers e of
          NeutralExpr (Fail _) -> true
          _ -> false
        branchArr = NonEmptyArray.toArray branches
        firstNonDivArmTy _ =
          Array.findMap (\(Pair _ b) -> if isDiverging b then Nothing else Just (inferTypeExpr currentMod aritiesMap globalClassFields bound b)) branchArr
    in case defTy of
      Any ->
        if isDiverging def then fromMaybe Any (firstNonDivArmTy unit)
        else case firstNonDivArmTy unit of
          Just t -> case unwrapType t of
            Func _ _ -> Any
            _ -> t
          Nothing -> Any
      _ -> case unwrapType defTy of
        Func _ _ | Array.any (\(Pair _ b) -> not (isDiverging b) && unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound b) == Any) branchArr -> Any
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
          TypeVar _, _ -> innerTy
          Record (Row _ (Just _)), Record (Row _ Nothing) -> innerTy
          _, Any -> ty
          Func _ _, Func _ _ -> case stripTyped inner of
            NeutralExpr (Abs _ _) -> stageNeutralFuncType (stripTyped inner) ty
            NeutralExpr (UncurriedAbs _ _) -> ty
            NeutralExpr (UncurriedEffectAbs _ _) -> ty
            -- A global alias can instantiate a polymorphic result as another
            -- function. Keep its TAST signature so boxUnbox adapts the arity.
            NeutralExpr (Var _) -> ty
            -- Keep the inner Rust function representation for locals, calls,
            -- projections, etc. so Typed annotations do not allocate an eager
            -- adapter closure that a caller immediately adapts back.
            _ -> innerTy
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
  Let Nothing lvl val body -> inferTypeExpr currentMod aritiesMap globalClassFields (Map.insert ("lvl_" <> show (unwrap lvl)) (inferTypeExpr currentMod aritiesMap globalClassFields bound val) bound) body
  Update base _ -> inferTypeExpr currentMod aritiesMap globalClassFields bound base

  PrimOp (Op2 OpArrayIndex xs _) ->
    case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound xs) of
      Array Int -> Int
      Array Number -> Number
      Array elTy | isPreservableUnknownElem elTy -> elTy
      _ -> Any
  Accessor base (GetIndex _) ->
    case unwrapType (inferTypeExpr currentMod aritiesMap globalClassFields bound base) of
      Array Int -> Int
      Array Number -> Number
      Array elTy | isPreservableUnknownElem elTy -> elTy
      _ -> Any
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
    LitRecord props ->
      if Array.null props then Any
      else Record (Row (map (\(Prop k v) -> Tuple k (inferTypeExpr currentMod aritiesMap globalClassFields bound v)) props) Nothing)
    _ -> Any
  _ -> Any

isPreservableUnknownElem :: ExprType -> Boolean
isPreservableUnknownElem t = case unwrapType t of
  Record (Row _ Nothing) -> true
  Array _ -> true
  _ -> false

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

-- | Match `let t = (travDict.traverse)(stateIdApp, f, x) in ... t(st) ...`
-- | when `t` is applied exactly once to a state argument and rewrite the call
-- | to a 4-arg application `(travDict.traverse)(stateIdApp, f, x, st)` so
-- | `emitDirectStateIdTraverse` lowers it to direct state-threading code.
