-- | Static-slice constant CAF arrays, inline constant record CAFs, and
-- | non-escaping local literal array stack-promotion analysis.
module Purust.CodeGen.Array.ConstSliceOpt
  ( computeConstStaticSliceCafs
  , isPureConstInlineRecord
  , onlyUsedAsStackArray
  ) where

import Prelude
import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Analysis.RecordLayouts (RecordFieldKind(..), TypedRecordLayouts, isInlineCopyRecord, lookupRecordFieldKind, resolveSpecializedRecordStruct)
import Purust.CodeGen.Ir.Analysis (matchFusedOptCall)
import Purust.CodeGen.TypeRepr (directCallName, exprChildren, exprMentionsVar, inlineJoinThunk, localIdentOf, localVarName, recordFieldIdent, recordStructName, sanitizeIdent, stripCodegenWrappers)
import Purust.Utf16 (rustCharLiteral)
import Purust.CodeGen.Types (FusedOptCall(..))

type ConstStaticSliceInfo = { kind :: String, elemRustTy :: String, staticLit :: String }

formatConstF64 :: Number -> String
formatConstF64 n
  | n /= n = "f64::NAN"
  | n == 1.0 / 0.0 = "f64::INFINITY"
  | n == -(1.0 / 0.0) = "f64::NEG_INFINITY"
  | n == 0.0 && 1.0 / n < 0.0 = "-0.0_f64"
  | otherwise = show n

formatConstI32 :: Int -> String
formatConstI32 i = "((" <> show i <> "_i64) as i32)"

scalarLitExprType :: NeutralExpr -> Maybe ExprType
scalarLitExprType e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitInt _)) -> Just Int
  NeutralExpr (Lit (LitNumber _)) -> Just Number
  NeutralExpr (Lit (LitBoolean _)) -> Just Boolean
  NeutralExpr (Lit (LitChar _)) -> Just Char
  _ -> Nothing

formatConstField :: RecordFieldKind -> NeutralExpr -> Maybe String
formatConstField fk e = case fk, stripCodegenWrappers e of
  FieldInt, NeutralExpr (Lit (LitInt i)) -> Just (formatConstI32 i)
  FieldNumber, NeutralExpr (Lit (LitNumber n)) -> Just (formatConstF64 n)
  FieldBoolean, NeutralExpr (Lit (LitBoolean b)) -> Just (if b then "true" else "false")
  FieldChar, NeutralExpr (Lit (LitChar c)) -> Just (rustCharLiteral c)
  _, _ -> Nothing

matchConstInlineRecLit :: TypedRecordLayouts -> Map String String -> NeutralExpr -> Maybe { structName :: String, rustLit :: String }
matchConstInlineRecLit typedLayouts renames e = case stripCodegenWrappers e of
  NeutralExpr (Lit (LitRecord props)) | not (Array.null props) -> do
    let keys = map (\(Prop k _) -> k) props
        keySet = Set.fromFoldable keys
    guard (Set.size keySet == Array.length keys)
    propTys <- traverse (\(Prop k v) -> map (Tuple k) (scalarLitExprType v)) props
    let baseSn = recordStructName renames keys
    guard (baseSn /= "Record_a")
    let structName = resolveSpecializedRecordStruct typedLayouts baseSn propTys
    guard (isInlineCopyRecord typedLayouts structName keys)
    fieldInits <- traverse (\(Prop k v) -> do
      fk <- lookupRecordFieldKind typedLayouts structName k
      litStr <- formatConstField fk v
      pure (recordFieldIdent renames k <> ": " <> litStr)
    ) props
    pure { structName, rustLit: "purust_core::" <> structName <> " { " <> String.joinWith ", " fieldInits <> " }" }
  _ -> Nothing

-- | True iff a 0-arity binding RHS is a pure constant inline Copy record literal
-- | (<= 16 bytes, all scalar fields). Such values need no TLS memoization cell.
isPureConstInlineRecord :: TypedRecordLayouts -> Map String String -> NeutralExpr -> Boolean
isPureConstInlineRecord typedLayouts renames e = case matchConstInlineRecLit typedLayouts renames e of
  Just _ -> true
  Nothing -> false

-- | Identify non-recursive 0-arity module bindings whose body is a constant
-- | literal array of Int, Number, Boolean, or inline Copy records, so indexed
-- | reads bypass TLS memoization and Rc cloning via a &'static slice companion.
computeConstStaticSliceCafs
  :: forall r
   . TypedRecordLayouts
  -> Map String String
  -> String
  -> Array { recursive :: Boolean, bindings :: Array (Tuple Ident NeutralExpr) | r }
  -> Map String ConstStaticSliceInfo
computeConstStaticSliceCafs typedLayouts renames modNameStr groups =
  Map.fromFoldable $ Array.concatMap (\g ->
    if g.recursive then []
    else Array.mapMaybe (\(Tuple (Ident rawNm) bExpr) ->
      case stripCodegenWrappers bExpr of
        NeutralExpr (Lit (LitArray xs)) | not (Array.null xs) && Array.length xs <= 4096 ->
          let fullName = modNameStr <> "_" <> sanitizeIdent rawNm
              mbI32 = do
                ints <- traverse (\x -> case stripCodegenWrappers x of
                  NeutralExpr (Lit (LitInt i)) -> Just (formatConstI32 i)
                  _ -> Nothing) xs
                pure { kind: "i32", elemRustTy: "i32", staticLit: "&[" <> String.joinWith ", " ints <> "]" }
              mbF64 = do
                nums <- traverse (\x -> case stripCodegenWrappers x of
                  NeutralExpr (Lit (LitNumber n)) -> Just (formatConstF64 n)
                  _ -> Nothing) xs
                pure { kind: "f64", elemRustTy: "f64", staticLit: "&[" <> String.joinWith ", " nums <> "]" }
              mbBool = do
                bs <- traverse (\x -> case stripCodegenWrappers x of
                  NeutralExpr (Lit (LitBoolean b)) -> Just (if b then "true" else "false")
                  _ -> Nothing) xs
                pure { kind: "bool", elemRustTy: "bool", staticLit: "&[" <> String.joinWith ", " bs <> "]" }
              mbRec = do
                recs <- traverse (matchConstInlineRecLit typedLayouts renames) xs
                first <- Array.head recs
                guard (Array.all (\r -> r.structName == first.structName) recs)
                pure
                  { kind: "rec:" <> first.structName
                  , elemRustTy: "purust_core::" <> first.structName
                  , staticLit: "&[" <> String.joinWith ", " (map _.rustLit recs) <> "]"
                  }
          in map (Tuple fullName) (case mbI32 of
              Just info -> Just info
              Nothing -> case mbF64 of
                Just info -> Just info
                Nothing -> case mbBool of
                  Just info -> Just info
                  Nothing -> mbRec)
        _ -> Nothing
    ) g.bindings
  ) groups

-- | Strict non-escaping check for local literal array stack promotion:
-- | every reference to `target` in `expr` must be an index or length read,
-- | never crossing an escaping closure, LetRec, or function argument.
onlyUsedAsStackArray :: String -> String -> NeutralExpr -> Boolean
onlyUsedAsStackArray currentMod target = go
  where
  go e@(NeutralExpr syn) =
    case matchFusedOptCall currentMod e of
      Just (OptArrayIndex arrE idxE) ->
        (localVarName arrE == Just target || go arrE) && go idxE
      _ -> case syn of
        Typed _ inner -> go inner
        Syn.TypeApp inner _ -> go inner
        PrimOp (Op2 OpArrayIndex arrE idxE) ->
          (localVarName arrE == Just target || go arrE) && go idxE
        PrimOp (Op1 OpArrayLength arrE) ->
          localVarName arrE == Just target || go arrE
        App fn args
          | directCallName currentMod fn == Just "Data_Array_length"
          , [ arrE ] <- NonEmptyArray.toArray args ->
              localVarName arrE == Just target || go arrE
          | directCallName currentMod fn == Just "Control_Bind_arrayBind"
          , [ arrE, cbE ] <- NonEmptyArray.toArray args ->
              go arrE && case stripCodegenWrappers cbE of
                NeutralExpr (Abs ps b) | NonEmptyArray.length ps == 1 ->
                  let Tuple mbId lvl = NonEmptyArray.head ps
                  in localIdentOf mbId lvl == target || go b
                NeutralExpr (UncurriedAbs ps b) | Array.length ps == 1 ->
                  case Array.head ps of
                    Just (Tuple mbId lvl) -> localIdentOf mbId lvl == target || go b
                    Nothing -> not (exprMentionsVar target cbE)
                _ -> not (exprMentionsVar target cbE)
        UncurriedApp fn [ arrE, cbE ]
          | directCallName currentMod fn == Just "Control_Bind_arrayBind" ->
              go arrE && case stripCodegenWrappers cbE of
                NeutralExpr (Abs ps b) | NonEmptyArray.length ps == 1 ->
                  let Tuple mbId lvl = NonEmptyArray.head ps
                  in localIdentOf mbId lvl == target || go b
                NeutralExpr (UncurriedAbs ps b) | Array.length ps == 1 ->
                  case Array.head ps of
                    Just (Tuple mbId lvl) -> localIdentOf mbId lvl == target || go b
                    Nothing -> not (exprMentionsVar target cbE)
                _ -> not (exprMentionsVar target cbE)
        Local mbId lvl -> localIdentOf mbId lvl /= target
        Let mbId lvl v b ->
          let nm = localIdentOf mbId lvl
          in case inlineJoinThunk nm v b of
            Just inlined -> go inlined
            Nothing -> go v && (nm == target || go b)
        EffectBind _ _ _ _ -> not (exprMentionsVar target e)
        LetRec _ _ _ -> not (exprMentionsVar target e)
        Abs _ _ -> not (exprMentionsVar target e)
        UncurriedAbs _ _ -> not (exprMentionsVar target e)
        UncurriedEffectAbs _ _ -> not (exprMentionsVar target e)
        _ -> Array.all go (exprChildren e)
