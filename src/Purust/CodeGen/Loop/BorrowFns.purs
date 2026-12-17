-- | Whole-module string-borrow and ADT-borrow function specialization analysis.
module Purust.CodeGen.Loop.BorrowFns
  ( computeStrBorrowFns
  , computeModuleStrBorrowFns
  , computeLocalAndExportedStrBorrowFns
  , computeAdtBorrowFns
  , computeValBorrowFns
  ) where

import Prelude
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendOperator2(..), BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import PureScript.Backend.Optimizer.Convert (BackendModule, BackendBindingGroup)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import Purust.Opt.MapCowHelpers (isStandardMapReprIn)
import PureScript.Backend.Optimizer.CoreFn (Ann, ExprType(..), Ident(..), Module(..), ModuleName(..), ProperName(..), Qualified(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.String.Pattern (Pattern(..), Replacement(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Purust.CodeGen.TypeRepr (arrayIntrinsicCall, codegenExprTypeWithValueEnums, directCallName, exprChildren, exprMentionsVar, extractAbsParams, extractAllArgTypes, extractFinalRetType, isEffectNode, leadingAbsArity, localVarName, sanitizeIdent, strVarIsBorrowSafe, stripCodegenWrappers, uncurriedFnSignature, unwrapType)
import Purust.CodeGen.Types (ArrayIntrinsic(..))
import Purust.CodeGen.Expr.CtorHelperExpand (expandLocalCtorHelpers)
import Purust.CodeGen.Ir.Core (dedupArgs, exprSizeWithin, hasTailSelfCall)
import Purust.CodeGen.Ir.Analysis (copyScalarType)
import Purust.CodeGen.Ir.Simplify (tryBranchEtaLift)
import Purust.CodeGen.Loop.ScalarRec (betaApplyTopLetRec)

computeStrBorrowFns
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Set.Set Ident
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String (Set.Set Int)
computeStrBorrowFns modNameStr aritiesMap globalClassFields externalStrBorrowFns exportedIdents groups =
  let
    allBindings = Array.concatMap (\g ->
      let selfRec = g.recursive && Array.length g.bindings == 1
      in map (\b -> { isSelfRecursive: selfRec, binding: b }) g.bindings) groups
    -- Pre-filter to bindings with at least one String argument before any AST walk.
    strCandidates = Array.mapMaybe (\item ->
      let Tuple (Ident rawNm) expr = item.binding
      in if rawNm == "main" then Nothing
         else
           let identName = modNameStr <> "_" <> sanitizeIdent rawNm
               fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
               argTypes = extractAllArgTypes fnTy
           in if Array.null argTypes then Nothing
              else
                let strIdxs = Set.fromFoldable $ Array.mapMaybe (\(Tuple i ty) -> if unwrapType ty == String then Just i else Nothing) (Array.mapWithIndex Tuple argTypes)
                in if Set.isEmpty strIdxs then Nothing
                   else Just { item, rawNm, expr, identName, fnTy, argTypes, strIdxs }
    ) allBindings
  in if Array.null strCandidates then Map.empty
     else
       let
         needsInternalCalls = Array.any (\c -> not (Set.member (Ident c.rawNm) exportedIdents)) strCandidates
         -- Collect all same-module functions referenced anywhere in the module using a threaded accumulator.
         collectModCalls acc e@(NeutralExpr syn) = case syn of
           Var (Qualified mbMod (Ident nm)) ->
             let pfx = case mbMod of
                   Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                   Nothing -> modNameStr
             in if pfx == modNameStr then Set.insert (modNameStr <> "_" <> sanitizeIdent nm) acc else acc
           _ -> Array.foldl collectModCalls acc (exprChildren e)
         calledInModule =
           if needsInternalCalls then
             Array.foldl (\s item -> let Tuple _ e = item.binding in collectModCalls s e) Set.empty allBindings
           else Set.empty

         -- Extract uniform (params, body) for each candidate function.
         extractFnSpec c =
           let retType = extractFinalRetType c.fnTy
               innerExpr = case c.expr of
                 NeutralExpr (Typed _ inner) -> inner
                 _ -> c.expr
           in if not (Set.member (Ident c.rawNm) exportedIdents || Set.member c.identName calledInModule) then Nothing
              else case extractAbsParams (Array.length c.argTypes) innerExpr of
                Just (Tuple params body) ->
                  Just { identName: c.identName, params: dedupArgs params, body, strIdxs: c.strIdxs }
                Nothing ->
                  let prefixArity = leadingAbsArity c.expr
                  in if not c.item.isSelfRecursive && prefixArity > 0 && prefixArity < Array.length c.argTypes then
                       case extractAbsParams prefixArity c.expr of
                         Just (Tuple prefixParams body) ->
                           let prefixTypes = Array.take prefixArity c.argTypes
                               remTypes = Array.drop prefixArity c.argTypes
                               argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) remTypes
                               prefixBound = Map.fromFoldable (Array.filter (\(Tuple nm _) -> nm /= "_") (Array.zip prefixParams prefixTypes))
                           in map (\applied -> { identName: c.identName, params: prefixParams <> argNames, body: applied, strIdxs: c.strIdxs })
                                (betaApplyTopLetRec modNameStr aritiesMap globalClassFields prefixBound retType argNames remTypes body)
                         Nothing -> Nothing
                     else if not c.item.isSelfRecursive && prefixArity == 0 then
                       let argNames = Array.mapWithIndex (\i _ -> "__purust_arg_" <> show i) c.argTypes
                       in map (\applied -> { identName: c.identName, params: argNames, body: applied, strIdxs: c.strIdxs })
                            (betaApplyTopLetRec modNameStr aritiesMap globalClassFields Map.empty retType argNames c.argTypes c.expr)
                     else Nothing

         specs = Array.mapMaybe extractFnSpec strCandidates
         initMap = Map.fromFoldable (map (\s -> Tuple s.identName s.strIdxs) specs)
         step curMap =
           let combined = Map.union curMap externalStrBorrowFns
               nextEntries = Array.mapMaybe (\s ->
                 case Map.lookup s.identName curMap of
                   Nothing -> Nothing
                   Just idxs ->
                     let kept = Set.filter (\i -> case Array.index s.params i of
                           Just p | p /= "_" -> strVarIsBorrowSafe modNameStr aritiesMap combined Nothing (sanitizeIdent p) s.body
                           _ -> false) idxs
                     in if Set.isEmpty kept then Nothing else Just (Tuple s.identName kept)
               ) specs
           in Map.fromFoldable nextEntries
         fixpoint n m
           | n <= 0 = m
           | otherwise =
               let m' = step m
               in if m' == m then m else fixpoint (n - 1) m'
       in fixpoint 6 initMap

-- | Compute cross-module exported `__sborrow` companions for a module in
-- | topological order. Restricts to exported non-recursive functions outside
-- | native-overridden stdlib modules so every published entry is guaranteed
-- | to have a matching `pub fn <fn>__sborrow` emitted by `codegenModuleWithOptions`.
computeModuleStrBorrowFns
  :: Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Module Ann
  -> BackendModule
  -> Map.Map String (Set.Set Int)
computeModuleStrBorrowFns aritiesMap globalClassFields externalStrBorrowFns (Module coreFnMod) backendMod =
  let modNameStr = String.replaceAll (Pattern ".") (Replacement "_") (unwrap backendMod.name)
  in if modNameStr == "Data_Map_Internal" || modNameStr == "Data_List_Types" || modNameStr == "Data_List" then Map.empty
     else
       let exportedIdents = Set.fromFoldable coreFnMod.exports
           nonRecExportedNames = Set.fromFoldable $ Array.concatMap (\g ->
             if g.recursive then []
             else Array.mapMaybe (\(Tuple ident@(Ident n) _) ->
               if Set.member ident exportedIdents then Just (modNameStr <> "_" <> sanitizeIdent n) else Nothing
             ) g.bindings
           ) backendMod.bindings
           found = computeStrBorrowFns modNameStr aritiesMap globalClassFields externalStrBorrowFns exportedIdents backendMod.bindings
       in Map.filterKeys (\k -> Set.member k nonRecExportedNames) found

-- | Compute `localStrBorrowFns` while pinning exported non-recursive functions
-- | to the exact signature published by `computeModuleStrBorrowFns` on the raw
-- | `backendMod.bindings`, guaranteeing 100% cross-module `__sborrow` ABI parity.
computeLocalAndExportedStrBorrowFns
  :: String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String (Set.Set Int)
  -> Set.Set Ident
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String (Set.Set Int)
computeLocalAndExportedStrBorrowFns modNameStr aritiesMap globalClassFields externalStrBorrowFns exportedIdents rawGroups namedGroups =
  let
    nonRecExportedNames = Set.fromFoldable $ Array.concatMap (\g ->
      if g.recursive then []
      else Array.mapMaybe (\(Tuple ident@(Ident n) _) ->
        if Set.member ident exportedIdents then Just (modNameStr <> "_" <> sanitizeIdent n) else Nothing
      ) g.bindings
    ) rawGroups
    published =
      if modNameStr == "Data_Map_Internal" || modNameStr == "Data_List_Types" || modNameStr == "Data_List" then Map.empty
      else Map.filterKeys (\k -> Set.member k nonRecExportedNames)
             (computeStrBorrowFns modNameStr aritiesMap globalClassFields externalStrBorrowFns exportedIdents rawGroups)
    localAll = computeStrBorrowFns modNameStr aritiesMap globalClassFields externalStrBorrowFns exportedIdents namedGroups
  in Map.union published (Map.filterKeys (\k -> not (Set.member k nonRecExportedNames)) localAll)

-- | Identify self-recursive scalar-returning top-level tree functions whose
-- | `Rc<T>` ADT parameter is only inspected (`OpIsTag`/`GetCtorField`) and
-- | passed recursively, allowing a private zero-`Rc::clone` `&T` companion.
computeAdtBorrowFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String { paramIdx :: Int, adtRepr :: String, innerAdt :: String, rcBorrow :: Boolean }
computeAdtBorrowFns valueEnums modNameStr aritiesMap globalClassFields groups =
  let
    isScalarRet ty = case unwrapType ty of
      Int -> true
      Number -> true
      Boolean -> true
      Char -> true
      String -> true
      _ -> false

    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)

    analyzeBinding g = case g.recursive, g.bindings of
      true, [ Tuple (Ident rawNm) expr ] ->
        let rawIdentName = sanitizeIdent rawNm
            identName = modNameStr <> "_" <> rawIdentName
            fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
            argTypes = extractAllArgTypes fnTy
            retType = extractFinalRetType fnTy
            innerExpr = case expr of
              NeutralExpr (Typed _ inner) -> inner
              _ -> expr
            retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
            extracted = case extractAbsParams (Array.length argTypes) innerExpr of
              Just res -> Just res
              Nothing -> tryBranchEtaLift modNameStr identName rawIdentName aritiesMap globalClassFields argTypes innerExpr
        in if rawNm == "main" || Array.null argTypes || not (isScalarRet retType || String.indexOf (Pattern "std::rc::Rc<") retRepr == Just 0) then Nothing
           else case extracted of
             Nothing -> Nothing
             Just (Tuple params rawBody) ->
               let body =
                     if Array.any (isJust <<< uncurriedFnSignature) argTypes then rawBody
                     else expandLocalCtorHelpers modNameStr Map.empty Map.empty rawBody
                   deduped = dedupArgs params
                   arity = Array.length argTypes
                   mbLoop = Just { name: identName, params: deduped, view: Nothing, tco: true, impl: Nothing, captures: [], int32Vars: Set.empty }
                   hasTailSelf = hasTailSelfCall modNameStr mbLoop body
                   -- Require at least one non-tail self-call (tree recursion).
                   hasNonTailSelf = goNT false body
                     where
                     goNT inNonTail e = case stripCodegenWrappers e of
                       NeutralExpr (App fn as)
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             inNonTail || Array.any (goNT true) (NonEmptyArray.toArray as)
                       NeutralExpr (Branch pairs def) ->
                         Array.any (\(Pair c b) -> goNT true c || goNT inNonTail b) (NonEmptyArray.toArray pairs) || goNT inNonTail def
                       NeutralExpr (Let _ _ v b) -> goNT true v || goNT inNonTail b
                       other -> Array.any (goNT true) (exprChildren other)
                   -- Check that `pName` never escapes (only OpIsTag, GetCtorField, or self-call at paramIdx).
                   onlyBorrowedUse pName pIdx = goB
                     where
                     goB e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
                       Typed _ inner -> goB inner
                       Syn.TypeApp inner _ -> goB inner
                       PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                       Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                       App fn as
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             Array.all (\(Tuple i a) -> if i == pIdx && localVarName a == Just pName then true else goB a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
                       Local mbId lvl -> identOf mbId lvl /= pName
                       Let mbId lvl v b -> goB v && (identOf mbId lvl == pName || goB b)
                       Abs _ _ -> not (exprMentionsVar pName e)
                       UncurriedAbs _ _ -> not (exprMentionsVar pName e)
                       UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
                       LetRec _ bs b ->
                         let bsArr = NonEmptyArray.toArray bs
                             shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == pName) bsArr
                         in Array.all (\(Tuple _ v) -> not (exprMentionsVar pName v)) bsArr && (shadowed || goB b)
                       _ -> Array.all goB (exprChildren e)
                   -- For `&'__pa Rc<T>` tree rewriters: every `GetCtorField` of `pName` must be
                   -- either a copy-scalar field or passed directly to a recursive self-call at `pIdx`
                   -- (so Perceus in-place reuse on `pName`'s children is never suppressed).
                   fieldDeclaredTy mbM ctorIdent fIdx =
                     let m = case mbM of
                           Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                           Nothing -> modNameStr
                         fqn = m <> "_" <> sanitizeIdent (unwrap ctorIdent)
                     in case Map.lookup fqn aritiesMap of
                       Just cTy -> fromMaybe Any (Array.index (extractAllArgTypes cTy) fIdx)
                       Nothing -> Any
                   allFieldsScalarOrSelfRec pName pIdx targetRepr = goR
                     where
                     isSelfBorrowArg a = case stripCodegenWrappers a of
                       NeutralExpr (Local _ _) -> localVarName a == Just pName
                       NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx))
                         | localVarName base == Just pName ->
                             codegenExprTypeWithValueEnums valueEnums modNameStr false (fieldDeclaredTy mbM cId fIdx) == targetRepr
                       _ -> false
                     goR e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
                       Typed _ inner -> goR inner
                       Syn.TypeApp inner _ -> goR inner
                       PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                       Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx)
                         | localVarName base == Just pName ->
                             copyScalarType valueEnums modNameStr (fieldDeclaredTy mbM cId fIdx)
                       App fn as
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             Array.all (\(Tuple i a) -> if i == pIdx && isSelfBorrowArg a then true else goR a) (Array.mapWithIndex Tuple (NonEmptyArray.toArray as))
                       Local _ _ -> true
                       Let mbId lvl v b -> goR v && (identOf mbId lvl == pName || goR b)
                       Abs _ _ -> not (exprMentionsVar pName e)
                       UncurriedAbs _ _ -> not (exprMentionsVar pName e)
                       UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
                       LetRec _ bs b ->
                         let bsArr = NonEmptyArray.toArray bs
                             shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == pName) bsArr
                         in Array.all (\(Tuple _ v) -> not (exprMentionsVar pName v)) bsArr && (shadowed || goR b)
                       _ -> Array.all goR (exprChildren e)
                   noBorrowedCapture pName = goNC
                     where
                     goNC e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
                       Typed _ inner -> goNC inner
                       Syn.TypeApp inner _ -> goNC inner
                       Let mbId lvl v b -> goNC v && (identOf mbId lvl == pName || goNC b)
                       Abs _ _ -> not (exprMentionsVar pName e)
                       UncurriedAbs _ _ -> not (exprMentionsVar pName e)
                       UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
                       LetRec _ bs b ->
                         let bsArr = NonEmptyArray.toArray bs
                             shadowed = Array.any (\(Tuple (Ident n) _) -> sanitizeIdent n == pName) bsArr
                         in Array.all (\(Tuple _ v) -> not (exprMentionsVar pName v)) bsArr && (shadowed || goNC b)
                       _ -> Array.all goNC (exprChildren e)
                   -- True when a recursive ADT-to-ADT function duplicates `pName` or any
                   -- non-scalar child field of `pName` across the same branch (e.g. DAG
                   -- builders, symbolic differentiation `Mul`/`Pow`, regex derivatives `Seq`/`Star`).
                   sharesSubtree pName = goSh
                     where
                     countUses e@(NeutralExpr syn) = case syn of
                       Typed _ inner -> countUses inner
                       Syn.TypeApp inner _ -> countUses inner
                       PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> { self: 0, fields: Map.empty, dup: false }
                       Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx)
                         | localVarName base == Just pName ->
                             if copyScalarType valueEnums modNameStr (fieldDeclaredTy mbM cId fIdx) then
                               { self: 0, fields: Map.empty, dup: false }
                             else
                               { self: 0, fields: Map.singleton (Tuple (unwrap cId) fIdx) 1, dup: false }
                       Local _ _ | localVarName e == Just pName -> { self: 1, fields: Map.empty, dup: false }
                       Branch pairs def ->
                         let mergeMax a b = { self: max a.self b.self, fields: Map.unionWith max a.fields b.fields, dup: a.dup || b.dup }
                             mergeAdd a b =
                               let fm = Map.unionWith (+) a.fields b.fields
                                   s = a.self + b.self
                                   d = a.dup || b.dup || s > 1 || Array.any (_ > 1) (Array.fromFoldable (Map.values fm))
                               in { self: s, fields: fm, dup: d }
                         in Array.foldl (\acc (Pair c arm) -> mergeMax acc (mergeAdd (countUses c) (countUses arm))) (countUses def) (NonEmptyArray.toArray pairs)
                       Let mbId lvl v b ->
                         let rv = countUses v
                         in if identOf mbId lvl == pName then rv
                            else
                              let rb = countUses b
                                  fm = Map.unionWith (+) rv.fields rb.fields
                                  s = rv.self + rb.self
                                  d = rv.dup || rb.dup || s > 1 || Array.any (_ > 1) (Array.fromFoldable (Map.values fm))
                              in { self: s, fields: fm, dup: d }
                       _ ->
                         Array.foldl (\a ch ->
                           let b = countUses ch
                               fm = Map.unionWith (+) a.fields b.fields
                               s = a.self + b.self
                               d = a.dup || b.dup || s > 1 || Array.any (_ > 1) (Array.fromFoldable (Map.values fm))
                           in { self: s, fields: fm, dup: d }
                         ) { self: 0, fields: Map.empty, dup: false } (exprChildren e)
                     goSh b = (countUses b).dup
                   tailSelfArgsBorrowable pName pIdx targetRepr = goT
                     where
                     isBorrowableChain a = case stripCodegenWrappers a of
                       NeutralExpr (Local _ _) -> localVarName a == Just pName
                       NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx)) ->
                         let fR = codegenExprTypeWithValueEnums valueEnums modNameStr false (fieldDeclaredTy mbM cId fIdx)
                         in (String.indexOf (Pattern "std::rc::Rc<") fR == Just 0 || fR == "crate::UnknownType" || fR == "purust_core::Value")
                              && isBorrowableChain base
                       _ -> false
                     isBorrowableTailArg a = case stripCodegenWrappers a of
                       NeutralExpr (Local _ _) -> localVarName a == Just pName
                       NeutralExpr (Accessor base (GetCtorField (Qualified mbM _) _ _ cId _ fIdx)) ->
                         let fR = codegenExprTypeWithValueEnums valueEnums modNameStr false (fieldDeclaredTy mbM cId fIdx)
                         in (fR == targetRepr || fR == "crate::UnknownType" || fR == "purust_core::Value")
                              && isBorrowableChain base
                       _ -> false
                     goT e = case stripCodegenWrappers e of
                       NeutralExpr (App fn as)
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             case Array.index (NonEmptyArray.toArray as) pIdx of
                               Just a -> isBorrowableTailArg a
                               Nothing -> false
                       NeutralExpr (UncurriedApp fn as)
                         | directCallName modNameStr fn == Just identName && Array.length as == arity ->
                             case Array.index as pIdx of
                               Just a -> isBorrowableTailArg a
                               Nothing -> false
                       NeutralExpr (Branch pairs def) ->
                         Array.all (\(Pair _ b) -> goT b) (NonEmptyArray.toArray pairs) && goT def
                       NeutralExpr (Let mbId lvl _ b) -> identOf mbId lvl == pName || goT b
                       NeutralExpr (LetRec _ _ b) -> goT b
                       NeutralExpr (PrimOp (Op2 OpBooleanAnd _ r)) -> goT r
                       NeutralExpr (PrimOp (Op2 OpBooleanOr _ r)) -> goT r
                       _ -> true
                   constructsRepr targetRepr = goC
                     where
                     goC e@(NeutralExpr syn) = case syn of
                       CtorSaturated (Qualified mbM _) _ (ProperName tNm) _ _ ->
                         let m = case mbM of
                               Just (ModuleName mn) -> String.replaceAll (Pattern ".") (Replacement "_") mn
                               Nothing -> modNameStr
                             r = "std::rc::Rc<" <> (if m == modNameStr then "crate::" else "Purs_" <> m <> "::") <> sanitizeIdent tNm <> ">"
                         in r == targetRepr || Array.any goC (exprChildren e)
                       _ -> Array.any goC (exprChildren e)
                   hasSelfFieldStep pName pIdx = goS
                     where
                     isFieldStepArg a = case stripCodegenWrappers a of
                       NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ _)) -> localVarName base == Just pName
                       _ -> false
                     goS e@(NeutralExpr syn) = case syn of
                       Typed _ inner -> goS inner
                       Syn.TypeApp inner _ -> goS inner
                       App fn as
                         | directCallName modNameStr fn == Just identName && NonEmptyArray.length as == arity ->
                             (case Array.index (NonEmptyArray.toArray as) pIdx of
                                Just a -> isFieldStepArg a
                                Nothing -> false)
                             || Array.any goS (NonEmptyArray.toArray as)
                       Let mbId lvl v b -> goS v || (identOf mbId lvl /= pName && goS b)
                       Abs _ _ -> false
                       UncurriedAbs _ _ -> false
                       UncurriedEffectAbs _ _ -> false
                       LetRec _ _ _ -> false
                       _ -> Array.any goS (exprChildren e)
                   hasTagOrFieldUseRec pName = goU
                     where
                     goU e@(NeutralExpr syn) = if isEffectNode e then false else case syn of
                       Typed _ inner -> goU inner
                       Syn.TypeApp inner _ -> goU inner
                       PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                       Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                       Let mbId lvl v b -> goU v || (identOf mbId lvl /= pName && goU b)
                       Abs _ _ -> false
                       UncurriedAbs _ _ -> false
                       UncurriedEffectAbs _ _ -> false
                       LetRec _ _ _ -> false
                       _ -> Array.any goU (exprChildren e)
                   findParam = Array.findMap (\(Tuple i (Tuple pNm ty)) ->
                     let repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                         pSan = sanitizeIdent pNm
                     in if pSan /= "_"
                           && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
                           && SCU.takeRight 1 repr == ">"
                           && not (isStandardMapReprIn aritiesMap modNameStr repr)
                        then
                          let innerAdt = SCU.dropRight 1 (SCU.drop 12 repr)
                              hasSelfStep = hasSelfFieldStep pSan i body
                          in if (hasSelfStep || hasTagOrFieldUseRec pSan body)
                                && (not hasTailSelf || tailSelfArgsBorrowable pSan i repr body)
                                && (isScalarRet retType || (retRepr /= repr && not (constructsRepr repr body)))
                                && onlyBorrowedUse pSan i body
                             then Just { paramIdx: i, adtRepr: repr, innerAdt, rcBorrow: false }
                             else if hasSelfStep
                                && hasNonTailSelf
                                && retRepr == repr
                                && (allFieldsScalarOrSelfRec pSan i repr body || (noBorrowedCapture pSan body && sharesSubtree pSan body))
                                && (not hasTailSelf || tailSelfArgsBorrowable pSan i repr body)
                             then Just { paramIdx: i, adtRepr: repr, innerAdt, rcBorrow: true }
                             else Nothing
                        else Nothing
                   ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
               in if hasNonTailSelf || hasTailSelf then
                    map (\info -> Tuple identName info) findParam
                  else Nothing
      _, _ -> Nothing
    analyzeNonRecBinding (Tuple (Ident rawNm) expr) =
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          retType = extractFinalRetType fnTy
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
          retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
          isUnboxedContainerRet = case unwrapType retType of
            ADT _ fqn _ -> case Array.last fqn of
              Just nm -> nm == "Maybe" || nm == "Either" || nm == "Tuple"
              Nothing -> false
            _ -> false
      in if rawNm == "main" || Array.null argTypes || isEffectNode innerExpr || isUnboxedContainerRet then Nothing
         else case extractAbsParams (Array.length argTypes) innerExpr of
           Nothing -> Nothing
           Just (Tuple params body) | not (isEffectNode body) ->
             let deduped = dedupArgs params
                 hasTagOrFieldUse pName = goU
                   where
                   goU e@(NeutralExpr syn) = if isEffectNode e then false else case syn of
                     Typed _ inner -> goU inner
                     Syn.TypeApp inner _ -> goU inner
                     PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                     Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                     Let mbId lvl v b -> goU v || (identOf mbId lvl /= pName && goU b)
                     Abs _ _ -> false
                     UncurriedAbs _ _ -> false
                     UncurriedEffectAbs _ _ -> false
                     LetRec _ _ _ -> false
                     _ -> Array.any goU (exprChildren e)
                 onlyBorrowedUseNR pName = goB
                   where
                   goB e@(NeutralExpr syn) = if isEffectNode e then not (exprMentionsVar pName e) else case syn of
                     Typed _ inner -> goB inner
                     Syn.TypeApp inner _ -> goB inner
                     PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just pName -> true
                     Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just pName -> true
                     Local mbId lvl -> identOf mbId lvl /= pName
                     Let mbId lvl v b -> goB v && (identOf mbId lvl == pName || goB b)
                     Abs _ _ -> not (exprMentionsVar pName e)
                     UncurriedAbs _ _ -> not (exprMentionsVar pName e)
                     UncurriedEffectAbs _ _ -> not (exprMentionsVar pName e)
                     LetRec _ _ _ -> not (exprMentionsVar pName e)
                     _ -> Array.all goB (exprChildren e)
                 findParam = Array.findMap (\(Tuple i (Tuple pNm ty)) ->
                   let repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                       pSan = sanitizeIdent pNm
                   in if pSan /= "_"
                         && String.indexOf (Pattern "std::rc::Rc<") repr == Just 0
                         && SCU.takeRight 1 repr == ">"
                         && not (isStandardMapReprIn aritiesMap modNameStr repr)
                         && repr /= retRepr
                         && hasTagOrFieldUse pSan body
                         && onlyBorrowedUseNR pSan body
                      then Just { paramIdx: i, adtRepr: repr, innerAdt: SCU.dropRight 1 (SCU.drop 12 repr), rcBorrow: false }
                      else Nothing
                 ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
             in map (\info -> Tuple identName info) findParam
           _ -> Nothing

    analyzeGroup g =
      if not g.recursive then Array.mapMaybe analyzeNonRecBinding g.bindings
      else case analyzeBinding g of
        Just pair -> [ pair ]
        Nothing -> []
  in Map.fromFoldable (Array.concatMap analyzeGroup groups)

-- | Non-recursive pure top-level helpers whose `Value` (`crate::UnknownType`)
-- | parameters are read-only (record/array/tag reads or branch-conditional uses)
-- | and never captured by nested closures. Emitting a `__vborrow` companion
-- | lets intra-module callers pass `&val` without `Arc`/`Rc` refcount traffic.
computeValBorrowFns
  :: ValueEnums
  -> String
  -> Map.Map String ExprType
  -> Set.Set String
  -> Array (BackendBindingGroup Ident NeutralExpr)
  -> Map.Map String (Set.Set Int)
computeValBorrowFns valueEnums modNameStr aritiesMap excluded groups =
  let
    identOf mbId lvl = case mbId of
      Just (Ident n) -> sanitizeIdent n
      Nothing -> "lvl_" <> show (unwrap lvl)
    collectDirectCalls e@(NeutralExpr syn) = case syn of
      App fn args ->
        let s0 = maybe Set.empty Set.singleton (directCallName modNameStr fn)
        in Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (Set.union s0 (collectDirectCalls fn)) (NonEmptyArray.toArray args)
      UncurriedApp fn args ->
        let s0 = maybe Set.empty Set.singleton (directCallName modNameStr fn)
        in Array.foldl (\a x -> Set.union a (collectDirectCalls x)) (Set.union s0 (collectDirectCalls fn)) args
      _ -> Array.foldl (\a x -> Set.union a (collectDirectCalls x)) Set.empty (exprChildren e)
    calledFns = Array.foldl (\acc g -> Array.foldl (\s (Tuple _ e) -> Set.union s (collectDirectCalls e)) acc g.bindings) Set.empty groups
    varCapturedInClosure target = goC
      where
      goC e@(NeutralExpr syn) = case syn of
        Abs _ _ -> exprMentionsVar target e
        UncurriedAbs _ _ -> exprMentionsVar target e
        UncurriedEffectAbs _ _ -> exprMentionsVar target e
        LetRec _ _ _ -> exprMentionsVar target e
        Let mbId lvl v b -> goC v || (identOf mbId lvl /= target && goC b)
        _ -> Array.any goC (exprChildren e)
    varConsumedForReuse target = goR
      where
      rootOf e = case stripCodegenWrappers e of
        NeutralExpr (Accessor b (GetProp _)) -> rootOf b
        _ -> localVarName e
      isOwningCall fn args =
        case arrayIntrinsicCall modNameStr false fn args of
          Just (TraverseArray { arr }) | localVarName arr == Just target -> true
          _ -> case directCallName modNameStr fn of
            Just fnNm ->
              (fnNm == "Data_Traversable_traverse" || fnNm == "Data_Traversable_traverseArrayImpl"
                || fnNm == "Data_Array_updateAt" || fnNm == "Data_Array_modifyAt"
                || fnNm == "Data_Array_snoc" || fnNm == "Data_Array_cons"
                || fnNm == "Data_Array_deleteAt" || fnNm == "Data_Array_insertAt"
                || fnNm == "Data_Array_reverse" || fnNm == "Data_Array_sortBy")
                && Array.any (\a -> localVarName a == Just target) args
            Nothing -> false
      goR e@(NeutralExpr syn) = case syn of
        Typed _ inner -> goR inner
        Syn.TypeApp inner _ -> goR inner
        Update base _ | rootOf base == Just target -> true
        App fn as | isOwningCall fn (NonEmptyArray.toArray as) -> true
        UncurriedApp fn as | isOwningCall fn as -> true
        Let mbId lvl v b -> goR v || (identOf mbId lvl /= target && goR b)
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        LetRec _ _ _ -> false
        _ -> Array.any goR (exprChildren e)
    hasValBorrowUse target = goU
      where
      isReadArrayCall fn args = case directCallName modNameStr fn of
        Just fnNm ->
          (fnNm == "Data_Array_indexImpl" || fnNm == "Data_Array_length" || fnNm == "Data_Array_slice")
            && Array.any (\a -> localVarName a == Just target) args
        Nothing -> false
      goU e@(NeutralExpr syn) = if isEffectNode e then false else case syn of
        Typed _ inner -> goU inner
        Syn.TypeApp inner _ -> goU inner
        Accessor base (GetProp _) | localVarName base == Just target -> true
        Accessor base (GetCtorField _ _ _ _ _ _) | localVarName base == Just target -> true
        PrimOp (Op1 (OpIsTag _) a) | localVarName a == Just target -> true
        App fn as | isReadArrayCall fn (NonEmptyArray.toArray as) -> true
        UncurriedApp fn as | isReadArrayCall fn as -> true
        Branch pairs def ->
          let arms = Array.snoc (map (\(Pair _ b) -> b) (NonEmptyArray.toArray pairs)) def
          in Array.any (\a -> not (exprMentionsVar target a)) arms || Array.any goU (exprChildren e)
        Let mbId lvl v b -> goU v || (identOf mbId lvl /= target && goU b)
        Abs _ _ -> false
        UncurriedAbs _ _ -> false
        UncurriedEffectAbs _ _ -> false
        LetRec _ _ _ -> false
        _ -> Array.any goU (exprChildren e)
    analyzeBinding (Tuple (Ident rawNm) expr) =
      let identName = modNameStr <> "_" <> sanitizeIdent rawNm
          fnTy = fromMaybe Any (Map.lookup identName aritiesMap)
          argTypes = extractAllArgTypes fnTy
          innerExpr = case expr of
            NeutralExpr (Typed _ inner) -> inner
            _ -> expr
      in if rawNm == "main" || Set.member identName excluded || not (Set.member identName calledFns) || Array.null argTypes || isEffectNode innerExpr then Nothing
         else case extractAbsParams (Array.length argTypes) innerExpr of
           Just (Tuple params body) | not (isEffectNode body) && exprSizeWithin 220 body ->
             let deduped = dedupArgs params
                 vIdxs = Set.fromFoldable $ Array.mapMaybe (\(Tuple i (Tuple pNm ty)) ->
                   let pSan = sanitizeIdent pNm
                       repr = codegenExprTypeWithValueEnums valueEnums modNameStr false ty
                   in if pSan /= "_"
                         && repr == "crate::UnknownType"
                         && exprMentionsVar pSan body
                         && localVarName (stripCodegenWrappers body) /= Just pSan
                         && not (varCapturedInClosure pSan body)
                         && not (varConsumedForReuse pSan body)
                         && hasValBorrowUse pSan body
                      then Just i
                      else Nothing
                 ) (Array.mapWithIndex Tuple (Array.zip deduped argTypes))
             in if Set.isEmpty vIdxs then Nothing else Just (Tuple identName vIdxs)
           _ -> Nothing
  in Map.fromFoldable (Array.concatMap (\g -> if g.recursive then [] else Array.mapMaybe analyzeBinding g.bindings) groups)

-- | Analyze a closed effectful loop body (`tailRecM`, `forE`/`ST.for`,
-- | `foreachE`/`ST.foreach`, `foldM Effect`) to determine whether it accesses
-- | a single non-escaping `STRef`/`Effect.Ref` or `STArray` exclusively with
-- | pure primitive operations and `Int` values, allowing lock-hoisting and
-- | unboxed `i64` / `&mut Vec<i64>` execution across the loop.
