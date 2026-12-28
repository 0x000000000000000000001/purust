-- | ST-worker companion emission for direct local LetRec groups.
module Purust.CodeGen.Expr.LetRecStWorker
  ( emitStWorkerGroupItem
  ) where

import Prelude
import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (ExprType(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr)
import Purust.CodeGen.Array.Analysis (wrapHoistedLoopArraySlices, wrapSTWorkerLockBlock)
import Purust.CodeGen.Effect.Emit (emitSTCountedLoop)
import Purust.CodeGen.Ir.Analysis (expandSmallDirectEffCalls, varyingLoopParams)
import Purust.CodeGen.Ir.Core (exprSizeWithin, tcoLoopHead)
import Purust.CodeGen.Ir.Simplify (hoistLoopAsciiStrs)
import Purust.CodeGen.Loop.TcoRecordParam (analyzeTcoScalarRecordParam)
import Purust.CodeGen.TypeRepr (codegenExprTypeWithValueEnums, sanitizeIdent, stArrParamRustType, stWorkerApplyTargetRet, stWorkerRetRustType)
import Purust.CodeGen.Types (EmitExprFn, LoopContext, ReuseContext, STWorkerSpec)
import Purust.DataLayout (ValueEnums)

emitStWorkerGroupItem
  :: { emitExpr :: EmitExprFn
     , renames :: Map.Map String String
     , valueEnums :: ValueEnums
     , currentMod :: String
     , allZeroArity :: Set.Set String
     , reuseContext :: ReuseContext
     , aritiesMap :: Map.Map String ExprType
     , globalClassFields :: Map.Map String (Array (Tuple String ExprType))
     , bound :: Map.Map String ExprType
     , innerBound :: Map.Map String ExprType
     , fnReuse0 :: ReuseContext
     , workerLoop :: Maybe LoopContext
     , hasSelfTail :: Boolean
     , loopBodyAlive :: Set.Set String
     , hasBorrowedStr :: Boolean
     , hasIntSliceCap :: Boolean
     , strTyRef :: String
     , borrowedStrCapSet :: Set.Set String
     , groupCaptures :: Array String
     , intSliceCapSet :: Set.Set String
     , numSliceCapSet :: Set.Set String
     , f32SliceCapSet :: Set.Set String
     , boxedSliceCapSet :: Set.Set String
     , intSliceArgName :: String -> String
     , numSliceArgName :: String -> String
     , f32SliceArgName :: String -> String
     , boxedSliceArgName :: String -> String
     , intSliceTyOf :: String -> String
     , grpBor :: { refCaps :: Set.Set String, rcCaps :: Set.Set String, funcCaps :: Set.Set String }
     , nSan :: String
     , fnName :: String
     , ltDecl :: String
     , allArgsCode :: String
     , dedupedParams :: Array String
     , argTypes :: Array ExprType
     , paramPairs :: Array (Tuple String ExprType)
     , innerExpr :: NeutralExpr
     , stSpec :: STWorkerSpec
     }
  -> String
emitStWorkerGroupItem ctx@{ emitExpr, renames, valueEnums, currentMod, allZeroArity, reuseContext, aritiesMap, globalClassFields, bound, innerBound, fnReuse0, workerLoop, hasSelfTail, loopBodyAlive, hasBorrowedStr, hasIntSliceCap, strTyRef, borrowedStrCapSet, groupCaptures, intSliceCapSet, numSliceCapSet, f32SliceCapSet, boxedSliceCapSet, intSliceArgName, numSliceArgName, f32SliceArgName, boxedSliceArgName, intSliceTyOf, grpBor, nSan, fnName, ltDecl, allArgsCode, dedupedParams, argTypes, paramPairs, innerExpr, stSpec } =
  let expandedEffInner = expandSmallDirectEffCalls currentMod reuseContext.directEffFns innerExpr
      stParamMap = Map.fromFoldable (map (\sp -> Tuple sp.paramIdx sp) stSpec.stParams)
      stLtParts = (if hasBorrowedStr then [ "'__ps" ] else [])
        <> (if hasIntSliceCap then [ "'__sl" ] else [])
        <> [ "'__st" ]
        <> (if isJust stSpec.borrowedAdtParam then [ "'__fa" ] else [])
        <> (if not (Set.isEmpty stSpec.borrowedRefParams) then [ "'__rb" ] else [])
      stLtDecl = "<" <> String.joinWith ", " stLtParts <> ">"
      stFuncArgs = Array.mapWithIndex (\i (Tuple p ty) ->
        let pSan = sanitizeIdent p
        in case Map.lookup i stParamMap of
          Just sp -> "mut __purust_starr_vec_" <> pSan <> ": " <> stArrParamRustType "'__st" sp.elemKind sp.readOnly
          Nothing -> case stSpec.borrowedAdtParam of
            Just ab | i == ab.paramIdx -> "mut " <> pSan <> ": &'__fa " <> ab.innerAdt
            _ ->
              if Set.member i stSpec.borrowedRefParams then pSan <> ": &'__rb crate::UnknownType"
              else
                let tyStr = codegenExprTypeWithValueEnums valueEnums currentMod false ty
                in (if pSan == "_" then "" else "mut ") <> pSan <> ": " <> tyStr
      ) paramPairs
      stCapturedArgs = map (\c ->
        if Set.member c intSliceCapSet then intSliceArgName c <> ": " <> intSliceTyOf c
        else if Set.member c numSliceCapSet then numSliceArgName c <> ": &'__sl [f64]"
        else if Set.member c f32SliceCapSet then f32SliceArgName c <> ": &'__sl [f32]"
        else if Set.member c boxedSliceCapSet then boxedSliceArgName c <> ": &'__sl [crate::UnknownType]"
        else if Set.member c stSpec.borrowedRefCaps then
          sanitizeIdent c <> ": &'__st crate::UnknownType"
        else
          let tyStr = if Set.member c reuseContext.borrowedStrVars then strTyRef
                      else codegenExprTypeWithValueEnums valueEnums currentMod false (fromMaybe Any (Map.lookup c bound))
          in "mut " <> sanitizeIdent c <> ": " <> tyStr
      ) groupCaptures
      stAllArgsCode = String.joinWith ", " (stCapturedArgs <> stFuncArgs)
      stEntries = Array.mapMaybe (\sp ->
        map (\pName ->
          let p = sanitizeIdent pName
          in Tuple p { vecVar: "__purust_starr_vec_" <> p, elemKind: sp.elemKind, readOnly: sp.readOnly }
        ) (Array.index dedupedParams sp.paramIdx)
      ) stSpec.stParams
      stBorrowedRefParamNames = Set.fromFoldable $ Array.catMaybes (Array.mapWithIndex (\i p ->
        if Set.member i stSpec.borrowedRefParams then Just (sanitizeIdent p) else Nothing
      ) dedupedParams)
      stFnReuseBase = stWorkerApplyTargetRet stSpec.retKind (fnReuse0
        { intSTArrVars = Map.union (Map.fromFoldable stEntries) fnReuse0.intSTArrVars
        , hasLockedOuterSTArr = true
        , borrowedRefValVars = Set.union stSpec.borrowedRefCaps stBorrowedRefParamNames
        , borrowedRcAdtVars = Set.empty
        , borrowedFuncVars = Set.empty
        })
      stFnReuse = case stSpec.borrowedAdtParam of
        Just ab ->
          let pSan = sanitizeIdent (fromMaybe "" (Array.index dedupedParams ab.paramIdx))
          in stFnReuseBase
            { borrowedAdtVars = Set.insert pSan stFnReuseBase.borrowedAdtVars
            , localAdtBorrowLoops = Map.insert nSan ab stFnReuseBase.localAdtBorrowLoops
            }
        Nothing -> stFnReuseBase
      stWorkerLoop = map (\l -> l { impl = Just { name: stSpec.workerName, result: Any, paramTypes: argTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: stSpec.borrowedRefCaps, borrowedRcCaps: Set.empty, borrowedFuncCaps: Set.empty } }) workerLoop
      stRetRust = stWorkerRetRustType valueEnums currentMod stSpec.retKind
      stBodyCode =
        if hasSelfTail then
          let stScalarRecMb = analyzeTcoScalarRecordParam stFnReuse.typedRecordLayouts renames currentMod stFnReuse.knownRecordShapes aritiesMap globalClassFields innerBound nSan paramPairs expandedEffInner
              stEffBody = case stScalarRecMb of
                Just sr -> sr.body
                Nothing -> expandedEffInner
              stEffParams = case stScalarRecMb of
                Just sr -> dedupedParams <> sr.extraParams
                Nothing -> dedupedParams
              stEffParamTypes = case stScalarRecMb of
                Just sr -> argTypes <> map (\(Tuple _ ty) -> ty) sr.extraParamPairs
                Nothing -> argTypes
              stEffBound = case stScalarRecMb of
                Just sr -> Array.foldl (\b (Tuple nm ty) -> Map.insert nm ty b) innerBound (sr.readOnlyBound <> sr.extraParamPairs)
                Nothing -> innerBound
              stEffLoop = map (\l -> l { params = stEffParams, impl = Just { name: stSpec.workerName, result: Any, paramTypes: stEffParamTypes, borrowedStrCaps: borrowedStrCapSet, borrowedRefCaps: stSpec.borrowedRefCaps, borrowedRcCaps: Set.empty, borrowedFuncCaps: Set.empty } }) workerLoop
              stEffReuse0 = case stScalarRecMb of
                Just sr -> stFnReuse { scalarizedRecExitVars = Map.insert sr.param { dirtyVar: sr.dirtyVar, structName: sr.structName, fields: sr.exitFields } stFnReuse.scalarizedRecExitVars }
                Nothing -> stFnReuse
              stSrInit = case stScalarRecMb of
                Just sr -> sr.initCode
                Nothing -> ""
              effVarying = varyingLoopParams currentMod nSan stEffParams stEffBody
              asciiHoist = hoistLoopAsciiStrs currentMod stEffReuse0 stEffBound effVarying stEffBody
              emitCore r =
                let fallbackLoop =
                      let raw = emitExpr renames valueEnums currentMod allZeroArity r stEffLoop aritiesMap globalClassFields stEffBound loopBodyAlive true stEffBody
                      in tcoLoopHead nSan raw <> "\n            break " <> raw <> ";\n        }"
                in emitSTCountedLoop emitExpr renames valueEnums currentMod allZeroArity r stEffLoop aritiesMap globalClassFields stEffBound loopBodyAlive nSan stEffParams effVarying stEffBody fallbackLoop
          in stSrInit <> asciiHoist.decls <> wrapHoistedLoopArraySlices valueEnums currentMod globalClassFields asciiHoist.reuse stEffBound effVarying stEffBody emitCore
        else
          let nonTailLoop = map (\l -> l { tco = false }) stWorkerLoop
          in emitExpr renames valueEnums currentMod allZeroArity stFnReuse nonTailLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
      fallbackBodyCode =
        if hasSelfTail then
          let raw = emitExpr renames valueEnums currentMod allZeroArity fnReuse0 workerLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
          in tcoLoopHead nSan raw <> "\n            break " <> raw <> ";\n        }"
        else
          let nonTailLoop = map (\l -> l { tco = false }) workerLoop
          in emitExpr renames valueEnums currentMod allZeroArity fnReuse0 nonTailLoop aritiesMap globalClassFields innerBound loopBodyAlive true expandedEffInner
      wrapperCapArgs = map (\c ->
        let cs = sanitizeIdent c
        in if Set.member c intSliceCapSet then intSliceArgName c
           else if Set.member c numSliceCapSet then numSliceArgName c
           else if Set.member c f32SliceCapSet then f32SliceArgName c
           else if Set.member c boxedSliceCapSet then boxedSliceArgName c
           else if Set.member c stSpec.borrowedRefCaps then
             if Set.member c grpBor.refCaps then cs else "&" <> cs
           else if Set.member c grpBor.refCaps || Set.member c grpBor.funcCaps then "(*" <> cs <> ").clone()"
           else if Set.member c grpBor.rcCaps then "std::rc::Rc::clone(" <> cs <> ")"
           else cs
      ) groupCaptures
      wrapperParamArgs = Array.mapWithIndex (\i p ->
        let ps = sanitizeIdent p
        in case stSpec.borrowedAdtParam of
          Just ab | i == ab.paramIdx -> ps <> ".as_ref()"
          _ -> if Set.member i stSpec.borrowedRefParams then "&" <> ps else ps
      ) dedupedParams
      wrapperBodyCode = wrapSTWorkerLockBlock reuseContext.typedRecordLayouts renames valueEnums globalClassFields currentMod stSpec.workerName stSpec.retKind wrapperCapArgs wrapperParamArgs stSpec.stParams fallbackBodyCode
      stWorkerInline = if exprSizeWithin 220 expandedEffInner && not (String.contains (Pattern (stSpec.workerName <> "(")) stBodyCode) then "#[inline]\n    " else ""
      _ = ctx
  in stWorkerInline <> "fn " <> stSpec.workerName <> stLtDecl <> "(" <> stAllArgsCode <> ") -> " <> stRetRust <> " {\n        " <> stBodyCode <> "\n    }\n    "
     <> "fn " <> fnName <> ltDecl <> "(" <> allArgsCode <> ") -> crate::UnknownType {\n        " <> wrapperBodyCode <> "\n    }"
