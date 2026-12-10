-- | CPS continuation defunctionalization into explicit iterative stack loops.
module Purust.CodeGen.Expr.CpsDefuncEmit
  ( tryEmitCpsDefunc
  ) where

import Prelude
import Control.Alternative (guard)
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Pair(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import Purust.DataLayout (ValueEnums)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Ident(..))
import Data.String as String
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Purust.CodeGen.Types (ReuseContext, CpsTree(..), EmitExprFn)
import Purust.CodeGen.TypeRepr (boxUnbox, codegenExprTypeWithValueEnums, directCallName, freeVariables, localVarName, sanitizeIdent, stripCodegenWrappers, unwrapType)
import Purust.CodeGen.Ir.Core (inferTypeExpr)
import Purust.CodeGen.Ir.Analysis (copyScalarType)

tryEmitCpsDefunc
  :: EmitExprFn -> Map.Map String String
  -> ValueEnums
  -> String
  -> Set.Set String
  -> ReuseContext
  -> Map.Map String ExprType
  -> Map.Map String (Array (Tuple String ExprType))
  -> Map.Map String ExprType
  -> String
  -> Array String
  -> Array ExprType
  -> ExprType
  -> NeutralExpr
  -> Maybe String
tryEmitCpsDefunc emitExpr renames valueEnums modNameStr allZeroArity reuseContext aritiesMap globalClassFields bound identName params argTypes retType body =
  let
    nParams = Array.length params
    retRepr = codegenExprTypeWithValueEnums valueEnums modNameStr true retType
    findContIdx i
      | i < 0 = Nothing
      | otherwise = case Array.index params i, Array.index argTypes i of
          Just pName, Just pTy | sanitizeIdent pName /= "_" ->
            case unwrapType pTy of
              Func [ resTy ] rTy
                | codegenExprTypeWithValueEnums valueEnums modNameStr true rTy == retRepr ->
                    Just { idx: i, param: sanitizeIdent pName, resTy }
              _ -> findContIdx (i - 1)
          _, _ -> findContIdx (i - 1)
  in if nParams < 2 then Nothing
     else case findContIdx (nParams - 1) of
       Nothing -> Nothing
       Just contInfo ->
         let
           contIdx = contInfo.idx
           contParam = contInfo.param
           resTy = contInfo.resTy
           nonContIndices = Array.filter (_ /= contIdx) (Array.range 0 (nParams - 1))
           nonContParams = Array.mapMaybe (\i -> map sanitizeIdent (Array.index params i)) nonContIndices
           nonContTypes = Array.mapMaybe (\i -> Array.index argTypes i) nonContIndices
           noCont e = not (Set.member contParam (freeVariables e))
           dropAt idx arr = Array.take idx arr <> Array.drop (idx + 1) arr

           analyze :: Map.Map String ExprType -> Int -> NeutralExpr -> Maybe { tree :: CpsTree, frames :: Array { frameIdx :: Int, resParam :: String, nextArgs :: Array NeutralExpr, captures :: Array (Tuple String ExprType) }, hasRet :: Boolean }
           analyze curBound nextIdx e = case stripCodegenWrappers e of
             NeutralExpr (Branch pairs def) -> do
               let pArr = NonEmptyArray.toArray pairs
               guard (Array.all (\(Pair c _) -> noCont c) pArr)
               st <- Array.foldl (\mbAcc (Pair c arm) -> do
                 acc <- mbAcc
                 r <- analyze curBound acc.nextIdx arm
                 pure { pairs: Array.snoc acc.pairs (Tuple c r.tree), frames: acc.frames <> r.frames, nextIdx: acc.nextIdx + Array.length r.frames, hasRet: acc.hasRet || r.hasRet }
               ) (Just { pairs: [], frames: [], nextIdx, hasRet: false }) pArr
               rd <- analyze curBound st.nextIdx def
               pure { tree: CpsBranch st.pairs rd.tree, frames: st.frames <> rd.frames, hasRet: st.hasRet || rd.hasRet }
             NeutralExpr (Let mbId lvl v b) -> do
               guard (noCont v)
               let nm = case mbId of
                     Just (Ident n) -> sanitizeIdent n
                     Nothing -> "lvl_" <> show (unwrap lvl)
               guard (nm /= contParam)
               let vTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound v
               rb <- analyze (Map.insert nm vTy curBound) nextIdx b
               pure { tree: CpsLet nm vTy v rb.tree, frames: rb.frames, hasRet: rb.hasRet }
             NeutralExpr (App fn args) ->
               let argsArr = NonEmptyArray.toArray args
               in if localVarName fn == Just contParam && Array.length argsArr == 1 then
                    case Array.index argsArr 0 of
                      Just valExpr | noCont valExpr ->
                        Just { tree: CpsReturn valExpr, frames: [], hasRet: true }
                      _ -> Nothing
                  else if directCallName modNameStr fn == Just identName && Array.length argsArr == nParams then
                    case Array.index argsArr contIdx of
                      Just contArg ->
                        let otherArgs = dropAt contIdx argsArr
                        in if not (Array.all noCont otherArgs) then Nothing
                           else if localVarName contArg == Just contParam then
                             Just { tree: CpsTail otherArgs, frames: [], hasRet: false }
                           else case stripCodegenWrappers contArg of
                             NeutralExpr (Abs rParams innerCall)
                               | [ Tuple rMbId rLvl ] <- NonEmptyArray.toArray rParams
                               , NeutralExpr (App innerFn innerArgs) <- stripCodegenWrappers innerCall
                               , directCallName modNameStr innerFn == Just identName
                               , innerArr <- NonEmptyArray.toArray innerArgs
                               , Array.length innerArr == nParams
                               , Just innerCont <- Array.index innerArr contIdx
                               , localVarName innerCont == Just contParam
                               , nextArgs <- dropAt contIdx innerArr
                               , Array.all noCont nextArgs ->
                                   let resParam = case rMbId of
                                         Just (Ident n) -> sanitizeIdent n
                                         Nothing -> "lvl_" <> show (unwrap rLvl)
                                       nextFvs = Set.delete resParam (Set.delete contParam (Array.foldl (\a x -> Set.union a (freeVariables x)) Set.empty nextArgs))
                                       capNames = Array.filter (\v -> Map.member v curBound) (Array.fromFoldable nextFvs)
                                       captures = Array.mapMaybe (\v -> map (\t -> Tuple v t) (Map.lookup v curBound)) capNames
                                       -- Make sure no unbound local escaped
                                       allResolved = Array.all (\v -> Map.member v curBound || Map.member v aritiesMap || Set.member v allZeroArity) (Array.fromFoldable nextFvs)
                                   in if allResolved then
                                        let frame = { frameIdx: nextIdx, resParam, nextArgs, captures }
                                        in Just { tree: CpsPush { frameIdx: nextIdx, callArgs: otherArgs, resParam, nextArgs, captures }, frames: [ frame ], hasRet: false }
                                      else Nothing
                             _ -> Nothing
                      Nothing -> Nothing
                  else Nothing
             _ -> Nothing
         in case analyze bound 0 body of
           Just parsed | parsed.hasRet && not (Array.null parsed.frames) ->
             let
               allCopyFrames = Array.all (\f -> Array.all (\(Tuple _ ty) -> copyScalarType valueEnums modNameStr ty) f.captures) parsed.frames
               frameEnumDef =
                 (if allCopyFrames then "#[derive(Clone, Copy)]\n" else "") <>
                 "enum __PurustCpsFrame {\n" <>
                 String.joinWith "" (map (\f ->
                   let fieldTys = map (\(Tuple _ ty) -> codegenExprTypeWithValueEnums valueEnums modNameStr false ty) f.captures
                   in "    F" <> show f.frameIdx <> "(" <> String.joinWith ", " fieldTys <> "),\n"
                 ) parsed.frames) <>
                 "}\n"
               stackInit =
                 if allCopyFrames then
                   "let mut __cps_inline: [std::mem::MaybeUninit<__PurustCpsFrame>; 128] = unsafe { std::mem::MaybeUninit::uninit().assume_init() };\n" <>
                   "let mut __cps_len: usize = 0;\n" <>
                   "let mut __cps_overflow: std::vec::Vec<__PurustCpsFrame> = std::vec::Vec::new();\n"
                 else
                   "let mut __cps_stack: std::vec::Vec<__PurustCpsFrame> = std::vec::Vec::new();\n"
               pushFrameCode frameExpr =
                 if allCopyFrames then
                   "if __cps_len < 128 { __cps_inline[__cps_len].write(" <> frameExpr <> "); __cps_len += 1; } else { __cps_overflow.push(" <> frameExpr <> "); }"
                 else
                   "__cps_stack.push(" <> frameExpr <> ");"
               popExpr =
                 if allCopyFrames then
                   "if !__cps_overflow.is_empty() { __cps_overflow.pop() } else if __cps_len > 0 { __cps_len -= 1; std::option::Option::Some(unsafe { __cps_inline[__cps_len].assume_init_read() }) } else { std::option::Option::None }"
                 else
                   "__cps_stack.pop()"
               emitParamUpdates curBound curAlive argExprs =
                 let argFrees = map freeVariables argExprs
                     isInv i = case Array.index nonContParams i, Array.index argExprs i of
                       Just pName, Just aExpr -> pName /= "_" && localVarName aExpr == Just pName
                       _, _ -> false
                     invSet = Set.fromFoldable $ Array.mapMaybe (\i -> if isInv i then Array.index nonContParams i else Nothing) (Array.range 0 (Array.length nonContParams - 1))
                     tmps = Array.mapWithIndex (\i aExpr ->
                       if isInv i then ""
                       else
                         let subF = Array.drop (i + 1) argFrees
                             aAlive = Set.union invSet (Set.union curAlive (Array.foldl Set.union Set.empty subF))
                             pTy = fromMaybe Any (Array.index nonContTypes i)
                             raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound aAlive false aExpr
                             aTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound aExpr
                             conv = boxUnbox renames valueEnums globalClassFields modNameStr pTy aTy raw
                         in "        let __cps_t_" <> show i <> " = " <> conv <> ";\n"
                     ) argExprs
                     assigns = Array.mapWithIndex (\i pName ->
                       if isInv i then ""
                       else "        " <> pName <> " = __cps_t_" <> show i <> ";\n"
                     ) nonContParams
                 in String.joinWith "" tmps <> String.joinWith "" assigns
               emitPopArms = String.joinWith "" (map (\f ->
                 let patNames = Array.mapWithIndex (\j _ -> "__cps_c_" <> show j) f.captures
                     capBinds = String.joinWith "" (Array.mapWithIndex (\j (Tuple cName _) ->
                       "                let mut " <> cName <> " = __cps_c_" <> show j <> ";\n"
                     ) f.captures)
                     armBound = Map.insert f.resParam resTy (Array.foldl (\b (Tuple cName cTy) -> Map.insert cName cTy b) bound f.captures)
                     argFrees = map freeVariables f.nextArgs
                     nextVals = Array.mapWithIndex (\i aExpr ->
                       let subF = Array.drop (i + 1) argFrees
                           aAlive = Array.foldl Set.union Set.empty subF
                           pTy = fromMaybe Any (Array.index nonContTypes i)
                           raw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields armBound aAlive false aExpr
                           aTy = inferTypeExpr modNameStr aritiesMap globalClassFields armBound aExpr
                       in boxUnbox renames valueEnums globalClassFields modNameStr pTy aTy raw
                     ) f.nextArgs
                     tupleBinds = String.joinWith ", " (Array.mapWithIndex (\i _ -> "__cps_n_" <> show i) nonContParams)
                     tupleAssigns = String.joinWith "" (Array.mapWithIndex (\i pName ->
                       "            " <> pName <> " = __cps_n_" <> show i <> ";\n"
                     ) nonContParams)
                 in "        __PurustCpsFrame::F" <> show f.frameIdx <> "(" <> String.joinWith ", " patNames <> ") => {\n" <>
                    "            let (" <> tupleBinds <> ",) = {\n" <>
                    capBinds <>
                    (if f.resParam /= "_" then "                let mut " <> f.resParam <> " = __cps_val;\n" else "                drop(__cps_val);\n") <>
                    "                (" <> String.joinWith ", " nextVals <> ",)\n" <>
                    "            };\n" <>
                    tupleAssigns <>
                    "            continue;\n" <>
                    "        }\n"
               ) parsed.frames)
               emitTree curBound tree = case tree of
                 CpsReturn valExpr ->
                   let vRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound Set.empty false valExpr
                       vTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound valExpr
                       vCode = boxUnbox renames valueEnums globalClassFields modNameStr resTy vTy vRaw
                   in "{\n    let __cps_val = " <> vCode <> ";\n" <>
                      "    if let std::option::Option::Some(__cps_frame) = (" <> popExpr <> ") {\n" <>
                      "        match __cps_frame {\n" <> emitPopArms <> "        }\n" <>
                      "    } else {\n" <>
                      "        break (" <> contParam <> ").invoke(__cps_val);\n" <>
                      "    }\n}"
                 CpsTail args ->
                   "{\n" <> emitParamUpdates curBound Set.empty args <> "        continue;\n    }"
                 CpsPush p ->
                   let capSet = Set.fromFoldable (map (\(Tuple c _) -> c) p.captures)
                       capArgs = String.joinWith ", " (map (\(Tuple cName cTy) ->
                         if copyScalarType valueEnums modNameStr cTy then cName else cName <> ".clone()"
                       ) p.captures)
                       frameExpr = "__PurustCpsFrame::F" <> show p.frameIdx <> "(" <> capArgs <> ")"
                       updates = emitParamUpdates curBound capSet p.callArgs
                   in "{\n    let __cps_new_frame = " <> frameExpr <> ";\n" <>
                      "    " <> pushFrameCode "__cps_new_frame" <> "\n" <>
                      updates <>
                      "        continue;\n    }"
                 CpsBranch pairs def ->
                   let emitBr idx = case Array.index pairs idx of
                         Nothing -> emitTree curBound def
                         Just (Tuple cond arm) ->
                           let cRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.fromFoldable (Map.keys curBound)) false cond
                               cTy = inferTypeExpr modNameStr aritiesMap globalClassFields curBound cond
                               cCode = boxUnbox renames valueEnums globalClassFields modNameStr Boolean cTy cRaw
                           in "if " <> cCode <> " {\n" <> emitTree curBound arm <> "\n} else {\n" <> emitBr (idx + 1) <> "\n}"
                   in emitBr 0
                 CpsLet nm vTy vExpr nextTree ->
                   let vRaw = emitExpr renames valueEnums modNameStr allZeroArity reuseContext Nothing aritiesMap globalClassFields curBound (Set.fromFoldable (Map.keys curBound)) false vExpr
                   in "{\n    let mut " <> nm <> " = " <> vRaw <> ";\n" <> emitTree (Map.insert nm vTy curBound) nextTree <> "\n}"
             in Just ("{\n" <> frameEnumDef <> stackInit <> "loop {\n    " <> emitTree bound parsed.tree <> "\n}\n}")
           _ -> Nothing

-- | Direct imperative state-threading lowering for a same-module `Traversable`
-- | dictionary's `traverse` applied to a `StateT s Identity` `Applicative` and
-- | run on an initial state `stArg`. Eliminates intermediate `StateT` closures,
-- | curried constructor `Func1::Shared` wrappers, and unused branch bindings.
