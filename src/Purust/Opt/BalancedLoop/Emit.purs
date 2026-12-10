-- | Emits 512-node uninit slab structs, affinity 3-cell rotations, iterative builders, and slab consumers.
module Purust.Opt.BalancedLoop.Emit
  ( emitSlabStructs
  , emitAffinityRotation
  , emitFastBuilder
  , emitSlabConsumer
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..))
import PureScript.Backend.Optimizer.CoreFn (Ident(..), ProperName(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendOperator(..), BackendOperator1(..), BackendSyntax(..), Level(..), Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.BalancedLoop.Types (BalancerSpec, BalancedEnv, BuildStep(..), BuildTree(..), BuilderSpec, ConsumerSpec, DescentAction(..), DescentTree(..), RotFieldVal(..), RotationCase, TreeLayout)
import Purust.Opt.BalancedLoop.Analysis (localName, sameModuleCtor, sameModuleVar, stripExpr)

emitSlabStructs :: BalancedEnv -> TreeLayout -> String -> String -> String
emitSlabStructs env layout slabNodeTy slabTy =
  let
    fieldsCode = String.joinWith "\n" $ Array.mapWithIndex (\i ty ->
      let fTy = if i == layout.leftIdx || i == layout.rightIdx then "*mut " <> slabNodeTy
                else env.representation ty
      in "    f" <> show i <> ": " <> fTy <> ","
    ) layout.fields
  in
    "\n#[derive(Clone, Copy)]\nstruct " <> slabNodeTy <> " {\n" <> fieldsCode <> "\n}\n" <>
    "struct " <> slabTy <> " {\n    _chunks: Vec<Vec<std::mem::MaybeUninit<" <> slabNodeTy <> ">>>,\n    root: *mut " <> slabNodeTy <> ",\n}\n"

emitAffinityRotation :: BalancedEnv -> BalancerSpec -> RotationCase -> String
emitAffinityRotation env bal rot =
  let
    layout = bal.layout
    otherChild = if rot.childSlot == layout.leftIdx then layout.rightIdx else layout.leftIdx
    otherGrand = if rot.grandSlot == layout.leftIdx then layout.rightIdx else layout.leftIdx
    fieldExprFor = case _ of
      RFCell "left" -> "__cell_left"
      RFCell "right" -> "__cell_right"
      RFCell s -> s
      RFEnum cn -> bal.tagTypeRepr <> "::" <> env.sanitizeIdent cn
      RFSubtree p ->
        if p == [ rot.childSlot, rot.grandSlot, layout.leftIdx ] then "(*__g).f" <> show layout.leftIdx
        else if p == [ rot.childSlot, rot.grandSlot, layout.rightIdx ] then "(*__g).f" <> show layout.rightIdx
        else if p == [ rot.childSlot, otherGrand ] then "(*__r).f" <> show otherGrand
        else "(*__p).f" <> show otherChild
      RFScalar p ->
        let fIdx = fromMaybe 0 (Array.last p)
            prefix = Array.dropEnd 1 p
            owner = if Array.null prefix then "__p"
                    else if prefix == [ rot.childSlot ] then "__r"
                    else "__g"
        in "(*" <> owner <> ").f" <> show fIdx
    knownVal cell idx =
      if idx == bal.tagIdx then
        Just (bal.tagTypeRepr <> "::" <> env.sanitizeIdent (if cell == "__p" then bal.guardTag else bal.triggerTag))
      else if cell == "__p" && idx == rot.childSlot then Just "__r"
      else if cell == "__r" && idx == rot.grandSlot then Just "__g"
      else Nothing
    resolveTargetExpr perm = case _ of
      RFCell "left" -> perm.left
      RFCell "right" -> perm.right
      other -> fieldExprFor other
    isAlready perm cell idx fv =
      let target = resolveTargetExpr perm fv
      in target == "(*" <> cell <> ").f" <> show idx || knownVal cell idx == Just target
    scoreNode perm cell fvs =
      foldl (+) 0 (Array.mapWithIndex (\i fv -> if isAlready perm cell i fv then 1 else 0) fvs)
    perms =
      [ { root: "__r", left: "__g", right: "__p" }
      , { root: "__r", left: "__p", right: "__g" }
      , { root: "__g", left: "__r", right: "__p" }
      , { root: "__g", left: "__p", right: "__r" }
      , { root: "__p", left: "__r", right: "__g" }
      , { root: "__p", left: "__g", right: "__r" }
      ]
    scorePerm p = scoreNode p p.root rot.rootFields + scoreNode p p.left rot.leftFields + scoreNode p p.right rot.rightFields
    best = foldl (\acc p -> if scorePerm p > scorePerm acc then p else acc)
      { root: "__r", left: "__g", right: "__p" } perms
    plannedFor cell fvs = Array.mapMaybe (\(Tuple i fv) ->
      if isAlready best cell i fv then Nothing
      else Just { cell, idx: i, rhs: resolveTargetExpr best fv }) (Array.mapWithIndex Tuple fvs)
    allWrites = plannedFor best.left rot.leftFields <> plannedFor best.right rot.rightFields <> plannedFor best.root rot.rootFields
    -- Snapshot any dereferenced RHS before writing so overlapping field reads/writes never clobber!
    staged = foldl (\acc (Tuple wi w) ->
      if String.take 2 w.rhs == "(*" then
        let tmp = "__rot_v" <> show wi
        in { snaps: Array.snoc acc.snaps ("let " <> tmp <> " = " <> w.rhs <> ";")
           , writes: Array.snoc acc.writes ("(*" <> w.cell <> ").f" <> show w.idx <> " = " <> tmp <> ";") }
      else
        acc { writes = Array.snoc acc.writes ("(*" <> w.cell <> ").f" <> show w.idx <> " = " <> w.rhs <> ";") }
    ) { snaps: [], writes: [] } (Array.mapWithIndex Tuple allWrites)
    setRoot = if best.root == "__r" then "" else " __r = " <> best.root <> ";"
  in
    "let __g = (*__r).f" <> show rot.grandSlot <> ";\n" <>
    "if !__g.is_null() && matches!((*__g).f" <> show bal.tagIdx <> ", " <> bal.tagTypeRepr <> "::" <> env.sanitizeIdent bal.triggerTag <> ") {\n" <>
    "    " <> String.joinWith " " staged.snaps <> " " <> String.joinWith " " staged.writes <> setRoot <> "\n    continue;\n}"

emitFastBuilder :: BalancedEnv -> BuilderSpec -> String -> String -> String -> String
emitFastBuilder env b slabNodeTy slabTy builderSlab =
  let
    norm = b.norm
    ins = norm.ins
    bal = ins.bal
    layout = bal.layout
    guardTagCode = bal.tagTypeRepr <> "::" <> env.sanitizeIdent bal.guardTag
    triggerTagCode = bal.tagTypeRepr <> "::" <> env.sanitizeIdent bal.triggerTag
    scalarParams = Array.mapMaybe (\i -> do
      p <- Array.index b.fn.params i
      ty <- Array.index b.fn.argTypes i
      pure (Tuple p ty)) b.scalarIndices
    paramsSig = String.joinWith ", " (map (\(Tuple p ty) -> "mut " <> env.sanitizeIdent p <> ": " <> env.representation ty) scalarParams)
    buildBound0 = Map.fromFoldable (map (\(Tuple p ty) -> Tuple (env.sanitizeIdent p) ty) scalarParams)
    insScalarParams = Array.mapMaybe (\i -> do
      p <- Array.index ins.fn.params i
      ty <- Array.index ins.fn.argTypes i
      pure (Tuple p ty)) ins.scalarIndices
    insTreeParam = fromMaybe "" (Array.index ins.fn.params ins.treeArgIdx)
    normScalarParams = Array.mapMaybe (\i -> do
      p <- Array.index norm.fn.params i
      ty <- Array.index norm.fn.argTypes i
      pure (Tuple p ty)) norm.scalarIndices
    normBound = Map.fromFoldable (map (\(Tuple p ty) -> Tuple (env.sanitizeIdent p) ty) normScalarParams)
    -- Rewrite scalar field accessors on insTreeParam to synthetic locals `__cur_f_{i}`
    rewriteCurAccessors expr@(NeutralExpr syn) = case syn of
      Typed ty inner -> NeutralExpr (Typed ty (rewriteCurAccessors inner))
      Syn.TypeApp inner ty -> NeutralExpr (Syn.TypeApp (rewriteCurAccessors inner) ty)
      Accessor base (GetCtorField q _ (ProperName tn) (Ident cn) _ idx)
        | tn == layout.typeName && cn == layout.nodeCtor
          && sameModuleCtor env.modName q == Just layout.nodeCtor
          && localName base == Just insTreeParam ->
            NeutralExpr (Local (Just (Ident ("__cur_f_" <> show idx))) (Level (-1)))
      PrimOp (Op1 op a) -> NeutralExpr (PrimOp (Op1 op (rewriteCurAccessors a)))
      PrimOp (Op2 op l r) -> NeutralExpr (PrimOp (Op2 op (rewriteCurAccessors l) (rewriteCurAccessors r)))
      App f args -> NeutralExpr (App (rewriteCurAccessors f) (map rewriteCurAccessors args))
      CtorSaturated q ct tn cn fs -> NeutralExpr (CtorSaturated q ct tn cn (map (\(Tuple k v) -> Tuple k (rewriteCurAccessors v)) fs))
      Let id lvl v body -> NeutralExpr (Let id lvl (rewriteCurAccessors v) (rewriteCurAccessors body))
      Branch bs d -> NeutralExpr (Branch (map (\(Pair c y) -> Pair (rewriteCurAccessors c) (rewriteCurAccessors y)) bs) (rewriteCurAccessors d))
      _ -> expr
    curFieldBound = Map.fromFoldable (Array.mapMaybe (\(Tuple i ty) ->
      if i == layout.leftIdx || i == layout.rightIdx then Nothing
      else Just (Tuple ("__cur_f_" <> show i) ty)) (Array.mapWithIndex Tuple layout.fields))
    insBound0 = Map.union (Map.fromFoldable (map (\(Tuple p ty) -> Tuple (env.sanitizeIdent p) ty) insScalarParams)) curFieldBound
    bindUsedCurFields e =
      let fvs = env.freeVars e
      in String.joinWith " " (Array.mapMaybe (\(Tuple i _) ->
           let nm = "__cur_f_" <> show i
           in if Set.member nm fvs then Just ("let " <> nm <> " = (*__cur).f" <> show i <> ";") else Nothing)
           (Array.mapWithIndex Tuple layout.fields))
    emitDescent curBound = case _ of
      DescentLeaf DescendLeft -> "__cur = (*__cur).f" <> show layout.leftIdx <> ";"
      DescentLeaf DescendRight -> "__dir_mask |= 1; __cur = (*__cur).f" <> show layout.rightIdx <> ";"
      DescentLeaf KeepUnchanged -> "__unchanged = true; break;"
      DescentLet nm val body ->
        let rw = rewriteCurAccessors val
            binds = bindUsedCurFields rw
            vCode = env.emitExpr curBound rw
            vTy = env.inferType val
            sNm = env.sanitizeIdent nm
        in "{ " <> binds <> " let mut " <> sNm <> " = " <> vCode <> "; " <> emitDescent (Map.insert sNm vTy curBound) body <> " }"
      DescentBranch cond yes no ->
        let rw = rewriteCurAccessors cond
            binds = bindUsedCurFields rw
            cCode = env.emitExpr curBound rw
        in "{ " <> binds <> " if " <> cCode <> " { " <> emitDescent curBound yes <> " } else { " <> emitDescent curBound no <> " } }"
    insLeafBound = Map.fromFoldable (map (\(Tuple p ty) -> Tuple (env.sanitizeIdent p) ty) insScalarParams)
    leafFieldWrites = String.joinWith "\n                " (Array.mapWithIndex (\i _ ->
      if i == layout.leftIdx || i == layout.rightIdx then
        "(*__r).f" <> show i <> " = std::ptr::null_mut();"
      else case Array.find (\(Tuple fi _) -> fi == i) ins.leafScalars of
        Just (Tuple _ valExpr) -> "(*__r).f" <> show i <> " = " <> env.emitExpr insLeafBound valExpr <> ";"
        Nothing -> "(*__r).f" <> show i <> " = " <> triggerTagCode <> ";"
    ) layout.fields)
    leftRots = Array.filter (\r -> r.childSlot == layout.leftIdx) bal.rotations
    rightRots = Array.filter (\r -> r.childSlot == layout.rightIdx) bal.rotations
    emitSideAscent sideIdx rots =
      "if (*__p).f" <> show sideIdx <> " != __r { (*__p).f" <> show sideIdx <> " = __r; }\n" <>
      "if matches!((*__p).f" <> show bal.tagIdx <> ", " <> guardTagCode <> ") {\n" <>
      "    if matches!((*__r).f" <> show bal.tagIdx <> ", " <> triggerTagCode <> ") {\n" <>
      String.joinWith "\n" (map (emitAffinityRotation env bal) rots) <> "\n" <>
      "    }\n" <>
      "    __broke = true;\n" <>
      "    break;\n" <>
      "}\n" <>
      "__r = __p;"
    emitBuildStep curBound = case _ of
      BuildLeaf (BuildDone true) -> "return " <> slabTy <> " { _chunks: __chunks, root: __root };"
      BuildLeaf (BuildDone false) -> "return " <> slabTy <> " { _chunks: __chunks, root: std::ptr::null_mut() };"
      BuildLeaf (BuildRecurse nextScalars normScalars) ->
        let
          stageNormArgs = String.joinWith "\n            " (Array.mapWithIndex (\i arg ->
            "let __narg_" <> show i <> " = " <> env.emitExpr curBound arg <> ";") normScalars)
          bindNormArgs = String.joinWith "\n            " (Array.mapWithIndex (\i (Tuple p ty) ->
            "let mut " <> env.sanitizeIdent p <> ": " <> env.representation ty <> " = __narg_" <> show i <> ";") normScalarParams)
          stageInsArgs = String.joinWith "\n            " (Array.mapWithIndex (\i arg ->
            "let __iarg_" <> show i <> " = " <> env.emitExpr normBound arg <> ";") norm.insScalarArgs)
          bindInsArgs = String.joinWith "\n            " (Array.mapWithIndex (\i (Tuple p ty) ->
            "let mut " <> env.sanitizeIdent p <> ": " <> env.representation ty <> " = __iarg_" <> show i <> ";") insScalarParams)
          bindNexts = String.joinWith "\n            " (Array.mapWithIndex (\i arg ->
            "let __next_" <> show i <> " = " <> env.emitExpr curBound arg <> ";") nextScalars)
          updateScalars = String.joinWith "\n            " (Array.mapWithIndex (\i (Tuple p _) ->
            env.sanitizeIdent p <> " = __next_" <> show i <> ";") scalarParams)
        in
          "{\n            " <> bindNexts <> "\n            " <> stageNormArgs <> "\n            {\n            " <> bindNormArgs <> "\n            " <> stageInsArgs <> "\n            {\n            " <> bindInsArgs <> "\n" <>
          "            let mut __depth: usize = 0;\n" <>
          "            let mut __dir_mask: u64 = 0;\n" <>
          "            let mut __cur = __root;\n" <>
          "            let mut __unchanged = false;\n" <>
          "            while !__cur.is_null() {\n" <>
          "                if __depth >= 64 { panic!(\"balanced tree height exceeded 64\"); }\n" <>
          "                unsafe {\n" <>
          "                    *__path.get_unchecked_mut(__depth) = __cur;\n" <>
          "                    __depth += 1;\n" <>
          "                    __dir_mask <<= 1;\n" <>
          "                    " <> emitDescent insBound0 ins.descent <> "\n" <>
          "                }\n" <>
          "            }\n" <>
          "            if !__unchanged {\n" <>
          "                if __pos == 512 {\n" <>
          "                    let mut __b: Vec<std::mem::MaybeUninit<" <> slabNodeTy <> ">> = Vec::with_capacity(512);\n" <>
          "                    __cur_slab = __b.as_mut_ptr() as *mut " <> slabNodeTy <> ";\n" <>
          "                    __chunks.push(__b);\n" <>
          "                    __pos = 0;\n" <>
          "                }\n" <>
          "                let mut __r = unsafe { __cur_slab.add(__pos) };\n" <>
          "                __pos += 1;\n" <>
          "                unsafe {\n" <>
          "                " <> leafFieldWrites <> "\n" <>
          "                if __depth == 0 {\n" <>
          "                    __root = __r;\n" <>
          "                    (*__root).f" <> show bal.tagIdx <> " = " <> guardTagCode <> ";\n" <>
          "                } else {\n" <>
          "                    __depth -= 1;\n" <>
          "                    let mut __p = *__path.get_unchecked(__depth);\n" <>
          "                    if (__dir_mask & 1) == 0 { (*__p).f" <> show layout.leftIdx <> " = __r; } else { (*__p).f" <> show layout.rightIdx <> " = __r; }\n" <>
          "                    __dir_mask >>= 1;\n" <>
          "                    if !matches!((*__p).f" <> show bal.tagIdx <> ", " <> guardTagCode <> ") {\n" <>
          "                        __r = __p;\n" <>
          "                        let mut __broke = false;\n" <>
          "                        while __depth > 0 {\n" <>
          "                            __depth -= 1;\n" <>
          "                            __p = *__path.get_unchecked(__depth);\n" <>
          "                            let __d = __dir_mask & 1;\n" <>
          "                            __dir_mask >>= 1;\n" <>
          "                            if __d == 0 {\n" <> emitSideAscent layout.leftIdx leftRots <> "\n" <>
          "                            } else {\n" <> emitSideAscent layout.rightIdx rightRots <> "\n" <>
          "                            }\n" <>
          "                        }\n" <>
          "                        if !__broke {\n" <>
          "                            __root = __r;\n" <>
          "                            (*__root).f" <> show bal.tagIdx <> " = " <> guardTagCode <> ";\n" <>
          "                        }\n" <>
          "                    }\n" <>
          "                }\n" <>
          "                }\n" <>
          "            }\n" <>
          "            }\n            }\n            " <> updateScalars <> "\n            continue;\n        }"
      BuildLet nm val body ->
        let vCode = env.emitExpr curBound val
            vTy = env.inferType val
            sNm = env.sanitizeIdent nm
        in "{ let mut " <> sNm <> " = " <> vCode <> "; " <> emitBuildStep (Map.insert sNm vTy curBound) body <> " }"
      BuildBranch cond yes no ->
        let cCode = env.emitExpr curBound cond
        in "if " <> cCode <> " { " <> emitBuildStep curBound yes <> " } else { " <> emitBuildStep curBound no <> " }"
  in
    "\nfn " <> builderSlab <> "(" <> paramsSig <> ") -> " <> slabTy <> " {\n" <>
    "    let mut __chunks: Vec<Vec<std::mem::MaybeUninit<" <> slabNodeTy <> ">>> = Vec::new();\n" <>
    "    let mut __cur_slab: *mut " <> slabNodeTy <> " = std::ptr::null_mut();\n" <>
    "    let mut __pos: usize = 512;\n" <>
    "    let mut __root: *mut " <> slabNodeTy <> " = std::ptr::null_mut();\n" <>
    "    let mut __path: [*mut " <> slabNodeTy <> "; 64] = [std::ptr::null_mut(); 64];\n" <>
    "    loop {\n        " <> emitBuildStep buildBound0 b.body <> "\n    }\n}\n"

emitSlabConsumer :: BalancedEnv -> ConsumerSpec -> String -> String -> String
emitSlabConsumer env cons slabNodeTy consSlab =
  let
    layout = cons.layout
    treeParam = fromMaybe "" (Array.index cons.fn.params cons.treeArgIdx)
    otherParams = Array.mapMaybe (\i -> do
      p <- Array.index cons.fn.params i
      ty <- Array.index cons.fn.argTypes i
      pure (Tuple p ty)) cons.otherIndices
    paramsSig = String.joinWith ", "
      (Array.cons ("__slab_node: *const " <> slabNodeTy)
        (map (\(Tuple p ty) -> "mut " <> env.sanitizeIdent p <> ": " <> env.representation ty) otherParams))
    retStr = env.representation cons.fn.retType
    bound0 = Map.fromFoldable (map (\(Tuple p ty) -> Tuple (env.sanitizeIdent p) ty) otherParams)
    emitBody curBound idxCounter expr =
      if not (Set.member treeParam (env.freeVars expr)) then
        env.emitExpr curBound expr
      else case stripExpr expr of
        NeutralExpr (PrimOp (Op1 (OpIsTag q) v)) | localName v == Just treeParam ->
          case sameModuleCtor env.modName q of
            Just cn | cn == layout.emptyCtor -> "(__slab_node.is_null())"
            Just cn | cn == layout.nodeCtor -> "(!__slab_node.is_null())"
            _ -> "false"
        NeutralExpr (Accessor base (GetCtorField _ _ _ _ _ idx)) | localName base == Just treeParam ->
          "unsafe { (*__slab_node).f" <> show idx <> " }"
        NeutralExpr (App f args) | sameModuleVar env.modName f == Just cons.fn.ident ->
          let argsArr = NEA.toArray args
              treeArgCode = case Array.index argsArr cons.treeArgIdx of
                Just (NeutralExpr inner) -> case stripExpr (NeutralExpr inner) of
                  NeutralExpr (Accessor _ (GetCtorField _ _ _ _ _ idx)) -> "unsafe { (*__slab_node).f" <> show idx <> " }"
                  _ -> "__slab_node"
                Nothing -> "__slab_node"
              otherArgCodes = Array.mapMaybe (\i -> Array.index argsArr i <#> \a -> env.emitExpr curBound a) cons.otherIndices
          in consSlab <> "(" <> String.joinWith ", " (Array.cons treeArgCode otherArgCodes) <> ")"
        NeutralExpr (Let mbId lvl val body) ->
          let nm = env.sanitizeIdent (case mbId of
                Just (Ident n) -> n
                Nothing -> "lvl_" <> show (unwrap lvl))
              vCode = emitBody curBound (idxCounter + 1) val
              vTy = env.inferType val
          in "{\n    let mut " <> nm <> " = " <> vCode <> ";\n    " <> emitBody (Map.insert nm vTy curBound) (idxCounter + 2) body <> "\n}"
        NeutralExpr (Branch bs def) ->
          let parts = map (\(Pair c y) ->
                "if " <> emitBody curBound (idxCounter + 1) c <> " {\n    " <> emitBody curBound (idxCounter + 2) y <> "\n}") (NEA.toArray bs)
              defCode = case stripExpr def of
                NeutralExpr (Fail _) -> "unreachable!()"
                _ -> emitBody curBound (idxCounter + 3) def
          in String.joinWith " else " parts <> " else {\n    " <> defCode <> "\n}"
        -- Lift any subexpression referencing treeParam into a let-temp, then delegate the outer PrimOp/App to env.emitExpr!
        NeutralExpr (PrimOp (Op1 op a)) ->
          let tmp = "__cs_t_" <> show idxCounter
              aCode = emitBody curBound (idxCounter + 1) a
              aTy = env.inferType a
              lifted = NeutralExpr (PrimOp (Op1 op (NeutralExpr (Local (Just (Ident tmp)) (Level (-1))))))
          in "{ let " <> tmp <> " = " <> aCode <> "; " <> env.emitExpr (Map.insert tmp aTy curBound) lifted <> " }"
        NeutralExpr (PrimOp (Op2 op a b)) ->
          let tmpA = "__cs_a_" <> show idxCounter
              tmpB = "__cs_b_" <> show idxCounter
              aHas = Set.member treeParam (env.freeVars a)
              bHas = Set.member treeParam (env.freeVars b)
              aExpr = if aHas then NeutralExpr (Local (Just (Ident tmpA)) (Level (-1))) else a
              bExpr = if bHas then NeutralExpr (Local (Just (Ident tmpB)) (Level (-1))) else b
              b1 = if aHas then Map.insert tmpA (env.inferType a) curBound else curBound
              b2 = if bHas then Map.insert tmpB (env.inferType b) b1 else b1
              bindA = if aHas then "let " <> tmpA <> " = " <> emitBody curBound (idxCounter + 1) a <> "; " else ""
              bindB = if bHas then "let " <> tmpB <> " = " <> emitBody curBound (idxCounter + 2) b <> "; " else ""
              lifted = NeutralExpr (PrimOp (Op2 op aExpr bExpr))
          in "{ " <> bindA <> bindB <> env.emitExpr b2 lifted <> " }"
        NeutralExpr (App f args) ->
          let argsArr = NEA.toArray args
              st = foldl (\acc (Tuple i a) ->
                if Set.member treeParam (env.freeVars a) then
                  let tmp = "__cs_arg_" <> show idxCounter <> "_" <> show i
                  in { binds: acc.binds <> "let " <> tmp <> " = " <> emitBody curBound (idxCounter + i + 1) a <> "; "
                     , bound: Map.insert tmp (env.inferType a) acc.bound
                     , newArgs: Array.snoc acc.newArgs (NeutralExpr (Local (Just (Ident tmp)) (Level (-1)))) }
                else
                  acc { newArgs = Array.snoc acc.newArgs a }
              ) { binds: "", bound: curBound, newArgs: [] } (Array.mapWithIndex Tuple argsArr)
          in case NEA.fromArray st.newArgs of
               Just neaArgs -> "{ " <> st.binds <> env.emitExpr st.bound (NeutralExpr (App f neaArgs)) <> " }"
               Nothing -> "unreachable!()"
        _ -> "unreachable!()"
  in
    "\nfn " <> consSlab <> "(" <> paramsSig <> ") -> " <> retStr <> " {\n    " <> emitBody bound0 0 cons.fn.body <> "\n}\n"
