-- | Proven-invariant iterative + 512-node slab specialization for balanced
-- | binary tree builders starting from an Empty constructor and consumed by
-- | a closed read-only tree traversal.
module Purust.Opt.BalancedLoop
  ( module Purust.Opt.BalancedLoop.Types
  , prepareBalancedLoops
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Set as Set
import Purust.Opt.BalancedLoop.Analysis (extractFnDefs, extractTreeLayout, findFamilies, recognizeConsumer)
import Purust.Opt.BalancedLoop.Emit (emitFastBuilder, emitSlabConsumer, emitSlabStructs)
import Purust.Opt.BalancedLoop.Types (BalancedEnv, BalancedResult, BalancedSlabPair)

prepareBalancedLoops :: BalancedEnv -> BalancedResult
prepareBalancedLoops env =
  let
    layouts = Array.mapMaybe (extractTreeLayout env) env.dataDecls
    fnDefs = extractFnDefs env
    families = Array.concatMap (\layout -> findFamilies env layout fnDefs) layouts
    emitted = foldl (\acc fam ->
      let
        consumers = Array.mapMaybe (recognizeConsumer env fam.builder.norm.ins.bal.layout) fnDefs
      in if Array.null consumers then acc
         else
           let
             layout = fam.builder.norm.ins.bal.layout
             slabNodeTy = env.sanitizeIdent layout.typeName <> "__PurustSlabNode"
             slabTy = env.sanitizeIdent layout.typeName <> "__PurustSlab"
             needStruct = not (Set.member layout.typeName acc.emittedTypes)
             structCode = if needStruct then emitSlabStructs env layout slabNodeTy slabTy else ""
             builderSlab = fam.builder.fn.fullName <> "__purust_slab"
             builderCode = emitFastBuilder env fam.builder slabNodeTy slabTy builderSlab
             consRes = foldl (\cAcc cons ->
               let
                 consSlab = cons.fn.fullName <> "__purust_slab"
                 needCons = not (Set.member consSlab cAcc.emittedCons)
                 consCode = if needCons then emitSlabConsumer env cons slabNodeTy consSlab else ""
                 pair =
                   { consumer: cons.fn.fullName
                   , consumerSlab: consSlab
                   , consumerTreeArgIdx: cons.treeArgIdx
                   , builder: fam.builder.fn.fullName
                   , builderSlab
                   , builderTreeArgIdx: fam.builder.treeArgIdx
                   , builderScalarArgTypes: Array.mapMaybe (Array.index fam.builder.fn.argTypes) fam.builder.scalarIndices
                   , consumerOtherArgTypes: Array.mapMaybe (Array.index cons.fn.argTypes) cons.otherIndices
                   , consumerRetType: cons.fn.retType
                   , emptyCtorName: layout.emptyCtor
                   , treeTypeName: layout.typeName
                   }
               in
                 { code: cAcc.code <> consCode
                 , pairs: Array.snoc cAcc.pairs pair
                 , emittedCons: Set.insert consSlab cAcc.emittedCons
                 }
             ) { code: "", pairs: [], emittedCons: acc.emittedCons } consumers
           in
             { code: acc.code <> structCode <> builderCode <> consRes.code
             , pairs: acc.pairs <> consRes.pairs
             , emittedTypes: Set.insert layout.typeName acc.emittedTypes
             , emittedCons: consRes.emittedCons
             }
    ) { code: "", pairs: [], emittedTypes: Set.empty, emittedCons: Set.empty } families
  in
    { code: emitted.code, pairs: emitted.pairs }
