-- | Compound product-producer scalarization (`Branch` and rank-2 Church record eliminators)
-- | inside product-scalarized tail loops.
module Purust.Opt.ProductLoopScalarization.Compound
  ( CompoundHooks
  , tryDecomposeCompoundLet
  ) where

import Prelude

import Control.Monad.State (State)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.Set as Set
import Data.Tuple (Tuple(..), fst)
import PureScript.Backend.Optimizer.CoreFn (ExprType(..), Literal(..), Prop(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendAccessor(..), BackendSyntax(..), Level, Pair(..))
import PureScript.Backend.Optimizer.Syntax as Syn
import Purust.Opt.IrHelpers (annotation, findRank2ExprType, strip, typed)
import Purust.Opt.ProductLoopScalarization.Shape (LeafSpec, LoopRewriteRes, PrefixLet, ProdBinding, ProductPath, ProductShape(..), SelfTarget, flattenShape, freshLevel, hasEffectOrRec, isScalarLeafTy, isTrivialExpr, isTupleQual, isValidTopShape, mentionsHead, projectedRootPath, subShapeAt, topShapeFromTypeIn, traverseMaybe, wrapPrefixLets)

type CompoundHooks =
  { rewriteExpr :: SelfTarget -> Boolean -> Map Level ProdBinding -> NeutralExpr -> State Int (Maybe NeutralExpr)
  , extractSubtree :: SelfTarget -> ProductPath -> ProductShape -> Map Level ProdBinding -> NeutralExpr -> State Int (Maybe { prefixLets :: Array PrefixLet, leaves :: Map ProductPath NeutralExpr })
  , rewriteLoopTail :: SelfTarget -> Map Level ProdBinding -> NeutralExpr -> State Int (Maybe LoopRewriteRes)
  }

shapeContainsRecord :: ProductShape -> Boolean
shapeContainsRecord = case _ of
  PSLeaf _ -> false
  PSRecord _ -> true
  PSTuple a b -> shapeContainsRecord a || shapeContainsRecord b

shapeDepth :: ProductShape -> Int
shapeDepth = case _ of
  PSLeaf _ -> 0
  PSTuple a b -> 1 + max (shapeDepth a) (shapeDepth b)
  PSRecord fs -> 1 + foldl (\acc (Tuple _ s) -> max acc (shapeDepth s)) 0 fs

isCompoundProductProducer :: NeutralExpr -> Boolean
isCompoundProductProducer expr = case strip expr of
  Branch _ _ -> true
  Let _ _ _ b -> isCompoundProductProducer b
  App fn args
    | [ arg0 ] <- NEA.toArray args
    , Lit (LitRecord _) <- strip arg0
    , isJust (findRank2ExprType fn) -> true
  _ -> false

-- | Decompose `let x = rhs in body` when `rhs` is a `Branch` or rank-2 record
-- | eliminator returning a product tree (`Record` / nested `Tuple`), flattening
-- | its result into a synthetic flat record that `LetUnboxed` lowers to a raw
-- | Rust tuple on the stack.
tryDecomposeCompoundLet
  :: CompoundHooks
  -> SelfTarget
  -> Map Level ProdBinding
  -> Level
  -> NeutralExpr
  -> NeutralExpr
  -> State Int (Maybe LoopRewriteRes)
tryDecomposeCompoundLet hooks target prodEnv lvl rhs body =
  if not (isCompoundProductProducer rhs) || hasEffectOrRec rhs || mentionsHead target.isSelfHead rhs then
    pure Nothing
  else case annotation rhs >>= topShapeFromTypeIn rhs of
    Nothing -> pure Nothing
    Just rhsShape ->
      let leafSpecs = flattenShape rhsShape
          leafCount = Array.length leafSpecs
      in if leafCount < 2 || leafCount > 8 || not (shapeContainsRecord rhsShape || shapeDepth rhsShape >= 2) then
           pure Nothing
         else do
           let flatFields = Array.mapWithIndex (\i ls -> Tuple ("__p" <> show i) ls.ty) leafSpecs
               flatRecTy = Record (Row flatFields Nothing)
           mbRhs' <- rewriteProductProducer hooks target rhsShape leafSpecs flatRecTy prodEnv rhs
           case mbRhs' of
             Nothing -> pure Nothing
             Just rhs' -> do
               flatLvl <- freshLevel
               let flatRef = typed flatRecTy (NeutralExpr (Local Nothing flatLvl))
               boundInfo <- foldl (\mAcc (Tuple i ls) -> do
                 acc <- mAcc
                 fLvl <- freshLevel
                 let propName = "__p" <> show i
                     proj = typed ls.ty (NeutralExpr (Accessor flatRef (GetProp propName)))
                     fRef = if isScalarLeafTy ls.ty
                       then typed ls.ty (NeutralExpr (Local Nothing fLvl))
                       else NeutralExpr (Local Nothing fLvl)
                 pure
                   { lets: Array.snoc acc.lets { mbId: Nothing, lvl: fLvl, rhs: proj }
                   , leafMap: Map.insert ls.path fRef acc.leafMap
                   }
               ) (pure { lets: [], leafMap: Map.empty }) (Array.mapWithIndex Tuple leafSpecs)
               let env' = Map.insert lvl { shape: rhsShape, leaves: boundInfo.leafMap } prodEnv
               mbBody <- hooks.rewriteLoopTail target env' body
               pure (map (\rb ->
                 let inner = wrapPrefixLets target.workerRetTy boundInfo.lets rb.expr
                 in rb { expr = NeutralExpr (Let Nothing flatLvl rhs' inner) }
               ) mbBody)

rewriteProductProducer
  :: CompoundHooks
  -> SelfTarget
  -> ProductShape
  -> Array LeafSpec
  -> ExprType
  -> Map Level ProdBinding
  -> NeutralExpr
  -> State Int (Maybe NeutralExpr)
rewriteProductProducer hooks target rhsShape leafSpecs flatRecTy = go
  where
  go prodEnv expr = case expr of
    NeutralExpr (Typed _ inner) -> go prodEnv inner
    NeutralExpr (Syn.TypeApp inner _) -> go prodEnv inner
    NeutralExpr (Fail msg) -> pure (Just (NeutralExpr (Fail msg)))
    NeutralExpr (Branch arms fb) -> do
      mbArms <- traverseMaybe (\(Pair c b) -> do
        mbC <- hooks.rewriteExpr target false prodEnv c
        mbB <- go prodEnv b
        pure (Pair <$> mbC <*> mbB)
      ) (NEA.toArray arms)
      mbFb <- go prodEnv fb
      pure ((\as' fb' -> typed flatRecTy (NeutralExpr (Branch as' fb'))) <$> (mbArms >>= NEA.fromArray) <*> mbFb)
    NeutralExpr (Let mbId lvl lRhs lBody) -> do
      mbLocal <- tryDecomposeLocalLet prodEnv lvl lRhs lBody
      case mbLocal of
        Just r -> pure (Just r)
        Nothing -> do
          mbR <- hooks.rewriteExpr target false prodEnv lRhs
          case mbR of
            Nothing -> pure Nothing
            Just r' -> do
              mbB <- go (Map.delete lvl prodEnv) lBody
              pure (map (\b' -> typed flatRecTy (NeutralExpr (Let mbId lvl r' b'))) mbB)
    NeutralExpr (App fn args)
      | [ arg0 ] <- NEA.toArray args
      , Lit (LitRecord props) <- strip arg0
      , Just r2 <- findRank2ExprType fn
      , Set.fromFoldable (map fst r2.fields) == Set.fromFoldable (map (\(Prop k _) -> k) props) -> do
          mbFn' <- hooks.rewriteExpr target false prodEnv fn
          case mbFn' of
            Nothing -> pure Nothing
            Just fn' -> do
              let fieldTyMap = Map.fromFoldable r2.fields
              mbProps' <- traverseMaybe (\(Prop k handler) ->
                case strip handler, Map.lookup k fieldTyMap of
                  Abs ps hBody, Just argTy | [ Tuple _ pLvl ] <- NEA.toArray ps -> do
                    mbHB <- go (Map.delete pLvl prodEnv) hBody
                    pure (map (\hb' -> Prop k (typed (Func [ argTy ] flatRecTy) (NeutralExpr (Abs ps hb')))) mbHB)
                  _, _ -> pure Nothing
              ) props
              case mbProps' of
                Nothing -> pure Nothing
                Just props' ->
                  let handlerRecTy = Record (Row (map (\(Tuple k argTy) -> Tuple k (Func [ argTy ] flatRecTy)) r2.fields) Nothing)
                      handlerRec = typed handlerRecTy (NeutralExpr (Lit (LitRecord props')))
                  in pure (Just (typed flatRecTy (NeutralExpr (App (typed r2.rank2Ty fn') (NEA.singleton handlerRec)))))
    _ -> do
      mbExt <- hooks.extractSubtree target [] rhsShape prodEnv expr
      case mbExt of
        Nothing -> pure Nothing
        Just ext ->
          let mbProps = Array.foldl (\acc (Tuple i ls) -> do
                ps <- acc
                lv <- Map.lookup ls.path ext.leaves
                pure (Array.snoc ps (Prop ("__p" <> show i) lv))
              ) (Just []) (Array.mapWithIndex Tuple leafSpecs)
          in pure (map (\ps ->
            wrapPrefixLets flatRecTy ext.prefixLets (typed flatRecTy (NeutralExpr (Lit (LitRecord ps))))
          ) mbProps)

  tryDecomposeLocalLet prodEnv lvl lRhs lBody =
    let mbSubShape = case projectedRootPath lRhs of
          Just pr -> Map.lookup pr.rootLvl prodEnv >>= \pb -> subShapeAt pr.steps pb.shape >>= \s -> if isValidTopShape s then Just s else Nothing
          Nothing -> case strip lRhs of
            Update base _ -> projectedRootPath base >>= \pr -> Map.lookup pr.rootLvl prodEnv >>= \pb -> subShapeAt pr.steps pb.shape
            Lit (LitRecord _) -> annotation lRhs >>= topShapeFromTypeIn lRhs
            CtorSaturated q _ _ _ [ _, _ ] | isTupleQual q -> annotation lRhs >>= topShapeFromTypeIn lRhs
            _ -> Nothing
    in case mbSubShape of
      Nothing -> pure Nothing
      Just subShape
        | hasEffectOrRec lRhs || mentionsHead target.isSelfHead lRhs -> pure Nothing
        | otherwise -> do
            mbExt <- hooks.extractSubtree target [] subShape prodEnv lRhs
            case mbExt of
              Nothing -> pure Nothing
              Just ext -> do
                let specs = flattenShape subShape
                boundInfo <- foldl (\mAcc ls -> do
                  acc <- mAcc
                  case Map.lookup ls.path ext.leaves of
                    Nothing -> pure acc
                    Just leafVal ->
                      if isTrivialExpr leafVal then
                        pure (acc { leafMap = Map.insert ls.path leafVal acc.leafMap })
                      else do
                        lLvl <- freshLevel
                        let lExpr = if isScalarLeafTy ls.ty
                              then typed ls.ty (NeutralExpr (Local Nothing lLvl))
                              else NeutralExpr (Local Nothing lLvl)
                        pure
                          { lets: Array.snoc acc.lets { mbId: Nothing, lvl: lLvl, rhs: leafVal }
                          , leafMap: Map.insert ls.path lExpr acc.leafMap
                          }
                ) (pure { lets: ext.prefixLets, leafMap: Map.empty }) specs
                let env' = Map.insert lvl { shape: subShape, leaves: boundInfo.leafMap } prodEnv
                mbB <- go env' lBody
                pure (map (wrapPrefixLets flatRecTy boundInfo.lets) mbB)
