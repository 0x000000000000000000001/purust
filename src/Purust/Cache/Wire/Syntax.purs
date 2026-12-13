-- | Binary wire codec for `NeutralExpr` trees used by the native module cache.
module Purust.Cache.Wire.Syntax
  ( writeNeutralExpr
  , readNeutralExpr
  ) where

import Prelude

import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import PureScript.Backend.Optimizer.CoreFn (ConstructorType, Ident(..), ProperName(..), Qualified)
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax (BackendSyntax(..), Level(..), Pair(..))
import Purust.Cache.Bin
  ( BinWriter
  , failReader
  , readStr
  , readU8
  , readVarInt
  , writeStr
  , writeU8
  , writeVarInt
  )
import Purust.Cache.Wire.ExprType (WireReader, readExprType, writeExprType)
import Purust.Cache.Wire.Primitives
  ( readArray
  , readCtorType
  , readNea
  , readQualIdent
  , writeArray
  , writeCtorType
  , writeQualIdent
  )
import Purust.Cache.Wire.SyntaxOps
  ( readAccessor
  , readBinder
  , readEffect
  , readLiteral
  , readOperator
  , readPropExpr
  , writeAccessor
  , writeBinder
  , writeEffect
  , writeLiteral
  , writeOperator
  , writePropExpr
  )

writeNeutralExpr :: BinWriter -> NeutralExpr -> Effect Unit
writeNeutralExpr w (NeutralExpr syn) = case syn of
  Var qi -> do
    writeU8 w 0
    writeQualIdent w qi
  Local mbId lvl -> do
    writeU8 w 1
    writeBinder w (Tuple mbId lvl)
  Lit lit -> do
    writeU8 w 2
    writeLiteral writeNeutralExpr w lit
  App fn args -> do
    writeU8 w 3
    writeNeutralExpr w fn
    writeArray w writeNeutralExpr (NonEmptyArray.toArray args)
  TypeApp fn ty -> do
    writeU8 w 4
    writeNeutralExpr w fn
    writeExprType w ty
  Abs bs body -> do
    writeU8 w 5
    writeArray w writeBinder (NonEmptyArray.toArray bs)
    writeNeutralExpr w body
  UncurriedApp fn args -> do
    writeU8 w 6
    writeNeutralExpr w fn
    writeArray w writeNeutralExpr args
  UncurriedAbs bs body -> do
    writeU8 w 7
    writeArray w writeBinder bs
    writeNeutralExpr w body
  UncurriedEffectApp fn args -> do
    writeU8 w 8
    writeNeutralExpr w fn
    writeArray w writeNeutralExpr args
  UncurriedEffectAbs bs body -> do
    writeU8 w 9
    writeArray w writeBinder bs
    writeNeutralExpr w body
  Accessor target acc -> do
    writeU8 w 10
    writeNeutralExpr w target
    writeAccessor w acc
  Update target ps -> do
    writeU8 w 11
    writeNeutralExpr w target
    writeArray w (writePropExpr writeNeutralExpr) ps
  _ -> writeNeutralExprMore w syn

writeCtorSaturated
  :: BinWriter
  -> Qualified Ident
  -> ConstructorType
  -> ProperName
  -> Ident
  -> Array (Tuple String NeutralExpr)
  -> Effect Unit
writeCtorSaturated w qi ct (ProperName pn) (Ident id_) fields = do
  writeU8 w 12
  writeQualIdent w qi
  writeCtorType w ct
  writeStr w pn
  writeStr w id_
  writeArray w
    ( \w' (Tuple k v) -> do
        writeStr w' k
        writeNeutralExpr w' v
    )
    fields

writeNeutralExprMore :: BinWriter -> BackendSyntax NeutralExpr -> Effect Unit
writeNeutralExprMore w = case _ of
  CtorSaturated qi ct pn id_ fields -> writeCtorSaturated w qi ct pn id_ fields
  CtorDef ct (ProperName pn) (Ident id_) fields -> do
    writeU8 w 13
    writeCtorType w ct
    writeStr w pn
    writeStr w id_
    writeArray w writeStr fields
  LetRec (Level lvl) bs body -> do
    writeU8 w 14
    writeVarInt w lvl
    writeArray w
      ( \w' (Tuple (Ident id_) e) -> do
          writeStr w' id_
          writeNeutralExpr w' e
      )
      (NonEmptyArray.toArray bs)
    writeNeutralExpr w body
  Let mbId lvl val body -> do
    writeU8 w 15
    writeBinder w (Tuple mbId lvl)
    writeNeutralExpr w val
    writeNeutralExpr w body
  EffectBind mbId lvl val body -> do
    writeU8 w 16
    writeBinder w (Tuple mbId lvl)
    writeNeutralExpr w val
    writeNeutralExpr w body
  EffectPure val -> do
    writeU8 w 17
    writeNeutralExpr w val
  EffectDefer val -> do
    writeU8 w 18
    writeNeutralExpr w val
  Branch ps def -> do
    writeU8 w 19
    writeArray w
      ( \w' (Pair a b) -> do
          writeNeutralExpr w' a
          writeNeutralExpr w' b
      )
      (NonEmptyArray.toArray ps)
    writeNeutralExpr w def
  PrimOp op -> do
    writeU8 w 20
    writeOperator writeNeutralExpr w op
  PrimEffect eff -> do
    writeU8 w 21
    writeEffect writeNeutralExpr w eff
  PrimUndefined -> writeU8 w 22
  Fail msg -> do
    writeU8 w 23
    writeStr w msg
  Typed ty expr -> do
    writeU8 w 24
    writeExprType w ty
    writeNeutralExpr w expr
  _ -> writeU8 w 22

readNeutralExpr :: WireReader -> Effect NeutralExpr
readNeutralExpr wr = do
  tag <- readU8 wr.r
  syn <- if tag <= 11 then readNeutralLow wr tag else readNeutralHigh wr tag
  pure (NeutralExpr syn)

readNeutralLow :: WireReader -> Int -> Effect (BackendSyntax NeutralExpr)
readNeutralLow wr = case _ of
  0 -> Var <$> readQualIdent wr.r
  1 -> (\(Tuple mbId lvl) -> Local mbId lvl) <$> readBinder wr.r
  2 -> Lit <$> readLiteral readNeutralExpr wr
  3 -> do
    fn <- readNeutralExpr wr
    args <- readNea wr.r dummy (\_ -> readNeutralExpr wr)
    pure (App fn args)
  4 -> do
    fn <- readNeutralExpr wr
    ty <- readExprType wr
    pure (TypeApp fn ty)
  5 -> do
    bs <- readNea wr.r (Tuple Nothing (Level 0)) readBinder
    body <- readNeutralExpr wr
    pure (Abs bs body)
  6 -> do
    fn <- readNeutralExpr wr
    args <- readArray wr.r (\_ -> readNeutralExpr wr)
    pure (UncurriedApp fn args)
  7 -> do
    bs <- readArray wr.r readBinder
    body <- readNeutralExpr wr
    pure (UncurriedAbs bs body)
  8 -> do
    fn <- readNeutralExpr wr
    args <- readArray wr.r (\_ -> readNeutralExpr wr)
    pure (UncurriedEffectApp fn args)
  9 -> do
    bs <- readArray wr.r readBinder
    body <- readNeutralExpr wr
    pure (UncurriedEffectAbs bs body)
  10 -> do
    target <- readNeutralExpr wr
    acc <- readAccessor wr.r
    pure (Accessor target acc)
  11 -> do
    target <- readNeutralExpr wr
    ps <- readArray wr.r (\_ -> readPropExpr readNeutralExpr wr)
    pure (Update target ps)
  _ -> do
    failReader wr.r
    pure PrimUndefined
  where
  dummy = NeutralExpr PrimUndefined

readCtorSaturated :: WireReader -> Effect (BackendSyntax NeutralExpr)
readCtorSaturated wr = do
  qi <- readQualIdent wr.r
  ct <- readCtorType wr.r
  pn <- readStr wr.r
  id_ <- readStr wr.r
  fields <- readArray wr.r \r' -> do
    k <- readStr r'
    v <- readNeutralExpr wr
    pure (Tuple k v)
  pure (CtorSaturated qi ct (ProperName pn) (Ident id_) fields)

readNeutralHigh :: WireReader -> Int -> Effect (BackendSyntax NeutralExpr)
readNeutralHigh wr = case _ of
  12 -> readCtorSaturated wr
  13 -> do
    ct <- readCtorType wr.r
    pn <- readStr wr.r
    id_ <- readStr wr.r
    fields <- readArray wr.r readStr
    pure (CtorDef ct (ProperName pn) (Ident id_) fields)
  14 -> do
    lvl <- readVarInt wr.r
    bs <- readNea wr.r (Tuple (Ident "") dummy) \r' -> do
      id_ <- readStr r'
      e <- readNeutralExpr wr
      pure (Tuple (Ident id_) e)
    body <- readNeutralExpr wr
    pure (LetRec (Level lvl) bs body)
  15 -> do
    Tuple mbId lvl <- readBinder wr.r
    val <- readNeutralExpr wr
    body <- readNeutralExpr wr
    pure (Let mbId lvl val body)
  16 -> do
    Tuple mbId lvl <- readBinder wr.r
    val <- readNeutralExpr wr
    body <- readNeutralExpr wr
    pure (EffectBind mbId lvl val body)
  17 -> EffectPure <$> readNeutralExpr wr
  18 -> EffectDefer <$> readNeutralExpr wr
  19 -> do
    ps <- readNea wr.r (Pair dummy dummy) \_ -> do
      a <- readNeutralExpr wr
      b <- readNeutralExpr wr
      pure (Pair a b)
    def <- readNeutralExpr wr
    pure (Branch ps def)
  20 -> PrimOp <$> readOperator readNeutralExpr wr
  21 -> PrimEffect <$> readEffect readNeutralExpr wr
  22 -> pure PrimUndefined
  23 -> Fail <$> readStr wr.r
  24 -> do
    ty <- readExprType wr
    expr <- readNeutralExpr wr
    pure (Typed ty expr)
  _ -> do
    failReader wr.r
    pure PrimUndefined
  where
  dummy = NeutralExpr PrimUndefined
