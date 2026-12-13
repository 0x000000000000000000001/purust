-- | Binary wire codecs for PBO accessors, primitive operators, literals,
-- | effects, and binders.
module Purust.Cache.Wire.SyntaxOps
  ( writeAccessor
  , readAccessor
  , writeBinder
  , readBinder
  , writeLiteral
  , readLiteral
  , writePropExpr
  , readPropExpr
  , writeOperator
  , readOperator
  , writeEffect
  , readEffect
  ) where

import Prelude

import Data.Char as Char
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import PureScript.Backend.Optimizer.CoreFn (Ident(..), Literal(..), Prop(..), ProperName(..))
import PureScript.Backend.Optimizer.Semantics (NeutralExpr(..))
import PureScript.Backend.Optimizer.Syntax
  ( BackendAccessor(..)
  , BackendEffect(..)
  , BackendOperator(..)
  , BackendOperator1(..)
  , BackendOperator2(..)
  , BackendOperatorNum(..)
  , BackendOperatorOrd(..)
  , BackendSyntax(..)
  , Level(..)
  )
import Purust.Cache.Bin
  ( BinReader
  , BinWriter
  , failReader
  , readF64
  , readStr
  , readU8
  , readVarInt
  , writeF64
  , writeStr
  , writeU8
  , writeVarInt
  )
import Purust.Cache.Wire.ExprType (WireReader)
import Purust.Cache.Wire.Primitives
  ( readArray
  , readBool
  , readCtorType
  , readMaybe
  , readQualIdent
  , writeArray
  , writeBool
  , writeCtorType
  , writeMaybe
  , writeQualIdent
  )

writeAccessor :: BinWriter -> BackendAccessor -> Effect Unit
writeAccessor w = case _ of
  GetProp s -> do
    writeU8 w 0
    writeStr w s
  GetIndex i -> do
    writeU8 w 1
    writeVarInt w i
  GetCtorField qi ct (ProperName pn) (Ident id_) field idx -> do
    writeU8 w 2
    writeQualIdent w qi
    writeCtorType w ct
    writeStr w pn
    writeStr w id_
    writeStr w field
    writeVarInt w idx

readAccessor :: BinReader -> Effect BackendAccessor
readAccessor r = readU8 r >>= case _ of
  0 -> GetProp <$> readStr r
  1 -> GetIndex <$> readVarInt r
  2 -> do
    qi <- readQualIdent r
    ct <- readCtorType r
    pn <- readStr r
    id_ <- readStr r
    field <- readStr r
    idx <- readVarInt r
    pure (GetCtorField qi ct (ProperName pn) (Ident id_) field idx)
  _ -> do
    failReader r
    pure (GetProp "")

writeOpNum :: BinWriter -> BackendOperatorNum -> Effect Unit
writeOpNum w = writeU8 w <<< case _ of
  OpAdd -> 0
  OpDivide -> 1
  OpMultiply -> 2
  OpSubtract -> 3
  OpMod -> 4

readOpNum :: BinReader -> Effect BackendOperatorNum
readOpNum r = readU8 r >>= case _ of
  0 -> pure OpAdd
  1 -> pure OpDivide
  2 -> pure OpMultiply
  3 -> pure OpSubtract
  4 -> pure OpMod
  _ -> do
    failReader r
    pure OpAdd

writeOpOrd :: BinWriter -> BackendOperatorOrd -> Effect Unit
writeOpOrd w = writeU8 w <<< case _ of
  OpEq -> 0
  OpNotEq -> 1
  OpGt -> 2
  OpGte -> 3
  OpLt -> 4
  OpLte -> 5

readOpOrd :: BinReader -> Effect BackendOperatorOrd
readOpOrd r = readU8 r >>= case _ of
  0 -> pure OpEq
  1 -> pure OpNotEq
  2 -> pure OpGt
  3 -> pure OpGte
  4 -> pure OpLt
  5 -> pure OpLte
  _ -> do
    failReader r
    pure OpEq

writeOp1 :: BinWriter -> BackendOperator1 -> Effect Unit
writeOp1 w = case _ of
  OpBooleanNot -> writeU8 w 0
  OpIntBitNot -> writeU8 w 1
  OpIntNegate -> writeU8 w 2
  OpNumberNegate -> writeU8 w 3
  OpArrayLength -> writeU8 w 4
  OpIsTag qi -> do
    writeU8 w 5
    writeQualIdent w qi

readOp1 :: BinReader -> Effect BackendOperator1
readOp1 r = readU8 r >>= case _ of
  0 -> pure OpBooleanNot
  1 -> pure OpIntBitNot
  2 -> pure OpIntNegate
  3 -> pure OpNumberNegate
  4 -> pure OpArrayLength
  5 -> OpIsTag <$> readQualIdent r
  _ -> do
    failReader r
    pure OpBooleanNot

writeOp2 :: BinWriter -> BackendOperator2 -> Effect Unit
writeOp2 w = case _ of
  OpArrayIndex -> writeU8 w 0
  OpBooleanAnd -> writeU8 w 1
  OpBooleanOr -> writeU8 w 2
  OpBooleanOrd o -> do
    writeU8 w 3
    writeOpOrd w o
  OpCharOrd o -> do
    writeU8 w 4
    writeOpOrd w o
  OpIntBitAnd -> writeU8 w 5
  OpIntBitOr -> writeU8 w 6
  OpIntBitShiftLeft -> writeU8 w 7
  OpIntBitShiftRight -> writeU8 w 8
  OpIntBitXor -> writeU8 w 9
  OpIntBitZeroFillShiftRight -> writeU8 w 10
  OpIntNum n -> do
    writeU8 w 11
    writeOpNum w n
  OpIntOrd o -> do
    writeU8 w 12
    writeOpOrd w o
  OpNumberNum n -> do
    writeU8 w 13
    writeOpNum w n
  OpNumberOrd o -> do
    writeU8 w 14
    writeOpOrd w o
  OpStringAppend -> writeU8 w 15
  OpStringOrd o -> do
    writeU8 w 16
    writeOpOrd w o

readOp2 :: BinReader -> Effect BackendOperator2
readOp2 r = readU8 r >>= case _ of
  0 -> pure OpArrayIndex
  1 -> pure OpBooleanAnd
  2 -> pure OpBooleanOr
  3 -> OpBooleanOrd <$> readOpOrd r
  4 -> OpCharOrd <$> readOpOrd r
  5 -> pure OpIntBitAnd
  6 -> pure OpIntBitOr
  7 -> pure OpIntBitShiftLeft
  8 -> pure OpIntBitShiftRight
  9 -> pure OpIntBitXor
  10 -> pure OpIntBitZeroFillShiftRight
  11 -> OpIntNum <$> readOpNum r
  12 -> OpIntOrd <$> readOpOrd r
  13 -> OpNumberNum <$> readOpNum r
  14 -> OpNumberOrd <$> readOpOrd r
  15 -> pure OpStringAppend
  16 -> OpStringOrd <$> readOpOrd r
  _ -> do
    failReader r
    pure OpArrayIndex

writeBinder :: BinWriter -> Tuple (Maybe Ident) Level -> Effect Unit
writeBinder w (Tuple mbId (Level lvl)) = do
  writeMaybe w (\w' (Ident s) -> writeStr w' s) mbId
  writeVarInt w lvl

readBinder :: BinReader -> Effect (Tuple (Maybe Ident) Level)
readBinder r = do
  mbId <- readMaybe r (\r' -> Ident <$> readStr r')
  lvl <- readVarInt r
  pure (Tuple mbId (Level lvl))

writePropExpr
  :: (BinWriter -> NeutralExpr -> Effect Unit) -> BinWriter -> Prop NeutralExpr -> Effect Unit
writePropExpr writeExpr w (Prop k v) = do
  writeStr w k
  writeExpr w v

readPropExpr :: (WireReader -> Effect NeutralExpr) -> WireReader -> Effect (Prop NeutralExpr)
readPropExpr readExpr wr = do
  k <- readStr wr.r
  v <- readExpr wr
  pure (Prop k v)

writeLiteral
  :: (BinWriter -> NeutralExpr -> Effect Unit) -> BinWriter -> Literal NeutralExpr -> Effect Unit
writeLiteral writeExpr w = case _ of
  LitInt i -> do
    writeU8 w 0
    writeVarInt w i
  LitNumber n -> do
    writeU8 w 1
    writeF64 w n
  LitString s -> do
    writeU8 w 2
    writeStr w s
  LitChar c -> do
    writeU8 w 3
    writeVarInt w (Char.toCharCode c)
  LitBoolean b -> do
    writeU8 w 4
    writeBool w b
  LitArray xs -> do
    writeU8 w 5
    writeArray w writeExpr xs
  LitRecord ps -> do
    writeU8 w 6
    writeArray w (writePropExpr writeExpr) ps

readLiteral :: (WireReader -> Effect NeutralExpr) -> WireReader -> Effect (Literal NeutralExpr)
readLiteral readExpr wr = readU8 wr.r >>= case _ of
  0 -> LitInt <$> readVarInt wr.r
  1 -> LitNumber <$> readF64 wr.r
  2 -> LitString <$> readStr wr.r
  3 -> do
    code <- readVarInt wr.r
    case Char.fromCharCode code of
      Just c -> pure (LitChar c)
      Nothing -> do
        failReader wr.r
        pure (LitChar ' ')
  4 -> LitBoolean <$> readBool wr.r
  5 -> LitArray <$> readArray wr.r (\_ -> readExpr wr)
  6 -> LitRecord <$> readArray wr.r (\_ -> readPropExpr readExpr wr)
  _ -> do
    failReader wr.r
    pure (LitInt 0)

writeOperator
  :: (BinWriter -> NeutralExpr -> Effect Unit)
  -> BinWriter
  -> BackendOperator NeutralExpr
  -> Effect Unit
writeOperator writeExpr w = case _ of
  Op1 op a -> do
    writeU8 w 0
    writeOp1 w op
    writeExpr w a
  Op2 op a b -> do
    writeU8 w 1
    writeOp2 w op
    writeExpr w a
    writeExpr w b

readOperator
  :: (WireReader -> Effect NeutralExpr) -> WireReader -> Effect (BackendOperator NeutralExpr)
readOperator readExpr wr = readU8 wr.r >>= case _ of
  0 -> do
    op <- readOp1 wr.r
    a <- readExpr wr
    pure (Op1 op a)
  1 -> do
    op <- readOp2 wr.r
    a <- readExpr wr
    b <- readExpr wr
    pure (Op2 op a b)
  _ -> do
    failReader wr.r
    pure (Op1 OpBooleanNot (NeutralExpr PrimUndefined))

writeEffect
  :: (BinWriter -> NeutralExpr -> Effect Unit)
  -> BinWriter
  -> BackendEffect NeutralExpr
  -> Effect Unit
writeEffect writeExpr w = case _ of
  EffectRefNew a -> do
    writeU8 w 0
    writeExpr w a
  EffectRefRead a -> do
    writeU8 w 1
    writeExpr w a
  EffectRefWrite a b -> do
    writeU8 w 2
    writeExpr w a
    writeExpr w b

readEffect :: (WireReader -> Effect NeutralExpr) -> WireReader -> Effect (BackendEffect NeutralExpr)
readEffect readExpr wr = readU8 wr.r >>= case _ of
  0 -> EffectRefNew <$> readExpr wr
  1 -> EffectRefRead <$> readExpr wr
  2 -> do
    a <- readExpr wr
    b <- readExpr wr
    pure (EffectRefWrite a b)
  _ -> do
    failReader wr.r
    pure (EffectRefRead (NeutralExpr PrimUndefined))
