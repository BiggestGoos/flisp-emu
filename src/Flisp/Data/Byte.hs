{-# LANGUAGE NoFieldSelectors #-}
module Flisp.Data.Byte
(
  Byte(..)
)
where

import Foreign.Marshal.Utils (fromBool, toBool)
import Data.Word (Word8)
import Data.Bits

import Flisp.Data.Bit
import qualified Flisp.Data.Bit.Operations as Bit
import Flisp.Data.BitSeq
import qualified Flisp.Data.BitSeq.Operations as Bits

data Byte = Byte { b0, b1, b2, b3, b4, b5, b6, b7 :: Bit }
  deriving (Eq)

instance BitSeq Byte where

  bitAt n (Byte x0 x1 x2 x3 x4 x5 x6 x7) = case n of
    0 -> x0
    1 -> x1
    2 -> x2
    3 -> x3
    4 -> x4
    5 -> x5
    6 -> x6
    7 -> x7
    _ -> error $ "bitAt: Byte doesn't have a bit #" ++ show n

  foldr op def (Byte x0 x1 x2 x3 x4 x5 x6 x7) =
    x0 .:. x1 .:. x2 .:. x3 .:. x4 .:. x5 .:. x6 .:. x7 .:. def
    where
      infixr 9 .:.
      (.:.) = op

  mapIndexed f (Byte x0 x1 x2 x3 x4 x5 x6 x7) =
    Byte (f 0 x0) (f 1 x1) (f 2 x2) (f 3 x3) (f 4 x4) (f 5 x5) (f 6 x6) (f 7 x7)

  zipWith f (Byte x0 x1 x2 x3 x4 x5 x6 x7) (Byte y0 y1 y2 y3 y4 y5 y6 y7) =
    Byte (f x0 y0) (f x1 y1) (f x2 y2) (f x3 y3)
         (f x4 y4) (f x5 y5) (f x6 y6) (f x7 y7)

  zipWithAccumL f acc0
    (Byte x0 x1 x2 x3 x4 x5 x6 x7) (Byte y0 y1 y2 y3 y4 y5 y6 y7) =
    (acc8, Byte z0 z1 z2 z3 z4 z5 z6 z7)
    where
      (acc1,z0) = f acc0 x0 y0
      (acc2,z1) = f acc1 x1 y1
      (acc3,z2) = f acc2 x2 y2
      (acc4,z3) = f acc3 x3 y3
      (acc5,z4) = f acc4 x4 y4
      (acc6,z5) = f acc5 x5 y5
      (acc7,z6) = f acc6 x6 y6
      (acc8,z7) = f acc7 x7 y7

  shiftInR si (Byte x0 x1 x2 x3 x4 x5 x6 x7) = (Byte x1 x2 x3 x4 x5 x6 x7 si, x0)
  shiftInL si (Byte x0 x1 x2 x3 x4 x5 x6 x7) = (Byte si x0 x1 x2 x3 x4 x5 x6, x7)

instance Show Byte where
  show = Bits.foldr (\b acc -> acc ++ show b) ""

instance FiniteBits Byte where
  finiteBitSize _ = 8

instance Bits Byte where

  (.&.) = Bits.zipWith Bit.and
  (.|.) = Bits.zipWith Bit.or
  xor   = Bits.zipWith Bit.xor

  complement = Bits.map Bit.not

  rotate = error "Byte does not implement rotate!"

  zeroBits = Byte 0 0 0 0 0 0 0 0

  bit = setBit zeroBits
  setBit = updateBit 1
  clearBit = updateBit 0
  complementBit = modifyBit Bit.not
  testBit = curry $ toBool . (uncurry $ flip bitAt)

  bitSizeMaybe = Just . finiteBitSize
  bitSize = finiteBitSize

  isSigned _ = False

  shiftR = shiftR'
  shiftL = shiftL'

  popCount = Bits.foldr (\x acc -> acc + (if toBool x then 1 else 0)) 0

instance Num Byte where

  {-# INLINE fromInteger #-}
  fromInteger int =
    Byte (bN' 0) (bN' 1) (bN' 2) (bN' 3) (bN' 4) (bN' 5) (bN' 6) (bN' 7)
    where
      w = fromInteger int :: Word8
      bN' = fromBool . testBit w

  (+) x y = fst $ Bits.add x y 0
  (-) x y = fst $ Bits.add x (complement y) 1
  (*) = error "Byte does not implement (*)!"
  negate = (+1) . complement

  abs = id
  signum = id

instance Bounded Byte where
  minBound = Byte 0 0 0 0 0 0 0 0
  maxBound = Byte 1 1 1 1 1 1 1 1

instance Enum Byte where
  toEnum = fromInteger . toInteger
  fromEnum = Bits.foldr (\b acc -> acc * 2 + (fromEnum . toBool $ b)) 0

-- Helpers

applyN :: (a -> a) -> Int -> a -> a
applyN f n = foldr (.) id (replicate n f)

type ShiftNFunc = Byte -> Int -> Byte

shiftN' :: (Bit -> Byte -> (Byte, Bit)) -> ShiftNFunc
shiftN' _ byte n | n < 0 = byte
shiftN' f byte n         = fst $ (applyN (\(byte',_) -> f 0 byte')
  (min n (finiteBitSize (undefined :: Byte)))) (byte, 0)

shiftR', shiftL' :: ShiftNFunc
shiftR' = shiftN' Bits.shiftInR
shiftL' = shiftN' Bits.shiftInL
