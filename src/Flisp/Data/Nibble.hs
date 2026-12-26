module Flisp.Data.Nibble
(
  Nibble(..)
)
where

import Foreign.Marshal.Utils (fromBool, toBool)
import Data.Word (Word8)
import Data.Bits

import Flisp.Data.Bit
import Flisp.Data.BitSeq
import qualified Flisp.Data.BitSeq.Operations as Bits

data Nibble = Nibble Bit Bit Bit Bit
  deriving (Eq)

instance BitSeq Nibble where

  bitAt n (Nibble x0 x1 x2 x3) = case n of
    0 -> x0
    1 -> x1
    2 -> x2
    3 -> x3
    _ -> error $ "bitAt: Nibble doesn't have a bit #" ++ show n

  foldr op def (Nibble x0 x1 x2 x3) =
    x0 .:. x1 .:. x2 .:. x3 .:. def
    where
      infixr 9 .:.
      (.:.) = op

  mapIndexed f (Nibble x0 x1 x2 x3) =
    Nibble (f 0 x0) (f 1 x1) (f 2 x2) (f 3 x3)

  zipWithAccumL f acc0
    (Nibble x0 x1 x2 x3) (Nibble y0 y1 y2 y3) =
    (acc4, Nibble z0 z1 z2 z3)
    where
      (acc1,z0) = f acc0 x0 y0
      (acc2,z1) = f acc1 x1 y1
      (acc3,z2) = f acc2 x2 y2
      (acc4,z3) = f acc3 x3 y3

instance Show Nibble where
  show = Bits.foldr (\b acc -> acc ++ show b) ""

instance Num Nibble where

  {-# INLINE fromInteger #-}
  fromInteger int =
    Nibble (bN' 0) (bN' 1) (bN' 2) (bN' 3)
    where
      w = fromInteger int :: Word8
      bN' = fromBool . testBit w

  (+) x y = fst $ Bits.add x y 0
  (-) = error "Nibble does not implement (-)!"
  (*) = error "Nibble does not implement (*)!"
  negate = error "Nibble does not implement complement!"

  abs = id
  signum = id

instance Bounded Nibble where
  minBound = Nibble 0 0 0 0
  maxBound = Nibble 1 1 1 1

instance Enum Nibble where
  toEnum = fromInteger . toInteger
  fromEnum = Bits.foldr (\b acc -> acc * 2 + (fromEnum . toBool $ b)) 0
