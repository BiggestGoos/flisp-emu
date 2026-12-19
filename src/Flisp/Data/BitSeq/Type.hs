module Flisp.Data.BitSeq.Type where

import Data.Tuple (swap)

import Flisp.Data.Bit
import qualified Flisp.Data.Bit.Operations as Op

class BitSeq b where

  -- | The given value should be discarded
  bitAt :: Int -> b -> Bit
  updateBit :: Bit -> b -> Int -> b
  updateBit = modifyBit . const
  modifyBit :: (Bit -> Bit) -> b -> Int -> b
  modifyBit op bs i = mapIndexedBits (\j b -> if i == j then op b else b) bs

  foldrBits :: (Bit -> a -> a) -> a -> b -> a
  foldrBits = undefined

  mapIndexedBits :: (Int -> Bit -> Bit) -> b -> b
  mapBits :: (Bit -> Bit) -> b -> b
  mapBits = mapIndexedBits . const

  zipWithBits :: (Bit -> Bit -> Bit) -> b -> b -> b
  zipWithBits = undefined
  zipWithAccumLBits :: (a -> Bit -> Bit -> (a, Bit)) -> a -> b -> b -> (a, b)

  shiftInRBits, shiftInLBits :: Bit -> b -> (b, Bit)
  shiftInRBits = undefined
  shiftInLBits = undefined

  addBits :: b -> b -> Op.Carry -> (b, Op.Carry)
  addBits x y c = (u, carry)
    where
      (carry, u) = zipWithAccumLBits (\c' x' y' -> swap $ Op.add x' y' c') c x y
