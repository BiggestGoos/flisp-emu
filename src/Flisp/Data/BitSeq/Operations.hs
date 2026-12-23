module Flisp.Data.BitSeq.Operations where

import Data.Tuple (swap)

import Flisp.Data.Bit
import qualified Flisp.Data.Bit.Operations as Bit

class BitSeq b where

  -- | The given value should be discarded
  bitAt :: Int -> b -> Bit
  updateBit :: Bit -> b -> Int -> b
  updateBit = modifyBit . const
  modifyBit :: (Bit -> Bit) -> b -> Int -> b
  modifyBit op bs i = mapIndexed (\j b -> if i == j then op b else b) bs

  foldr :: (Bit -> a -> a) -> a -> b -> a
  foldr = undefined

  mapIndexed :: (Int -> Bit -> Bit) -> b -> b
  map :: (Bit -> Bit) -> b -> b
  map = mapIndexed . const

  zipWith :: (Bit -> Bit -> Bit) -> b -> b -> b
  zipWith = undefined
  zipWithAccumL :: (a -> Bit -> Bit -> (a, Bit)) -> a -> b -> b -> (a, b)

  shiftInR, shiftInL :: Bit -> b -> (b, Bit)
  shiftInR = undefined
  shiftInL = undefined

  add :: b -> b -> Bit.Carry -> (b, Bit.Carry)
  add x y c = (u, carry)
    where
      (carry, u) = zipWithAccumL (\c' x' y' -> swap $ Bit.add x' y' c') c x y
