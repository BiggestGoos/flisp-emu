{-# LANGUAGE NoFieldSelectors #-}
module Flisp.Data.Bus
(
  Level(..),
  Bus,
  emptyBus,
  shortedBus,
  (<->),
  writeBus,
  readBus,
  testBus,
) where

import Flisp.Data.Byte
import Flisp.Data.Bit

data Level = ShortCircuit | Z | Level Bit deriving (Eq)

instance Show Level where
  show ShortCircuit = "SC"
  show Z = "Z"
  show (Level x) = show x

combineLevels, (+:) :: Level -> Level -> Level
combineLevels Z Z = Z
combineLevels x Z = x
combineLevels Z x = x
combineLevels _ _ = ShortCircuit

(+:) = combineLevels

data Bus = Bus { b0, b1, b2, b3, b4, b5, b6, b7 :: Level } deriving (Eq)

instance Show Bus where
  show (Bus { b0, b1, b2, b3, b4, b5, b6, b7 }) =
    show b7 +++ show b6 +++ show b5 +++ show b4 +++ show b3 +++ show b2 +++ show b1 +++ show b0
    where
      (+++) l r = l ++ "|" ++ r

-- | An empty bus with no set channels, only Z.
emptyBus :: Bus
emptyBus = Bus Z Z Z Z Z Z Z Z

-- | A bus where all channels are short-circuited.
shortedBus :: Bus
shortedBus = Bus ShortCircuit ShortCircuit ShortCircuit ShortCircuit
                 ShortCircuit ShortCircuit ShortCircuit ShortCircuit

-- | Combines two Bus values into one. Errors on short-circuits,
-- i.e. two Bus values which both hold something other than Z
(<->) :: Bus -> Bus -> Bus
(Bus x0 x1 x2 x3 x4 x5 x6 x7) <-> (Bus y0 y1 y2 y3 y4 y5 y6 y7) =
  Bus (x0 +: y0) (x1 +: y1) (x2 +: y2) (x3 +: y3)
      (x4 +: y4) (x5 +: y5) (x6 +: y6) (x7 +: y7)
infixl 9 <->

-- | Writes a Byte to the Bus, i.e. creates new Bus with the levels
-- from the Byte.
writeBus :: Byte -> Bus
writeBus (Byte { b0, b1, b2, b3, b4, b5, b6, b7 })
  = Bus (Level b0) (Level b1) (Level b2) (Level b3)
        (Level b4) (Level b5) (Level b6) (Level b7)

-- | Attempts to read the Bus to a Byte. If any of the channels in
-- the bus isn't a Level, then short-circuits to Nothing.
readBus :: Bus -> Maybe Byte
readBus (Bus (Level x0) (Level x1) (Level x2) (Level x3)
             (Level x4) (Level x5) (Level x6) (Level x7))
  = Just $ Byte x0 x1 x2 x3 x4 x5 x6 x7
readBus _ = Nothing

-- | Tests the given Bus channel and returns the Level,
-- errors on incorrect levels.
testBus :: Bus -> Int -> Level
testBus (Bus { b0, b1, b2, b3, b4, b5, b6, b7 }) n = case n of
  0 -> b0
  1 -> b1
  2 -> b2
  3 -> b3
  4 -> b4
  5 -> b5
  6 -> b6
  7 -> b7
  _ -> error $ "testBus: Bus has no channel #" ++ show n
