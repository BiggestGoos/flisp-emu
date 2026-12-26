module Flisp.Counter
(
  Counter,
  reset,
  read,
  set,
  clock
) where

import Prelude hiding (read)

import Flisp.Data.Bit
import Flisp.Data.Nibble

-- | Represents the internal 4-bit counter of the FLISP.
--
-- A reset counter should overflow to zero when it reaches its maximum value.
newtype Counter = Counter Nibble
  deriving (Show)

-- | A reset counter.
reset :: Counter
reset = Counter $ Nibble 0 0 0 0

-- | Reads the counters value to a nibble.
read :: Counter -> Nibble
read (Counter n) = n

-- | Sets the counters value, to the given nibble.
set :: Nibble -> Counter
set = Counter

-- | Increments the counter by one.
--
-- If the 'nf' bit is a one, then, if the current counter state is
-- in the range [4,15], the counter will have its state set to 3.
clock :: Counter -> Bit -> Counter
clock (Counter n) nf = Counter $ case n of
  0 -> n + 1
  1 -> n + 1
  2 -> n + 1
  3 -> n + 1
  _ -> if nf == Zero
       then n + 1
       else 3
