module Flisp.Data.ControlSignals
(
  Signal(..),
  ControlSignals(..),
  test,
  create
) where

import Data.Word
import Data.Bits
import Foreign (fromBool)

import Flisp.Data.Bit

-- | Each signal signifies some action or state, which is used in the data path
-- and control unit to dediced on and perform certain actions.
--
-- 'Ld' is short for 'load'
-- 'Oe' is short for 'open'
-- 'Clr' is short for 'clear'
-- 'Inc' is short for 'increment'
-- 'Dec' is short for 'decrement'
-- 'r' and 'w' in Mr and Mw are short for 'read' and 'write'
--
-- I don't know what 'G' is short for in G0-14, maybe 'gate'?
--
-- 'Nf' is short for 'new fetch'
-- 'Irq' is short for 'interrupt request'
-- 'Ack' is short for 'acknowledge'
data Signal =
    LdA | LdT | LdX | LdY | LdPC | LdSP | LdTA | LdR | LdCC | LdI
  | OeA | OeX | OeY | OePC | OeSP | OeR | OeCC
  | ClrT
  | IncPC | IncSP
  | DecSP
  | F3 | F2 | F1 | F0
  | Mr | Mw
  | G14 | G13 | G12 | G11 | G10 | G9 | G8 | G7 | G6 | G5 | G4 | G3 | G2 | G1 | G0
  | Nf | IrqStart | IrqAck
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | We represent our control signals in a 64-bit word. Very efficient.
newtype ControlSignals = ControlSignals Word64

instance Show ControlSignals where
  show s = foldl
    (\acc i ->
      if test s i == 0
      then acc
      else acc ++ " " ++ show i
    ) ""
    [minBound .. maxBound :: Signal]

-- | Test if a given signal is set.
test :: ControlSignals -> Signal -> Bit
test (ControlSignals s) i = fromBool $ testBit s (fromEnum i)

-- | Create a ControlSignals from a list of Signal.
create :: [Signal] -> ControlSignals
create = ControlSignals . foldr (\b acc -> acc `setBit` fromEnum b) zeroBits
