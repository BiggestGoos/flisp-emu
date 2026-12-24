module Flisp.ALU
(
  alu
) where

import Foreign.Marshal.Utils (fromBool)
import Data.Bits
import qualified Data.Functor as F

import Flisp.Data.Bit
import Flisp.Data.Bit.Operations (Carry)
import qualified Flisp.Data.Bit.Operations as Bit
import Flisp.Data.BitSeq
import qualified Flisp.Data.BitSeq.Operations as Bits
import Flisp.Data.Nibble
import Flisp.Data.Byte
import Flisp.Data.Status

type Function = Nibble
-- | c v z n
type Flags = Nibble

type ALUResult = (Byte, Flags)

-- | Tests for the N and Z flags
testNZ :: ALUResult -> ALUResult
testNZ (u@(Byte { b7 }), Nibble c v _ _) =
  let n = b7
      z = Bit.not $ Bits.foldr (+) 0 u
   in (u, Nibble c v z n)

-- | Tests for the V flag, specifically in
-- the case of addition.
testV :: Byte -> Byte -> (Byte, Nibble) -> (Byte, Nibble)
testV d e (u, Nibble c _ z n)
  = (u, Nibble c (v (ba u) (ba d) (ba e)) z n)
  where
    ba = bitAt 7
    v u7 d7 e7 = (Bit.not u7 * d7 * e7) + (u7 * Bit.not d7 * Bit.not e7)

-- | Inverts the C flag.
invertC :: ALUResult -> ALUResult
invertC (u, Nibble c v z n) = (u, Nibble (Bit.not c) v z n)

addFunc :: Status Byte -> Status Byte -> Status Carry -> Status ALUResult
addFunc d e c = testV <$> d <*> e <*> (pack <$> (Bits.add <$> d <*> e <*> c))
  where
    pack (u, c') = (u, Nibble c' 0 0 0)

zipStatus :: (Status a, Status b) -> Status (a,b)
zipStatus (x, y) = (,) <$> x <*> y

-- | Performs ALU calculations.
--
-- Takes a function (nibble), two input bytes and one input carry
-- and returns a tuple consisting of the resulting value and flags.
--
-- All with status.
alu :: Function -> Status Byte -> Status Byte -> Status Carry -> Status ALUResult
alu f d e c = testNZ <$> case f of
  0  -> pure (0x00, 0)
  1  -> pure (0xfd, 0)
  2  -> pure (0xfe, 0)
  3  -> pure (0xff, 0)
  4  -> zipStatus (e, pure 0)
  5  -> zipStatus (fst <$> result, flags)
    where
      result = Bits.add . complement <$> d <*> pure 0 <*> c
      c' = fromBool . (0 /=) <$> d
      v' = fromBool . (0b10000000 ==) <$> d
      flags = Nibble <$> c' <*> v' <*> pure 0 <*> pure 0
  6  -> zipStatus ((.|.) <$> d <*> e, pure 0)
  7  -> zipStatus ((.&.) <$> d <*> e, pure 0)
  8  -> zipStatus ((.^.) <$> d <*> e, pure 0)
  9  -> addFunc d (pure 0) c
  10 -> addFunc d (pure 0xff) (pure 0)
  11 -> addFunc d e c
  12 -> invertC <$> addFunc d (complement <$> e) c
  13 -> zipStatus (u, Nibble <$> c' <*> v <*> pure 0 <*> pure 0)
    where
      v = (|+|) <$> (bitAt 7 <$> d) <*> (bitAt 6 <$> d)
      (u, c') = F.unzip $ Bits.shiftInL <$> c <*> d
  14 -> zipStatus (u, Nibble <$> c' <*> v <*> pure 0 <*> pure 0)
    where
      v = (|+|) <$> c <*> (bitAt 7 <$> d)
      (u, c') = F.unzip $ Bits.shiftInR <$> c <*> d
  15 -> zipStatus (u, Nibble <$> c' <*> v <*> pure 0 <*> pure 0)
    where
      v = pure 0
      (u, c') = F.unzip $ Bits.shiftInR <$> (bitAt 7 <$> d) <*> d
  _  -> undefined
