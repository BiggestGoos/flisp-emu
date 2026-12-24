module Misc.Generators where

import Test.QuickCheck

import Flisp.Data.Bit
import Flisp.Data.Byte
import Flisp.Data.Status
import Flisp.Data.Register (Register)
import Flisp.Data.Register qualified as Reg
import Flisp.Data.Memory (Memory)
import Flisp.Data.Memory qualified as Mem

genStatus :: Gen a -> Gen (Status a)
genStatus gen = oneof [pure Floating, Level <$> gen, pure Conflict]

genBit :: Gen Bit
genBit = fromInteger <$> choose (0,1)

genStatusBit :: Gen (Status Bit)
genStatusBit = genStatus genBit

genByte :: Gen Byte
genByte = fromInteger <$> choose (0,255)

genStatusByte :: Gen (Status Byte)
genStatusByte = genStatus genByte

genRegister :: Gen Register
genRegister =  Reg.create <$> genStatusByte

genMemoryBytes :: Gen [Byte]
genMemoryBytes = choose (0,256) >>= \n -> vectorOf n genByte

genMemory :: Gen Memory
genMemory = Mem.flash <$> genMemoryBytes
