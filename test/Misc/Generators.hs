module Misc.Generators where

import Test.QuickCheck

import Flisp.Data.Bit
import Flisp.Data.Byte
import Flisp.Data.Status
import Flisp.Data.Register (Register)
import Flisp.Data.Register qualified as Reg

genBit :: Gen Bit
genBit = fromInteger <$> choose (0,1)

genByte :: Gen Byte
genByte = fromInteger <$> choose (0,255)

genStatusByte :: Gen (Status Byte)
genStatusByte = oneof [pure Floating, Level <$> genByte, pure Conflict]

genRegister :: Gen Register
genRegister =  Reg.create <$> genStatusByte
