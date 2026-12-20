module Flisp.Data.Register
(
  Register,
  createRegister,
  registerValue,
  readRegister,
  writeRegister,
  Gate
) where

import Data.Maybe

import Flisp.Data.Byte
import Flisp.Data.Bit
import Flisp.Data.Bus

-- | Encapsulates a Byte into a data type with some bus interfaces.
newtype Register = Register Byte

instance Show Register where
  show (Register b) = show b

-- | Creates a register, initialized with a Byte.
createRegister :: Byte -> Register
createRegister = Register

-- | Reads the underlying Byte value of the register.
registerValue :: Register -> Byte
registerValue (Register b) = b

type Gate = Bit

-- | Reads the register to the bus.
readRegister :: Register -> Gate -> Bus
readRegister _            Zero = emptyBus
readRegister (Register x) One  = writeBus x

-- | Writes to the register from the bus.
writeRegister :: Register -> Bus -> Gate -> Register
writeRegister _ bus One
  | b /= Nothing = createRegister $ fromJust b
  where
    b = readBus bus
writeRegister reg _ _ = reg
