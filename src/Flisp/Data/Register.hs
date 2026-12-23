module Flisp.Data.Register
(
  Register,
  createRegister,
  Gate,
  readRegister,
  writeRegister,
) where

import Flisp.Data.Bit
import Flisp.Data.Byte
import Flisp.Data.Status

-- | Encapsulates a byte with a status.
newtype Register = Register (Status Byte)
  deriving (Show)

-- | Creates a register, initialized with a byte of some status.
createRegister :: Status Byte -> Register
createRegister = Register

-- | Gate bit for interacting with registers. 'One' means open,
-- and 'Zero' means closed.
type Gate = Bit

-- | Reads the register, gated by a gate-bit,
-- giving a byte with some status.
readRegister :: Register -> Gate -> Status Byte
readRegister _            Zero = Floating
readRegister (Register x) One  = x

-- | Writes to the register, with a byte of some status,
-- gated by a gate-bit.
writeRegister :: Register -> Status Byte -> Gate -> Register
writeRegister reg _   Zero = reg
writeRegister _   bus One  = Register bus
