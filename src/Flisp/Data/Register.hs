module Flisp.Data.Register
(
  Register,
  create,
  Gate,
  read,
  write,
) where

import Prelude hiding (read)

import Flisp.Data.Bit
import Flisp.Data.Byte
import Flisp.Data.Status

-- | Encapsulates a byte with a status.
newtype Register = Register (Status Byte)
  deriving (Show)

-- | Creates a register, initialized with a byte of some status.
create :: Status Byte -> Register
create = Register

-- | Gate bit for interacting with registers. 'One' means open,
-- and 'Zero' means closed.
type Gate = Bit

-- | Reads the register, gated by a gate-bit,
-- giving a byte with some status.
read :: Register -> Gate -> Status Byte
read _            Zero = Floating
read (Register x) One  = x

-- | Writes to the register, with a byte of some status,
-- gated by a gate-bit.
write :: Register -> Status Byte -> Gate -> Register
write reg _   Zero = reg
write _   bus One  = Register bus
