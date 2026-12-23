module Flisp.Data.Memory
(
  Memory,
  Address,
  flashMemory,
  readMemory,
  setMemory,
  writeMemory
)
where

import Flisp.Data.Bit
import Flisp.Data.Byte
import Flisp.Data.Nibble
import Flisp.Data.Register (Register, Gate)
import Flisp.Data.Register qualified as Reg
import Flisp.Data.Status

-- | 16 values of some type
data Block a = Block { v0, v1, v2,  v3,  v4,  v5,  v6,  v7
                     , v8, v9, v10, v11, v12, v13, v14, v15 :: a
                     }
  deriving (Show)

type Address = Byte
type HalfAddress = Nibble

splitAddress :: Address -> (HalfAddress, HalfAddress)
splitAddress (Byte x0 x1 x2 x3 x4 x5 x6 x7)
  = (Nibble x0 x1 x2 x3, Nibble x4 x5 x6 x7)

readBlock :: HalfAddress -> Block a -> a
readBlock a = case a of
  0  -> v0
  1  -> v1
  2  -> v2
  3  -> v3
  4  -> v4
  5  -> v5
  6  -> v6
  7  -> v7
  8  -> v8
  9  -> v9
  10 -> v10
  11 -> v11
  12 -> v12
  13 -> v13
  14 -> v14
  15 -> v15
  _  -> undefined

writeBlock :: HalfAddress -> Block a -> (a -> a) -> Block a
writeBlock a b f = case a of
  0  -> b { v0  = f $ v0  b }
  1  -> b { v1  = f $ v1  b }
  2  -> b { v2  = f $ v2  b }
  3  -> b { v3  = f $ v3  b }
  4  -> b { v4  = f $ v4  b }
  5  -> b { v5  = f $ v5  b }
  6  -> b { v6  = f $ v6  b }
  7  -> b { v7  = f $ v7  b }
  8  -> b { v8  = f $ v8  b }
  9  -> b { v9  = f $ v9  b }
  10 -> b { v10 = f $ v10 b }
  11 -> b { v11 = f $ v11 b }
  12 -> b { v12 = f $ v12 b }
  13 -> b { v13 = f $ v13 b }
  14 -> b { v14 = f $ v14 b }
  15 -> b { v15 = f $ v15 b }
  _  -> undefined

fillBlock :: a -> Block a
fillBlock x = Block x x x x x x x x x x x x x x x x

-- A memory segment, 16 registers
type MemoryBlock = Block Register

-- | 256 bytes of memory, each "cell" is represented by a register.
-- Split into 16 memory blocks, each with 16 registers.
newtype Memory = Memory (Block MemoryBlock) deriving (Show)

-- | Fill memory with some byte (with status) in all addresses
fillMemory :: Status Byte -> Memory
fillMemory = Memory . fillBlock . fillBlock . Reg.create

-- | Flash memory given a list of bytes. An empty list results
-- in a fully floating memory. Each byte in the list is mapped to
-- an address depending on it's index in the list. The address
-- space matches the index space, and given a list of length greater
-- than 256, elements past the index 255 will simply be discarded.
flashMemory :: [Byte] -> Memory
flashMemory bytes
  = foldr (\(a, b) acc -> setMemory acc a b)
    (fillMemory Floating) indexed
  where
    -- Here is where values past the index 255 are discarded,
    -- thanks to zip.
    indexed = zip [minBound .. maxBound] bytes

fromMemory :: Memory -> Address -> Register
fromMemory (Memory m) a = readBlock h block
  where
    (h,l) = splitAddress a
    block = readBlock l m

-- | Read the register at the supplied address.
readMemory :: Memory -> Address -> Gate -> Status Byte
readMemory m a = Reg.read $ fromMemory m a

toMemory :: (Register -> Register) -> Memory -> Address -> Memory
toMemory writeReg (Memory m) a = Memory $ block (\b -> writeBlock h b writeReg)
  where
    (h,l) = splitAddress a
    block = writeBlock l m

-- | Set the register's value to a given byte at a
-- given address.
setMemory :: Memory -> Address -> Byte -> Memory
setMemory m a b = toMemory writeReg m a
  where
    writeReg = const $ Reg.create . pure $ b

-- | Writes to the register at the supplied address.
writeMemory :: Memory -> Address -> Status Byte -> Gate -> Memory
writeMemory m _ _ Zero = m
writeMemory m a bus g = toMemory writeReg m a
  where
    writeReg = \r -> Reg.write r bus g
