module Flisp.Access.Introspection
(
  counter,
  memory,
  atAddress,
  register,
  address,
  bus,
  controlSignals,
  interruptRequested,
  interruptOngoing,
) where

import Flisp.Access

import Flisp
import Flisp.DataPath qualified as DP
import Flisp.Counter qualified as Counter
import Flisp.ControlUnit qualified as CU

import Flisp.Data.Nibble
import Flisp.Data.Byte
import Flisp.Data.Status
import Flisp.Data.Register qualified as Reg
import Flisp.Data.Memory (Memory, Address)
import Flisp.Data.Memory qualified as Mem
import Flisp.Data.ControlSignals (ControlSignals)
import Flisp.Data.ControlUnit.Interrupt (ongoing, requested)

dp :: Flisp -> Status DP.DataPath
dp = CU.dataPath

-- | Reads the internal counter from the Flisp.
counter :: Flisp -> Status Nibble
counter = fmap Counter.read . CU.counter

-- | The memory of the Flisp.
memory :: Flisp -> Status Memory
memory cu = dp cu >>= DP.memory

-- | Reads the value at the address in memory.
atAddress :: Flisp -> Address -> Status Byte
atAddress cu a = do
  m <- memory cu
  Mem.read m a 1

regN :: Register -> DP.DataPath -> Reg.Register
regN t = case t of
  A  -> DP.regA
  T  -> DP.regT
  X  -> DP.regX
  Y  -> DP.regY
  PC -> DP.regPC
  SP -> DP.regSP
  TA -> DP.regTA
  R  -> DP.regR
  CC -> DP.regCC
  I  -> DP.regI

-- | Reads the given register of the Flisp.
register :: Register -> Flisp -> Status Byte
register t cu = dp cu >>= \d -> Reg.read (regN t d) 1

-- | Returns the current address.
address :: Flisp -> Status Address
address cu = do
  d <- dp cu
  s <- controlSignals cu
  DP.previewAddress d s

-- | Returns the current bus.
bus :: Flisp -> CU.InputIO -> Status Byte
bus cu io = do
  d <- dp cu
  s <- controlSignals cu
  DP.previewBus d s io

-- | Returns the current control signals.
controlSignals :: Flisp -> Status ControlSignals
controlSignals = CU.previewSignals

-- | Tests whether an interrupt has be requested, but not yet handled.
interruptRequested :: Flisp -> Status Bool
interruptRequested cu = do
  int <- CU.interrupt cu
  return $ requested int

-- | Tests whether the FLISP is currently handling an interrupt.
interruptOngoing :: Flisp -> Status Bool
interruptOngoing cu = do
  int <- CU.interrupt cu
  return $ ongoing int
