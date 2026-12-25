module Flisp
(
  Flisp,
  flash,
  flash',
  reflash,
  reset,
  InputIO,
  IOPort,
  clock,
  readOutput,
  requestInterrupt,
  interruptAcknowledged
) where

import Flisp.Data.Status
import Flisp.Data.Byte
import Flisp.Data.Memory (Memory)
import Flisp.Data.Memory qualified as Mem
import Flisp.ControlUnit (ControlUnit)
import Flisp.ControlUnit (InputIO, IOPort)
import Flisp.ControlUnit qualified as CU

-- | The FLISP, "FLexible Instruction Set Processor"
type Flisp = ControlUnit

-- | Flash a new Flisp given some memory.
flash :: Memory -> Flisp
flash = CU.flash

-- | Flash a new Flisp given a list of Int.
--
-- Each Int will be interpreted as a byte by simply taking the 8
-- least significant bits.
--
-- The list can be any length, shorter than 256 results in the unspecified
-- addresses being left floating. The address space matches the index space,
-- so the floating addresses will start from the back.
--
-- If the given list is longer than 256,
-- the tail beyond 256 is simply igronerd.
flash' :: [Int] -> Flisp
flash' = CU.flash . Mem.flash . map toEnum

-- | Reflash an existing Flisp. Only changes the memory to the given one,
-- changes nothing else.
reflash :: Flisp -> Memory -> Flisp
reflash = CU.reflash

-- | Resets the internal counter, while keeping all other state the same.
reset :: Flisp -> Flisp
reset = CU.reset

-- | Run a clock-cycle for a given Flisp, with the input to it's IO ports.
clock :: Flisp -> InputIO -> Flisp
clock = CU.clock

-- | Read the given IO port from the Flisp.
readOutput :: Flisp -> IOPort -> Status Byte
readOutput = CU.readOutput

-- | Request a hardware interrupt.
requestInterrupt :: Flisp -> Flisp
requestInterrupt = CU.requestInterrupt

-- | Test whether a hardware interrupt was acknowleged on the previous clock-cycle.
interruptAcknowledged :: Flisp -> Status Bool
interruptAcknowledged = CU.interruptAcknowledged
