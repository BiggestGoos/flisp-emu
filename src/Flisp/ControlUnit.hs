{-# LANGUAGE RecordWildCards #-}
module Flisp.ControlUnit
(
  ControlUnit(..),
  flash,
  reflash,
  reset,
  DP.InputIO,
  clock,
  previewSignals,
  requestInterrupt,
  interruptAcknowledged,
  IOPort,
  readOutput,
) where

import Flisp.Data.Status
import Flisp.Data.Byte
import Flisp.Data.Register qualified as Reg
import Flisp.Data.Memory (Memory)
import Flisp.Data.Memory qualified as Mem
import Flisp.Counter (Counter)
import Flisp.Counter qualified as C
import Flisp.DataPath (DataPath)
import Flisp.DataPath qualified as DP

import Flisp.Data.ControlUnit.Interrupt (ongoing, requested, acknowlege)
import Flisp.Data.ControlUnit.Interrupt qualified as Int
import Flisp.ControlSignals qualified as CS
import Flisp.Data.ControlSignals (ControlSignals, Signal(..))
import Flisp.Data.ControlSignals qualified as CS

data ControlUnit = ControlUnit
  { counter :: Status Counter
  , dataPath :: Status DataPath
  , interrupt :: Status Int.State
  }

-- | Create a new control unit, flashing the data path's memory
-- with the given one.
flash :: Memory -> ControlUnit
flash memory = ControlUnit
  { counter = pure C.reset
  , dataPath = pure $ DP.flash memory
  , interrupt = pure $ Int.State False False False
  }

-- | Reflash an existing control unit, only updates the memory
-- to the given one.
reflash :: ControlUnit -> Memory -> ControlUnit
reflash cu m = cu
  { dataPath = DP.reflash <$> (dataPath cu) <*> pure m
  }

-- | Takes a control unit and returns it in a reset state. The internal
-- counter and interrupt state is reset, but the data path is the same: memory
-- and registers remain untouched.
reset :: ControlUnit -> ControlUnit
reset cu = cu
  { counter = pure C.reset
  , interrupt = pure $ Int.State False False False
  }

-- | Given a control unit, returns the control signals which will
-- be active for that control unit.
composeSignals :: ControlUnit -> Status ControlSignals
composeSignals (ControlUnit {..}) =
  let
    -- If the counters current cycle is in the reset or fetch phase,
    -- we don't actually use the I or CC registers, as they aren't used
    -- anyways and if they are floating or conflicted at that point
    -- (they will usually be floating during the first reset), then that
    -- will short-circuit the result.
    pick c' d reg = if c' `elem` [0,1,2,3]
                    then pure 0
                    else Reg.read (reg d) 1
  in do
    d <- dataPath
    c <- counter
    let c' = C.read c
    i  <- pick c' d DP.regI
    cc <- pick c' d DP.regCC

    interrupt'' <- interrupt
    return $ CS.signals interrupt'' c' i cc

previewSignals :: ControlUnit -> Status ControlSignals
previewSignals = composeSignals

-- | Run a clock cycle, decodes the counter and instruction register,
-- clocks the data path with the control signals, etc.
clock :: ControlUnit -> DP.InputIO -> ControlUnit
clock cu@(ControlUnit {..}) io = ControlUnit
  { counter = C.clock <$> counter <*> nf
  , dataPath = DP.clock <$> dataPath <*> signals <*> pure io
  , interrupt = interrupt'
  }
  where
    nf = CS.test <$> signals <*> pure CS.Nf
    signals = composeSignals cu

    interrupt' = do
      s <- signals
      int <- interrupt
      let ts = CS.test s
      return $ Int.State
        { requested =
            if ts IrqStart == 1
            then False
            else requested int
        , ongoing = ts IrqStart == 1 || ongoing int && ts IrqAck == 0
        , acknowlege = ts IrqAck == 1
        }

-- | Requests a hardware interrupt to be thrown. Such an interrupt
-- will first start on the next clock-cycle at fetch-phase.
requestInterrupt :: ControlUnit -> ControlUnit
requestInterrupt cu = cu
  { interrupt = do
      interrupt' <- interrupt cu
      return $ interrupt' { requested = True }
  }

-- | Test whether an interrupt was acknowleged on the previous clock-cycle.
interruptAcknowledged :: ControlUnit -> Status Bool
interruptAcknowledged cu = do
  int <- interrupt cu
  return $ acknowlege int

data IOPort = FB | FC

-- | In the FLISP, the output of the IO port is simply connected
-- to a special register which holds the output of that port. It
-- should be fine to simply use the memory addresses for FB and FC,
-- as reading from those addresses is intercepted to be from the input.
readOutput :: ControlUnit -> IOPort -> Status Byte
readOutput cu port = do
  d <- dataPath cu
  m <- DP.memory d
  Mem.read m a 1
  where
    a = case port of
      FB -> 0xfb
      FC -> 0xfc
