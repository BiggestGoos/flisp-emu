module Flisp.ControlSignals
(
  signals
) where

import Flisp.Data.ControlSignals (ControlSignals, Signal(..))
import Flisp.Data.ControlSignals qualified as CS

import Flisp.ControlSignals.Instructions qualified as Instr

import Flisp.Data.Nibble
import Flisp.Data.Byte
import Flisp.Data.ControlUnit.Interrupt (requested, ongoing)
import Flisp.Data.ControlUnit.Interrupt qualified as Int

-- | Given an interrupt state, counter, instruction-, and CC register,
-- returns control signals for the instruction or state that is decoded.
--
-- If the counter is in the range [0,2], then FLISP is in the Reset-phase.
-- During this, the signals will cause the FLISP to enter a state from which
-- it can enter the next state:
--
-- If the counter has the value 3, then FLISP is in the Fetch-phase.
-- During this, the signals will cause the FLISP to read the next instruction
-- and place it in the instruction register. This is needed during the
-- next phase:
--
-- If the counter is in the range [4,15], then FLISP is in the Execute-phase.
-- During this, the signals will cause the FLISP to perform some specific
-- actions, depending on the instruction register and the counters state.
-- Each instruction always finishes with a 'NF' (new fetch) signal.
--
-- If there is an interrupt request, that request will wait until the current
-- instruction is finished. When the I flag in the CC register is zero and the
-- counter is in the fetch-phase, a new interrupt can start.
signals :: Int.State -> Nibble -> Byte -> Byte -> ControlSignals
signals interrupt counter regI regCC@(Byte { b4 = i }) = CS.create $
  -- If there is an ongoing interrupt, or if there is one requested and all
  -- prerequisites hold, then we get our signals for an interrupt
  if ongoing interrupt || requested interrupt && counter == fetchPhase && i == 0
  then interruptSignals counter
  else case counter of
    -- Reset
    0 -> [LdR, F1, F0, G11, LdCC]
    1 -> [OeR, LdTA]
    2 -> [Mr, G14, LdPC]
    -- Fetch
    3 -> [Mr, LdI, IncPC, ClrT]
    -- Execute
    _ -> Instr.signals counter regI regCC
  where
    fetchPhase = 3

-- | Hardware interrupt signals
interruptSignals :: Nibble -> [Signal]
interruptSignals c = case c of
  3  -> [IrqStart, DecSP, ClrT]
  4  -> [OePC, DecSP, Mw, G12]
  5  -> [OeY, DecSP, Mw, G12]
  6  -> [OeX, DecSP, Mw, G12]
  7  -> [OeA, DecSP, Mw, G12]
  8  -> [OeCC, Mw, G12, G11, G9, G8, G7, G6, G5, G4, G3, G2, LdCC]
  9  -> [LdR, F0]
  10 -> [OeR, LdTA]
  _  -> [Mr, G14, LdPC, Nf, IrqAck]
