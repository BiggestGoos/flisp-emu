module Flisp.Data.ControlUnit.Interrupt where

-- | The hardware interrupt state of the control unit.
data State = State
  { requested
  , ongoing
  , acknowlege :: Bool
  }
