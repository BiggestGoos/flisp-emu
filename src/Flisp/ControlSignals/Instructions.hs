module Flisp.ControlSignals.Instructions
(
  signals
) where

import Flisp.Data.ControlSignals (Signal(..))

import Flisp.Data.Nibble
import Flisp.Data.Byte

-- | Given a counter, instruction-, and CC register, returns control signals
-- for the given instruction at the counter's state.
--
-- Throws a software interrupt if an invalid instruction is given.
signals :: Nibble -> Byte -> Byte -> [Signal]
signals counter instruction (Byte c v z n _ _ _ _) =
  let
    nop = [Nf]
  in
  case (instruction, counter) of
  -- NOP
  (0x00,4) -> nop
  -- LD
  (0xf0,4) -> [Mr, F3, F0, LdCC, G5, G3, G2, IncPC, LdA, Nf]
  -- Temporary, for debugging and finding missing instructions
  -- When all instructions are implemented, should result in a software interrupt.
  _ -> error $ "Instruction " ++ show instruction ++ " with counter " ++ show counter ++ " is not implemented!"
