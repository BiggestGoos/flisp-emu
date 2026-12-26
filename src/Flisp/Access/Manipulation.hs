module Flisp.Access.Manipulation
(
  counter,
  atAddress,
  register
) where

import Flisp.Access
import Flisp.Access.Introspection qualified as Intro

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

dp :: Flisp -> Status DP.DataPath
dp = CU.dataPath

-- | Change the state of the internal counter of the Flisp.
counter :: Flisp -> Status Nibble -> Flisp
counter cu c = cu
  { CU.counter = Counter.set <$> c
  }

-- | Replace the whole memory with the one given.
memory :: Flisp -> Status Memory -> Flisp
memory cu m = cu
  { CU.dataPath = do
    d <- dp cu
    return $ d
      { DP.memory = m
      }
  }

-- | Write data to a given address in memory.
atAddress :: Flisp -> Address -> Status Byte -> Flisp
atAddress cu a b = memory cu mem
  where
    mem = do
      m <- Intro.memory cu
      return $ Mem.write m a b 1

regN :: Register -> DP.DataPath -> Status Byte -> DP.DataPath
regN t d b = case t of
  A  -> d { DP.regA  = r }
  T  -> d { DP.regT  = r }
  X  -> d { DP.regX  = r }
  Y  -> d { DP.regY  = r }
  PC -> d { DP.regPC = r }
  SP -> d { DP.regSP = r }
  TA -> d { DP.regTA = r }
  R  -> d { DP.regR  = r }
  CC -> d { DP.regCC = r }
  I  -> d { DP.regI  = r }
  where
    r = Reg.create b

-- | Write data to some register of the Flisp.
register :: Flisp -> Register -> Status Byte -> Flisp
register cu t b = cu
  { CU.dataPath = do
      d <- dp cu
      return $ regN t d b
  }
