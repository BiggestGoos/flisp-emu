{-# LANGUAGE RecordWildCards #-}
module Flisp.DataPath
(
  DataPath(..),
  flash,
  reflash,
  InputIO,
  previewAddress,
  previewBus,
  previewAlu,
  clock
) where

import Flisp.Data.Bit
import Flisp.Data.Bit.Operations qualified as Bit
import Flisp.Data.BitSeq
import Flisp.Data.Nibble
import Flisp.Data.Byte
import Flisp.Data.Status
import Flisp.Data.Register (Register)
import Flisp.Data.Register qualified as Reg
import Flisp.Data.Memory (Memory, Address)
import Flisp.Data.Memory qualified as Mem
import Flisp.Data.ControlSignals (ControlSignals, Signal(..))
import Flisp.Data.ControlSignals qualified as Signal
import Flisp.ALU

-- | The data path is basically all "data" in the FLISP. It holds all
-- 256 bytes of RAM, and several different registers.
data DataPath = DataPath
  { regA, regT, regX, regY, regPC
  , regSP, regTA, regR, regCC, regI :: Register
  , memory :: Status Memory
  } deriving (Show)

-- | Create a new data path, with all registers initially floating,
-- and with the given memory.
flash :: Memory -> DataPath
flash memory = DataPath
  { regA  = zeroR
  , regT  = zeroR
  , regX  = zeroR
  , regY  = zeroR
  , regPC = zeroR
  , regSP = zeroR
  , regTA = zeroR
  , regR  = zeroR
  , regCC = zeroR
  , regI  = zeroR
  , memory = pure memory
  }
  where
    zeroR = Reg.create Floating

-- | Reflashes data path, keeping everything except the memory,
-- which is switched out for the given one.
reflash :: DataPath -> Memory -> DataPath
reflash dataPath memory = dataPath { memory = pure memory }

-- | The two IO pins, their input.
type InputIO = (Status Byte, Status Byte)

pickSource :: ControlSignals -> Signal -> Signal -> a -> a -> a -> a -> a
pickSource s s0 s1 x y z w = case (s `Signal.test` s0, s `Signal.test` s1) of
  (Zero, Zero) -> x
  (One,  Zero) -> y
  (Zero,  One) -> z
  (One,   One) -> w

-- | The address used when reading from and writing to the memory.
--
-- It is decided depending on the given control signals.
getAddress, previewAddress :: DataPath -> ControlSignals -> Status Address
getAddress (DataPath {..}) s
  -- When selecting the address, importantly all but the PC register
  -- also have the contents of the T register added to the address.
  =
  if Signal.test s G14 == One
  then rv regTA
  else pickSource s G12 G13 (rv regPC) (rv' regSP) (rv' regY) (rv' regX)
  where
    rv = flip Reg.read $ One
    rv' = (\x -> (+) <$> x <*> (rv regT)) . rv

-- | Preview the chosen address.
previewAddress = getAddress

composeBus, previewBus :: DataPath -> ControlSignals -> InputIO -> Status Byte
composeBus dp@(DataPath {..}) s (ioFB, ioFC)
  =
  let
    ts = Signal.test s
    address = getAddress dp s
    readR = Reg.read

    ioStatus io = case ts Mr of
      Zero -> Floating
      One  -> io

    -- If the address is 0xfb or 0xfc then a memory read would look
    -- at the IO ports, at their respective address.
    readMemory = memory >>= \m -> address >>= \a -> case a of
      0xfb -> ioStatus ioFB
      0xfc -> ioStatus ioFC
      _    -> Mem.read m a (ts Mr)
  in
    readR regA  (ts OeA)  <->
    readR regX  (ts OeX)  <->
    readR regY  (ts OeY)  <->
    readR regPC (ts OePC) <->
    readR regSP (ts OeSP) <->
    readR regR  (ts OeR)  <->
    readR regCC (ts OeCC) <->
    readMemory

-- | Preview the state of the bus.
previewBus = composeBus

-- | Preview the results of the ALU.
previewAlu :: DataPath -> ControlSignals -> InputIO -> Status (Byte, Nibble)
previewAlu dp@(DataPath {..}) s io =
  let
    ts = Signal.test s
    bus = composeBus dp s io
    regT' = Reg.read regT One
    cin = carry . bitAt 0 <$> Reg.read regCC One
    carry c = pickSource s G0 G1 Zero One c (Bit.not c)
    function = Nibble (ts F0) (ts F1) (ts F2) (ts F3)
  in
    alu function bus regT' cin

-- | Takes a data path, control signals, and the IO ports' input, and returns
-- the resulting data path after one clock-cycle.
clock :: DataPath -> ControlSignals -> InputIO -> DataPath
clock dp@(DataPath {..}) s io =
  let
    ts = Signal.test s
    ps = pickSource s

    address = getAddress dp s
    bus = composeBus dp s io

    -- The ALU gets its main inputs from the bus and the T register
    aluResult = alu function bus regT' cin
      where
        function = Nibble (ts F0) (ts F1) (ts F2) (ts F3)
        regT' = Reg.read regT One
        -- The carry-in bit is either a constant or function of the c-flag in
        -- the CC register
        cin = carry . bitAt 0 <$> Reg.read regCC One
        carry c = ps G0 G1 Zero One c (Bit.not c)

    -- New CC register data, each flag can have a new value which is decided
    -- by control signals
    newCC =
      Byte <$> flag 0 G2 G3 <*> flag 1 G4 G5
           <*> flag 2 G6 G7 <*> flag 3 G8 G9
           <*> iFlag 4 G10 G11
           <*> zero <*> zero <*> zero
      where
        zero = pure Zero
        aluF = snd <$> aluResult
        old  = Reg.read regCC One

        at :: BitSeq a => Int -> Status a -> Status Bit
        at n = fmap (bitAt n)

        flag n s0 s1 = pickSource s s0 s1
          (at n aluF) (at n bus) (pure Zero) (at n old)
        iFlag n s0 s1 = pickSource s s0 s1
          (at n old) (at n bus) (pure One) (at n old)

    newT = case ts ClrT of
      Zero -> bus
      One  -> pure 0
    ldT = ts LdT + ts ClrT

    addToReg reg x = (+) <$> Reg.read reg One <*> pure x

    newPC = case ts IncPC of
      Zero -> bus
      One  -> addToReg regPC 1
    ldPC = ts LdPC + ts IncPC

    newSP = case ts IncSP + ts DecSP of
      Zero -> bus
      -- If both dec and inc sp are set then inc wins,
      -- like on Digiflisp.
      One  -> if ts IncSP == One
              then addToReg regSP 1
              -- Decrement by 1 via adding 0xff
              else addToReg regSP 0xff
    ldSP = ts LdSP + ts IncSP + ts DecSP

    newR = fst <$> aluResult

    writeR = Reg.write
  in
    DataPath
    { regA   = writeR regA  bus   (ts LdA)
    , regT   = writeR regT  newT  ldT
    , regX   = writeR regX  bus   (ts LdX)
    , regY   = writeR regY  bus   (ts LdY)
    , regPC  = writeR regPC newPC ldPC
    , regSP  = writeR regSP newSP ldSP
    , regTA  = writeR regTA bus   (ts LdTA)
    , regR   = writeR regR  newR  (ts LdR)
    , regCC  = writeR regCC newCC (ts LdCC)
    , regI   = writeR regI  bus   (ts LdI)

    -- The memory becomes floating or conflicted if the address
    -- is such. If that happens, it can't be recovered without
    -- reflashing.
    , memory = if ts Mw == 1
      then do
        m <- memory
        a <- address
        return $ Mem.write m a bus (ts Mw)
      else memory
    }
