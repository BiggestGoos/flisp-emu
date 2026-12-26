module Flisp.ControlSignals.Instructions
(
  signals
) where

import Flisp.Data.ControlSignals (Signal(..))

import Flisp.Data.Bit
import Flisp.Data.Nibble
import Flisp.Data.Byte

-- | Given a counter, instruction-, and CC register, returns control signals
-- for the given instruction at the counter's state.
--
-- Throws a software interrupt if an invalid instruction is given.
signals :: Nibble -> Byte -> Byte -> [Signal]
signals counter instruction (Byte c v z n _ _ _ _) =
  let

    -- No op
    nop = [Nf]

    -- Init

    pcMr = [Mr, IncPC]

    imInit = pcMr
    abInit = LdTA:pcMr

    idInit = LdT:pcMr
    aidInit = [LdT, OeA]

    -- Addressing

    abA = [G14]
    abMr = Mr:abA
    abMw = Mw:abA

    spA = [G12]
    xA  = [G13, G12]
    yA  = [G13]

    -- CC binds

    ccNZ0_ = [LdCC, G5, G3, G2]
    ccBus = [LdCC, G8, G6, G4, G2]
    ccBusI = G10:ccBus

    -- Arithemtic and logic

    --- Addition
    ad = [F3, F1, F0]
    adxa = LdR:ad
    adda = LdCC:OeA:adxa
    adca = G1:adda

    --- Subtraction
    sb  = [F3, F2]
    sbxa = LdR:sb
    suba = LdCC:G0:OeA:sbxa
    sbca = G1:suba

    --- Increment
    inc = [F3, F0, G0, LdR]
    incCC = LdCC:G3:G2:inc

    --- Decrement
    dec = [F3, F1, LdR]
    decCC = LdCC:G3:G2:dec

    --- Logical shift
    lsl = [F3, F2, F0, LdR, LdCC]
    -- The handbook says that N should be set to 0,
    -- but reading from the ALU after shifting in a 0
    -- to the right is equivalent, so no G9.
    lsr = [F3, F2, F1, LdR, LdCC]

    --- Arithmetic shift
    asl = lsl
    asr = [F3, F2, F1, F0, LdR, LdCC, G5]

    --- Rotate
    rol = G1:lsl
    ror = G1:lsr

    --- Complement
    com = [F2, F0, LdR]
    comCC = ccNZ0_ ++ com

    --- Negate
    neg = LdCC:G0:com

    --- And
    bwAnd = [F2, F1, F0]
    bwAndCC = LdCC:bwAnd
    anda = OeA:LdR:bwAndCC

    --- Or
    bwOr = [F2, F1]
    bwOrCC = LdCC:bwOr
    ora = OeA:LdR:bwOrCC

    --- Xor
    eor = [F3, LdR] ++ ccNZ0_

    --- Clear
    clr = [LdR, LdCC]

    --- ALU end
    aluEnd = [OeR]
    aluRet = Nf:aluEnd
    aluRetA = LdA:aluRet

    -- Tests
    bitaRet = Nf:OeA:bwAnd
    cmpRet = [Nf, LdCC, G0] ++ sb
    tstRet = [Nf, F3, F0, LdCC, G5, G4, G3, G2]

    -- Brancing
    brInit = LdT:imInit
    brCalc = [OePC, F3, F1, F0, LdR]
    brStore = [OeR, LdPC, Nf]

    brIf cond = [
        brInit,
        brCalc,
        if cond
        then brStore
        else nop
      ]

    -- Load
    ldBaseNoRet = [Mr, F3, F0] ++ ccNZ0_
    ldBase = Nf:ldBaseNoRet

    ldIm = IncPC:ldBase
    ldAb = abA ++ ldBase
    ldNs = spA ++ ldBase
    ldNx = xA ++ ldBase
    ldNxNoRet = xA ++ ldBaseNoRet
    ldAx = ldNx
    ldNy = yA ++ ldBase
    ldNyNoRet = yA ++ ldBaseNoRet
    ldAy = ldNy

    -- Store
    stBaseNoRet = [Mw]
    stBase = Nf:stBaseNoRet

    stAb = abA ++ stBase
    stNs = spA ++ stBase
    stNx = xA ++ stBase
    stNxNoRet = xA ++ stBaseNoRet
    stAx = stNx
    stNy = yA ++ stBase
    stNyNoRet = yA ++ stBase
    stAy = stNy

    -- Stack
    psh oe = [
        [DecSP],
        oe:Nf:Mw:spA
      ]

    pul ld = [
        Mr:spA ++
        if ld == LdCC
        then ccBus
        else [ld],
        [IncSP, Nf]
      ]

    -- Exchange
    exg oel ldl oer ldr = [
        [oel, F3, F0, LdR],
        [ldl, oer],
        ldr:aluEnd ++
        if ldr == LdCC
        then ccBus
        else []
      ]

    -- Transfer
    tfr oe ld = [
        oe:ld:
        if ld == LdCC
        then ccBus
        else []
      ]

    -- Subroutine
    retPul = IncSP:Mr:spA

    -- Interrupt
    intPsh = DecSP:Mw:spA
    intPul = retPul

    swInterrupt = [
        [DecSP],
        OePC:intPsh,
        OeY:intPsh,
        OeX:intPsh,
        OeA:intPsh,
        [OeCC, Mw, G12, G11, G9, G8, G7, G6, G5, G4, G3, G2, LdCC],
        [LdR, F1], -- Vector
        [OeR, LdTA],
        [LdPC, Nf] ++ abMr
      ]

    -- Helper
    atCounter s = s !! index
      where
        cnt = fromEnum counter
        execPhase = 4
        index = cnt - execPhase

  in atCounter $
  case instruction of
  -- ADCA
  0x95 -> [
      LdT:imInit,
      adca,
      aluRetA
    ]
  0xa5 -> [
      abInit,
      LdT:abMr,
      adca,
      aluRetA
    ]
  0xb5 -> [
      idInit,
      LdT:Mr:spA,
      adca,
      aluRetA
    ]
  0xc5 -> [
      idInit,
      LdT:Mr:xA,
      adca,
      aluRetA
    ]
  0xd5 -> [
      idInit,
      LdT:Mr:yA,
      adca,
      aluRetA
    ]
  -- ANDA
  0x99 -> [
      LdT:imInit,
      anda,
      aluRetA
    ]
  0xa9 -> [
      abInit,
      LdT:abMr,
      anda,
      aluRetA
    ]
  0xb9 -> [
      idInit,
      LdT:Mr:spA,
      anda,
      aluRetA
    ]
  0xc9 -> [
      idInit,
      LdT:Mr:xA,
      anda,
      aluRetA
    ]
  0xd9 -> [
      idInit,
      LdT:Mr:yA,
      anda,
      aluRetA
    ]
  -- ANDCC
  0x01 -> [
      LdT:imInit,
      LdR:OeCC:bwAnd,
      ccBusI ++ aluRet
    ]

  -- ASL
  0x0b -> [
      OeA:asl,
      aluRetA
    ]
  0x3b -> [
      abInit,
      abMr ++ asl,
      abMw ++ aluRet
    ]
  0x4b -> [
      idInit,
      Mr:spA ++ asl,
      Mw:spA ++ aluRet
    ]
  0x5b -> [
      idInit,
      Mr:xA ++ asl,
      Mw:xA ++ aluRet
    ]
  0x6b -> [
      aidInit,
      Mr:xA ++ asl,
      Mw:xA ++ aluRet
    ]
  0x7b -> [
      idInit,
      Mr:yA ++ asl,
      Mw:yA ++ aluRet
    ]
  0x8b -> [
      aidInit,
      Mr:yA ++ asl,
      Mw:yA ++ aluRet
    ]
  -- ASR
  0x0f -> [
      OeA:asr,
      aluRetA
    ]
  0x3f -> [
      abInit,
      abMr ++ asr,
      abMw ++ aluRet
    ]
  0x4f -> [
      idInit,
      Mr:spA ++ asr,
      Mw:spA ++ aluRet
    ]
  0x5f -> [
      idInit,
      Mr:xA ++ asr,
      Mw:xA ++ aluRet
    ]
  0x6f -> [
      aidInit,
      Mr:xA ++ asr,
      Mw:xA ++ aluRet
    ]
  0x7f -> [
      idInit,
      Mr:yA ++ asr,
      Mw:yA ++ aluRet
    ]
  0x8f -> [
      aidInit,
      Mr:yA ++ asr,
      Mw:yA ++ aluRet
    ]
  -- BCC
  0x29 -> brIf $ c == 0
  -- BCS
  0x28 -> brIf $ c == 1
  -- BEQ
  0x24 -> brIf $ z == 1
  -- BGE
  0x2d -> brIf $ n |+| v == 0
  -- BGT
  0x2c -> brIf $ (n |+| v) + z == 0
  -- BHS (=BCC)
  -- BHI
  0x2a -> brIf $ c + z == 0
  -- BLO (=BCS)
  -- BITA
  0x98 -> [
      LdT:imInit,
      bitaRet
    ]
  0xa8 -> [
      abInit,
      LdT:abMr,
      bitaRet
    ]
  0xb8 -> [
      idInit,
      LdT:Mr:spA,
      bitaRet
    ]
  0xc8 -> [
      idInit,
      LdT:Mr:xA,
      bitaRet
    ]
  0xd8 -> [
      idInit,
      LdT:Mr:yA,
      bitaRet
    ]
  -- BLE
  0x2e -> brIf $ (n |+| v) + z == 1
  -- BLS
  0x2b -> brIf $ c + z == 1
  -- BLT
  0x2f -> brIf $ n |+| v == 1
  -- BMI
  0x22 -> brIf $ n == 1
  -- BNE
  0x25 -> brIf $ z == 0
  -- BPL
  0x23 -> brIf $ n == 0
  -- BRA
  0x21 -> brIf $ True
  -- BSR
  0x20 -> [
      DecSP:brInit,
      ClrT:brCalc,
      OePC:Mw:spA,
      brStore
    ]
  -- BVC
  0x27 -> brIf $ v == 0
  -- BVS
  0x26 -> brIf $ v == 1
  -- CLR
  0x05 -> [
      clr,
      aluRetA
    ]
  0x35 -> [
      abInit ++ clr,
      abMw ++ aluRet
    ]
  0x45 -> [
      idInit ++ clr,
      Mw:spA ++ aluRet
    ]
  0x55 -> [
      idInit ++ clr,
      Mw:xA ++ aluRet
    ]
  0x65 -> [
      aidInit ++ clr,
      Mw:xA ++ aluRet
    ]
  0x75 -> [
      idInit ++ clr,
      Mw:yA ++ aluRet
    ]
  0x85 -> [
      aidInit ++ clr,
      Mw:yA ++ aluRet
    ]
  -- CMP
  0x97 -> [
      LdT:imInit,
      OeA:cmpRet
    ]
  0xa7 -> [
      abInit,
      LdT:abMr,
      OeA:cmpRet
    ]
  0xb7 -> [
      idInit,
      LdT:Mr:spA,
      OeA:cmpRet
    ]
  0xc7 -> [
      idInit,
      LdT:Mr:xA,
      OeA:cmpRet
    ]
  0xd7 -> [
      idInit,
      LdT:Mr:yA,
      OeA:cmpRet
    ]
  0x9c -> [
      LdT:imInit,
      OeX:cmpRet
    ]
  0xac -> [
      abInit,
      LdT:abMr,
      OeX:cmpRet
    ]
  0xbc -> [
      idInit,
      LdT:Mr:spA,
      OeX:cmpRet
    ]
  0x9d -> [
      LdT:imInit,
      OeY:cmpRet
    ]
  0xad -> [
      abInit,
      LdT:abMr,
      OeY:cmpRet
    ]
  0xbd -> [
      idInit,
      LdT:Mr:spA,
      OeY:cmpRet
    ]
  0x9e -> [
      LdT:imInit,
      OeSP:cmpRet
    ]
  0xae -> [
      abInit,
      LdT:abMr,
      OeSP:cmpRet
    ]
  -- COM
  0x0a -> [
      OeA:comCC,
      aluRetA
    ]
  0x3a -> [
      abInit,
      abMr ++ comCC,
      abMw ++ aluRet
    ]
  0x4a -> [
      idInit,
      Mr:spA ++ comCC,
      Mw:spA ++ aluRet
    ]
  0x5a -> [
      idInit,
      Mr:xA ++ comCC,
      Mw:xA ++ aluRet
    ]
  0x6a -> [
      aidInit,
      Mr:xA ++ comCC,
      Mw:xA ++ aluRet
    ]
  0x7a -> [
      idInit,
      Mr:yA ++ comCC,
      Mw:yA ++ aluRet
    ]
  0x8a -> [
      aidInit,
      Mr:yA ++ comCC,
      Mw:yA ++ aluRet
    ]
  -- DEC
  0x08 -> [
      OeA:decCC,
      aluRetA
    ]
  0x38 -> [
      abInit,
      abMr ++ decCC,
      abMw ++ aluRet
    ]
  0x48 -> [
      idInit,
      Mr:spA ++ decCC,
      Mw:spA ++ aluRet
    ]
  0x58 -> [
      idInit,
      Mr:xA ++ decCC,
      Mw:xA ++ aluRet
    ]
  0x68 -> [
      aidInit,
      Mr:xA ++ decCC,
      Mw:xA ++ aluRet
    ]
  0x78 -> [
      idInit,
      Mr:yA ++ decCC,
      Mw:yA ++ aluRet
    ]
  0x88 -> [
      aidInit,
      Mr:yA ++ decCC,
      Mw:yA ++ aluRet
    ]
  -- EOR
  0x9b -> [
      OeA:eor,
      aluRetA
    ]
  0xab -> [
      abInit,
      abMr ++ eor,
      abMw ++ aluRet
    ]
  0xbb -> [
      idInit,
      Mr:spA ++ eor,
      Mw:spA ++ aluRet
    ]
  0xcb -> [
      idInit,
      Mr:xA ++ eor,
      Mw:xA ++ aluRet
    ]
  0xdb -> [
      idInit,
      Mr:yA ++ eor,
      Mw:yA ++ aluRet
    ]
  -- EXG
  0x9f -> exg OeA LdA OeCC LdCC
  0xaf -> exg OeX LdX OeY LdY
  0xbf -> exg OeX LdX OeSP LdSP
  0xcf -> exg OeY LdY OeSP LdSP
  -- INC
  0x07 -> [
      OeA:incCC,
      aluRetA
    ]
  0x37 -> [
      abInit,
      abMr ++ incCC,
      abMw ++ aluRet
    ]
  0x47 -> [
      idInit,
      Mr:spA ++ incCC,
      Mw:spA ++ aluRet
    ]
  0x57 -> [
      idInit,
      Mr:xA ++ incCC,
      Mw:xA ++ aluRet
    ]
  0x67 -> [
      aidInit,
      Mr:xA ++ incCC,
      Mw:xA ++ aluRet
    ]
  0x77 -> [
      idInit,
      Mr:yA ++ incCC,
      Mw:yA ++ aluRet
    ]
  0x87 -> [
      aidInit,
      Mr:yA ++ incCC,
      Mw:yA ++ aluRet
    ]
  -- JMP
  0x33 -> [[LdPC, Mr, Nf]]
  0x53 -> [
      idInit,
      OeX:adxa,
      LdPC:aluRet
    ]
  0x63 -> [
      aidInit,
      OeX:adxa,
      LdPC:aluRet
    ]
  0x73 -> [
      idInit,
      OeY:adxa,
      LdPC:aluRet
    ]
  0x83 -> [
      aidInit,
      OeY:adxa,
      LdPC:aluRet
    ]
  -- JSR
  0x34 -> [
      DecSP:F3:F0:(LdR:imInit),
      OePC:Mw:spA,
      LdPC:aluRet
    ]
  0x54 -> [
      DecSP:idInit,
      OePC:Mw:spA,
      OeX:adxa,
      LdPC:aluRet
    ]
  0x64 -> [
      DecSP:aidInit,
      OePC:Mw:spA,
      OeX:adxa,
      LdPC:aluRet
    ]
  0x74 -> [
      DecSP:idInit,
      OePC:Mw:spA,
      OeY:adxa,
      LdPC:aluRet
    ]
  0x84 -> [
      DecSP:aidInit,
      OePC:Mw:spA,
      OeY:adxa,
      LdPC:aluRet
    ]
  -- LD
  0xf0 -> [LdA:ldIm]
  0xf1 -> [
      abInit,
      LdA:ldAb
    ]
  0xf2 -> [
      idInit,
      LdA:ldNs
    ]
  0xf3 -> [
      idInit,
      LdA:ldNx
    ]
  0xf4 -> [
      aidInit,
      LdA:ldAx
    ]
  0xf5 -> [
      LdA:ldNxNoRet,
      OeX:inc,
      LdX:aluRet
    ]
  0xf6 -> [
      LdA:ldNxNoRet,
      OeX:dec,
      LdX:aluRet
    ]
  0xf7 -> [
      OeX:inc,
      LdX:aluEnd,
      LdA:ldNx
    ]
  0xf8 -> [
      OeX:dec,
      LdX:aluRet,
      LdA:ldNx
    ]
  0xf9 -> [
      idInit,
      LdA:ldNy
    ]
  0xfa -> [
      aidInit,
      LdA:ldAy
    ]
  0xfb -> [
      LdA:ldNyNoRet,
      OeY:inc,
      LdY:aluRet
    ]
  0xfc -> [
      LdA:ldNyNoRet,
      OeY:dec,
      LdY:aluRet
    ]
  0xfd -> [
      OeY:inc,
      LdY:aluEnd,
      LdA:ldNy
    ]
  0xfe -> [
      OeY:dec,
      LdY:aluRet,
      LdA:ldNy
    ]
  0x90 -> [LdX:ldIm]
  0xa0 -> [
      abInit,
      LdX:ldAb
    ]
  0xb0 -> [
      idInit,
      LdX:ldNs
    ]
  0xc0 -> [
      idInit,
      LdX:ldNx
    ]
  0xd0 -> [
      idInit,
      LdX:ldNy
    ]
  0x91 -> [LdY:ldIm]
  0xa1 -> [
      abInit,
      LdY:ldAb
    ]
  0xb1 -> [
      idInit,
      LdY:ldNs
    ]
  0xc1 -> [
      idInit,
      LdY:ldNx
    ]
  0xd1 -> [
      idInit,
      LdY:ldNy
    ]
  0x92 -> [LdSP:ldIm]
  0xa2 -> [
      abInit,
      LdSP:ldAb
    ]
  0xb2 -> [
      idInit,
      LdSP:ldNs
    ]
  0xc2 -> [
      idInit,
      LdSP:ldNx
    ]
  0xd2 -> [
      idInit,
      LdSP:ldNy
    ]
  -- LEA
  0xcc -> [
      idInit,
      OeX:adxa,
      LdX:aluRet
    ]
  0xdc -> [
      idInit,
      OeSP:adxa,
      LdX:aluRet
    ]
  0xcd -> [
      idInit,
      OeY:adxa,
      LdY:aluRet
    ]
  0xdd -> [
      idInit,
      OeSP:adxa,
      LdY:aluRet
    ]
  0xbe -> [
      idInit,
      OeSP:adxa,
      LdSP:aluRet
    ]
  0xce -> [
      idInit,
      OeX:adxa,
      LdSP:aluRet
    ]
  0xde -> [
      idInit,
      OeY:adxa,
      LdSP:aluRet
    ]
  -- LSL (=ASL)
  -- LSR
  0x0c -> [
      OeA:lsr,
      aluRetA
    ]
  0x3c -> [
      abInit,
      abMr ++ lsr,
      abMw ++ aluRet
    ]
  0x4c -> [
      idInit,
      Mr:spA ++ lsr,
      Mw:spA ++ aluRet
    ]
  0x5c -> [
      idInit,
      Mr:xA ++ lsr,
      Mw:xA ++ aluRet
    ]
  0x6c -> [
      aidInit,
      Mr:xA ++ lsr,
      Mw:xA ++ aluRet
    ]
  0x7c -> [
      idInit,
      Mr:yA ++ lsr,
      Mw:yA ++ aluRet
    ]
  0x8c -> [
      aidInit,
      Mr:yA ++ lsr,
      Mw:yA ++ aluRet
    ]
  -- NEG
  0x06 -> [
      OeA:neg,
      aluRetA
    ]
  0x36 -> [
      abInit,
      abMr ++ neg,
      abMw ++ aluRet
    ]
  0x46 -> [
      idInit,
      Mr:spA ++ neg,
      Mw:spA ++ aluRet
    ]
  0x56 -> [
      idInit,
      Mr:xA ++ neg,
      Mw:xA ++ aluRet
    ]
  0x66 -> [
      aidInit,
      Mr:xA ++ neg,
      Mw:xA ++ aluRet
    ]
  0x76 -> [
      idInit,
      Mr:yA ++ neg,
      Mw:yA ++ aluRet
    ]
  0x86 -> [
      aidInit,
      Mr:yA ++ neg,
      Mw:yA ++ aluRet
    ]
  -- NOP
  0x00 -> [nop]
  -- ORA
  0x9a -> [
      LdT:imInit,
      ora,
      aluRetA
    ]
  0xaa -> [
      abInit,
      LdT:abMr,
      ora,
      aluRetA
    ]
  0xba -> [
      idInit,
      LdT:Mr:spA,
      ora,
      aluRetA
    ]
  0xca -> [
      idInit,
      LdT:Mr:xA,
      ora,
      aluRetA
    ]
  0xda -> [
      idInit,
      LdT:Mr:yA,
      ora,
      aluRetA
    ]
  -- ORCC
  0x02 -> [
      LdT:imInit,
      LdR:OeCC:bwOr,
      ccBusI ++ aluRet
    ]
  -- PSH
  0x10 -> psh OeA
  0x11 -> psh OeX
  0x12 -> psh OeY
  0x13 -> psh OeCC
  -- PUL
  0x14 -> pul LdA
  0x15 -> pul LdX
  0x16 -> pul LdY
  0x17 -> pul LdCC
  -- ROL
  0x0d -> [
      OeA:rol,
      aluRetA
    ]
  0x3d -> [
      abInit,
      abMr ++ rol,
      abMw ++ aluRet
    ]
  0x4d -> [
      idInit,
      Mr:spA ++ rol,
      Mw:spA ++ aluRet
    ]
  0x5d -> [
      idInit,
      Mr:xA ++ rol,
      Mw:xA ++ aluRet
    ]
  0x6d -> [
      aidInit,
      Mr:xA ++ rol,
      Mw:xA ++ aluRet
    ]
  0x7d -> [
      idInit,
      Mr:yA ++ rol,
      Mw:yA ++ aluRet
    ]
  0x8d -> [
      aidInit,
      Mr:yA ++ rol,
      Mw:yA ++ aluRet
    ]
  -- ROR
  0x0e -> [
      OeA:ror,
      aluRetA
    ]
  0x3e -> [
      abInit,
      abMr ++ ror,
      abMw ++ aluRet
    ]
  0x4e -> [
      idInit,
      Mr:spA ++ ror,
      Mw:spA ++ aluRet
    ]
  0x5e -> [
      idInit,
      Mr:xA ++ ror,
      Mw:xA ++ aluRet
    ]
  0x6e -> [
      aidInit,
      Mr:xA ++ ror,
      Mw:xA ++ aluRet
    ]
  0x7e -> [
      idInit,
      Mr:yA ++ ror,
      Mw:yA ++ aluRet
    ]
  0x8e -> [
      aidInit,
      Mr:yA ++ ror,
      Mw:yA ++ aluRet
    ]
  -- RTS
  0x43 -> [Nf:LdPC:retPul]
  -- RTI
  0x44 -> [
      intPul ++ ccBusI,
      LdA:intPul,
      LdX:intPul,
      LdY:intPul,
      Nf:LdPC:intPul
    ]
  -- SBCA
  0x93 -> [
      LdT:imInit,
      sbca,
      aluRetA
    ]
  0xa3 -> [
      abInit,
      LdT:abMr,
      sbca,
      aluRetA
    ]
  0xb3 -> [
      idInit,
      LdT:Mr:spA,
      sbca,
      aluRetA
    ]
  0xc3 -> [
      idInit,
      LdT:Mr:xA,
      sbca,
      aluRetA
    ]
  0xd3 -> [
      idInit,
      LdT:Mr:yA,
      sbca,
      aluRetA
    ]
  -- ST
  0xe1 -> [
      abInit,
      OeA:stAb
    ]
  0xe2 -> [
      idInit,
      OeA:stNs
    ]
  0xe3 -> [
      idInit,
      OeA:stNx
    ]
  0xe4 -> [
      aidInit,
      OeA:stAx
    ]
  0xe5 -> [
      OeA:stNxNoRet,
      OeX:inc,
      LdX:aluRet
    ]
  0xe6 -> [
      OeA:stNxNoRet,
      OeX:dec,
      LdX:aluRet
    ]
  0xe7 -> [
      OeX:inc,
      LdX:aluEnd,
      OeA:stNx
    ]
  0xe8 -> [
      OeX:dec,
      LdX:aluRet,
      OeA:stNx
    ]
  0xe9 -> [
      idInit,
      OeA:stNy
    ]
  0xea -> [
      aidInit,
      OeA:stAy
    ]
  0xeb -> [
      OeA:stNyNoRet,
      OeY:inc,
      LdY:aluRet
    ]
  0xec -> [
      OeA:stNyNoRet,
      OeY:dec,
      LdY:aluRet
    ]
  0xed -> [
      OeY:inc,
      LdY:aluEnd,
      OeA:stNy
    ]
  0xee -> [
      OeY:dec,
      LdY:aluRet,
      OeA:stNy
    ]
  0x30 -> [
      abInit,
      OeX:stAb
    ]
  0x40 -> [
      idInit,
      OeX:stNs
    ]
  0x50 -> [
      idInit,
      OeX:stNx
    ]
  0x60 -> [
      aidInit,
      OeX:stAx
    ]
  0x70 -> [
      idInit,
      OeX:stNy
    ]
  0x80 -> [
      aidInit,
      OeX:stAy
    ]
  0x31 -> [
      abInit,
      OeY:stAb
    ]
  0x41 -> [
      idInit,
      OeY:stNs
    ]
  0x51 -> [
      idInit,
      OeY:stNx
    ]
  0x61 -> [
      aidInit,
      OeY:stAx
    ]
  0x71 -> [
      idInit,
      OeY:stNy
    ]
  0x81 -> [
      aidInit,
      OeY:stAy
    ]
  0x32 -> [
      abInit,
      OeSP:stAb
    ]
  0x42 -> [
      idInit,
      OeSP:stNs
    ]
  0x52 -> [
      idInit,
      OeSP:stNx
    ]
  0x62 -> [
      aidInit,
      OeSP:stAx
    ]
  0x72 -> [
      idInit,
      OeSP:stNy
    ]
  0x82 -> [
      aidInit,
      OeSP:stAy
    ]
  -- SUBA
  0x94 -> [
      LdT:imInit,
      suba,
      aluRetA
    ]
  0xa4 -> [
      abInit,
      LdT:abMr,
      suba,
      aluRetA
    ]
  0xb4 -> [
      idInit,
      LdT:Mr:spA,
      suba,
      aluRetA
    ]
  0xc4 -> [
      idInit,
      LdT:Mr:xA,
      suba,
      aluRetA
    ]
  0xd4 -> [
      idInit,
      LdT:Mr:yA,
      suba,
      aluRetA
    ]
  -- TFR
  0x18 -> tfr OeA LdCC
  0x19 -> tfr OeCC LdA
  0x1a -> tfr OeX LdY
  0x1b -> tfr OeY LdX
  0x1c -> tfr OeX LdSP
  0x1d -> tfr OeSP LdX
  0x1e -> tfr OeY LdSP
  0x1f -> tfr OeSP LdY
  -- TST
  0x09 -> [OeA:tstRet]
  0x39 -> [
      abInit,
      abMr ++ tstRet
    ]
  0x49 -> [
      idInit,
      Mr:spA ++ tstRet
    ]
  0x59 -> [
      idInit,
      Mr:xA ++ tstRet
    ]
  0x69 -> [
      aidInit,
      Mr:xA ++ tstRet
    ]
  0x79 -> [
      idInit,
      Mr:yA ++ tstRet
    ]
  0x89 -> [
      aidInit,
      Mr:yA ++ tstRet
    ]
  -- Software interrupt
  _ -> swInterrupt
