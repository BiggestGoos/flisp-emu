module Output (runFlisp) where

import System.IO (hFlush, stdout)
import Data.List (stripPrefix, isPrefixOf)
import Numeric (showHex)

import Flisp.Access
import Flisp.Access.Introspection qualified as Intro
import Flisp.Access.Manipulation  qualified as Manip

import Flisp (Flisp)
import Flisp qualified as Flisp

import Flisp.Data.Status
import Flisp.Data.Bit
import Flisp.Data.Byte

import Flisp.Data.Memory (Memory, Address)
import Flisp.Data.Memory qualified as Mem

import Utils

evalNStatus :: Num a => Status a -> a
evalNStatus (Level x) = x
evalNStatus _         = 0

data NumberMode = Dec | Bin | Hex deriving (Eq)

data OutputState = OutputState {
  flisp :: Flisp,
  numberMode :: NumberMode,
  showSignals :: Bool,
  breakpoint :: Maybe Byte,
  run :: Maybe Int, -- If Nothing, then don't run, if 0 run full speed, if n, run at n Hz (TODO last part)
  inputs :: (Byte, Byte)
}

testBreakpoint :: OutputState -> (Bool, OutputState)
testBreakpoint state@(OutputState {
  flisp,
  numberMode,
  showSignals,
  breakpoint,
  inputs
}) =
  if
    let
      bp = case breakpoint of
        Nothing -> 0 -- Can't happen
        (Just bp') -> bp'
      fetch = 3
      counter = evalNStatus $ Intro.counter flisp
      reg_pc = evalNStatus $ Intro.register PC flisp
    in
      breakpoint /= Nothing && reg_pc == bp && counter == fetch
  then (True, OutputState {
    flisp,
    numberMode,
    showSignals,
    breakpoint,
    run = Nothing,
    inputs
  })
  else (False, state)

showBit :: Bit -> String
showBit bit =
  let
    c = if bit == 1
        then "X"
        else " "
  in
    "[" ++ c ++ "]"

showByte :: Byte -> NumberMode -> String
showByte byte Dec =
  let
    dec' = show (fromEnum byte)
    missing = 3 - (length dec')
    dec = (replicate missing '0') ++ dec'
  in
    dec
showByte byte Bin = show byte
showByte byte Hex =
  let
    hex' = showHex (fromEnum byte) ""
    hex = if length hex' == 1
          then "0" ++ hex'
          else hex'
  in
    "0x" ++ hex

showRegister :: Byte -> String -> NumberMode -> String
showRegister byte label numbermode = label ++ ": " ++ (showByte byte numbermode)

showMemory :: Memory -> Byte -> Byte -> NumberMode -> String
showMemory memory pc sp numbermode =
  let
    pc_index = fromEnum pc
    sp_index = fromEnum sp
    mem = foldr (\a acc -> (evalNStatus $ Mem.read memory a 1):acc) [] [0..255 :: Address]
    indexed = zip [0..255] mem
    per_row = 8
  in
    foldl' (\ acc (index, byte) ->
      let
        spacing =
          if index == pc_index && index == sp_index
          then ('{', '}')
          else
            if index == pc_index
            then ('[', ']')
            else
              if index == sp_index
              then ('(', ')')
              else (' ', ' ')
        new_line =
          if index `mod` per_row /= 0
          then ""
          else "\n (" ++ (showByte (toEnum index) Hex) ++ ") "
      in
        acc ++ new_line ++ [fst spacing] ++ (showByte byte numbermode) ++ [snd spacing]
    ) "" indexed

showDatapath :: Flisp -> NumberMode -> String
showDatapath f {-(Flisp.Datapath {
  reg_a,
  reg_t,
  reg_x,
  reg_y,
  reg_pc,
  reg_sp,
  reg_ta,
  reg_r,
  reg_cc,
  reg_i,
  memory
})-} numbermode =
  let
    readReg r = evalNStatus $ Intro.register r f
    reg_a  = readReg A
    reg_t  = readReg T
    reg_x  = readReg X
    reg_y  = readReg Y
    reg_pc = readReg PC
    reg_sp = readReg SP
    reg_ta = readReg TA
    reg_r  = readReg R
    reg_cc = readReg CC
    reg_i  = readReg I

    memory = case Intro.memory f of
      (Level x) -> x
      _         -> Mem.flash []

    registers_top = [(reg_a, "Reg A"), (reg_t, "Reg  T"), (reg_x, "Reg  X"), (reg_y, "Reg  Y"), (reg_ta, "Reg TA")]
    registers_bot = [(reg_r, "Reg R"), (reg_cc, "Reg CC"), (reg_sp, "Reg SP"), (reg_pc, "Reg PC"), (reg_i, "Reg  I")]
    top_string = (foldl' (\ acc (byte, label) -> acc ++ " --- " ++ (showRegister byte label numbermode)) "" registers_top) ++ " ---"
    bot_string = (foldl' (\ acc (byte, label) -> acc ++ " --- " ++ (showRegister byte label numbermode)) "" registers_bot) ++ " ---"
  in
    top_string ++ "\n" ++ bot_string ++ "\n\n" ++ (showMemory memory reg_pc reg_sp numbermode)

showCounter :: Flisp -> String
showCounter f = "Counter: Q" ++ (show $ Intro.counter f)

showSignals' :: Flisp -> String
showSignals' f = case Intro.controlSignals f of
  (Level x) -> show x
  _         -> "No control signals!"

showInputs :: (Byte, Byte) -> NumberMode -> String
showInputs (inputFB, inputFC) nrMode = "Inputs\nFB: " ++ (showByte inputFB nrMode) ++ "\nFC: " ++ (showByte inputFC nrMode) ++ "\n"

instance Show OutputState where
  show (OutputState {
    flisp,
    numberMode,
    showSignals,
    breakpoint,
    inputs
  }) =
    let
      signals =
        if showSignals
        then (showSignals' flisp) ++ "\n"
        else ""
      bp = (case breakpoint of
        Nothing -> ""
        (Just bp') -> "Breakpoint: " ++ (showByte bp' Hex)) ++ "\n"
    in
       signals ++ bp ++ (showInputs inputs numberMode) ++ "\n" ++ (showCounter flisp) ++ "\n" ++ (showDatapath flisp numberMode)

parseData :: Maybe String -> Maybe (Int, Int)
parseData (Just (adr2:adr1:'$':data2:data1:[])) =
  let
    adr = twoHexToInt adr2 adr1
    input = twoHexToInt data2 data1
  in
    Just (adr, input)
parseData (Just (adr2:adr1:'%':bits')) =
  let
    adr = twoHexToInt adr2 adr1
    input = read $ "0b" ++ bits'
  in
    Just (adr, input)
parseData (Just (_:_:[])) = Nothing
parseData (Just (adr2:adr1:digits')) =
  let
    adr = twoHexToInt adr2 adr1
    realDigits = ['0'..'9']
    digits = map (\ x -> if not $ x `elem` realDigits then error $ [x] ++ " is not a valid digit for decimal numbers!" else x) digits'
    input = read digits
  in
    Just (adr, input)
parseData _ = Nothing

setMemory :: Maybe String -> Flisp -> Flisp
setMemory Nothing flisp = flisp
setMemory inputData flisp =
  let
    parsedData = parseData inputData
    (adr, input) = case parsedData of
      Just data' -> data'
      Nothing -> (0, 0)
  in
    if parsedData == Nothing
    then flisp
    else Manip.atAddress flisp (toEnum adr) (pure $ toEnum input)

parseInput :: String -> OutputState -> OutputState
parseInput input (OutputState {
  flisp,
  numberMode,
  showSignals,
  breakpoint,
  inputs = (inputFB, inputFC)
}) = OutputState {
  flisp =
    let
      value
        | null input = Flisp.clock flisp (pure inputFB, pure inputFC)
        | input == "r" = Flisp.reset flisp
        | input == "irq" = Flisp.requestInterrupt flisp
        | "mw" `isPrefixOf` input = setMemory (stripPrefix "mw" input) flisp
        | otherwise        = flisp
    in
      value,
  numberMode =
    let
      value
        | input == "d" = Dec
        | input == "b" = Bin
        | input == "h" = Hex
        | otherwise        = numberMode
    in
      value,
  showSignals =
    if input == "s"
    then not showSignals
    else showSignals,
  breakpoint =
    if "bp" `isPrefixOf` input
    then
      let
        bp = case input of
          'b':'p':adr1:adr0:[] -> Just $ toEnum $ twoHexToInt adr1 adr0
          _ -> Nothing
      in
        bp
    else breakpoint,
  run =
    if "run" `isPrefixOf` input
    then Just 0
    else Nothing,
  inputs =
    let
      parsedData =
        if "in" `isPrefixOf` input
        then parseData $ stripPrefix "in" input
        else Nothing
      (adr, newInput) = case parsedData of
        Just data' -> data'
        Nothing -> (0, 0)
    in (
      if adr == 0xfb
      then toEnum newInput
      else inputFB,
      if adr == 0xfc
      then toEnum newInput
      else inputFC
    )
}

runFlisp :: Flisp -> IO ()
runFlisp flisp = do
  let state = OutputState {
    flisp = flisp,
    numberMode = Hex,
    showSignals = False,
    breakpoint = Nothing,
    run = Nothing,
    inputs = (0, 0)
  }
  loop state

prompt :: IO String
prompt = do
  putStr "\n>>> "
  hFlush stdout
  input <- getLine
  putStrLn "\n"
  return input

loop :: OutputState -> IO ()
loop state@(OutputState {
  flisp,
  numberMode,
  showSignals,
  breakpoint,
  inputs = inputs@(inputFB, inputFC)
}) = do
  print state

  let (bp_hit, bp_state@(OutputState {
    run
  })) = testBreakpoint state

  if bp_hit
  then
    let
      bp_byte = case breakpoint of
        Nothing -> 0 -- Can't happen
        (Just bp) -> bp
    in
       putStrLn $ "Breakpoint hit at: " ++ (showByte bp_byte Hex)
  else return ()

  if run == Nothing
  then do
    input <- prompt

    let newState = parseInput input bp_state

    if input /= "q"
    then loop newState
    else return ()
  else loop (OutputState {
    flisp = Flisp.clock flisp (pure inputFB, pure inputFC),
    numberMode,
    showSignals,
    breakpoint,
    run,
    inputs
  })
