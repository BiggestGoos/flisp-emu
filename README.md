# flisp-emu - Library for emulating the FLIS processor, a simple 8-bit processor with a "FLexible Instruction Set"

flisp-emu is written as a Haskell library and can be used to create FLISP emulators.

flisp-emu attempts to be as accurate as possible and tries to follow the specification in [FLISP handbok](https://www.gbgmv.se/dl/pdf/FlisProcessorHandbok-A4.pdf). The emulation runs as a fairly simple state-machine, and emulates at the clock-cycle level. 

All 250 defined instructions are implemented, each one as a sequence of control signals. Among other things, the emulator handles IO at the defined addresses and supports both hardware- and software interrupts.

# Building and running

flisp-emu is designed to be a library that other programs could use to create proper emulators, but there is an example program for flisp-emu under `./app`.

## Set up environment:

Make sure that `cabal` and `ghc` are installed, with at least version `9.10.3` for `ghc`.

### If using nix:

```
# simply open the devshell provided in the repo
nix develop
```

## Compiling and running example program

Using `cabal`, this process is very simple.

```
# ./examples is a directory containing several example assembly programs
cabal run flisp-emu ./examples/<example-name>/<example-name>.s19
```

### The example program

When the example program starts, it will simply show the start state of the FLISP.

All memory content as well as the contents of each register is shown by default, and for a given state, the control signals can also be shown via a command listed below.

Then, to step through the emulation, you need to write commands as a string of symbols into the prompt and press enter.

| Command     | Action                                                                 |
| :---------- | :--------------------------------------------------------------------- |
| [empty]     | Cycle clock once                                                       |
| r           | Reset state                                                            |
| q           | Quit                                                                   |
| irq         | Request hardware interrupt                                             |
| d           | Show as decimal                                                        |
| b           | Show as binary                                                         |
| h           | Show as hexadecimal                                                    |
| s           | Show control signals                                                   |
| bpAA        | Set breakpoint at the hexadecimal address AA                           |
| run         | Run the FLISP without user input, until a breakpoint is hit            | 
| inAA[value] | Set the input value for the IO address AA (either FB or FC) to [value] |
| mwAA[value] | Write the [value] to the given memory address                          |

Where [value] can either be written `decimal`, `$hexadecimal`, or `%binary`. (E.g. `mw10255`, `mw20$64`, `mwff%10110011`)

# Using the library

Note: The interface is very unstable at the moment and is surely subject to breaking changes.

The `flash` function (`[Int] -> Flisp`) is used to create, or "flash", the initial state of the FLISP. Each `Int` is interpreted as a byte and so only the first 8 bits are used.

```Haskell
myFlispData :: [Int]
myFlispData = [...]

myFlisp :: Flisp
myFlisp = flash myFlispData
```

Then, to run the emulation, there are four main functions: `clock`, `clock'`, `reset`, and `interruptRequest`. Each one takes a `Flisp` and returns a *new* `Flisp` (`clock'` takes an additional `(Byte, Byte)` input).

```Haskell
myClockedFlisp, myClockedAndInputtedFlisp, myResetFlisp, myInterruptedFlisp :: Flisp

-- Runs one clock cycle, with two zero-bytes as input
myClockedFlisp = clock myFlisp -- == clock' (0, 0) myFlisp

-- Clock with input to the IO ports FB and FC
myClockedAndInputtedFlisp = clock' (<in FB>, <in FC>) myFlisp

-- Resets the Flisp according to spec, the memory is the same but the internal counter is reset
myResetFlisp = reset myFlisp

-- Request a hardware interrupt
myInterruptedFlisp = interruptRequest myFlisp
```

The library doesn't yet have a proper interface for reading the state of a `Flisp`. Adding one is part of the refactor described below.

# Refactor

A refactor is in progress on the `refactor` branch.

# References

This is an unofficial project, not affiliated with or endorsed by Chalmers or GMV.

See [GMV's website](https://www.gbgmv.se/studies.html) for official material related to FLISP.
