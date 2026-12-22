# Advent of Code in Haskell

> In which Neill learns Haskell via Advent of Code.

## Setup

To build the project: `stack build`

To run a given solution for a year/day/part:

```shell
stack exec aoc2015 1 a
```

To interactively experiment with a specific day:

```ghci
:l AOC2015.Day01 Load Core

Core.runSol "((()(())" day01a

-- Or, using the official input:

cd <- Load.challengeData_ 2015 1 1
Core.runSol (Data.Either.fromRight "" $ Load._cdInput cd) day01a
```

To interactively run tests for a specific day:

```ghci
:l AOC2015.Day01 Load Core

cd <- Load.challengeData_ 2015 1 1
Core.testSol (Load._cdTests cd) day01a
```

### Advent of Code API

For the Advent of Code API to work, a session key needs to be stored in `/aoc-conf.yaml`.

Use the following format for the file:

```yaml
session: YOUR_KEY_HERE
email: name@example.com
repo: github.com/name/advent-of-code
```

## Inspiration

Although the solutions to the puzzles themselves are all purely my own, the scaffolding for
interacting with the AoC API and organizing solutions is heavily inspired by Justin Le's
[advent-of-code](https://github.com/mstksg/advent-of-code) repository. I am grateful for their
generous sharing of their Haskell knowledge!

## Notes & Learnings

### Evaluate & Force

| Function   | Signature   | Purpose                                        |
| ---------- | ----------- | ---------------------------------------------- |
| `force`    | `a -> a`    | When this value is read, read it fully.        |
| `evaluate` | `a -> IO a` | Read this value and put any errors into an IO. |

On its own, `evaluate` will just read to weak-head normal form. For the string (character array)
contents of files, WHNF is just the first cons operator. Invalid values are missed.

On its own, `force` won't actually read (evaluate) its argument. It just says that the argument will
be fully, deeply evaluated _whenever it is requested_.

### Template Haskell

To view and debug splice output outside the terminal on a per-file basis:

1. Add the following GHC options to the top of the file:

   ```haskell
   {-# OPTIONS_GHC -ddump-splices #-}
   {-# OPTIONS_GHC -ddump-to-file #-}
   ```

2. Trigger a build. If using `stack ghci`, the dump file will appear alongside the source. If using
   `stack build`, continue to the next step.

3. Locate the `.dump-splices` file deep within the `.stack-work` directory. For example, the dump
   for the `Sandbox.Splices` module appears in `.stack-work/dist/{{env
info}}/build/advent-haskell/advent-haskell-tmp/src/Sandbox/Splices.dump-splices`
