# Advent of Code 2026

[Advent of Code 2026](https://adventofcode.com/2026) solutions in Haskell. Each part is a standalone program under `src/<day>/` that reads from standard input.

## Run a part

From the project root:

```sh
./run-part 1 1 < src/1/input.txt
```

Cabal builds each puzzle as a native executable with GHC `-O2`. `run-part` prints elapsed execution time to stderr, excluding the build. `run-part` regenerates the executable entries in `aoc2026.cabal` from the puzzle files before building. To update them without compiling, run `./run-part --configure`.
