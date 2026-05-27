# Skyscraper Solver

A Haskell solver for the Skyscraper puzzle.

## Requirements

Install GHC and the `vector` library on Ubuntu:

```bash
sudo apt update
sudo apt install -y ghc libghc-vector-dev
```

## Run

From the project root, compile and run:

```bash
ghc -O2 Solver.hs -o solver_app
./solver_app
```

## Change Puzzle

The solver uses the puzzle at `allPuzzles !! 0` by default.
Edit `Solver.hs` and change `let puzzleIndex = 0` in `main` to another index.

Available puzzles are defined in `PuzzleData.hs`.
