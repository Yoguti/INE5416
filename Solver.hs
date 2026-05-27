module Main where

-- Skyscraper puzzle solver

import Puzzle
import PuzzleData
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Bits (testBit, popCount)
import System.CPUTime (getCPUTime)
import Text.Printf (printf)
import Control.Monad (when)

-- Visibility checks

-- | Count visible buildings in a line.
-- A building is visible if it is taller than all previous ones.
countVisible :: [Int] -> Int
countVisible line = go line 0 0
  where
    -- go traverses the list tracking the highest building and visible count
    go [] _ count = count
    go (h:hs) maxHeight count
      | h > maxHeight = go hs h (count + 1) -- new visible building
      | otherwise     = go hs maxHeight count -- building hidden

-- | Check if a line satisfies its visibility constraint.
-- A value of 0 means no restriction.
checkLine :: [Int] -> Int -> Bool
checkLine line expected =
  expected == 0 || countVisible line == expected

-- | Extract a row and check left/right visibility.
checkRow :: Puzzle -> Int -> Bool
checkRow p y =
  let rowVector = grid p V.! y
      rowList = V.toList rowVector
      leftExpected = left p V.! y
      rightExpected = right p V.! y
  in checkLine rowList leftExpected && checkLine (reverse rowList) rightExpected

-- | Extract a column and check top/bottom visibility.
checkCol :: Puzzle -> Int -> Bool
checkCol p x =
  let colList = [getElement x y p | y <- [0 .. size p - 1]]
      topExpected = top p V.! x
      bottomExpected = bottom p V.! x
  in checkLine colList topExpected && checkLine (reverse colList) bottomExpected

-- Minimum Remaining Values heuristic

-- | Return all possible values for a cell from its bitmask.
getOptions :: Int -> Int -> [Int]
getOptions pSize maskVal = [ i | i <- [1..pSize], testBit maskVal (i - 1) ]

-- | Find the empty cell with the fewest remaining options.
findBestCell :: Puzzle -> Maybe (Int, Int, [Int])
findBestCell p =
  let s = size p
      coords = [(x, y) | y <- [0 .. s - 1], x <- [0 .. s - 1]]
      emptyCells = filter (\(x, y) -> isEmpty x y p) coords
  in if null emptyCells
     then Nothing
     else Just $ foldl1 bestCell (map getCellInfo emptyCells)
  where
    -- For each empty cell, return (x, y, options)
    getCellInfo (x, y) =
      let mVal = (mask p V.! y) V.! x
          opts = getOptions (size p) mVal
      in (x, y, opts)
    
    -- Choose the cell with fewer options
    bestCell cellA@(x1, y1, opts1) cellB@(x2, y2, opts2)
      | length opts1 < length opts2 = cellA
      | otherwise                   = cellB

-- Initialization and basic pruning

-- | Prepare the puzzle by applying initial values and removing impossible options.
initPuzzle :: Puzzle -> Puzzle
initPuzzle p =
  let s = size p
      cleanP = p { mask = V.replicate s (V.replicate s (2^s - 1))
                 , rowUsed = V.replicate s 0
                 , colUsed = V.replicate s 0
                 }
      
      -- Apply edge visibility bounds to remove impossible heights
      prunedP = foldl applyBounds cleanP [(x, y) | x <- [0..s-1], y <- [0..s-1]]
      
      applyBounds acc (x, y) =
        let leftE = left acc V.! y
            rightE = right acc V.! y
            topE = top acc V.! x
            bottomE = bottom acc V.! x
            
            acc1 = if leftE > 0 then foldl (\a h -> if h > s - leftE + 1 + x then removeOption x y h a else a) acc [1..s] else acc
            acc2 = if rightE > 0 then foldl (\a h -> if h > s - rightE + 1 + (s - 1 - x) then removeOption x y h a else a) acc1 [1..s] else acc1
            acc3 = if topE > 0 then foldl (\a h -> if h > s - topE + 1 + y then removeOption x y h a else a) acc2 [1..s] else acc2
            acc4 = if bottomE > 0 then foldl (\a h -> if h > s - bottomE + 1 + (s - 1 - y) then removeOption x y h a else a) acc3 [1..s] else acc3
        in acc4
        
      coords = [(x, y) | y <- [0 .. s - 1], x <- [0 .. s - 1]]
      nonEmpty = filter (\(x, y) -> getElement x y p /= 0) coords
      
  in foldl (\acc (x, y) -> placeValue x y (getElement x y p) acc) prunedP nonEmpty

-- Backtracking search

-- | Try to solve the puzzle recursively.
-- Returns (solution, iteration count).
solve :: Puzzle -> Int -> (Maybe Puzzle, Int)
solve p iters =
  case findBestCell p of
    Nothing -> (Just p, iters + 1)
    Just (x, y, options) -> tryOptions options (iters + 1)
      where
        tryOptions :: [Int] -> Int -> (Maybe Puzzle, Int)
        tryOptions [] currentIters = (Nothing, currentIters)
        tryOptions (opt:rest) currentIters =
          if isPossible x y opt p
          then
            let newP = placeValue x y opt p
                rowIsFull = not (0 `elem` V.toList (grid newP V.! y))
                colIsFull = not (0 `elem` [getElement x i newP | i <- [0 .. size newP - 1]])
                rowOk = not rowIsFull || checkRow newP y
                colOk = not colIsFull || checkCol newP x
            in
            if rowOk && colOk
            then
              let (result, nextIters) = solve newP currentIters
              in case result of
                   Just solvedP -> (Just solvedP, nextIters)
                   Nothing -> tryOptions rest nextIters
            else tryOptions rest currentIters
          else tryOptions rest currentIters

-- Main entry point

main :: IO ()
main = do
    putStrLn "\n=== WOLKENKRATZER SOLVER (SKYSCRAPER) ==="
    
    -- Select the puzzle to solve. Index 0 is the 8x8 example.
    let puzzleIndex = 0
    let initialPuzzle = initPuzzle (allPuzzles !! puzzleIndex)
    
    putStrLn $ "\n-> Solving Puzzle " ++ show puzzleIndex ++ " (Size: " ++ show (size initialPuzzle) ++ "x" ++ show (size initialPuzzle) ++ ")"
    putStrLn "\nInitial board (cleaned):"
    displayPuzzle initialPuzzle
    
    -- Record CPU time before solving
    start <- getCPUTime
    
    -- Start backtracking with iteration count 0
    let (result, totalIters) = solve initialPuzzle 0
    
    -- Record CPU time after solving
    end <- getCPUTime
    
    -- CPU time is in picoseconds; divide by 10^6 for milliseconds.
    let diff = fromIntegral (end - start) / (10^(6 :: Integer)) :: Double
    
    case result of
        Just solvedP -> do
            putStrLn "\n*** SOLUTION FOUND! ***\n"
            displayPuzzle solvedP
        Nothing -> putStrLn "\n*** NO VALID SOLUTION FOR THIS BOARD! ***\n"
        
    putStrLn "\n-> Processing metrics:"
    printf "Processing time: %0.2f ms\n" diff
    putStrLn $ "Iterations (search paths explored): " ++ show totalIters
    putStrLn "==================================================\n"
