module PuzzleData where

-- ===========================================
-- Gustavo Rodrigues Alves D'Angelo - 23102761
-- Klaus Schneider - 23203332
-- ===========================================

import Puzzle
import Data.Vector (Vector)
import qualified Data.Vector as V

allPuzzles :: [Puzzle]
allPuzzles = [puzzle1, puzzle2, puzzle3, puzzle4, puzzle5, puzzle6, puzzle7]

-- 8x8
puzzle1 :: Puzzle
puzzle1 = Puzzle
  { grid = V.fromList
      [ V.fromList [0,0,0,0,0,0,0,0]
      , V.fromList [0,0,0,0,0,0,0,0]
      , V.fromList [0,0,0,0,4,0,0,0]
      , V.fromList [0,0,0,0,0,0,0,0]
      , V.fromList [0,0,0,0,0,0,0,0]
      , V.fromList [0,0,0,0,0,0,0,0]
      , V.fromList [0,0,0,0,0,0,0,0]
      , V.fromList [0,0,0,0,0,0,0,0]
      ]
  , mask = V.replicate 8 (V.replicate 8 (2^8 - 1))
  , top     = V.fromList [0,0,4,5,4,2,0,0]
  , bottom  = V.fromList [4,5,0,4,3,0,0,4]
  , left    = V.fromList [5,0,2,3,4,0,6,5]
  , right   = V.fromList [0,5,5,0,3,5,0,3]
  , rowUsed = V.replicate 8 0
  , colUsed = V.replicate 8 0
  , size = 8
  }

-- 5x5 (Otto Janko)
puzzle2 :: Puzzle
puzzle2 = Puzzle
  { grid    = V.replicate 5 (V.replicate 5 0)
  , mask    = V.replicate 5 (V.replicate 5 (2^5 - 1))
  , top     = V.fromList [1,4,3,4,2]
  , bottom  = V.fromList [0,0,2,0,0]
  , left    = V.fromList [1,0,0,0,0]
  , right   = V.fromList [2,1,0,2,0]
  , rowUsed = V.replicate 5 0
  , colUsed = V.replicate 5 0
  , size = 5
  }

-- 6x6 (Otto Janko - 757617)
puzzle3 :: Puzzle
puzzle3 = Puzzle
  { grid    = V.replicate 6 (V.replicate 6 0)
  , mask    = V.replicate 6 (V.replicate 6 (2^6 - 1))
  , top     = V.fromList [4,3,5,2,1,5]
  , bottom  = V.fromList [2,2,1,2,2,1]
  , left    = V.fromList [4,3,2,1,2,5]
  , right   = V.fromList [1,2,3,3,2,1]
  , rowUsed = V.replicate 6 0
  , colUsed = V.replicate 6 0
  , size = 6
  }

-- 6x6 (Otto Janko - 800908)
puzzle4 :: Puzzle
puzzle4 = Puzzle
  { grid    = V.replicate 6 (V.replicate 6 0)
  , mask    = V.replicate 6 (V.replicate 6 (2^6 - 1))
  , top     = V.fromList [2,3,1,2,3,2]
  , bottom  = V.fromList [2,1,3,3,2,2]
  , left    = V.fromList [2,3,3,1,3,2]
  , right   = V.fromList [4,1,3,5,2,4]
  , rowUsed = V.replicate 6 0
  , colUsed = V.replicate 6 0
  , size = 6
  }

-- 7x7 (Mikhail Khotiner)
puzzle5 :: Puzzle
puzzle5 = Puzzle
  { grid    = V.replicate 7 (V.replicate 7 0)
  , mask    = V.replicate 7 (V.replicate 7 (2^7 - 1))
  , top     = V.fromList [2,1,5,2,3,3,2]
  , bottom  = V.fromList [4,5,3,4,2,1,3]
  , left    = V.fromList [2,5,1,4,2,5,6]
  , right   = V.fromList [3,1,4,4,4,2,2]
  , rowUsed = V.replicate 7 0
  , colUsed = V.replicate 7 0
  , size = 7
  }

-- 4x4 (Otto Janko - 867233)
puzzle6 :: Puzzle
puzzle6 = Puzzle
  { grid    = V.replicate 4 (V.replicate 4 0)
  , mask    = V.replicate 4 (V.replicate 4 (2^4 - 1))
  , top     = V.fromList [0,0,0,1]
  , bottom  = V.fromList [0,0,3,0]
  , left    = V.fromList [0,0,0,2]
  , right   = V.fromList [0,0,3,0]
  , rowUsed = V.replicate 4 0
  , colUsed = V.replicate 4 0
  , size = 4
  }

-- 5x5 (Otto Janko - 353397)
puzzle7 :: Puzzle
puzzle7 = Puzzle
  { grid    = V.replicate 5 (V.replicate 5 0)
  , mask    = V.replicate 5 (V.replicate 5 (2^5 - 1))
  , top     = V.fromList [2,0,0,0,0]
  , bottom  = V.fromList [0,0,4,0,2]
  , left    = V.fromList [2,0,0,3,3]
  , right   = V.fromList [4,0,4,0,0]
  , rowUsed = V.replicate 5 0
  , colUsed = V.replicate 5 0
  , size = 5
  }