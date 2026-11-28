-- | A sudoku solver over many generated puzzles: backtracking that always fills in the square
-- | with the fewest candidates first, and keeps going after the first solution to tell whether
-- | the puzzle has only one.
module Holdout.Sudoku (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (draw, drawMany)

main :: Effect Unit
main = do
  puzzleCount <- inputSize 2000
  let searches = Array.range 1 puzzleCount <#> \puzzleNumber -> solve (randomPuzzle puzzleNumber)
  log ("puzzles " <> show puzzleCount <> ", with one solution " <> show (Array.length (Array.filter (\search -> search.solutions == 1) searches)) <> ", guesses " <> show (sum (searches <#> _.guesses)))
  log ("checksum " <> show (foldl solutionChecksum 0 searches))
  where
  solutionChecksum checksum search = foldl (\sum digit -> (sum * 10 + digit) `mod` 1000003) checksum (fromMaybe [] search.first)

-- | 81 digits row by row, 0 for an empty square.
type Grid = Array Int

-- | Solutions found, up to two, the first of them, and how many digits were tried.
type Search = { solutions :: Int, first :: Maybe Grid, guesses :: Int }

solve :: Grid -> Search
solve puzzle = search puzzle { solutions: 0, first: Nothing, guesses: 0 }
  where
  search grid found
    | found.solutions >= 2 = found
    | otherwise = case mostConstrained grid of
        Nothing -> found { solutions = found.solutions + 1, first = Just (fromMaybe grid found.first) }
        Just { square, candidates } -> foldl (tryDigit grid square) found candidates

  tryDigit grid square found digit
    | found.solutions >= 2 = found
    | otherwise = search (fromMaybe grid (Array.updateAt square digit grid)) found { guesses = found.guesses + 1 }

-- | The empty square with the fewest digits left for it, the first such square on a tie.
mostConstrained :: Grid -> Maybe { square :: Int, candidates :: Array Int }
mostConstrained grid = foldl fewer Nothing (Array.filter isEmpty (Array.range 0 80))
  where
  isEmpty square = digitAt grid square == 0
  fewer best square = do
    let candidates = candidatesFor grid square
    case best of
      Just known | Array.length known.candidates <= Array.length candidates -> best
      _ -> Just { square, candidates }

candidatesFor :: Grid -> Int -> Array Int
candidatesFor grid square = Array.difference (Array.range 1 9) (fromMaybe [] (Array.index peers square) <#> digitAt grid)

digitAt :: Grid -> Int -> Int
digitAt grid square = fromMaybe 0 (Array.index grid square)

-- | Every square's row, column and box.
peers :: Array (Array Int)
peers = Array.range 0 80 <#> \square -> do
  let row = square / 9
  let column = square `mod` 9
  let boxCorner = (row / 3) * 27 + (column / 3) * 3
  (Array.range 0 8 <#> \i -> row * 9 + i)
    <> (Array.range 0 8 <#> \i -> i * 9 + column)
    <> (Array.range 0 8 <#> \i -> boxCorner + (i / 3) * 9 + i `mod` 3)

------------------------------------------------------------------------------------------------
-- Random puzzles

-- | A solved grid from the usual pattern, its digits relabelled and its rows and columns shuffled
-- | within their bands and stacks, with about six squares in ten emptied.
randomPuzzle :: Int -> Grid
randomPuzzle seed = Array.zipWith (\square blank -> if blank < 62 then 0 else solvedAt square) (Array.range 0 80) blanks.value
  where
  digitKeys = drawMany 9 (draw 1000000) seed
  rowKeys = drawMany 9 (draw 1000000) digitKeys.seed
  columnKeys = drawMany 9 (draw 1000000) rowKeys.seed
  blanks = drawMany 81 (draw 100) columnKeys.seed

  digits = Array.sortWith (\digit -> keyAt digitKeys.value (digit - 1) /\ digit) (Array.range 1 9)
  rows = withinThrees rowKeys.value
  columns = withinThrees columnKeys.value
  withinThrees keys = Array.sortWith (\line -> line / 3 /\ keyAt keys line /\ line) (Array.range 0 8)

  solvedAt square = do
    let row = fromMaybe 0 (Array.index rows (square / 9))
    let column = fromMaybe 0 (Array.index columns (square `mod` 9))
    fromMaybe 0 (Array.index digits ((row * 3 + row / 3 + column) `mod` 9))

  keyAt keys index = fromMaybe 0 (Array.index keys index)
