-- | Conway's Game of Life on a board that wraps around at the edges, run for many generations
-- | from a random soup.
module Holdout.GameOfLife (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  generations <- inputSize 300
  let final = foldl (\board _ -> nextGeneration board) soup (Array.replicate generations unit)
  log ("final population " <> show (population final))
  log ("checksum " <> show (foldl checksumStep 0 (livingCells final)))
  where
  soup = randomSoup 256 256

type Board = { width :: Int, height :: Int, cells :: Array Boolean }

nextGeneration :: Board -> Board
nextGeneration board = board { cells = Array.mapWithIndex nextState board.cells }
  where
  nextState index alive = do
    let neighbours = livingNeighbours board (index `mod` board.width) (index / board.width)
    neighbours == 3 || (alive && neighbours == 2)

livingNeighbours :: Board -> Int -> Int -> Int
livingNeighbours board x y = Array.length (Array.filter isAliveAt neighbourOffsets)
  where
  isAliveAt (dx /\ dy) = isAlive board (x + dx) (y + dy)

neighbourOffsets :: Array (Int /\ Int)
neighbourOffsets = [ -1 /\ -1, 0 /\ -1, 1 /\ -1, -1 /\ 0, 1 /\ 0, -1 /\ 1, 0 /\ 1, 1 /\ 1 ]

-- | Whether the cell at x, y lives, counting past one edge as coming back in at the other.
isAlive :: Board -> Int -> Int -> Boolean
isAlive board x y = fromMaybe false (Array.index board.cells (wrappedY * board.width + wrappedX))
  where
  wrappedX = x `mod` board.width
  wrappedY = y `mod` board.height

population :: Board -> Int
population board = Array.length (Array.filter identity board.cells)

livingCells :: Board -> Array Int
livingCells board = Array.catMaybes (Array.mapWithIndex (\index alive -> if alive then Just index else Nothing) board.cells)

-- | About a third of the cells alive.
randomSoup :: Int -> Int -> Board
randomSoup width height = { width, height, cells: randomInts 1 (width * height) 100 <#> (_ < 35) }
