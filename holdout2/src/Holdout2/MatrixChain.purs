-- | The cheapest order to multiply a chain of matrices of random sizes, by dynamic programming
-- | over ever longer runs of the chain, and the parenthesisation that achieves it.
module Holdout2.MatrixChain (main) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl, minimumBy)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.String.CodeUnits (toCharArray)
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  matrixCount <- inputSize 900
  let small = solve (dimensionsFor 12)
  let large = solve (dimensionsFor matrixCount)
  log ("12 matrices: cost " <> show small.cost <> ", " <> small.order)
  log (show matrixCount <> " matrices: cost " <> show large.cost <> ", nesting " <> show (nesting large.order) <> ", order checksum " <> show (orderChecksum large.order))
  where
  dimensionsFor count = randomInts 5 (count + 1) 60 <#> (_ + 5)
  orderChecksum order = foldl checksumStep 0 (toCharArray order <#> toCharCode)

-- | The best way to multiply one run of the chain: what it costs, and where it splits last.
type Choice = { cost :: Int, split :: Int }

type Solution = { cost :: Int, order :: String }

solve :: Array Int -> Solution
solve dimensions = { cost: (choiceFor 0 (matrixCount - 1)).cost, order: parenthesise 0 (matrixCount - 1) }
  where
  matrixCount = Array.length dimensions - 1

  -- Row `length - 1` holds the choices for every run of that many matrices, by where it starts.
  table = foldl addRow [ Array.replicate matrixCount { cost: 0, split: 0 } ] (Array.range 2 matrixCount)
  addRow rows length = Array.snoc rows (Array.range 0 (matrixCount - length) <#> bestChoice rows length)

  bestChoice :: Array (Array Choice) -> Int -> Int -> Choice
  bestChoice rows length first = do
    let last = first + length - 1
    let candidates = Array.range first (last - 1) <#> \split ->
          { cost: costIn rows first split + costIn rows (split + 1) last + dimension first * dimension (split + 1) * dimension (last + 1)
          , split
          }
    fromMaybe { cost: 0, split: first } (minimumBy (comparing _.cost) candidates)

  costIn rows first last = (choiceIn rows first last).cost
  choiceIn rows first last = fromMaybe { cost: 0, split: first } (Array.index rows (last - first) >>= flip Array.index first)
  choiceFor = choiceIn table
  dimension index = fromMaybe 0 (Array.index dimensions index)

  parenthesise first last
    | first == last = "M" <> show first
    | otherwise = do
        let split = (choiceFor first last).split
        "(" <> parenthesise first split <> " " <> parenthesise (split + 1) last <> ")"

-- | How deep the parentheses go.
nesting :: String -> Int
nesting order = (foldl step { depth: 0, deepest: 0 } (toCharArray order)).deepest
  where
  step state = case _ of
    '(' -> { depth: state.depth + 1, deepest: max state.deepest (state.depth + 1) }
    ')' -> state { depth = state.depth - 1 }
    _ -> state
