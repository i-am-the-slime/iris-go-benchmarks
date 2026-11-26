-- | 300. Longest Increasing Subsequence — patience sorting: keep the smallest tail of an
-- | increasing run of every length, and binary-search where each number goes.
module LC.LongestIncreasingSubsequence (main, longestIncreasing) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (foldl, for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ longestIncreasing [ 10, 9, 2, 5, 3, 7, 101, 18 ], longestIncreasing [ 0, 1, 0, 3, 2, 3 ], longestIncreasing [ 7, 7, 7, 7 ] ])
  cases <- inputSize 10
  let lengths = Array.range 1 cases <#> \caseNumber -> longestIncreasing (randomInts caseNumber 2000000 1000000000)
  log (show (foldl checksumStep 0 lengths))

longestIncreasing :: Array Int -> Int
longestIncreasing numbers = ST.run do
  tails <- STArray.new
  for_ numbers \number -> do
    runs <- STArray.length tails
    position <- firstTailNotBelow number 0 runs tails
    if position == runs then void (STArray.push number tails)
    else void (STArray.poke position number tails)
  STArray.length tails

-- | The first position in `[low, high)` whose tail is at least `number`, or `high`.
firstTailNotBelow :: forall h. Int -> Int -> Int -> STArray h Int -> ST h Int
firstTailNotBelow number low high tails
  | low >= high = pure low
  | otherwise = do
      let middle = (low + high) / 2
      tail <- STArray.peek middle tails
      case tail of
        Just smaller | smaller < number -> firstTailNotBelow number (middle + 1) high tails
        _ -> firstTailNotBelow number low middle tails
