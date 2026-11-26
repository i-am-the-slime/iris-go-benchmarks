-- | 56. Merge Intervals — sort by start, then grow each merged interval while the next one
-- | starts before it ends.
module LC.MergeIntervals (main, mergeIntervals, Interval) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show ([ mergeIntervals (intervals [ 1 /\ 3, 2 /\ 6, 8 /\ 10, 15 /\ 18 ]), mergeIntervals (intervals [ 1 /\ 4, 4 /\ 5 ]) ] <#> map pairs))
  cases <- inputSize 10
  let merged = Array.range 1 cases <#> \caseNumber -> mergeIntervals (randomIntervals caseNumber)
  log (show (foldl checksumStep 0 (merged <#> summary)))
  where
  pairs { start, end } = [ start, end ]
  intervals = map \(start /\ end) -> { start, end }
  summary merged = Array.length merged + foldl (\total { start, end } -> (total + end - start) `mod` 1000003) 0 merged

type Interval = { start :: Int, end :: Int }

mergeIntervals :: Array Interval -> Array Interval
mergeIntervals intervals = unfoldr mergedFrom 0
  where
  byStart = Array.sortWith _.start intervals
  mergedFrom position = Array.index byStart position <#> \first -> growFrom first (position + 1)

  growFrom :: Interval -> Int -> Interval /\ Int
  growFrom merged position = case Array.index byStart position of
    Just next | next.start <= merged.end -> growFrom merged { end = max merged.end next.end } (position + 1)
    _ -> merged /\ position

-- | 1 000 000 intervals of up to 200 starting anywhere in the first hundred million.
randomIntervals :: Int -> Array Interval
randomIntervals seed = Array.zipWith interval (randomInts seed 1000000 100000000) (randomInts (seed + 1000) 1000000 200)
  where
  interval start length = { start, end: start + length }
