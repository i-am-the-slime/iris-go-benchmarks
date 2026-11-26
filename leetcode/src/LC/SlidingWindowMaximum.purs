-- | 239. Sliding Window Maximum — cut the numbers into blocks of the window's size; a window
-- | covers the end of one block and the start of the next, so its maximum is the larger of
-- | the running maximum from the right in the first and from the left in the second.
module LC.SlidingWindowMaximum (main, windowMaxima) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ windowMaxima 3 [ 1, 3, -1, -3, 5, 3, 6, 7 ], windowMaxima 1 [ 1 ] ])
  cases <- inputSize 30
  let maxima = Array.range 1 cases >>= \caseNumber -> windowMaxima (100 * caseNumber) (randomInts caseNumber 1000000 1000000)
  log (show (foldl checksumStep 0 maxima))

windowMaxima :: Int -> Array Int -> Array Int
windowMaxima windowSize numbers = Array.zipWith max fromTheRight (Array.drop (windowSize - 1) fromTheLeft)
  where
  blocks = blockStarts <#> \start -> Array.slice start (start + windowSize) numbers
  blockStarts = Array.range 0 ((Array.length numbers - 1) / windowSize) <#> (_ * windowSize)
  fromTheLeft = blocks >>= Array.scanl max bottom
  fromTheRight = blocks >>= Array.scanr max bottom
