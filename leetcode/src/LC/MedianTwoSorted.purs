-- | 4. Median of Two Sorted Arrays — binary search for the cut through the
-- | shorter run that splits both runs into a lower and an upper half.
module LC.MedianTwoSorted (main, twiceTheMedian, Run(..)) where

import Prelude

import Data.Array as Array
import Data.Array.Indexed (at, index, withIndexed)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  queryCount <- inputSize 2000000
  let firstSorted = sortedNumbers 31
  let secondSorted = sortedNumbers 32
  let runsFrom firstStart secondStart = twiceTheMedian (Run { values: firstSorted, start: firstStart, size: 1 + firstStart `mod` 99991 }) (Run { values: secondSorted, start: secondStart, size: secondStart `mod` 77777 })
  let medians = Array.zipWith runsFrom (randomInts 21 queryCount 900000) (randomInts 22 queryCount 900000)
  log (show (foldl checksumStep 0 medians))

-- | `size` consecutive values of a sorted array, starting at `start`.
newtype Run = Run { values :: Array Int, start :: Int, size :: Int }

-- | Twice the median keeps even totals in whole numbers.
twiceTheMedian :: Run -> Run -> Int
twiceTheMedian first second
  | sizeOf first > sizeOf second = twiceTheMedian second first
  | otherwise = searchCut first second 0 (sizeOf first)

-- | Taking `cut` values from the shorter run and the rest of the lower half
-- | from the longer one is right once neither lower side beats the other's upper side.
searchCut :: Run -> Run -> Int -> Int -> Int
searchCut shorter longer low high = case sidesOfCut cut shorter longer of
  sides
    | sides.shorterLow > sides.longerHigh -> searchCut shorter longer low (cut - 1)
    | sides.longerLow > sides.shorterHigh -> searchCut shorter longer (cut + 1) high
    | totalSize `mod` 2 == 1 -> 2 * max sides.shorterLow sides.longerLow
    | otherwise -> max sides.shorterLow sides.longerLow + min sides.shorterHigh sides.longerHigh
  where
  cut = (low + high) / 2
  totalSize = sizeOf shorter + sizeOf longer

type Sides = { shorterLow :: Int, shorterHigh :: Int, longerLow :: Int, longerHigh :: Int }

-- | The values on either side of the cut in both runs; past the ends count as minus or plus infinity.
sidesOfCut :: Int -> Run -> Run -> Sides
sidesOfCut cut shorter longer =
  { shorterLow: fromMaybe bottom (valueAt (cut - 1) shorter)
  , shorterHigh: fromMaybe top (valueAt cut shorter)
  , longerLow: fromMaybe bottom (valueAt (rest - 1) longer)
  , longerHigh: fromMaybe top (valueAt rest longer)
  }
  where
  rest = (sizeOf shorter + sizeOf longer + 1) / 2 - cut

sizeOf :: Run -> Int
sizeOf (Run { size }) = size

valueAt :: Int -> Run -> Maybe Int
valueAt position (Run { values, start, size })
  | position < 0 || position >= size = Nothing
  | otherwise = withIndexed values \sorted -> (\i -> at i sorted) <$> index (start + position) sorted

-- | A million ascending numbers with random gaps.
sortedNumbers :: Int -> Array Int
sortedNumbers seed = Array.scanl (+) 0 (randomInts seed 1000000 1000)
