-- | 295. Find Median from Data Stream — a max-heap for the lower half and a
-- | min-heap for the upper half, kept within one element of each other.
module LC.MedianStream (main, addNumber, twiceTheMedian, emptyStream, Stream) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord.Down (Down(..))
import Effect (Effect)
import Effect.Console (log)
import LC.Heap (Heap)
import LC.Heap as Heap
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  count <- inputSize 1000000
  let checksum = (foldl addAndRecord { stream: emptyStream, checksum: 0 } (randomInts 5 count 1000000)).checksum
  log (show checksum)
  where
  addAndRecord { stream, checksum } number = do
    let grown = addNumber number stream
    { stream: grown, checksum: checksumStep checksum (twiceTheMedian grown) }

type Stream = { lowerHalf :: Heap (Down Int), lowerSize :: Int, upperHalf :: Heap Int, upperSize :: Int }

emptyStream :: Stream
emptyStream = { lowerHalf: Heap.empty, lowerSize: 0, upperHalf: Heap.empty, upperSize: 0 }

-- | The number goes through the lower half to the upper one, and the upper
-- | half gives one back whenever it gets bigger than the lower half.
addNumber :: Int -> Stream -> Stream
addNumber number stream = rebalance (passUp (stream { lowerHalf = Heap.insert (Down number) stream.lowerHalf }))
  where
  passUp halves = case Heap.smallest halves.lowerHalf of
    Just (Down largestLow) -> halves
      { lowerHalf = Heap.withoutSmallest halves.lowerHalf
      , upperHalf = Heap.insert largestLow halves.upperHalf
      , upperSize = halves.upperSize + 1
      }
    Nothing -> halves
  rebalance halves = case Heap.smallest halves.upperHalf of
    Just smallestHigh | halves.upperSize > halves.lowerSize -> halves
      { upperHalf = Heap.withoutSmallest halves.upperHalf
      , upperSize = halves.upperSize - 1
      , lowerHalf = Heap.insert (Down smallestHigh) halves.lowerHalf
      , lowerSize = halves.lowerSize + 1
      }
    _ -> halves

-- | Twice the median keeps even-sized streams in whole numbers.
twiceTheMedian :: Stream -> Int
twiceTheMedian stream = case Heap.smallest stream.lowerHalf, Heap.smallest stream.upperHalf of
  Just (Down largestLow), _ | stream.lowerSize > stream.upperSize -> 2 * largestLow
  Just (Down largestLow), Just smallestHigh -> largestLow + smallestHigh
  _, _ -> 0
