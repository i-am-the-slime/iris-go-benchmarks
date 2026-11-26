-- | 692. Top K Frequent Words — tally the words, then sort the tallies by count, most first,
-- | and alphabetically among equal counts.
module LC.TopKFrequentWords (main, topKFrequent) where

import Prelude

import Data.Array as Array
import Data.Char (fromCharCode, toCharCode)
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)
import Data.Ord.Down (Down(..))
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as Object
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ topKFrequent 2 [ "i", "love", "leetcode", "i", "love", "coding" ], topKFrequent 4 [ "the", "day", "is", "sunny", "the", "the", "the", "sunny", "is", "is" ] ])
  cases <- inputSize 10
  let topWords = Array.range 1 cases >>= \caseNumber -> topKFrequent 1000 (randomWords caseNumber)
  log (show (foldl checksumStep 0 (topWords <#> wordCode)))
  where
  wordCode word = foldl (\code letter -> code * 31 + toCharCode letter) 0 (toCharArray word)

topKFrequent :: Int -> Array String -> Array String
topKFrequent k words = Array.take k (Array.sortBy mostFrequentFirst tallies) <#> _.word
  where
  tallies = Object.toArrayWithKey { word: _, count: _ } (Object.fromFoldableWith (+) (words <#> \word -> word /\ 1))
  mostFrequentFirst = comparing (Down <<< _.count) <> comparing _.word

-- | 1 000 000 three-letter words from a vocabulary of 2 000, the early ones much more common.
randomWords :: Int -> Array String
randomWords seed = Array.zipWith (\a b -> wordNumbered (a * b / 2000)) (randomInts seed 1000000 2000) (randomInts (seed + 1000) 1000000 2000)
  where
  wordNumbered number = fromCharArray ([ number / 676, (number / 26) `mod` 26, number `mod` 26 ] <#> letter)
  letter offset = fromMaybe 'a' (fromCharCode (97 + offset))
