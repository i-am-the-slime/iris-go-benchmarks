-- | 49. Group Anagrams — words that sort to the same letters share a bucket.
module LC.GroupAnagrams (main, groupAnagrams) where

import Prelude

import Data.Array as Array
import Data.Char (fromCharCode)
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Foreign.Object as Object
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  wordCount <- inputSize 400000
  let groupSizes = Array.sort (Array.length <$> groupAnagrams (randomWords wordCount))
  log (show (foldl checksumStep (Array.length groupSizes) groupSizes))

groupAnagrams :: Array String -> Array (Array String)
groupAnagrams words = Object.values (Object.fromFoldableWith (<>) (words <#> \word -> sortedLetters word /\ [ word ]))
  where
  sortedLetters word = fromCharArray (Array.sort (toCharArray word))

-- | Words of four to eight lowercase letters.
randomWords :: Int -> Array String
randomWords count = Array.zipWith wordAt (Array.range 0 (count - 1)) (randomInts 7 count 5)
  where
  letters = randomInts 11 (count * 8) 26 <#> \offset -> fromMaybe 'a' (fromCharCode (97 + offset))
  wordAt position extraLength = fromCharArray (Array.slice (position * 8) (position * 8 + 4 + extraLength) letters)
