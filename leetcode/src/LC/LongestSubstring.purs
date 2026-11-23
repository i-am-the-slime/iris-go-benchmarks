-- | 3. Longest Substring Without Repeating Characters — a sliding window that
-- | jumps past the last time it saw the incoming letter.
module LC.LongestSubstring (main, longestUniqueStretch) where

import Prelude

import Data.Array as Array
import Data.Char (fromCharCode)
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  cases <- inputSize 100
  let stretches = Array.range 1 cases <#> \caseNumber -> longestUniqueStretch (randomText caseNumber)
  log (show (foldl checksumStep 0 stretches))

type Window = { start :: Int, longest :: Int, lastSeen :: Map Char Int }

longestUniqueStretch :: String -> Int
longestUniqueStretch text = (foldlWithIndex slide { start: 0, longest: 0, lastSeen: Map.empty } (toCharArray text)).longest
  where
  slide :: Int -> Window -> Char -> Window
  slide position window letter = do
    let start = startAfterRepeatOf letter window
    { start, longest: max window.longest (position - start + 1), lastSeen: Map.insert letter position window.lastSeen }

-- | The window must begin after the previous copy of the letter, if that copy is inside it.
startAfterRepeatOf :: Char -> Window -> Int
startAfterRepeatOf letter window = case Map.lookup letter window.lastSeen of
  Just seen | seen >= window.start -> seen + 1
  _ -> window.start

-- | 200 000 characters drawn from 64 printable ones.
randomText :: Int -> String
randomText seed = fromCharArray (randomInts seed 200000 64 <#> \offset -> fromMaybe '?' (fromCharCode (48 + offset)))
