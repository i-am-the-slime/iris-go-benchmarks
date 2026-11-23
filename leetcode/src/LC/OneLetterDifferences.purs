-- | 1638. Count Substrings That Differ by One Character — walk every diagonal
-- | of the s × t table and count, at each position, the substrings ending
-- | there with exactly one mismatch.
module LC.OneLetterDifferences (main, countOneLetterDifferences) where

import Prelude

import Data.Array as Array
import Data.Char (fromCharCode)
import Data.Foldable (foldl, sum)
import Data.Maybe (fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ countOneLetterDifferences "aba" "baba", countOneLetterDifferences "ab" "bb" ])
  cases <- inputSize 20
  let counts = Array.range 1 cases <#> \caseNumber -> countOneLetterDifferences (randomWord caseNumber) (randomWord (caseNumber + 1000))
  log (show (foldl checksumStep 0 counts))

countOneLetterDifferences :: String -> String -> Int
countOneLetterDifferences s t = sum (startsInS <#> \start -> countAlong (Array.zipWith (==) (Array.drop start sLetters) tLetters))
  + sum (startsInT <#> \start -> countAlong (Array.zipWith (==) sLetters (Array.drop start tLetters)))
  where
  sLetters = toCharArray s
  tLetters = toCharArray t
  startsInS = Array.range 0 (Array.length sLetters - 1)
  startsInT = Array.range 1 (Array.length tLetters - 1)

type Diagonal = { matchesSinceMismatch :: Int, startsBeforeMismatch :: Int, total :: Int }

-- | After a mismatch, a substring ending here may start anywhere in the run
-- | of matches before that mismatch, or on the mismatch itself.
countAlong :: Array Boolean -> Int
countAlong matches = (foldl step { matchesSinceMismatch: 0, startsBeforeMismatch: 0, total: 0 } matches).total
  where
  step diagonal same
    | same = diagonal { matchesSinceMismatch = diagonal.matchesSinceMismatch + 1, total = diagonal.total + diagonal.startsBeforeMismatch }
    | otherwise = do
        let starts = diagonal.matchesSinceMismatch + 1
        { matchesSinceMismatch: 0, startsBeforeMismatch: starts, total: diagonal.total + starts }

-- | 2 000 letters from a three-letter alphabet.
randomWord :: Int -> String
randomWord seed = fromCharArray (randomInts seed 2000 3 <#> \offset -> fromMaybe 'a' (fromCharCode (97 + offset)))
