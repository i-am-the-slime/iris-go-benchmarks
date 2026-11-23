-- | 72. Edit Distance — the DP table, one row of the source at a time.
module LC.EditDistance (main, editDistance) where

import Prelude

import Data.Array as Array
import Data.Char (fromCharCode)
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  cases <- inputSize 30
  let distances = Array.range 1 cases <#> \caseNumber -> editDistance (randomWord caseNumber) (randomWord (caseNumber + 1000))
  log (show (foldl checksumStep 0 distances))

editDistance :: String -> String -> Int
editDistance source target = fromMaybe 0 (Array.last (foldl (nextRow targetLetters) firstRow (toCharArray source)))
  where
  targetLetters = toCharArray target
  firstRow = Array.range 0 (Array.length targetLetters)

-- | Each cell is the cheapest of deleting, replacing or keeping, and inserting.
-- | Inserting depends on the cell to the left, so it is a running minimum.
nextRow :: Array Char -> Array Int -> Char -> Array Int
nextRow targetLetters previous letter =
  Array.scanl (\left cheapest -> min (left + 1) cheapest) firstCell (Array.zipWith min deleting replacing)
    # Array.cons firstCell
  where
  firstCell = fromMaybe 0 (Array.head previous) + 1
  deleting = Array.drop 1 previous <#> (_ + 1)
  replacing = Array.zipWith (\diagonal targetLetter -> diagonal + costOf targetLetter) previous targetLetters
  costOf targetLetter = if targetLetter == letter then 0 else 1

-- | 2 500 letters from a four-letter alphabet.
randomWord :: Int -> String
randomWord seed = fromCharArray (randomInts seed 2500 4 <#> \offset -> fromMaybe 'a' (fromCharCode (97 + offset)))
