-- | 1869. Longer Contiguous Segments of Ones than Zeros — one pass that
-- | remembers the longest run of each digit.
module LC.LongerSegments (main, onesRunLonger) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ onesRunLonger "1101", onesRunLonger "111000", onesRunLonger "110100010" ])
  cases <- inputSize 2000
  let answers = Array.range 1 cases <#> \caseNumber -> if onesRunLonger (randomBits caseNumber) then 1 else 0
  log (show (foldl checksumStep 0 answers))

type Runs = { digit :: Char, length :: Int, longestOnes :: Int, longestZeros :: Int }

onesRunLonger :: String -> Boolean
onesRunLonger bits = runs.longestOnes > runs.longestZeros
  where
  runs = foldl extend { digit: ' ', length: 0, longestOnes: 0, longestZeros: 0 } (toCharArray bits)

-- | The digit either continues the current run or starts a new one.
extend :: Runs -> Char -> Runs
extend runs digit = do
  let grown = runs { digit = digit, length = if digit == runs.digit then runs.length + 1 else 1 }
  if digit == '1' then grown { longestOnes = max runs.longestOnes grown.length }
  else grown { longestZeros = max runs.longestZeros grown.length }

-- | 50 000 digits; each string leans a little differently towards ones.
randomBits :: Int -> String
randomBits seed = fromCharArray (randomInts seed 50000 100 <#> \draw -> if draw < 40 + seed `mod` 21 then '1' else '0')
