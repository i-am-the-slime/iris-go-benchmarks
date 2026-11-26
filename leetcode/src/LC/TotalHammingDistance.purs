-- | 477. Total Hamming Distance — bit by bit: every pair with one number having the bit set
-- | and the other not differs there once.
module LC.TotalHammingDistance (main, differingPairsPerBit) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Int.Bits (shr, (.&.))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ sum (differingPairsPerBit [ 4, 14, 2 ]), sum (differingPairsPerBit [ 4, 14, 4 ]) ])
  cases <- inputSize 300
  let pairCounts = Array.range 1 cases >>= \caseNumber -> differingPairsPerBit (randomInts caseNumber 46000 1073741824)
  log (show (foldl checksumStep 0 pairCounts))

-- | For each of the thirty bits, how many pairs of numbers differ in it; their sum is the
-- | total Hamming distance.
differingPairsPerBit :: Array Int -> Array Int
differingPairsPerBit numbers = Array.range 0 29 <#> \bit -> do
  let withBitSet = countWhere (hasBit bit) numbers
  withBitSet * (Array.length numbers - withBitSet)
  where
  hasBit bit number = (number `shr` bit) .&. 1 == 1
  countWhere isCounted = foldl (\count number -> if isCounted number then count + 1 else count) 0
