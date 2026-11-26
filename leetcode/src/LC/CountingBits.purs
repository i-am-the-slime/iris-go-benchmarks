-- | 338. Counting Bits — a number has the bits of its half, plus its lowest bit.
module LC.CountingBits (main, countBits) where

import Prelude

import Control.Monad.ST (ST)
import Data.Array as Array
import Data.Array.Indexed (Index, toInt)
import Data.Array.ST.Indexed (Fixed, index, indices, read, withArray, write)
import Data.Foldable (foldl, for_, sum)
import Data.Int.Bits (shr, (.&.))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep)

main :: Effect Unit
main = do
  cases <- inputSize 20
  let bitTotals = Array.range 1 cases <#> \caseNumber -> sum (countBits (1000000 + caseNumber))
  log (show (foldl checksumStep 0 bitTotals))

countBits :: Int -> Array Int
countBits n = withArray fillFromHalves (Array.replicate (n + 1) 0)
  where
  fillFromHalves :: forall s h. Fixed s h Int -> ST h Unit
  fillFromHalves counts = for_ (indices counts) \number -> do
    for_ (index (toInt number `shr` 1) counts) \half -> do
      bitsOfHalf <- read half counts
      write number (bitsOfHalf + lowestBit number) counts
  lowestBit :: forall s. Index s -> Int
  lowestBit number = toInt number .&. 1
