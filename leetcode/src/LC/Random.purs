-- | Deterministic test data: an xorshift32 stream that the Go programs
-- | reproduce bit for bit.
module LC.Random
  ( randomInts
  , checksumStep
  ) where

import Prelude

import Data.Array as Array
import Data.Int.Bits (shl, xor, zshr)

-- | `count` numbers in `[0, bound)`, all drawn from the stream that starts at `seed`.
randomInts :: Int -> Int -> Int -> Array Int
randomInts seed count bound =
  Array.scanl (\state _ -> nextState state) seed (Array.replicate count unit) <#> belowBound
  where
  belowBound state = (state `zshr` 1) `mod` bound

nextState :: Int -> Int
nextState x0 = do
  let x1 = x0 `xor` (x0 `shl` 13)
  let x2 = x1 `xor` (x1 `zshr` 17)
  x2 `xor` (x2 `shl` 5)

-- | Folds one more number into a running checksum without leaving 32 bits.
checksumStep :: Int -> Int -> Int
checksumStep checksum value = (checksum * 31 + value `mod` 1000003) `mod` 1000003
