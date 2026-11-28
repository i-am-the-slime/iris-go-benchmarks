-- | Deterministic test data: an xorshift32 stream that the Go programs
-- | reproduce bit for bit.
module Holdout2.Random
  ( randomInts
  , checksumStep
  , Drawn
  , draw
  , drawMany
  ) where

import Prelude

import Data.Array as Array
import Data.Traversable (mapAccumL)
import Data.Int.Bits (shl, xor, zshr)

-- | `count` numbers in `[0, bound)`, all drawn from the stream that starts at `seed`.
randomInts :: Int -> Int -> Int -> Array Int
randomInts seed count bound =
  Array.scanl (\state _ -> nextState state) seed (Array.replicate count unit) <#> belowBound bound

-- | Something drawn from the stream, and the seed to keep drawing from.
type Drawn a = { value :: a, seed :: Int }

-- | One number in `[0, bound)`, for generators that carry the stream along themselves.
draw :: Int -> Int -> Drawn Int
draw bound seed = do
  let next = nextState seed
  { value: belowBound bound next, seed: next }

-- | `count` things drawn one after the other by `generate`.
drawMany :: forall a. Int -> (Int -> Drawn a) -> Int -> Drawn (Array a)
drawMany count generate seed = do
  let drawn = mapAccumL drawOneMore seed (Array.replicate count unit)
  { value: drawn.value, seed: drawn.accum }
  where
  drawOneMore current _ = do
    let next = generate current
    { accum: next.seed, value: next.value }

belowBound :: Int -> Int -> Int
belowBound bound state = (state `zshr` 1) `mod` bound

-- | One xorshift32 step on a state kept in `[0, 2^32)`, so that it wraps at 32 bits wherever Int
-- | is wider.
nextState :: Int -> Int
nextState x0 = do
  let x1 = low32Bits (x0 `xor` (x0 `shl` 13))
  let x2 = x1 `xor` (x1 `zshr` 17)
  low32Bits (x2 `xor` (x2 `shl` 5))
  where
  low32Bits x = (x `shl` 32) `zshr` 32

-- | Folds one more number into a running checksum without leaving 32 bits.
checksumStep :: Int -> Int -> Int
checksumStep checksum value = (checksum * 31 + value `mod` 1000003) `mod` 1000003
