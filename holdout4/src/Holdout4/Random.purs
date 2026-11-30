-- | A tiny deterministic random stream (xorshift32) shared by the holdout4 programs, so that
-- | every program and its Go twin see exactly the same numbers.
module Holdout4.Random
  ( randomInts
  , randomRows
  , nextSeed
  , belowFromSeed
  , checksum
  , checksumStep
  , checksumString
  ) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Int.Bits (shl, xor, zshr)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (toCharArray)
import Data.Tuple.Nested ((/\))
import Data.Unfoldable (unfoldr)

-- | `count` numbers in [0, bound) from the stream that starts at `seed`.
randomInts :: Int -> Int -> Int -> Array Int
randomInts seed count bound = unfoldr step (count /\ seed)
  where
  step (remaining /\ state)
    | remaining <= 0 = Nothing
    | otherwise = do
        let next = nextSeed state
        Just (belowFromSeed bound next /\ ((remaining - 1) /\ next))

-- | `count` rows of `width` numbers each, all in [0, bound).
randomRows :: Int -> Int -> Int -> Int -> Array (Array Int)
randomRows seed count width bound = Array.range 0 (count - 1) <#> row
  where
  numbers = randomInts seed (count * width) bound
  row index = Array.slice (index * width) ((index + 1) * width) numbers

nextSeed :: Int -> Int
nextSeed x = do
  let a = low32Bits (x `xor` (x `shl` 13))
  let b = a `xor` (a `zshr` 17)
  low32Bits (b `xor` (b `shl` 5))
  where
  -- Keeps the state in `[0, 2^32)` so the stream wraps at 32 bits wherever Int is wider.
  low32Bits v = (v `shl` 32) `zshr` 32

belowFromSeed :: Int -> Int -> Int
belowFromSeed bound seed = (seed `zshr` 1) `mod` bound

checksum :: Array Int -> Int
checksum = foldl checksumStep 0

checksumStep :: Int -> Int -> Int
checksumStep total value = (total * 31 + value `mod` 1000003) `mod` 1000003

checksumString :: String -> Int
checksumString text = foldl (\total char -> checksumStep total (toCharCode char)) 0 (toCharArray text)
