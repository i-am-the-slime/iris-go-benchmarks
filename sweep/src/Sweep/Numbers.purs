-- | Int and Number arithmetic, conversions and bit twiddling.
module Sweep.Numbers (sections) where

import Prelude

import Data.Array as Array
import Data.Int (ceil, floor, quot, rem, round, toNumber)
import Data.Int.Bits (shl, xor, zshr, (.&.))
import Data.Number as Number
import Effect (Effect)
import Sweep.Data (digestInts, digestNumbers, randomInts, randomNumbers)
import Sweep.Harness (section)

sections :: Effect Unit
sections = do
  section "int.toNumber-floor" 100000 numbers (map \number -> floor (toNumber number * 1.37)) digestInts
  section "int.round-ceil" 100000 fractions (map \fraction -> round (fraction / 3.0) + ceil fraction) digestInts
  section "int.div-mod" 100000 signedNumbers (map \number -> number / 7 + number `mod` 7) digestInts
  section "int.quot-rem" 100000 signedNumbers (map \number -> quot number 7 + rem number 7) digestInts
  section "int.xorshift-iterate" 100000 identity (xorshiftTimes 1) identity
  section "int.popcount" 100000 numbers (map populationCount) digestInts
  section "int.gcd" 100000 twoNumberArrays (\(Pair left right) -> Array.zipWith gcd left right) digestInts
  section "int.collatz-steps" 10000 identity totalCollatzSteps identity
  section "int.fibonacci-mod" 100000 identity (fibonacciMod 0 1) identity
  section "number.sqrt" 100000 fractions (map Number.sqrt) digestNumbers
  section "number.arith" 100000 fractions (map \fraction -> fraction * 1.5 + fraction / 3.0 - 2.0) digestNumbers
  section "int.min-max-clamp" 100000 numbers (map (clamp 200 800)) digestInts
  where
  numbers count = randomInts 41 count 1000
  signedNumbers count = randomInts 42 count 2001 <#> (_ - 1000)
  fractions count = randomNumbers 43 count
  twoNumberArrays count = Pair (randomInts 44 count 100000 <#> (_ + 1)) (randomInts 45 count 100000 <#> (_ + 1))

data Pair = Pair (Array Int) (Array Int)

xorshiftTimes :: Int -> Int -> Int
xorshiftTimes state remaining
  | remaining <= 0 = state `zshr` 1
  | otherwise = xorshiftTimes (nextState state) (remaining - 1)
  where
  nextState x0 = do
    let x1 = low32Bits (x0 `xor` (x0 `shl` 13))
    let x2 = x1 `xor` (x1 `zshr` 17)
    low32Bits (x2 `xor` (x2 `shl` 5))
  low32Bits x = (x `shl` 32) `zshr` 32

populationCount :: Int -> Int
populationCount 0 = 0
populationCount number = (number .&. 1) + populationCount (number `zshr` 1)

totalCollatzSteps :: Int -> Int
totalCollatzSteps limit = Array.foldl (\total start -> total + stepsToOne 0 start) 0 (Array.range 1 limit)
  where
  stepsToOne steps 1 = steps
  stepsToOne steps number
    | number `mod` 2 == 0 = stepsToOne (steps + 1) (number / 2)
    | otherwise = stepsToOne (steps + 1) (3 * number + 1)

fibonacciMod :: Int -> Int -> Int -> Int
fibonacciMod current _ 0 = current
fibonacciMod current following remaining = fibonacciMod following ((current + following) `mod` 1000003) (remaining - 1)
