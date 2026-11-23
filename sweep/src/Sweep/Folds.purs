-- | Numeric folds and maps: the shapes Iris may turn into SIMD kernels.
module Sweep.Folds (sections) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl, maximum, minimum, product, sum)
import Data.Monoid.Additive (Additive(..))
import Data.Newtype (un)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Sweep.Data (digestBool, digestInts, digestMaybeInt, digestNumber, digestNumbers, randomInts, randomNumbers)
import Sweep.Harness (section)

sections :: Effect Unit
sections = do
  section "simd.sum-int" 100000 numbers sum identity
  section "simd.foldl-plus" 100000 numbers (foldl (+) 0) identity
  section "simd.foldMap-additive" 100000 numbers (un Additive <<< foldMap Additive) identity
  section "simd.product-int" 100000 smallFactors product identity
  section "simd.maximum-int" 100000 numbers maximum digestMaybeInt
  section "simd.minimum-int" 100000 numbers minimum digestMaybeInt
  section "simd.foldl-max" 100000 numbers (foldl max 0) identity
  section "simd.count-filter" 100000 numbers (Array.length <<< Array.filter (_ > 500)) identity
  section "simd.count-equal" 100000 numbers (Array.length <<< Array.filter (_ == 7)) identity
  section "simd.all" 100000 numbers (Array.all (_ < 1000)) digestBool
  section "simd.any" 100000 numbers (Array.any (_ > 999)) digestBool
  section "simd.map-sum" 100000 numbers (sum <<< map (_ * 2)) identity
  section "simd.filter-sum" 100000 numbers (sum <<< Array.filter (\number -> number `mod` 2 == 0)) identity
  section "simd.dot-int" 100000 smallPairs (\(left /\ right) -> sum (Array.zipWith (*) left right)) identity
  section "simd.map-int" 100000 numbers (map (_ * 3)) digestInts
  section "simd.map-add-arrays" 100000 smallPairs (\(left /\ right) -> Array.zipWith (+) left right) digestInts
  section "simd.sum-number" 100000 fractions sum digestNumber
  section "simd.dot-number" 100000 fractionPairs (\(left /\ right) -> sum (Array.zipWith (*) left right)) digestNumber
  section "simd.maximum-number" 100000 fractions maximum (digestNumbers <<< Array.fromFoldable)
  section "simd.sum-squares-number" 100000 fractions (sum <<< map \fraction -> fraction * fraction) digestNumber
  section "simd.map-number" 100000 fractions (map (_ * 2.5)) digestNumbers
  where
  numbers count = randomInts 51 count 1000
  smallFactors count = randomInts 52 count 3 <#> (_ + 1)
  smallPairs count = randomInts 53 count 40 /\ randomInts 54 count 40
  fractions count = randomNumbers 55 count
  fractionPairs count = randomNumbers 56 count /\ randomNumbers 57 count
