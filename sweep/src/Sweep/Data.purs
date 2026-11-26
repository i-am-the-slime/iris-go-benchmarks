-- | Deterministic inputs that the Go mirror reproduces bit for bit, and
-- | digests that fold any result into one Int outside the timed region.
module Sweep.Data
  ( randomInts
  , randomNumbers
  , randomWords
  , randomText
  , checksumStep
  , digestInts
  , digestNumbers
  , digestString
  , digestStrings
  , digestPairs
  , digestIntMap
  , digestStringMap
  , digestIntSet
  , digestStringSet
  , digestObject
  , digestBool
  , digestMaybeInt
  , digestNumber
  ) where

import Prelude

import Data.Array as Array
import Data.Char (fromCharCode)
import Data.Enum (fromEnum)
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Int (floor)
import Data.Int.Bits (shl, xor, zshr)
import Data.Map (Map)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.String as String
import Data.String.CodeUnits (fromCharArray)
import Data.Int (toNumber)
import Data.Number as Number
import Data.Tuple.Nested (type (/\), (/\))
import Foreign.Object (Object)
import Foreign.Object as Object

-- | `count` numbers in `[0, bound)`, all drawn from the xorshift32 stream that starts at `seed`.
randomInts :: Int -> Int -> Int -> Array Int
randomInts seed count bound =
  Array.scanl (\state _ -> nextState state) seed (Array.replicate count unit) <#> belowBound
  where
  belowBound state = (state `zshr` 1) `mod` bound

-- | One xorshift32 step on a state kept in `[0, 2^32)`, so that it wraps at 32 bits wherever Int
-- | is wider.
nextState :: Int -> Int
nextState x0 = do
  let x1 = low32Bits (x0 `xor` (x0 `shl` 13))
  let x2 = x1 `xor` (x1 `zshr` 17)
  low32Bits (x2 `xor` (x2 `shl` 5))
  where
  low32Bits x = (x `shl` 32) `zshr` 32

-- | `count` fractional numbers in `[0, 14286)`.
randomNumbers :: Int -> Int -> Array Number
randomNumbers seed count = randomInts seed count 100000 <#> \drawn -> toNumber drawn / 7.0

-- | `count` words of one to eight letters from `a` to `p`.
randomWords :: Int -> Int -> Array String
randomWords seed count = Array.range 0 (count - 1) <#> wordAt
  where
  draws = randomInts seed (count * 9) 16
  drawAt position = fromMaybe 0 (Array.index draws position)
  wordAt word = do
    let start = word * 9
    let letters = 1 + drawAt start `mod` 8
    fromCharArray (Array.range 1 letters <#> \offset -> letterFor (drawAt (start + offset)))
  letterFor offset = fromMaybe '?' (fromCharCode (97 + offset))

-- | `count` random words separated by single spaces.
randomText :: Int -> Int -> String
randomText seed count = String.joinWith " " (randomWords seed count)

-- | Folds one more number into a running checksum without leaving 32 bits.
checksumStep :: Int -> Int -> Int
checksumStep checksum value = (checksum * 31 + value `mod` 1000003) `mod` 1000003

digestInts :: Array Int -> Int
digestInts = foldl checksumStep 0

digestNumber :: Number -> Int
digestNumber number = floor (number - 1000003.0 * Number.floor (number / 1000003.0))

digestNumbers :: Array Number -> Int
digestNumbers = foldl (\checksum number -> checksumStep checksum (digestNumber number)) 0

digestString :: String -> Int
digestString text = foldl checksumStep (String.length text) (fromEnum <$> String.toCodePointArray text)

digestStrings :: Array String -> Int
digestStrings = foldl (\checksum text -> checksumStep checksum (digestString text)) 0

digestPairs :: Array (Int /\ Int) -> Int
digestPairs = foldl (\checksum (key /\ value) -> checksumStep (checksumStep checksum key) value) 0

digestIntMap :: Map Int Int -> Int
digestIntMap = foldlWithIndex (\key checksum value -> checksumStep (checksumStep checksum key) value) 0

digestStringMap :: Map String Int -> Int
digestStringMap = foldlWithIndex (\key checksum value -> checksumStep (checksumStep checksum (digestString key)) value) 0

digestIntSet :: Set Int -> Int
digestIntSet = foldl checksumStep 0

digestStringSet :: Set String -> Int
digestStringSet = foldl (\checksum text -> checksumStep checksum (digestString text)) 0

digestObject :: Object Int -> Int
digestObject object = foldl (\checksum (key /\ value) -> checksumStep (checksumStep checksum (digestString key)) value) 0 sortedEntries
  where
  sortedEntries :: Array (String /\ Int)
  sortedEntries = Object.toAscUnfoldable object

digestBool :: Boolean -> Int
digestBool true = 1
digestBool false = 0

digestMaybeInt :: Maybe Int -> Int
digestMaybeInt (Just value) = value
digestMaybeInt Nothing = -1
