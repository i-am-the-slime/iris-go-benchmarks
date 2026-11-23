-- | Data.String in its code-point and code-unit flavours.
module Sweep.Strings (sections) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (Pattern(..), Replacement(..))
import Data.String as String
import Data.String.CodePoints (codePointFromChar)
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Sweep.Data (digestInts, digestString, digestStrings, randomInts, randomNumbers, randomText, randomWords)
import Sweep.Harness (section)

sections :: Effect Unit
sections = do
  section "string.length-codepoints" 100000 words (foldl (\total word -> total + String.length word) 0) identity
  section "string.length-codeunits" 100000 words (foldl (\total word -> total + CodeUnits.length word) 0) identity
  section "string.length-nonascii" 100000 nonAsciiWords (foldl (\total word -> total + String.length word) 0) identity
  section "string.charAt-scan" 10000 text (countLetterA <<< \whole -> Array.range 0 (CodeUnits.length whole - 1) <#> \position -> CodeUnits.charAt position whole) identity
  section "string.codePointAt-scan" 1000 text countCodePointAByIndex identity
  section "string.toCharArray-roundtrip" 100000 text (CodeUnits.fromCharArray <<< CodeUnits.toCharArray) digestString
  section "string.toCodePointArray-roundtrip" 100000 text (String.fromCodePointArray <<< String.toCodePointArray) digestString
  section "string.split" 100000 text (String.split (Pattern " ")) digestStrings
  section "string.joinWith" 100000 words (String.joinWith " ") digestString
  section "string.replace-first" 100000 words (map (String.replace (Pattern "a") (Replacement "A"))) digestStrings
  section "string.replaceAll" 100000 text (String.replaceAll (Pattern "ab") (Replacement "X")) digestString
  section "string.indexOf-all" 100000 text (countOccurrencesFrom 0 0) identity
  section "string.indexOf-words" 100000 words (Array.length <<< Array.filter (isJust <<< String.indexOf (Pattern "ab"))) identity
  section "string.contains" 100000 words (Array.length <<< Array.filter (String.contains (Pattern "ab"))) identity
  section "string.toUpper" 100000 text String.toUpper digestString
  section "string.toLower" 100000 (String.toUpper <<< text) String.toLower digestString
  section "string.trim" 100000 paddedWords (map String.trim) digestStrings
  section "string.take-drop-codeunits" 100000 words (map \word -> CodeUnits.take 2 word <> CodeUnits.drop 3 word) digestStrings
  section "string.take-drop-codepoints" 100000 words (map \word -> String.take 2 word <> String.drop 3 word) digestStrings
  section "string.concat-loop" 2000 words (foldl (<>) "") digestString
  section "string.append-build" 100000 words (map \word -> "<" <> word <> ">") digestStrings
  section "string.show-int" 100000 numbers (map show) digestStrings
  section "string.show-number" 100000 (randomNumbers 34) (map show) digestStrings
  section "string.parse-int" 100000 numberText (map (fromMaybe 0 <<< Int.fromString) <<< String.split (Pattern ",")) digestInts
  section "string.uncons-codepoints" 2000 text (countByUncons 0) identity
  section "string.uncons-codeunits" 2000 text (countByCodeUnitUncons 0) identity
  section "string.slice-scan" 100000 text countAbSlices identity
  section "string.equality" 100000 words countEqualNeighbours identity
  section "string.stripPrefix" 100000 words (Array.length <<< Array.mapMaybe (String.stripPrefix (Pattern "a"))) identity
  section "string.compare-sorted" 100000 words countAscendingNeighbours identity
  where
  words count = randomWords 31 count
  text count = randomText 32 count
  nonAsciiWords count = map (String.replaceAll (Pattern "p") (Replacement "é")) (words count)
  paddedWords count = words count <#> \word -> "  " <> word <> " "
  numbers count = randomInts 33 count 100000
  numberText count = String.joinWith "," (map show (numbers count))

countLetterA :: Array (Maybe Char) -> Int
countLetterA = Array.length <<< Array.filter (_ == Just 'a')

countCodePointAByIndex :: String -> Int
countCodePointAByIndex whole = Array.length (Array.filter isLetterA (Array.range 0 (String.length whole - 1)))
  where
  isLetterA position = String.codePointAt position whole == Just (codePointFromChar 'a')

countOccurrencesFrom :: Int -> Int -> String -> Int
countOccurrencesFrom found start whole = case CodeUnits.indexOf' (Pattern "ab") start whole of
  Just at -> countOccurrencesFrom (found + 1) (at + 2) whole
  Nothing -> found

countByUncons :: Int -> String -> Int
countByUncons found remaining = case String.uncons remaining of
  Just { head, tail } -> countByUncons (if head == codePointFromChar 'a' then found + 1 else found) tail
  Nothing -> found

countByCodeUnitUncons :: Int -> String -> Int
countByCodeUnitUncons found remaining = case CodeUnits.uncons remaining of
  Just { head, tail } -> countByCodeUnitUncons (if head == 'a' then found + 1 else found) tail
  Nothing -> found

countAbSlices :: String -> Int
countAbSlices whole = Array.length (Array.filter startsWithAb (Array.range 0 (CodeUnits.length whole / 3 - 1)))
  where
  startsWithAb third = CodeUnits.slice (third * 3) (third * 3 + 2) whole == "ab"

countEqualNeighbours :: Array String -> Int
countEqualNeighbours all = Array.length (Array.filter identity (Array.zipWith (==) all (Array.drop 1 all)))

countAscendingNeighbours :: Array String -> Int
countAscendingNeighbours all = Array.length (Array.filter identity (Array.zipWith (<) all (Array.drop 1 all)))
