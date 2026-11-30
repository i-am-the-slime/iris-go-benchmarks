-- | A spelling corrector: misspelled queries are matched against a dictionary by first
-- | shortlisting words that share trigrams, then ranking the shortlist by edit distance.
module Holdout4.StringSimilarity (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (checksum, randomRows)

type Match = { word :: Int, distance :: Int, shortlisted :: Int }

type Dictionary = { words :: Array String, index :: Map String (Array Int) }

main :: Effect Unit
main = do
  queryCount <- inputSize 22000
  let dictionary = buildDictionary (generateWords 6000)
  let queries = misspell dictionary.words <$> randomRows 808 queryCount 6 1000000
  let matches = queries <#> \(original /\ query) -> original /\ correct dictionary query
  let found = Array.mapMaybe (\(original /\ match) -> match <#> \m -> original /\ m) matches
  log ("dictionary: " <> show (Array.length dictionary.words) <> " words, " <> show (Map.size dictionary.index) <> " trigrams")
  log ("queries: " <> show queryCount)
  log ("no candidates: " <> show (queryCount - Array.length found))
  log ("corrected to the original: " <> show (Array.length (Array.filter (\(original /\ m) -> original == m.word) found)))
  log ("total distance: " <> show (sum (found <#> \(_ /\ m) -> m.distance)))
  log ("words compared: " <> show (sum (found <#> \(_ /\ m) -> m.shortlisted)))
  log ("match checksum: " <> show (checksum (found <#> \(_ /\ m) -> m.word)))

------------------------------------------------------------------------------------------------
-- Matching

correct :: Dictionary -> String -> Maybe Match
correct dictionary query = foldlWithIndex closer Nothing shortlist
  where
  grams = trigrams query
  shared = Map.fromFoldableWith (+) (Array.fromFoldable grams >>= \gram -> fromMaybe [] (Map.lookup gram dictionary.index) <#> \word -> word /\ 1)
  shortlist = Map.filter (\count -> count * 2 >= Set.size grams) shared
  closer word best _ = do
    let distance = editDistance query (fromMaybe "" (Array.index dictionary.words word))
    case best of
      Just current | current.distance <= distance -> Just current { shortlisted = current.shortlisted + 1 }
      Just current -> Just { word, distance, shortlisted: current.shortlisted + 1 }
      Nothing -> Just { word, distance, shortlisted: 1 }

trigrams :: String -> Set String
trigrams word = do
  let padded = "$" <> word <> "$"
  Set.fromFoldable (Array.range 0 (CodeUnits.length padded - 3) <#> \at -> CodeUnits.slice at (at + 3) padded)

-- | Levenshtein distance, one row of the table at a time.
editDistance :: String -> String -> Int
editDistance a b = fromMaybe 0 (Array.last (foldl nextRow firstRow (CodeUnits.toCharArray a)))
  where
  target = CodeUnits.toCharArray b
  firstRow = Array.range 0 (Array.length target)
  nextRow previous char = do
    let start = fromMaybe 0 (Array.head previous) + 1
    let above = Array.zip (Array.zip previous (Array.drop 1 previous)) target
    Array.cons start (Array.scanl (cell char) start above)
  cell char left ((diagonal /\ up) /\ targetChar) =
    minimum3 (left + 1) (up + 1) (diagonal + if char == targetChar then 0 else 1)
  minimum3 x y z = min x (min y z)

------------------------------------------------------------------------------------------------
-- Dictionary and queries

buildDictionary :: Array String -> Dictionary
buildDictionary words = { words, index }
  where
  index = Map.fromFoldableWith (flip (<>)) (Array.mapWithIndex (\at word -> Array.fromFoldable (trigrams word) <#> \gram -> gram /\ [ at ]) words # Array.concat)

generateWords :: Int -> Array String
generateWords count = Array.nub (randomRows 303 count 4 1000000 <#> \row -> String.joinWith "" (Array.take (2 + (fromMaybe 0 (Array.head row)) `mod` 3) (Array.drop 1 row) <#> syllable))
  where
  syllable n = fromMaybe "" (Array.index syllables (n `mod` Array.length syllables))
  syllables =
    [ "ka", "lo", "mi", "ren", "tor", "sa", "vu", "el", "dra", "qui", "zan", "po", "fe", "gil", "hon"
    , "ix", "jo", "ble", "cra", "dun", "es", "fio", "gar", "ul", "nor", "pre", "sti", "ty", "wen", "ob"
    ]

misspell :: Array String -> Array Int -> Int /\ String
misspell words row = case row of
  [ which, edits, first, second, letter, third ] -> do
    let original = which `mod` Array.length words
    let word = fromMaybe "" (Array.index words original)
    original /\ foldl applyEdit word (Array.take (edits `mod` 3) [ first /\ letter, second /\ (letter / 26), third /\ (letter / 676) ])
  _ -> 0 /\ ""
  where
  applyEdit word (position /\ letterCode) = do
    let at = position `mod` max 1 (CodeUnits.length word)
    let letter = CodeUnits.singleton (fromMaybe 'a' (CodeUnits.charAt (letterCode `mod` 26) alphabet))
    case position `mod` 3 of
      0 -> CodeUnits.take at word <> letter <> CodeUnits.drop (at + 1) word
      1 -> CodeUnits.take at word <> CodeUnits.drop (at + 1) word
      _ -> CodeUnits.take at word <> letter <> CodeUnits.drop at word
  alphabet = "abcdefghijklmnopqrstuvwxyz"
