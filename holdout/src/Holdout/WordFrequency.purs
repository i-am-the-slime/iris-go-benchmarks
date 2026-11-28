-- | Word frequencies over a generated text: split it into words, fold case, strip punctuation,
-- | count every word in a map and report the most common ones.
module Holdout.WordFrequency (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Ord.Down (Down(..))
import Data.String (Pattern(..), joinWith, split, toLower, toUpper)
import Data.String as String
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (Drawn, draw, drawMany)

main :: Effect Unit
main = do
  lineCount <- inputSize 300000
  let text = joinWith "\n" (drawMany lineCount randomLine 5).value
  let counts = wordCounts text
  let tallies = Map.toUnfoldable counts <#> \(word /\ count) -> { word, count }
  log ("characters " <> show (CodeUnits.length text) <> ", words " <> show (sum (Map.values counts)) <> ", distinct " <> show (Map.size counts))
  for_ (Array.take 10 (Array.sortBy (comparing (Down <<< _.count) <> comparing _.word) tallies)) \{ word, count } ->
    log (word <> " " <> show count)

wordCounts :: String -> Map String Int
wordCounts text = foldl (\counts word -> Map.insertWith (+) word 1 counts) Map.empty (wordsOf text)

-- | Lower-cased, with everything but letters taken out, and without what was only punctuation.
wordsOf :: String -> Array String
wordsOf text = split (Pattern "\n") text >>= split (Pattern " ") <#> normalised # Array.filter (not <<< String.null)
  where
  normalised = toLower >>> toCharArray >>> Array.filter isLetter >>> fromCharArray
  isLetter character = character >= 'a' && character <= 'z'

------------------------------------------------------------------------------------------------
-- Random text

-- | One to fifteen words, the early words of the vocabulary much more common than the late ones,
-- | some capitalised or shouted, some followed by punctuation or put in quotes.
randomLine :: Int -> Drawn String
randomLine seed = do
  let length = draw 15 seed
  let line = drawMany (length.value + 1) randomWord length.seed
  { value: joinWith " " line.value, seed: line.seed }
  where
  randomWord seed' = do
    let first = draw vocabularySize seed'
    let second = draw vocabularySize first.seed
    let style = draw 20 second.seed
    let punctuation = draw 12 style.seed
    let word = fromMaybe "" (Array.index vocabulary (first.value * second.value / vocabularySize))
    { value: punctuated punctuation.value (styled style.value word), seed: punctuation.seed }

  styled style word
    | style == 0 = toUpper word
    | style < 5 = toUpper (CodeUnits.take 1 word) <> CodeUnits.drop 1 word
    | otherwise = word

  punctuated punctuation word = case punctuation of
    0 -> word <> ","
    1 -> word <> "."
    2 -> word <> "!"
    3 -> word <> "?"
    4 -> "\"" <> word <> "\""
    5 -> word <> ";"
    _ -> word

vocabularySize :: Int
vocabularySize = 3000

-- | Words of two or three syllables.
vocabulary :: Array String
vocabulary = (drawMany vocabularySize randomVocabularyWord 77).value
  where
  randomVocabularyWord seed = do
    let length = draw 2 seed
    let parts = drawMany (length.value + 2) (draw (Array.length syllables)) length.seed
    { value: Array.foldMap (\index -> fromMaybe "" (Array.index syllables index)) parts.value, seed: parts.seed }

syllables :: Array String
syllables = [ "ka", "lo", "mi", "ren", "to", "sa", "vi", "del", "an", "or", "qu", "ex", "ba", "ne", "tis", "mu" ]
