-- | Typesetting a generated corpus: each paragraph is split into words, wrapped greedily into
-- | lines of at most sixty-four characters, and every line but the last of a paragraph is fully
-- | justified by spreading spaces from the left.
module Holdout3.TextJustify (main) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl, maximum, sum)
import Data.Maybe (fromMaybe)
import Data.Monoid (power)
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (Drawn, checksumStep, draw, drawMany)

main :: Effect Unit
main = do
  paragraphCount <- inputSize 30000
  let corpus = (drawMany paragraphCount paragraph 8086).value
  let typeset = corpus <#> typesetParagraph lineWidth
  let lines = Array.concat typeset
  log ("paragraphs: " <> show paragraphCount)
  log ("words: " <> show (sum (corpus <#> wordsOf >>> Array.length)))
  log ("lines: " <> show (Array.length lines))
  log ("full lines: " <> show (Array.length (Array.filter (\line -> String.length line == lineWidth) lines)))
  log ("characters: " <> show (sum (lines <#> String.length)))
  log ("widest gap: " <> show (fromMaybe 0 (maximum (lines <#> widestGap))))
  log ("checksum: " <> show (foldl checksumLine 0 lines))
  where
  lineWidth = 64
  checksumLine checksum line = foldl checksumStep checksum (CodeUnits.toCharArray line <#> toCharCode)

wordsOf :: String -> Array String
wordsOf = String.split (Pattern " ")

------------------------------------------------------------------------------------------------
-- Layout

typesetParagraph :: Int -> String -> Array String
typesetParagraph width text = Array.mapWithIndex setLine wrapped
  where
  wrapped = wrap width (wordsOf text)
  lastLine = Array.length wrapped - 1
  setLine index line = if index == lastLine then String.joinWith " " line else justify width line

type Wrapping = { finished :: Array (Array String), current :: Array String, currentWidth :: Int }

-- | Greedy wrapping: a word goes on the current line while it still fits, else it starts the next.
wrap :: Int -> Array String -> Array (Array String)
wrap width words = finish (foldl place { finished: [], current: [], currentWidth: 0 } words)
  where
  place wrapping word
    | Array.null wrapping.current = wrapping { current = [ word ], currentWidth = String.length word }
    | wrapping.currentWidth + 1 + String.length word <= width = wrapping { current = Array.snoc wrapping.current word, currentWidth = wrapping.currentWidth + 1 + String.length word }
    | otherwise = { finished: Array.snoc wrapping.finished wrapping.current, current: [ word ], currentWidth: String.length word }

  finish wrapping = if Array.null wrapping.current then wrapping.finished else Array.snoc wrapping.finished wrapping.current

-- | Pads the gaps between words so the line is exactly `width` long, wider gaps first.
justify :: Int -> Array String -> String
justify width words = String.joinWith "" (Array.mapWithIndex withGapAfter words)
  where
  gaps = Array.length words - 1
  spaces = width - sum (words <#> String.length)
  withGapAfter index word
    | index < gaps = word <> power " " (spaces / gaps + if index < spaces `mod` gaps then 1 else 0)
    | otherwise = word

widestGap :: String -> Int
widestGap line = _.widest (foldl measure { widest: 0, run: 0 } (CodeUnits.toCharArray line))
  where
  measure gap character
    | character == ' ' = { widest: max gap.widest (gap.run + 1), run: gap.run + 1 }
    | otherwise = gap { run = 0 }

------------------------------------------------------------------------------------------------
-- Generating the corpus

paragraph :: Int -> Drawn String
paragraph seed = do
  let wordCount = draw 80 seed
  let words = drawMany (40 + wordCount.value) generateWord wordCount.seed
  { value: String.joinWith " " words.value, seed: words.seed }

generateWord :: Int -> Drawn String
generateWord seed = do
  let syllableCount = draw 4 seed
  let syllables = drawMany (1 + syllableCount.value) (draw (Array.length syllableTable)) syllableCount.seed
  { value: String.joinWith "" (syllables.value <#> syllable), seed: syllables.seed }
  where
  syllable index = fromMaybe "" (Array.index syllableTable index)

syllableTable :: Array String
syllableTable = [ "ka", "lo", "mir", "ten", "qua", "so", "ri", "bel", "an", "dor", "u", "fex", "pi", "nar", "ost", "e" ]
