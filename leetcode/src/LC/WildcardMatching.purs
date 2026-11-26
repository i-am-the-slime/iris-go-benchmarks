-- | 44. Wildcard Matching — the DP table one pattern letter at a time: which prefixes of the
-- | text the pattern so far matches.
module LC.WildcardMatching (main, matchesWildcard) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ matchesWildcard "aa" "a", matchesWildcard "aa" "*", matchesWildcard "cb" "?a", matchesWildcard "adceb" "*a*b", matchesWildcard "acdcb" "a*c?b" ])
  cases <- inputSize 24
  let matches = Array.range 1 cases <#> \caseNumber -> matchesWildcard (randomText caseNumber) (patternFor caseNumber (randomText (patternSource caseNumber)))
  log (show (foldl checksumStep 0 (matches <#> if _ then 1 else 0)))
  where
  patternSource caseNumber = if caseNumber `mod` 2 == 1 then caseNumber + 500 else caseNumber

matchesWildcard :: String -> String -> Boolean
matchesWildcard text pattern = fromMaybe false (Array.last (foldl (nextRow textLetters) firstRow (toCharArray pattern)))
  where
  textLetters = toCharArray text
  firstRow = Array.cons true (textLetters $> false)

-- | A star matches what the pattern before it matched, followed by anything; any other
-- | letter extends a match by one letter of the text.
nextRow :: Array Char -> Array Boolean -> Char -> Array Boolean
nextRow textLetters previous = case _ of
  '*' -> Array.scanl (||) false previous
  letter -> Array.cons false (Array.zipWith (\diagonal textLetter -> diagonal && fits letter textLetter) previous textLetters)
  where
  fits letter textLetter = letter == '?' || letter == textLetter

-- | 5 000 letters, a or b.
randomText :: Int -> String
randomText seed = fromCharArray (randomInts seed 5000 2 <#> letterFor)
  where
  letterFor draw = if draw == 0 then 'a' else 'b'

-- | The text with some letters turned into wildcards.
patternFor :: Int -> String -> String
patternFor seed text = fromCharArray (Array.zipWith disguise (randomInts (seed + 1000) 5000 1000) (toCharArray text))
  where
  disguise draw letter
    | draw < 80 = '*'
    | draw < 200 = '?'
    | otherwise = letter
