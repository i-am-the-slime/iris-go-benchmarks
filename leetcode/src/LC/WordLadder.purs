-- | 127. Word Ladder — breadth-first search, one letter change per step, a whole level at a time.
module LC.WordLadder (main, ladderLength) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Char (fromCharCode)
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String.CodeUnits (charAt, drop, fromCharArray, length, singleton, take)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ ladderLength "hit" "cog" [ "hot", "dot", "dog", "lot", "log", "cog" ], ladderLength "hit" "cog" [ "hot", "dot", "dog", "lot", "log" ] ])
  cases <- inputSize 60
  let lengths = Array.range 1 cases <#> \caseNumber -> ladderFor (randomDictionary caseNumber)
  log (show (foldl checksumStep 0 lengths))
  where
  ladderFor words = ladderLength (firstOf words) (lastOf words) words
  firstOf words = fromMaybe "" (Array.head words)
  lastOf words = fromMaybe "" (Array.last words)

-- | The number of words on the shortest ladder from `begin` to `end`, both included, or 0.
ladderLength :: String -> String -> Array String -> Int
ladderLength begin end words = if Set.member end dictionary then climb 1 [ begin ] (Set.delete begin dictionary) else 0
  where
  dictionary = Set.fromFoldable words

  climb :: Int -> Array String -> Set String -> Int
  climb steps level unvisited
    | Array.null level = 0
    | Array.elem end level = steps
    | otherwise = do
        let reached = Set.fromFoldable (Array.filter (_ `Set.member` unvisited) (level >>= oneLetterAway))
        climb (steps + 1) (Set.toUnfoldable reached) (unvisited `Set.difference` reached)

-- | Every word that differs from `word` in exactly one letter.
oneLetterAway :: String -> Array String
oneLetterAway word = do
  position <- Array.range 0 (length word - 1)
  letter <- alphabet
  guard (charAt position word /= pure letter)
  pure (take position word <> singleton letter <> drop (position + 1) word)

alphabet :: Array Char
alphabet = Array.range 0 25 <#> \offset -> fromMaybe 'a' (fromCharCode (97 + offset))

-- | 8 000 five-letter words over the letters a to h.
randomDictionary :: Int -> Array String
randomDictionary seed = Array.range 0 (wordCount - 1) <#> wordAt
  where
  wordCount = 8000
  letters = randomInts seed (wordCount * 5) 8 <#> \offset -> fromMaybe 'a' (fromCharCode (97 + offset))
  wordAt position = fromCharArray (Array.slice (position * 5) (position * 5 + 5) letters)
