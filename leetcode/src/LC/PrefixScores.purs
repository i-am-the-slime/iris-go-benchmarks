-- | 2416. Sum of Prefix Scores of Strings — a trie that counts the words passing through each
-- | node; a word's score is the sum of those counts along its path.
module LC.PrefixScores (main, prefixScores, randomWords) where

import Prelude

import Data.Array as Array
import Data.Char (fromCharCode)
import Data.Foldable (foldl, foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (fromCharArray, uncons)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ prefixScores [ "abc", "ab", "bc", "b" ], prefixScores [ "abcd" ] ])
  cases <- inputSize 3
  let scores = Array.range 1 cases >>= \caseNumber -> prefixScores (randomWords caseNumber)
  log (show (foldl checksumStep 0 scores))

prefixScores :: Array String -> Array Int
prefixScores words = words <#> \word -> scoreAlong word trie
  where
  trie = foldr insertWord emptyTrie words

newtype Trie = Trie { passing :: Int, children :: Map Char Trie }

emptyTrie :: Trie
emptyTrie = Trie { passing: 0, children: Map.empty }

insertWord :: String -> Trie -> Trie
insertWord word (Trie node) = case uncons word of
  Nothing -> Trie node
  Just { head: letter, tail: rest } -> Trie node { children = Map.alter (Just <<< insertWord rest <<< passedThrough) letter node.children }
  where
  passedThrough existing = do
    let Trie child = fromMaybe emptyTrie existing
    Trie child { passing = child.passing + 1 }

-- | How many words share each prefix of `word`, added up.
scoreAlong :: String -> Trie -> Int
scoreAlong word (Trie { children }) = case uncons word of
  Nothing -> 0
  Just { head: letter, tail: rest } -> case Map.lookup letter children of
    Nothing -> 0
    Just child@(Trie { passing }) -> passing + scoreAlong rest child

-- | 200 000 words of six to thirteen letters from a to d, so that prefixes are shared a lot.
randomWords :: Int -> Array String
randomWords seed = Array.zipWith wordAt (Array.range 0 (wordCount - 1)) (randomInts (seed + 1000) wordCount 8)
  where
  wordCount = 200000
  letters = randomInts seed (wordCount * 13) 4 <#> \offset -> fromMaybe 'a' (fromCharCode (97 + offset))
  wordAt position extraLength = fromCharArray (Array.slice (position * 13) (position * 13 + 6 + extraLength) letters)
