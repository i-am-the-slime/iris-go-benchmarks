-- | 2416. Sum of Prefix Scores of Strings, with each node's children in an array of 26 slots
-- | indexed by letter, as the Go version has them.
module LC.PrefixScoresArray (main, prefixScores) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (uncons)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.PrefixScores (randomWords)
import LC.Random (checksumStep)

main :: Effect Unit
main = do
  log (show [ prefixScores [ "abc", "ab", "bc", "b" ], prefixScores [ "abcd" ] ])
  cases <- inputSize 3
  let scores = Array.range 1 cases >>= \caseNumber -> prefixScores (randomWords caseNumber)
  log (show (foldl checksumStep 0 scores))

prefixScores :: Array String -> Array Int
prefixScores words = words <#> \word -> scoreAlong word trie
  where
  trie = foldl (flip insertWord) emptyTrie words

newtype Trie = Trie { passing :: Int, children :: Array (Maybe Trie) }

emptyTrie :: Trie
emptyTrie = Trie { passing: 0, children: Array.replicate 26 Nothing }

insertWord :: String -> Trie -> Trie
insertWord word (Trie node) = case uncons word of
  Nothing -> Trie node
  Just { head: letter, tail: rest } -> Trie node { children = fromMaybe node.children (Array.modifyAt (slotOf letter) (Just <<< insertWord rest <<< passedThrough) node.children) }
  where
  passedThrough existing = do
    let Trie child = fromMaybe emptyTrie existing
    Trie child { passing = child.passing + 1 }

-- | How many words share each prefix of `word`, added up.
scoreAlong :: String -> Trie -> Int
scoreAlong word (Trie { children }) = case uncons word of
  Nothing -> 0
  Just { head: letter, tail: rest } -> case join (Array.index children (slotOf letter)) of
    Nothing -> 0
    Just child@(Trie { passing }) -> passing + scoreAlong rest child

slotOf :: Char -> Int
slotOf letter = toCharCode letter - toCharCode 'a'
