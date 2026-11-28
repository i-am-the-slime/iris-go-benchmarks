-- | 2416. Sum of Prefix Scores of Strings, with each node's children in a vector of 26 slots
-- | whose length is in its type, so that a node holds them inline as the Go version's array does.
module LC.PrefixScoresVect (main, prefixScores) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.FastVect.FastVect (Vect, indexModulo, modify, replicate)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (uncons)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.PrefixScores (randomWords)
import LC.Random (checksumStep)
import Type.Proxy (Proxy(..))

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

newtype Trie = Trie { passing :: Int, children :: Vect 26 (Maybe Trie) }

emptyTrie :: Trie
emptyTrie = Trie { passing: 0, children: replicate (Proxy @26) Nothing }

insertWord :: String -> Trie -> Trie
insertWord word (Trie node) = case uncons word of
  Nothing -> Trie node
  Just { head: letter, tail: rest } -> Trie node { children = modifyChild letter (Just <<< insertWord rest <<< passedThrough) node.children }
  where
  passedThrough existing = do
    let Trie child = fromMaybe emptyTrie existing
    Trie child { passing = child.passing + 1 }

-- | How many words share each prefix of `word`, added up.
scoreAlong :: String -> Trie -> Int
scoreAlong word (Trie { children }) = case uncons word of
  Nothing -> 0
  Just { head: letter, tail: rest } -> case indexModulo (slotOf letter) children of
    Nothing -> 0
    Just child@(Trie { passing }) -> passing + scoreAlong rest child

slotOf :: Char -> Int
slotOf letter = toCharCode letter - toCharCode 'a'

-- | The type-level index of a letter's slot is the letter's place in the alphabet.
modifyChild :: Char -> (Maybe Trie -> Maybe Trie) -> Vect 26 (Maybe Trie) -> Vect 26 (Maybe Trie)
modifyChild letter change children = case letter of
  'a' -> modify (Proxy @0) change children
  'b' -> modify (Proxy @1) change children
  'c' -> modify (Proxy @2) change children
  'd' -> modify (Proxy @3) change children
  'e' -> modify (Proxy @4) change children
  'f' -> modify (Proxy @5) change children
  'g' -> modify (Proxy @6) change children
  'h' -> modify (Proxy @7) change children
  'i' -> modify (Proxy @8) change children
  'j' -> modify (Proxy @9) change children
  'k' -> modify (Proxy @10) change children
  'l' -> modify (Proxy @11) change children
  'm' -> modify (Proxy @12) change children
  'n' -> modify (Proxy @13) change children
  'o' -> modify (Proxy @14) change children
  'p' -> modify (Proxy @15) change children
  'q' -> modify (Proxy @16) change children
  'r' -> modify (Proxy @17) change children
  's' -> modify (Proxy @18) change children
  't' -> modify (Proxy @19) change children
  'u' -> modify (Proxy @20) change children
  'v' -> modify (Proxy @21) change children
  'w' -> modify (Proxy @22) change children
  'x' -> modify (Proxy @23) change children
  'y' -> modify (Proxy @24) change children
  'z' -> modify (Proxy @25) change children
  _ -> children
