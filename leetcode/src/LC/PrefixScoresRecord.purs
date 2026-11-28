-- | 2416. Sum of Prefix Scores of Strings, with each node's children in a record of one field
-- | per letter, so that a node holds its children the way the Go version's array does.
module LC.PrefixScoresRecord (main, prefixScores) where

import Prelude

import Data.Array as Array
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

newtype Trie = Trie { passing :: Int, children :: Children }

type Children =
  { a :: Maybe Trie, b :: Maybe Trie, c :: Maybe Trie, d :: Maybe Trie, e :: Maybe Trie, f :: Maybe Trie, g :: Maybe Trie
  , h :: Maybe Trie, i :: Maybe Trie, j :: Maybe Trie, k :: Maybe Trie, l :: Maybe Trie, m :: Maybe Trie, n :: Maybe Trie
  , o :: Maybe Trie, p :: Maybe Trie, q :: Maybe Trie, r :: Maybe Trie, s :: Maybe Trie, t :: Maybe Trie, u :: Maybe Trie
  , v :: Maybe Trie, w :: Maybe Trie, x :: Maybe Trie, y :: Maybe Trie, z :: Maybe Trie
  }

emptyTrie :: Trie
emptyTrie = Trie { passing: 0, children: noChildren }

noChildren :: Children
noChildren =
  { a: Nothing, b: Nothing, c: Nothing, d: Nothing, e: Nothing, f: Nothing, g: Nothing
  , h: Nothing, i: Nothing, j: Nothing, k: Nothing, l: Nothing, m: Nothing, n: Nothing
  , o: Nothing, p: Nothing, q: Nothing, r: Nothing, s: Nothing, t: Nothing, u: Nothing
  , v: Nothing, w: Nothing, x: Nothing, y: Nothing, z: Nothing
  }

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
  Just { head: letter, tail: rest } -> case childAt letter children of
    Nothing -> 0
    Just child@(Trie { passing }) -> passing + scoreAlong rest child

childAt :: Char -> Children -> Maybe Trie
childAt letter children = case letter of
  'a' -> children.a
  'b' -> children.b
  'c' -> children.c
  'd' -> children.d
  'e' -> children.e
  'f' -> children.f
  'g' -> children.g
  'h' -> children.h
  'i' -> children.i
  'j' -> children.j
  'k' -> children.k
  'l' -> children.l
  'm' -> children.m
  'n' -> children.n
  'o' -> children.o
  'p' -> children.p
  'q' -> children.q
  'r' -> children.r
  's' -> children.s
  't' -> children.t
  'u' -> children.u
  'v' -> children.v
  'w' -> children.w
  'x' -> children.x
  'y' -> children.y
  'z' -> children.z
  _ -> Nothing

modifyChild :: Char -> (Maybe Trie -> Maybe Trie) -> Children -> Children
modifyChild letter change children = case letter of
  'a' -> children { a = change children.a }
  'b' -> children { b = change children.b }
  'c' -> children { c = change children.c }
  'd' -> children { d = change children.d }
  'e' -> children { e = change children.e }
  'f' -> children { f = change children.f }
  'g' -> children { g = change children.g }
  'h' -> children { h = change children.h }
  'i' -> children { i = change children.i }
  'j' -> children { j = change children.j }
  'k' -> children { k = change children.k }
  'l' -> children { l = change children.l }
  'm' -> children { m = change children.m }
  'n' -> children { n = change children.n }
  'o' -> children { o = change children.o }
  'p' -> children { p = change children.p }
  'q' -> children { q = change children.q }
  'r' -> children { r = change children.r }
  's' -> children { s = change children.s }
  't' -> children { t = change children.t }
  'u' -> children { u = change children.u }
  'v' -> children { v = change children.v }
  'w' -> children { w = change children.w }
  'x' -> children { x = change children.x }
  'y' -> children { y = change children.y }
  'z' -> children { z = change children.z }
  _ -> children
