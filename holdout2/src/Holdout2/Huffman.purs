-- | Huffman coding of a text with English-like letter frequencies: count the letters, build the
-- | code tree from a priority queue, encode the text into bits, and decode the bits back.
module Holdout2.Huffman (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Tuple (fst)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (checksumStep, draw, drawMany)

main :: Effect Unit
main = do
  textLength <- inputSize 3000000
  let text = randomText textLength
  let tree = buildTree (letterCounts text)
  let codes = codeTable tree
  let bits = encode codes text
  log ("text " <> show textLength <> " letters, " <> show (Map.size codes) <> " distinct")
  for_ (Map.toUnfoldable codes :: Array _) \(letter /\ code) -> log ("[" <> fromCharArray [ letter ] <> "] " <> showBits code)
  log ("encoded " <> show (Array.length bits) <> " bits, bits checksum " <> show (foldl checksumStep 0 (bits <#> bitValue)))
  log ("decoded intact " <> show (decode tree bits == text))
  where
  showBits code = fromCharArray (code <#> \bit -> if bit then '1' else '0')
  bitValue bit = if bit then 1 else 0

data Tree
  = Leaf Char
  | Branch Tree Tree

letterCounts :: String -> Map Char Int
letterCounts text = foldl (\counts letter -> Map.insertWith (+) letter 1 counts) Map.empty (toCharArray text)

-- | Merges the two lightest trees until one is left. The queue is keyed by weight and then by
-- | when a tree was made, so that ties always break the same way.
buildTree :: Map Char Int -> Tree
buildTree counts = mergeLightest (Map.size leaves) leaves
  where
  leaves = Map.fromFoldable (Array.mapWithIndex (\made (letter /\ count) -> (count /\ made) /\ Leaf letter) (Map.toUnfoldable counts))

  mergeLightest :: Int -> Map (Int /\ Int) Tree -> Tree
  mergeLightest made queue = case Map.findMin queue of
    Nothing -> Leaf ' '
    Just lightest -> do
      let rest = Map.delete lightest.key queue
      case Map.findMin rest of
        Nothing -> lightest.value
        Just next -> mergeLightest (made + 1)
          (Map.insert ((fst lightest.key + fst next.key) /\ made) (Branch lightest.value next.value) (Map.delete next.key rest))

-- | Each letter's path from the root, `false` for the first branch and `true` for the second.
codeTable :: Tree -> Map Char (Array Boolean)
codeTable tree = Map.fromFoldable (pathsBelow tree [])
  where
  pathsBelow (Leaf letter) path = [ letter /\ path ]
  pathsBelow (Branch zero one) path = pathsBelow zero (Array.snoc path false) <> pathsBelow one (Array.snoc path true)

encode :: Map Char (Array Boolean) -> String -> Array Boolean
encode codes text = toCharArray text >>= \letter -> fromMaybe [] (Map.lookup letter codes)

-- | Walks down from the root for each letter, one bit at a time.
decode :: Tree -> Array Boolean -> String
decode tree bits = fromCharArray (unfoldr nextLetter 0)
  where
  nextLetter position
    | position >= Array.length bits = Nothing
    | otherwise = Just (walk tree position)
  walk (Leaf letter) position = letter /\ position
  walk (Branch zero one) position = case Array.index bits position of
    Just true -> walk one (position + 1)
    Just false -> walk zero (position + 1)
    Nothing -> '?' /\ position

------------------------------------------------------------------------------------------------
-- A text

-- | Letters drawn with a skew towards the front of " etaoinshrdlcumwfgypbvkjxqz".
randomText :: Int -> String
randomText textLength = fromCharArray (drawMany textLength skewedLetter 1952).value
  where
  skewedLetter seed = do
    let spread = draw 27 seed
    let picked = draw (spread.value + 1) spread.seed
    { value: fromMaybe ' ' (Array.index byFrequency picked.value), seed: picked.seed }
  byFrequency = toCharArray " etaoinshrdlcumwfgypbvkjxqz"
