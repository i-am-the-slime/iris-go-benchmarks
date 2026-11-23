module Bench.RBTree (main) where

import Prelude

import Bench.Input (inputSize)
import Bench.RedBlack (Tree(..), foldTree, insert)
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  n <- inputSize 4200000
  logShow (countTrue (makeTree n))

makeTree :: Int -> Tree Int Boolean
makeTree = go Leaf
  where
  go tree n
    | n <= 0 = tree
    | otherwise = go (insert n (n `mod` 10 == 0) tree) (n - 1)

countTrue :: Tree Int Boolean -> Int
countTrue tree = foldTree count 0 tree
  where
  count _ v acc = if v then acc + 1 else acc
