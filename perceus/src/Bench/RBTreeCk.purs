module Bench.RBTreeCk (main) where

import Prelude

import Bench.Input (inputSize)
import Bench.RedBlack (Tree(..), foldTree, insert)
import Data.List (List(..), (:))
import Effect (Effect)
import Effect.Console (log, logShow)

main :: Effect Unit
main = do
  n <- inputSize 4200000
  case makeMaps 5 n of
    latest : _ -> logShow (countTrue latest)
    Nil -> log "fail"

-- | Every `freq`th tree along the way is kept, so the trees share structure.
makeMaps :: Int -> Int -> List (Tree Int Boolean)
makeMaps freq = go Leaf Nil
  where
  go tree checkpoints n
    | n <= 0 = tree : checkpoints
    | otherwise = do
        let next = insert n (n `mod` 10 == 0) tree
        go next (if n `mod` freq == 0 then next : checkpoints else checkpoints) (n - 1)

countTrue :: Tree Int Boolean -> Int
countTrue tree = foldTree count 0 tree
  where
  count _ v acc = if v then acc + 1 else acc
