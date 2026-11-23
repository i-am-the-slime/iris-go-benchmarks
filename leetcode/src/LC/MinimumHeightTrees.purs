-- | 310. Minimum Height Trees — peel off the leaves layer by layer; the last
-- | one or two nodes standing are the centres.
module LC.MinimumHeightTrees (main, minimumHeightRoots) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.Indexed (withIndexed)
import Data.Array.Indexed as Indexed
import Data.Maybe (Maybe(..), maybe)
import Data.Array.ST.Indexed (Fixed, index, modify, read, withArray, withFixed)
import Data.Foldable (foldl, for_, sum)
import Data.Traversable (for)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ minimumHeightRoots 4 [ 1 /\ 0, 1 /\ 2, 1 /\ 3 ], minimumHeightRoots 6 [ 3 /\ 0, 3 /\ 1, 3 /\ 2, 3 /\ 4, 5 /\ 4 ] ])
  cases <- inputSize 6
  let rootsPerCase = Array.range 1 cases <#> \caseNumber -> minimumHeightRoots treeSize (randomTree caseNumber)
  log (show (foldl checksumStep 0 (rootsPerCase <#> \roots -> Array.length roots * 1000 + sum roots)))
  where
  treeSize = 500000

minimumHeightRoots :: Int -> Array (Int /\ Int) -> Array Int
minimumHeightRoots nodeCount edges
  | nodeCount <= 2 = Array.range 0 (nodeCount - 1)
  | otherwise = do
      let neighbours = neighbourLists nodeCount edges
      let firstLeaves = leavesOf neighbours
      ST.run do
        _ /\ roots <- withFixed (Array.length <$> neighbours) \degrees -> peelLeaves neighbours degrees nodeCount firstLeaves
        pure roots

-- | Removes one layer of leaves and finds the nodes that just became leaves.
peelLeaves :: forall s h. Array (Array Int) -> Fixed s h Int -> Int -> Array Int -> ST h (Array Int)
peelLeaves neighbours degrees remaining leaves
  | remaining <= 2 = pure leaves
  | otherwise = do
      newLeaves <- Array.concat <$> for leaves \leaf -> Array.catMaybes <$> for (neighboursOf leaf) becomesLeaf
      peelLeaves neighbours degrees (remaining - Array.length leaves) newLeaves
  where
  neighboursOf node = withIndexed neighbours \lists -> maybe [] (\at -> Indexed.at at lists) (Indexed.index node lists)
  becomesLeaf node = case index node degrees of
    Nothing -> pure Nothing
    Just at -> do
      modify at (_ - 1) degrees
      degree <- read at degrees
      pure (if degree == 1 then pure node else Nothing)

leavesOf :: Array (Array Int) -> Array Int
leavesOf neighbours = Array.catMaybes (Array.mapWithIndex (\node linked -> if Array.length linked == 1 then pure node else Nothing) neighbours)

neighbourLists :: Int -> Array (Int /\ Int) -> Array (Array Int)
neighbourLists nodeCount edges = withArray link (Array.replicate nodeCount [])
  where
  link :: forall s h. Fixed s h (Array Int) -> ST h Unit
  link lists = for_ edges \(a /\ b) -> do
    for_ (index a lists) \at -> modify at (_ `Array.snoc` b) lists
    for_ (index b lists) \at -> modify at (_ `Array.snoc` a) lists

-- | Every node after the first hangs off a random earlier one.
randomTree :: Int -> Array (Int /\ Int)
randomTree seed = Array.zipWith (\child draw -> child /\ draw `mod` child) (Array.range 1 (500000 - 1)) (randomInts seed (500000 - 1) 1073741824)
