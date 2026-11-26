-- | 323. Number of Connected Components in an Undirected Graph — union-find with path halving
-- | and union by size; every successful union joins two components into one.
module LC.ConnectedComponents (main, countComponents) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST.Indexed (Fixed, index, read, withFixed, write)
import Data.Foldable (foldM, foldl, for_)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ countComponents 5 [ 0 /\ 1, 1 /\ 2, 3 /\ 4 ], countComponents 5 [ 0 /\ 1, 1 /\ 2, 2 /\ 3, 3 /\ 4 ] ])
  cases <- inputSize 10
  let componentsPerCase = Array.range 1 cases <#> \caseNumber -> countComponents nodeCount (randomEdges caseNumber)
  log (show (foldl checksumStep 0 componentsPerCase))
  where
  nodeCount = 1000000

countComponents :: Int -> Array (Int /\ Int) -> Int
countComponents nodeCount edges = ST.run do
  _ /\ components <- withFixed (Array.range 0 (nodeCount - 1)) \parents -> do
    _ /\ joined <- withFixed (Array.replicate nodeCount 1) \sizes -> foldM (joinEnds parents sizes) 0 edges
    pure (nodeCount - joined)
  pure components
  where
  joinEnds :: forall s t h. Fixed s h Int -> Fixed t h Int -> Int -> Int /\ Int -> ST h Int
  joinEnds parents sizes joined (a /\ b) = do
    rootOfA <- rootOf a parents
    rootOfB <- rootOf b parents
    if rootOfA == rootOfB then pure joined
    else do
      union rootOfA rootOfB parents sizes
      pure (joined + 1)

-- | Follows parents up to the root, pointing every other node at its grandparent on the way.
rootOf :: forall s h. Int -> Fixed s h Int -> ST h Int
rootOf node parents = case index node parents of
  Nothing -> pure node
  Just at -> do
    parent <- read at parents
    if parent == node then pure node
    else do
      grandparent <- parentOf parent
      write at grandparent parents
      rootOf grandparent parents
  where
  parentOf other = case index other parents of
    Nothing -> pure other
    Just at -> read at parents

-- | Hangs the smaller tree under the larger one.
union :: forall s t h. Int -> Int -> Fixed s h Int -> Fixed t h Int -> ST h Unit
union rootOfA rootOfB parents sizes = do
  sizeOfA <- sizeOf rootOfA
  sizeOfB <- sizeOf rootOfB
  if sizeOfA < sizeOfB then hang rootOfA rootOfB (sizeOfA + sizeOfB)
  else hang rootOfB rootOfA (sizeOfA + sizeOfB)
  where
  sizeOf root = case index root sizes of
    Nothing -> pure 0
    Just at -> read at sizes
  hang child root combinedSize = do
    for_ (index child parents) \at -> write at root parents
    for_ (index root sizes) \at -> write at combinedSize sizes

-- | 1 000 000 nodes and 700 000 random edges, leaving a few hundred thousand components.
randomEdges :: Int -> Array (Int /\ Int)
randomEdges seed = Array.zipWith (/\) (randomInts seed 700000 1000000) (randomInts (seed + 1000) 700000 1000000)
