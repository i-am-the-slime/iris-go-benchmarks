-- | Kruskal's minimum spanning forest of a random weighted graph, with a union-find that unites
-- | by size and halves paths. Every eighth of the edges, it notes how many components are left
-- | and how large the largest has grown.
module Holdout2.UnionFind (main) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (randomInts)

main :: Effect Unit
main = do
  nodeCount <- inputSize 300000
  let edges = randomEdges nodeCount (3 * nodeCount)
  let forest = spanningForest nodeCount edges
  log ("nodes " <> show nodeCount <> ", edges " <> show (Array.length edges))
  log ("forest weight " <> show forest.weight <> ", forest edges " <> show forest.edges)
  for_ forest.milestones \milestone ->
    log ("after " <> show milestone.processed <> " edges: " <> show milestone.components <> " components, largest " <> show milestone.largest)

type Edge = { from :: Int, to :: Int, weight :: Int }

type Progress = { processed :: Int, weight :: Int, edges :: Int, components :: Int, largest :: Int }

type Forest = { weight :: Int, edges :: Int, milestones :: Array Progress }

-- | Goes through the edges from the lightest, keeping each that joins two components.
spanningForest :: Int -> Array Edge -> Forest
spanningForest nodeCount edges = ST.run do
  components <- newUnionFind nodeCount
  progress <- STRef.new { processed: 0, weight: 0, edges: 0, components: nodeCount, largest: 1 }
  milestones <- STArray.new
  ST.foreach (Array.sortWith _.weight edges) \edge -> do
    joined <- unite components edge.from edge.to
    current <- STRef.modify (\before -> record joined edge before) progress
    when (current.processed `mod` milestoneEvery == 0) (void (STArray.push current milestones))
  final <- STRef.read progress
  noted <- STArray.unsafeFreeze milestones
  pure { weight: final.weight, edges: final.edges, milestones: noted }
  where
  milestoneEvery = max 1 (Array.length edges / 8)
  record joined edge before = case joined of
    0 -> before { processed = before.processed + 1 }
    size -> before
      { processed = before.processed + 1
      , weight = before.weight + edge.weight
      , edges = before.edges + 1
      , components = before.components - 1
      , largest = max before.largest size
      }

------------------------------------------------------------------------------------------------
-- Union-find

type UnionFind r = { parents :: STArray r Int, sizes :: STArray r Int }

newUnionFind :: forall r. Int -> ST r (UnionFind r)
newUnionFind nodeCount = do
  parents <- STArray.thaw (Array.range 0 (nodeCount - 1))
  sizes <- STArray.thaw (Array.replicate nodeCount 1)
  pure { parents, sizes }

-- | The root of a node's component, pointing every node on the way at its grandparent.
findRoot :: forall r. UnionFind r -> Int -> ST r Int
findRoot components node = do
  parent <- valueAt components.parents node
  if parent == node then pure node
  else do
    grandparent <- valueAt components.parents parent
    _ <- STArray.poke node grandparent components.parents
    findRoot components grandparent

-- | Joins the components of two nodes, the smaller under the larger, and gives the size of the
-- | joined component, or 0 if they were one already.
unite :: forall r. UnionFind r -> Int -> Int -> ST r Int
unite components a b = do
  rootA <- findRoot components a
  rootB <- findRoot components b
  if rootA == rootB then pure 0
  else do
    sizeA <- valueAt components.sizes rootA
    sizeB <- valueAt components.sizes rootB
    let joined = if sizeA >= sizeB then { root: rootA, child: rootB } else { root: rootB, child: rootA }
    _ <- STArray.poke joined.child joined.root components.parents
    _ <- STArray.poke joined.root (sizeA + sizeB) components.sizes
    pure (sizeA + sizeB)

valueAt :: forall r. STArray r Int -> Int -> ST r Int
valueAt array index = fromMaybe 0 <$> STArray.peek index array

------------------------------------------------------------------------------------------------
-- A random graph

randomEdges :: Int -> Int -> Array Edge
randomEdges nodeCount edgeCount = Array.zipWith (\{ from, to } weight -> { from, to, weight }) endpoints weights
  where
  endpoints = Array.zipWith { from: _, to: _ } (randomInts 11 edgeCount nodeCount) (randomInts 12 edgeCount nodeCount)
  weights = randomInts 13 edgeCount 1000
