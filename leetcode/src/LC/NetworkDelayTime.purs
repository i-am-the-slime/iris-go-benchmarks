-- | 743. Network Delay Time — Dijkstra: settle the closest unsettled node until none is left.
module LC.NetworkDelayTime (main, networkDelay, Edge, randomNetwork, networkSize) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import LC.Heap (Heap)
import LC.Heap as Heap
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ networkDelay 4 1 (edges [ 2 /\ 1 /\ 1, 2 /\ 3 /\ 1, 3 /\ 4 /\ 1 ]), networkDelay 2 0 (edges [ 1 /\ 2 /\ 1 ]), networkDelay 2 1 (edges [ 1 /\ 2 /\ 1 ]) ])
  cases <- inputSize 4
  let delays = Array.range 1 cases <#> \caseNumber -> networkDelay networkSize 0 (randomNetwork caseNumber)
  log (show (foldl checksumStep 0 delays))
  where
  edges = map \(from /\ to /\ weight) -> { from: from - 1, to: to - 1, weight }

type Edge = { from :: Int, to :: Int, weight :: Int }

-- | How long a signal from `source` takes to reach every node, or -1 if some node never hears it.
-- | Like the Go version, a node goes onto the frontier only when its best known arrival improves.
networkDelay :: Int -> Int -> Array Edge -> Int
networkDelay nodeCount source edges = if Map.size arrivals == nodeCount then fromMaybe 0 (maximum arrivals) else -1
  where
  arrivals = settle { frontier: Heap.insert (0 /\ source) Heap.empty, best: Map.singleton source 0 }
  outgoing = Map.fromFoldableWith (<>) (edges <#> \edge -> edge.from /\ [ edge ])

  settle :: Search -> Map Int Int
  settle search = case Heap.smallest search.frontier of
    Nothing -> search.best
    Just (arrival /\ node)
      | isStale arrival node search.best -> settle search { frontier = Heap.withoutSmallest search.frontier }
      | otherwise -> settle (foldl (sendFrom arrival) search { frontier = Heap.withoutSmallest search.frontier } (edgesFrom node))

  sendFrom arrival search edge = do
    let candidate = arrival + edge.weight
    if improves candidate edge.to search.best then search { frontier = Heap.insert (candidate /\ edge.to) search.frontier, best = Map.insert edge.to candidate search.best }
    else search

  isStale arrival node best = maybe false (_ < arrival) (Map.lookup node best)
  improves candidate node best = maybe true (candidate < _) (Map.lookup node best)
  edgesFrom node = fromMaybe [] (Map.lookup node outgoing)

type Search = { frontier :: Heap (Int /\ Int), best :: Map Int Int }

networkSize :: Int
networkSize = 100000

-- | Every node hears from some earlier node, and four more random links per node make shortcuts;
-- | each link takes 1 to 100 time units.
randomNetwork :: Int -> Array Edge
randomNetwork seed = Array.zipWith link (treeLinks <> shortcuts) (randomInts (seed + 2000) (5 * networkSize - 1) 100)
  where
  treeLinks = Array.zipWith (\to draw -> { from: draw `mod` to, to }) (Array.range 1 (networkSize - 1)) (randomInts seed (networkSize - 1) 1073741824)
  shortcuts = Array.zipWith { from: _, to: _ } (randomInts (seed + 1000) (4 * networkSize) networkSize) (randomInts (seed + 3000) (4 * networkSize) networkSize)
  link { from, to } delay = { from, to, weight: delay + 1 }
