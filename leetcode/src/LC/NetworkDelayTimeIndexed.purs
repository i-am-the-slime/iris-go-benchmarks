-- | 743. Network Delay Time, with arrays indexed by node as the Go version has them. Each edge's
-- | ends are checked against the graph once, so the loop reads and writes distances by an index
-- | that is known to be valid.
module LC.NetworkDelayTimeIndexed (main, networkDelay) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.Indexed (Index)
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Indexed (Fixed, index, indices, modify, read, replicateLike, withFixed, write)
import Data.Array.ST.Partial as Partial
import Data.Foldable (foldM, foldl, for_)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.NetworkDelayTime (Edge, networkSize, randomNetwork)
import LC.Random (checksumStep)
import Partial.Unsafe (unsafePartial)

main :: Effect Unit
main = do
  log (show [ networkDelay 4 1 (edges [ 2 /\ 1 /\ 1, 2 /\ 3 /\ 1, 3 /\ 4 /\ 1 ]), networkDelay 2 0 (edges [ 1 /\ 2 /\ 1 ]), networkDelay 2 1 (edges [ 1 /\ 2 /\ 1 ]) ])
  cases <- inputSize 4
  let delays = Array.range 1 cases <#> \caseNumber -> networkDelay networkSize 0 (randomNetwork caseNumber)
  log (show (foldl checksumStep 0 delays))
  where
  edges = map \(from /\ to /\ weight) -> { from: from - 1, to: to - 1, weight }

-- | How long a signal from `source` takes to reach every node, or -1 if some node never hears it.
networkDelay :: Int -> Int -> Array Edge -> Int
networkDelay nodeCount source edges = ST.run do
  _ /\ longest <- withFixed (Array.replicate nodeCount unreached) \earliest -> do
    outgoing <- replicateLike [] earliest
    for_ edges (link earliest outgoing)
    frontier <- STArray.new
    for_ (index source earliest) \start -> do
      write start 0 earliest
      push { time: 0, node: start } frontier
    ST.while (isWaiting frontier) do
      arrival <- popEarliest frontier
      best <- read arrival.node earliest
      when (arrival.time == best) do
        links <- read arrival.node outgoing
        for_ links (sendAlong arrival earliest frontier)
    foldM (\latest node -> read node earliest <#> max latest) 0 (indices earliest)
  pure (if longest == unreached then -1 else longest)

unreached :: Int
unreached = top

type Link s = { to :: Index s, weight :: Int }

type Arrival s = { time :: Int, node :: Index s }

-- | Adds the edge to its start's links, if both its ends are nodes of the graph.
link :: forall s h. Fixed s h Int -> Fixed s h (Array (Link s)) -> Edge -> ST h Unit
link nodes outgoing edge = case index edge.from nodes, index edge.to nodes of
  Just from, Just to -> modify from (\links -> Array.snoc links { to, weight: edge.weight }) outgoing
  _, _ -> pure unit

-- | An arrival over this link, if it beats the best one known for its end.
sendAlong :: forall s h. Arrival s -> Fixed s h Int -> Frontier s h -> Link s -> ST h Unit
sendAlong arrival earliest frontier { to, weight } = do
  let time = arrival.time + weight
  best <- read to earliest
  when (time < best) do
    write to time earliest
    push { time, node: to } frontier

-- | A binary min-heap of arrivals by time, in a growable array.
type Frontier s h = STArray h (Arrival s)

isWaiting :: forall s h. Frontier s h -> ST h Boolean
isWaiting frontier = STArray.length frontier <#> (_ > 0)

push :: forall s h. Arrival s -> Frontier s h -> ST h Unit
push arrival frontier = do
  count <- STArray.push arrival frontier
  siftUp frontier (count - 1)

-- | Takes the earliest arrival out. The frontier must not be empty.
popEarliest :: forall s h. Frontier s h -> ST h (Arrival s)
popEarliest frontier = do
  earliest <- at frontier 0
  last <- STArray.pop frontier
  count <- STArray.length frontier
  case last of
    Just moved | count > 0 -> do
      put frontier 0 moved
      siftDown frontier count 0
    _ -> pure unit
  pure earliest

siftUp :: forall s h. Frontier s h -> Int -> ST h Unit
siftUp frontier position = when (position > 0) do
  let parent = (position - 1) / 2
  child <- at frontier position
  above <- at frontier parent
  when (child.time < above.time) do
    swap frontier position parent
    siftUp frontier parent

siftDown :: forall s h. Frontier s h -> Int -> Int -> ST h Unit
siftDown frontier count position = do
  let left = 2 * position + 1
  smallest <- earlierOf (left + 1) =<< earlierOf left position
  when (smallest /= position) do
    swap frontier position smallest
    siftDown frontier count smallest
  where
  earlierOf candidate current
    | candidate >= count = pure current
    | otherwise = do
        challenger <- at frontier candidate
        holder <- at frontier current
        pure (if challenger.time < holder.time then candidate else current)

swap :: forall s h. Frontier s h -> Int -> Int -> ST h Unit
swap frontier first second = do
  one <- at frontier first
  other <- at frontier second
  put frontier first other
  put frontier second one

at :: forall s h. Frontier s h -> Int -> ST h (Arrival s)
at frontier position = unsafePartial (Partial.peek position frontier)

put :: forall s h. Frontier s h -> Int -> Arrival s -> ST h Unit
put frontier position arrival = unsafePartial (Partial.poke position arrival frontier)
