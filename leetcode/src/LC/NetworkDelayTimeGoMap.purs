-- | 743. Network Delay Time, written the way the Go version is: Dijkstra over a mutable map of the
-- | earliest known arrivals and a mutable binary heap, skipping arrivals that were beaten.
module LC.NetworkDelayTimeGoMap (main, networkDelay) where

import Prelude

import Control.Monad.ST.Class (liftST)
import Control.Monad.ST.Global (Global)
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as Partial
import Data.Foldable (foldM, foldl, for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Traversable (for)
import Data.Tuple.Nested ((/\))
import Effect (Effect, whileE)
import Effect.Console (log)
import Go.Map (GoMap)
import Go.Map as GoMap
import LC.Input (inputSize)
import LC.NetworkDelayTime (Edge, networkSize, randomNetwork)
import LC.Random (checksumStep)
import Partial.Unsafe (unsafePartial)

main :: Effect Unit
main = do
  examples <- for [ 4 /\ 1 /\ [ 2 /\ 1 /\ 1, 2 /\ 3 /\ 1, 3 /\ 4 /\ 1 ], 2 /\ 0 /\ [ 1 /\ 2 /\ 1 ], 2 /\ 1 /\ [ 1 /\ 2 /\ 1 ] ] \(nodeCount /\ source /\ links) ->
    networkDelay nodeCount source (edges links)
  log (show examples)
  cases <- inputSize 4
  delays <- for (Array.range 1 cases) \caseNumber -> networkDelay networkSize 0 (randomNetwork caseNumber)
  log (show (foldl checksumStep 0 delays))
  where
  edges = map \(from /\ to /\ weight) -> { from: from - 1, to: to - 1, weight }

-- | How long a signal from `source` takes to reach every node, or -1 if some node never hears it.
networkDelay :: Int -> Int -> Array Edge -> Effect Int
networkDelay nodeCount source edges = do
  outgoing <- edgesByOrigin nodeCount edges
  earliest <- GoMap.newWithCapacity nodeCount
  frontier <- newFrontier
  GoMap.insert source 0 earliest
  push { time: 0, node: source } frontier
  whileE (isWaiting frontier) do
    arrival <- popEarliest frontier
    best <- GoMap.lookup arrival.node earliest
    when (Just arrival.time == best) do
      links <- GoMap.lookup arrival.node outgoing
      for_ (fromMaybe [] links) (sendAlong arrival earliest frontier)
  heard <- GoMap.size earliest
  if heard < nodeCount then pure (-1) else latest earliest
  where
  latest earliest = foldM (\longest node -> GoMap.lookup node earliest <#> maybeLonger longest) 0 (Array.range 0 (nodeCount - 1))
  maybeLonger longest = maybe longest (max longest)

-- | An arrival over this edge, if it beats the best one known for its end.
sendAlong :: Arrival -> GoMap Int Int -> Frontier -> Edge -> Effect Unit
sendAlong arrival earliest frontier edge = do
  let time = arrival.time + edge.weight
  best <- GoMap.lookup edge.to earliest
  when (beats time best) do
    GoMap.insert edge.to time earliest
    push { time, node: edge.to } frontier
  where
  beats time = case _ of
    Nothing -> true
    Just known -> time < known

edgesByOrigin :: Int -> Array Edge -> Effect (GoMap Int (Array Edge))
edgesByOrigin nodeCount edges = do
  byOrigin <- GoMap.newWithCapacity nodeCount
  for_ edges \edge -> GoMap.alter (\known -> Just (Array.snoc (fromMaybe [] known) edge)) edge.from byOrigin
  pure byOrigin

type Arrival = { time :: Int, node :: Int }

-- | A binary min-heap of arrivals by time, in a growable array.
type Frontier = STArray Global Arrival

newFrontier :: Effect Frontier
newFrontier = STArray.new # liftST

isWaiting :: Frontier -> Effect Boolean
isWaiting frontier = STArray.length frontier <#> (_ > 0) # liftST

push :: Arrival -> Frontier -> Effect Unit
push arrival frontier = do
  count <- STArray.push arrival frontier # liftST
  siftUp frontier (count - 1)

-- | Takes the earliest arrival out. The frontier must not be empty.
popEarliest :: Frontier -> Effect Arrival
popEarliest frontier = do
  earliest <- at frontier 0
  last <- STArray.pop frontier # liftST
  count <- STArray.length frontier # liftST
  case last of
    Just moved | count > 0 -> do
      put frontier 0 moved
      siftDown frontier count 0
    _ -> pure unit
  pure earliest

siftUp :: Frontier -> Int -> Effect Unit
siftUp frontier position = when (position > 0) do
  let parent = (position - 1) / 2
  child <- at frontier position
  above <- at frontier parent
  when (child.time < above.time) do
    swap frontier position parent
    siftUp frontier parent

siftDown :: Frontier -> Int -> Int -> Effect Unit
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

swap :: Frontier -> Int -> Int -> Effect Unit
swap frontier first second = do
  one <- at frontier first
  other <- at frontier second
  put frontier first other
  put frontier second one

at :: Frontier -> Int -> Effect Arrival
at frontier position = unsafePartial (Partial.peek position frontier) # liftST

put :: Frontier -> Int -> Arrival -> Effect Unit
put frontier position arrival = unsafePartial (Partial.poke position arrival frontier) # liftST
