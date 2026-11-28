-- | A build scheduler: tasks with durations and dependencies on each other, run by a pool of
-- | workers that always pick the lowest numbered task whose dependencies are done. With a single
-- | worker that is a topological sort; the critical path follows from it.
module Holdout.TaskScheduler (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (mapAccumL)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (checksumStep, draw, drawMany, randomInts)

main :: Effect Unit
main = do
  taskCount <- inputSize 200000
  let project = randomProject taskCount
  let alone = schedule 1 project
  let team = schedule 8 project
  log ("tasks " <> show taskCount <> ", critical path " <> show (criticalPath project (alone <#> _.task)))
  log ("one worker: done at " <> show (finishedAt alone) <> ", order checksum " <> show (orderChecksum alone))
  log ("eight workers: done at " <> show (finishedAt team) <> ", order checksum " <> show (orderChecksum team))
  where
  finishedAt completions = maybe 0 _.finish (Array.last completions)
  orderChecksum completions = foldl checksumStep 0 (completions <#> _.task)

type Project = { durations :: Array Int, dependencies :: Map Int (Array Int), dependents :: Map Int (Array Int) }

type Completion = { task :: Int, finish :: Int }

type Schedule =
  { time :: Int
  , ready :: Set Int
  , running :: Set (Int /\ Int)
  , waitingOn :: Map Int Int
  }

-- | Every task in the order it is finished, and when.
schedule :: Int -> Project -> Array Completion
schedule workers project = unfoldr nextCompletion start
  where
  start =
    { time: 0
    , ready: Set.fromFoldable (Array.filter (\task -> waitingCount task == 0) (Array.range 0 (Array.length project.durations - 1)))
    , running: Set.empty
    , waitingOn: Map.mapMaybe (\dependencies -> Just (Array.length dependencies)) project.dependencies
    }

  nextCompletion :: Schedule -> Maybe (Completion /\ Schedule)
  nextCompletion state = do
    let busy = startWhileIdle state
    Set.findMin busy.running <#> \event@(finish /\ task) ->
      { task, finish } /\ foldl release busy { time = finish, running = Set.delete event busy.running } (dependentsOf task)

  startWhileIdle state = case Set.findMin state.ready of
    Just task | Set.size state.running < workers ->
      startWhileIdle state { ready = Set.delete task state.ready, running = Set.insert ((state.time + durationOf task) /\ task) state.running }
    _ -> state

  release state dependent = case Map.lookup dependent state.waitingOn of
    Just 1 -> state { waitingOn = Map.delete dependent state.waitingOn, ready = Set.insert dependent state.ready }
    Just count -> state { waitingOn = Map.insert dependent (count - 1) state.waitingOn }
    Nothing -> state

  waitingCount task = maybe 0 Array.length (Map.lookup task project.dependencies)
  dependentsOf task = fromMaybe [] (Map.lookup task project.dependents)
  durationOf task = fromMaybe 0 (Array.index project.durations task)

-- | How long the project takes with as many workers as there are tasks: the longest chain of
-- | durations, found by going through the tasks in a topological order.
criticalPath :: Project -> Array Int -> Int
criticalPath project order = fromMaybe 0 (maximum earliestFinish)
  where
  earliestFinish = foldl finishOf Map.empty order
  finishOf finishes task = do
    let start = fromMaybe 0 (maximum (Array.mapMaybe (\dependency -> Map.lookup dependency finishes) (dependenciesOf task)))
    Map.insert task (start + fromMaybe 0 (Array.index project.durations task)) finishes
  dependenciesOf task = fromMaybe [] (Map.lookup task project.dependencies)

------------------------------------------------------------------------------------------------
-- A random project

-- | The tasks are shuffled into a hidden order, and each depends on up to three of the forty
-- | before it in that order, which keeps the dependencies free of cycles.
randomProject :: Int -> Project
randomProject taskCount =
  { durations: randomInts 41 taskCount 60 <#> (_ + 1)
  , dependencies
  , dependents: Map.fromFoldableWith (<>) (Map.toUnfoldable dependencies >>= \(task /\ needs) -> needs <#> \need -> need /\ [ task ])
  }
  where
  shuffleKeys = randomInts 42 taskCount 1000000000
  hiddenOrder = Array.sortWith (\task -> fromMaybe 0 (Array.index shuffleKeys task) /\ task) (Array.range 0 (taskCount - 1))
  dependencies = Map.fromFoldable (Array.catMaybes (mapAccumL dependenciesAt 43 (Array.range 0 (taskCount - 1))).value)

  dependenciesAt seed position
    | position == 0 = { accum: seed, value: Nothing }
    | otherwise = do
        let count = draw 4 seed
        let earlier = drawMany count.value (draw (min position 40)) count.seed
        let needs = Array.nub (earlier.value <#> \back -> taskAt (position - 1 - back))
        { accum: earlier.seed, value: if Array.null needs then Nothing else Just (taskAt position /\ needs) }

  taskAt position = fromMaybe 0 (Array.index hiddenOrder position)
