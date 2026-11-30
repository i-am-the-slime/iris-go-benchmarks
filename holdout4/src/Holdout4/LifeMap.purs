-- | HighLife (born on 3 or 6 neighbours, survives on 2 or 3) on a wrapping world, with the
-- | live cells kept as a set of coordinates and neighbour counts gathered in a map.
module Holdout4.LifeMap (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (checksumStep, randomInts)

type Cell = { x :: Int, y :: Int }

type Run = { alive :: Set Cell, births :: Int, deaths :: Int, populations :: Array Int }

main :: Effect Unit
main = do
  generations <- inputSize 60
  let run = foldl generation { alive: soup, births: 0, deaths: 0, populations: [] } (Array.range 1 generations)
  log ("generations: " <> show generations)
  log ("initial population: " <> show (Set.size soup))
  for_ (Array.mapWithIndex (\index population -> (index + 1) /\ population) run.populations) \(at /\ population) ->
    when (at `mod` 10 == 0) (log ("generation " <> show at <> ": " <> show population))
  log ("births: " <> show run.births)
  log ("deaths: " <> show run.deaths)
  log ("final checksum: " <> show (foldl (\total cell -> checksumStep total (cell.x * worldSize + cell.y)) 0 run.alive))
  where
  generation run _ = do
    let next = step run.alive
    { alive: next
    , births: run.births + Set.size (Set.difference next run.alive)
    , deaths: run.deaths + Set.size (Set.difference run.alive next)
    , populations: Array.snoc run.populations (Set.size next)
    }

worldSize :: Int
worldSize = 256

step :: Set Cell -> Set Cell
step alive = Map.keys (Map.filterWithKey comesAlive neighbourCounts)
  where
  neighbourCounts = Map.fromFoldableWith (+) (Array.fromFoldable alive >>= neighbours <#> \cell -> cell /\ 1)
  comesAlive cell count
    | Set.member cell alive = count == 2 || count == 3
    | otherwise = count == 3 || count == 6

neighbours :: Cell -> Array Cell
neighbours { x, y } = offsets <#> \(dx /\ dy) -> { x: (x + dx) `mod` worldSize, y: (y + dy) `mod` worldSize }
  where
  offsets = [ -1 /\ -1, -1 /\ 0, -1 /\ 1, 0 /\ -1, 0 /\ 1, 1 /\ -1, 1 /\ 0, 1 /\ 1 ]

soup :: Set Cell
soup = Set.fromFoldable (Array.catMaybes (Array.mapWithIndex seeded (randomInts 1234 (worldSize * worldSize) 100)))
  where
  seeded index roll
    | roll < 30 = Just { x: index `mod` worldSize, y: index / worldSize }
    | otherwise = Nothing
