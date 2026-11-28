-- | The safest way across a cave: every square of a grid has a risk from 1 to 9, and Dijkstra's
-- | algorithm finds the least total risk from the top left to the bottom right, keeping its
-- | frontier in a set ordered by risk so far.
module Holdout.GridDijkstra (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  caveCount <- inputSize 40
  let risks = Array.range 1 caveCount <#> \caveNumber -> lowestTotalRisk (randomCave caveNumber 200 200)
  log ("first cave " <> show (fromMaybe 0 (Array.head risks)))
  log ("caves " <> show caveCount <> ", total risk " <> show (sum risks))
  log ("checksum " <> show (foldl checksumStep 0 risks))

type Cave = { width :: Int, height :: Int, risks :: Array Int }

-- | Squares are numbered row by row; the entrance's own risk doesn't count.
lowestTotalRisk :: Cave -> Int
lowestTotalRisk cave = explore { frontier: Set.singleton (0 /\ entrance), best: Map.singleton entrance 0 }
  where
  entrance = 0
  exit = cave.width * cave.height - 1

  explore :: Search -> Int
  explore search = case Set.findMin search.frontier of
    Nothing -> fromMaybe (-1) (Map.lookup exit search.best)
    Just closest@(risk /\ square)
      | square == exit -> risk
      | otherwise -> explore (foldl (stepTo risk) search { frontier = Set.delete closest search.frontier } (neighbours square))

  stepTo riskSoFar search neighbour = do
    let candidate = riskSoFar + riskAt neighbour
    case Map.lookup neighbour search.best of
      Just known | known <= candidate -> search
      known ->
        { frontier: Set.insert (candidate /\ neighbour) (maybe search.frontier (\old -> Set.delete (old /\ neighbour) search.frontier) known)
        , best: Map.insert neighbour candidate search.best
        }

  neighbours square = do
    let x = square `mod` cave.width
    let y = square / cave.width
    Array.catMaybes
      [ if y > 0 then Just (square - cave.width) else Nothing
      , if x > 0 then Just (square - 1) else Nothing
      , if x < cave.width - 1 then Just (square + 1) else Nothing
      , if y < cave.height - 1 then Just (square + cave.width) else Nothing
      ]

  riskAt square = fromMaybe 0 (Array.index cave.risks square)

-- | Squares still to settle, ordered by the risk of reaching them, and the best risk known so far
-- | for every square reached.
type Search = { frontier :: Set (Int /\ Int), best :: Map Int Int }

randomCave :: Int -> Int -> Int -> Cave
randomCave seed width height = { width, height, risks: randomInts seed (width * height) 9 <#> (_ + 1) }
