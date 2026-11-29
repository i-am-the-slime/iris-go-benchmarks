-- | Resolves a build order for a generated package graph with Kahn's algorithm, always building
-- | the alphabetically first ready package next, then works out how many build layers the graph
-- | needs. A second graph with a few backwards dependencies added shows which packages get stuck
-- | in cycles.
module Holdout3.DependencyResolver (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximum)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe, fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple.Nested ((/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  packageCount <- inputSize 200000
  let graph = generateGraph packageCount
  let resolution = resolve graph
  let tangled = resolve (withBackwardsDependencies graph)
  log ("packages: " <> show (Map.size graph))
  log ("dependencies: " <> show (foldl (\total dependencies -> total + Array.length dependencies) 0 graph))
  log ("resolved: " <> show (Array.length resolution.order))
  log ("build layers: " <> show (buildLayers graph resolution.order))
  log ("order checksum: " <> show (foldl (\checksum package -> checksumStep checksum (packageNumber package)) 0 resolution.order))
  log ("tangled resolved: " <> show (Array.length tangled.order))
  log ("tangled stuck: " <> show (Set.size tangled.stuck))

------------------------------------------------------------------------------------------------
-- Graphs

newtype PackageName = PackageName String

derive instance Eq PackageName
derive instance Ord PackageName

-- | Every package with the packages it needs built first.
type Graph = Map PackageName (Array PackageName)

type Resolution = { order :: Array PackageName, stuck :: Set PackageName }

type Progress = { ready :: Set PackageName, waitingOn :: Map PackageName Int }

resolve :: Graph -> Resolution
resolve graph = do
  let waitingOn = graph <#> Array.length
  let ready = Set.fromFoldable (Map.keys (Map.filter (_ == 0) waitingOn))
  let order = unfoldr buildNext { ready, waitingOn }
  { order, stuck: Set.difference (Set.fromFoldable (Map.keys graph)) (Set.fromFoldable order) }
  where
  dependents = reverseEdges graph

  buildNext :: Progress -> Maybe _
  buildNext progress = Set.findMin progress.ready <#> \package -> do
    let unblocked = foldl release progress { ready = Set.delete package progress.ready } (fromMaybe [] (Map.lookup package dependents))
    package /\ unblocked

  release progress dependent = do
    let remaining = fromMaybe 0 (Map.lookup dependent progress.waitingOn) - 1
    progress
      { waitingOn = Map.insert dependent remaining progress.waitingOn
      , ready = if remaining == 0 then Set.insert dependent progress.ready else progress.ready
      }

-- | Every package with the packages that need it.
reverseEdges :: Graph -> Map PackageName (Array PackageName)
reverseEdges graph = foldl addEdges Map.empty (Map.toUnfoldable graph :: Array _)
  where
  addEdges reversed (package /\ dependencies) = foldl (\soFar dependency -> Map.insertWith (flip (<>)) dependency [ package ] soFar) reversed dependencies

-- | The length of the longest chain of dependencies, found by walking the build order once.
buildLayers :: Graph -> Array PackageName -> Int
buildLayers graph order = fromMaybe 0 (maximum (Map.values layers))
  where
  layers = foldl placePackage Map.empty order

  placePackage placed package = do
    let dependencies = fromMaybe [] (Map.lookup package graph)
    let deepestDependency = fromMaybe 0 (maximum (Array.mapMaybe (\dependency -> Map.lookup dependency placed) dependencies))
    Map.insert package (deepestDependency + 1) placed

packageNumber :: PackageName -> Int
packageNumber (PackageName name) = fromMaybe 0 (Int.fromString (String.drop 4 name))

------------------------------------------------------------------------------------------------
-- Generating graphs

packageName :: Int -> PackageName
packageName number = PackageName ("pkg-" <> show number)

-- | Package `n` depends on up to four packages made shortly before it, so the graph has no cycles.
generateGraph :: Int -> Graph
generateGraph packageCount = Map.fromFoldable (Array.range 0 (packageCount - 1) <#> \number -> packageName number /\ dependenciesOf number)
  where
  numbers = randomInts 31337 (5 * packageCount) 1000000

  numberAt index = fromMaybe 0 (Array.index numbers index)

  dependenciesOf number
    | number == 0 = []
    | otherwise = do
        let count = numberAt (5 * number) `mod` 5
        Array.take count [ 1, 2, 3, 4 ] <#> \slot -> packageName (number - 1 - numberAt (5 * number + slot) `mod` min number 500)

-- | In the last tenth of the graph, every thousandth package and the one after it also depend on
-- | each other, which ties them and everything built on them into cycles.
withBackwardsDependencies :: Graph -> Graph
withBackwardsDependencies graph = mapWithIndex addBackwards graph
  where
  lastTenth = Map.size graph * 9 / 10

  addBackwards package dependencies = do
    let number = packageNumber package
    let partner = if number `mod` 1000 == 999 then packageName (number + 1) else packageName (number - 1)
    let tied = number > lastTenth && (number `mod` 1000 == 999 || number `mod` 1000 == 0) && Map.member partner graph
    if tied then Array.snoc dependencies partner else dependencies
