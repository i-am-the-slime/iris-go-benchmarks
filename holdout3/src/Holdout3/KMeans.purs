-- | Lloyd's k-means on generated points scattered around eight hidden centres: assign every point
-- | to its nearest centroid, move every centroid to the mean of its points, and repeat until no
-- | point changes cluster.
module Holdout3.KMeans (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (cos, sin)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (randomInts)

main :: Effect Unit
main = do
  pointCount <- inputSize 500000
  let points = generatePoints pointCount
  let result = cluster 60 points (Array.take clusterCount points)
  log ("points: " <> show pointCount)
  log ("iterations: " <> show result.iterations)
  log ("cluster sizes: " <> show (clusterSizes result.assignments))
  log ("inertia: " <> show (Int.round (inertia points result.centroids result.assignments)))
  log ("centroid fingerprint: " <> show (Int.round (sum (result.centroids <#> \centroid -> centroid.x + 3.0 * centroid.y) * 1000.0)))
  where
  clusterSizes assignments = Array.range 0 (clusterCount - 1) <#> \index -> Array.length (Array.filter (_ == index) assignments)

type Point = { x :: Number, y :: Number }

type Clustering = { centroids :: Array Point, assignments :: Array Int, iterations :: Int }

clusterCount :: Int
clusterCount = 8

-- | Lloyd's iterations until the assignments settle or the budget runs out.
cluster :: Int -> Array Point -> Array Point -> Clustering
cluster budget points initialCentroids = refine 1 initialCentroids (points <#> nearest initialCentroids)
  where
  refine iteration centroids assignments = do
    let moved = Array.mapWithIndex (meanOfCluster assignments) centroids
    let reassigned = points <#> nearest moved
    if reassigned == assignments || iteration >= budget then { centroids: moved, assignments: reassigned, iterations: iteration }
    else refine (iteration + 1) moved reassigned

  meanOfCluster assignments index previous = do
    let members = Array.zip points assignments # Array.mapMaybe \(point /\ assigned) -> if assigned == index then Just point else Nothing
    if Array.null members then previous else mean members

-- | The index of the centroid closest to a point.
nearest :: Array Point -> Point -> Int
nearest centroids point = _.index (foldlWithIndex closer { index: 0, distance: infinity } centroids)
  where
  closer index best centroid = do
    let distance = squaredDistance point centroid
    if distance < best.distance then { index, distance } else best
  infinity = 1.0e300

squaredDistance :: Point -> Point -> Number
squaredDistance a b = do
  let dx = a.x - b.x
  let dy = a.y - b.y
  dx * dx + dy * dy

mean :: Array Point -> Point
mean members = do
  let total = foldl (\sums point -> { x: sums.x + point.x, y: sums.y + point.y }) { x: 0.0, y: 0.0 } members
  let count = Int.toNumber (Array.length members)
  { x: total.x / count, y: total.y / count }

inertia :: Array Point -> Array Point -> Array Int -> Number
inertia points centroids assignments = sum (Array.zipWith distanceToOwnCentroid points assignments)
  where
  distanceToOwnCentroid point assigned = squaredDistance point (fromMaybe point (Array.index centroids assigned))

-- | Points around eight hidden centres on a circle, each nudged by up to ten units either way.
generatePoints :: Int -> Array Point
generatePoints pointCount = Array.range 0 (pointCount - 1) <#> pointAt
  where
  numbers = randomInts 2718 (3 * pointCount) 2001

  numberAt index = fromMaybe 0 (Array.index numbers index)

  pointAt index = do
    let centre = hiddenCentre (numberAt (3 * index) `mod` clusterCount)
    { x: centre.x + nudge (numberAt (3 * index + 1)), y: centre.y + nudge (numberAt (3 * index + 2)) }

  nudge number = Int.toNumber (number - 1000) / 100.0

  hiddenCentre index = do
    let angle = Int.toNumber index * 0.785
    { x: 60.0 * cos angle, y: 60.0 * sin angle }
