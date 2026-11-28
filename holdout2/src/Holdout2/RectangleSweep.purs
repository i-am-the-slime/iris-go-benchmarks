-- | A sweep line across many random rectangles, left to right: the area they cover together, and
-- | how many pairs of them overlap. The rectangles the line crosses are kept ordered by their
-- | bottom edge, so the covered height is one pass over them.
module Holdout2.RectangleSweep (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (randomInts)

main :: Effect Unit
main = do
  rectangleCount <- inputSize 80000
  let swept = sweep (randomRectangles rectangleCount)
  log ("rectangles " <> show rectangleCount)
  log ("covered area " <> show swept.area)
  log ("overlapping pairs " <> show swept.overlaps)
  log ("most crossed at once " <> show swept.mostActive)

type Rectangle = { id :: Int, left :: Int, right :: Int, bottom :: Int, top :: Int }

-- | Where the line meets a rectangle's left or right edge. Right edges sort first, so that
-- | rectangles that only touch don't overlap.
type Event = { x :: Int, opens :: Boolean, rectangle :: Rectangle }

-- | Bottom, top and id of a rectangle the line crosses.
type Crossing = Int /\ Int /\ Int

type Sweep = { active :: Set Crossing, lastX :: Int, area :: Int, overlaps :: Int, mostActive :: Int }

sweep :: Array Rectangle -> Sweep
sweep rectangles = foldl step { active: Set.empty, lastX: 0, area: 0, overlaps: 0, mostActive: 0 } events
  where
  events = Array.sortWith (\event -> event.x /\ event.opens /\ event.rectangle.id) (rectangles >>= edges)
  edges rectangle = [ { x: rectangle.left, opens: true, rectangle }, { x: rectangle.right, opens: false, rectangle } ]

  step state event = do
    let advanced = advanceTo event.x state
    let crossing = event.rectangle.bottom /\ event.rectangle.top /\ event.rectangle.id
    if event.opens then do
      let active = Set.insert crossing advanced.active
      advanced
        { active = active
        , overlaps = advanced.overlaps + countOverlapping crossing advanced.active
        , mostActive = max advanced.mostActive (Set.size active)
        }
    else advanced { active = Set.delete crossing advanced.active }

  advanceTo x state
    | x == state.lastX = state
    | otherwise = state { lastX = x, area = state.area + coveredHeight state.active * (x - state.lastX) }

-- | The total height of the union of the crossings, which come ordered by their bottom.
coveredHeight :: Set Crossing -> Int
coveredHeight active = (foldl extend { height: 0, reach: 0 } active).height
  where
  extend covered (bottom /\ top /\ _)
    | top <= covered.reach = covered
    | otherwise = { height: covered.height + top - max bottom covered.reach, reach: top }

countOverlapping :: Crossing -> Set Crossing -> Int
countOverlapping (bottom /\ top /\ _) active = foldl countIt 0 active
  where
  countIt count (otherBottom /\ otherTop /\ _) = if otherBottom < top && bottom < otherTop then count + 1 else count

------------------------------------------------------------------------------------------------
-- Random rectangles

-- | Rectangles up to 400 on a side, scattered over a 20000 by 20000 field.
randomRectangles :: Int -> Array Rectangle
randomRectangles count = Array.zipWith toRectangle (Array.zip corners sizes) (Array.range 0 (count - 1))
  where
  corners = Array.zip (randomInts 21 count 20000) (randomInts 22 count 20000)
  sizes = Array.zip (randomInts 23 count 400) (randomInts 24 count 400)
  toRectangle ((x /\ y) /\ (width /\ height)) index = { id: index, left: x, right: x + width + 1, bottom: y, top: y + height + 1 }
