-- | 42. Trapping Rain Water — two pointers walking in from both ends.
module LC.TrappingRainWater (main, trappedWater) where

import Prelude

import Data.Array as Array
import Data.Array.Indexed (Index, Indexed, at, first, last, next, prev, withIndexed)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  cases <- inputSize 200
  let waterPerCase = Array.range 1 cases <#> \caseNumber -> trappedWater (randomInts caseNumber 100000 10000)
  log (show (foldl checksumStep 0 waterPerCase))

trappedWater :: Array Int -> Int
trappedWater heights = withIndexed heights \bars -> case first bars, last bars of
  Just left, Just right -> pourBetween bars { left, right, leftWall: 0, rightWall: 0, water: 0 }
  _, _ -> 0

type Pour s = { left :: Index s, right :: Index s, leftWall :: Int, rightWall :: Int, water :: Int }

-- | The lower side decides how much water stands above it, so that side moves inwards.
pourBetween :: forall s. Indexed s Int -> Pour s -> Int
pourBetween bars pour
  | pour.left >= pour.right = pour.water
  | otherwise = case stepInwards of
      Just poured -> pourBetween bars poured
      Nothing -> pour.water
  where
  leftBar = at pour.left bars
  rightBar = at pour.right bars
  stepInwards
    | leftBar < rightBar = fromTheLeft <$> next pour.left bars
    | otherwise = fromTheRight <$> prev pour.right bars
  fromTheLeft left = do
    let leftWall = max pour.leftWall leftBar
    pour { left = left, leftWall = leftWall, water = pour.water + leftWall - leftBar }
  fromTheRight right = do
    let rightWall = max pour.rightWall rightBar
    pour { right = right, rightWall = rightWall, water = pour.water + rightWall - rightBar }
