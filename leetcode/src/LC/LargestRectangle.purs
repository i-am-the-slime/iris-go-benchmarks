-- | 84. Largest Rectangle in Histogram — a stack of ever taller bars; a lower
-- | bar closes every taller rectangle still open.
module LC.LargestRectangle (main, largestRectangle) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.Indexed (Index, Indexed, at, toInt, withIndexed)
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  cases <- inputSize 100
  let areas = Array.range 1 cases <#> \caseNumber -> largestRectangle (randomInts caseNumber 100000 10000)
  log (show (foldl checksumStep 0 areas))

largestRectangle :: Array Int -> Int
largestRectangle heights = withIndexed (Array.snoc heights 0) \bars -> ST.run do
  risingBars <- STArray.new
  largest <- STRef.new 0
  forWithIndex_ bars \position _ -> do
    closeTallerThan position bars risingBars largest
    void (STArray.push position risingBars)
  STRef.read largest

-- | Every open bar at least as tall as the one at `position` ends its rectangle here.
closeTallerThan :: forall s h. Index s -> Indexed s Int -> STArray h (Index s) -> STRef h Int -> ST h Unit
closeTallerThan position bars risingBars largest = do
  tallest <- topOf risingBars
  case tallest of
    Just top | at top bars >= at position bars -> do
      void (STArray.pop risingBars)
      below <- topOf risingBars
      let width = toInt position - maybe 0 (\bar -> toInt bar + 1) below
      void (STRef.modify (max (at top bars * width)) largest)
      closeTallerThan position bars risingBars largest
    _ -> pure unit

topOf :: forall h a. STArray h a -> ST h (Maybe a)
topOf stack = do
  size <- STArray.length stack
  STArray.peek (size - 1) stack
