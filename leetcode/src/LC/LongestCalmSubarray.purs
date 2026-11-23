-- | 1438. Longest Continuous Subarray With Absolute Diff Less Than or Equal to Limit —
-- | a sliding window that knows its maximum and minimum through two monotonic deques.
module LC.LongestCalmSubarray (main, longestCalmSubarray) where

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
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ longestCalmSubarray 4 [ 8, 2, 4, 7 ], longestCalmSubarray 5 [ 10, 1, 2, 4, 7, 2 ], longestCalmSubarray 0 [ 4, 2, 2, 2, 4, 4, 2, 2 ] ])
  cases <- inputSize 30
  let lengths = Array.range 1 cases <#> \caseNumber -> longestCalmSubarray (1000 * caseNumber) (randomWalk caseNumber)
  log (show (foldl checksumStep 0 lengths))
  where
  randomWalk seed = Array.scanl (+) 500000000 (randomInts seed 1000000 201 <#> (_ - 100))

-- | The longest stretch whose largest and smallest values are at most `limit` apart.
longestCalmSubarray :: Int -> Array Int -> Int
longestCalmSubarray limit numbers = withIndexed numbers \values -> ST.run do
  maxima <- newDeque
  minima <- newDeque
  windowStart <- STRef.new 0
  longest <- STRef.new 0
  forWithIndex_ values \position value -> do
    dropBackWhile (\back -> at back values < value) maxima
    pushBack position maxima
    dropBackWhile (\back -> at back values > value) minima
    pushBack position minima
    shrinkUntilCalm values limit windowStart maxima minima
    start <- STRef.read windowStart
    void (STRef.modify (max (toInt position - start + 1)) longest)
  STRef.read longest

-- | Moves the window start right until the window's spread fits the limit again.
shrinkUntilCalm :: forall s h. Indexed s Int -> Int -> STRef h Int -> Deque h (Index s) -> Deque h (Index s) -> ST h Unit
shrinkUntilCalm values limit windowStart maxima minima = do
  largest <- front maxima
  smallest <- front minima
  case largest, smallest of
    Just high, Just low | at high values - at low values > limit -> do
      start <- STRef.modify (_ + 1) windowStart
      when (toInt high < start) (popFront maxima)
      when (toInt low < start) (popFront minima)
      shrinkUntilCalm values limit windowStart maxima minima
    _, _ -> pure unit

-- | A growable array whose front moves forward instead of shifting elements.
data Deque h a = Deque (STArray h a) (STRef h Int)

newDeque :: forall h a. ST h (Deque h a)
newDeque = Deque <$> STArray.new <*> STRef.new 0

front :: forall h a. Deque h a -> ST h (Maybe a)
front (Deque items frontAt) = do
  position <- STRef.read frontAt
  STArray.peek position items

back :: forall h a. Deque h a -> ST h (Maybe a)
back (Deque items frontAt) = do
  position <- STRef.read frontAt
  size <- STArray.length items
  if size > position then STArray.peek (size - 1) items else pure Nothing

pushBack :: forall h a. a -> Deque h a -> ST h Unit
pushBack item (Deque items _) = void (STArray.push item items)

popFront :: forall h a. Deque h a -> ST h Unit
popFront (Deque _ frontAt) = void (STRef.modify (_ + 1) frontAt)

dropBackWhile :: forall h a. (a -> Boolean) -> Deque h a -> ST h Unit
dropBackWhile shouldDrop deque@(Deque items _) = do
  last <- back deque
  case last of
    Just item | shouldDrop item -> do
      void (STArray.pop items)
      dropBackWhile shouldDrop deque
    _ -> pure unit
