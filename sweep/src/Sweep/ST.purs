-- | Data.Array.ST, STRef and arrays-indexed: mutable code in ST.
module Sweep.ST (sections) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.Indexed (Index, Indexed, at, first, last, next, prev, withIndexed)
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Indexed as Fixed
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Sweep.Data (digestInts, randomInts)
import Sweep.Harness (section)

sections :: Effect Unit
sections = do
  section "st.push" 100000 numbers pushEach digestInts
  section "st.pop-drain" 100000 numbers popUntilEmpty identity
  section "st.shift-queue" 100000 numbers shiftUntilEmpty identity
  section "st.push-shift-queue" 100000 numbers breadthFirstLike identity
  section "st.unshift" 2000 numbers unshiftEach digestInts
  section "st.peek-poke-pass" 100000 numbers bubblePass digestInts
  section "st.modify-all" 100000 numbers doubleEach digestInts
  section "st.splice-middle" 2000 numbers spliceIntoMiddle digestInts
  section "st.thaw-freeze" 100000 numbers thawPokeFreeze digestInts
  section "st.sortBy" 100000 numbers sortDescendingInPlace digestInts
  section "st.sort" 100000 numbers sortInPlace digestInts
  section "st.for-poke" 100000 identity squaresByFor digestInts
  section "st.foreach-push" 100000 numbers evensByForeach digestInts
  section "st.while-countdown" 100000 identity countdownWithWhile identity
  section "stref.modify-loop" 100000 numbers sumWithSTRef identity
  section "indexed.next-walk" 100000 numbers sumWalkingForward identity
  section "indexed.prev-walk" 100000 numbers sumWalkingBackward identity
  section "indexed.forWithIndex" 100000 numbers prefixSumsWithIndex digestInts
  section "indexed.st-prefix-sums" 100000 numbers prefixSumsInPlace digestInts
  section "indexed.st-swap-reverse" 100000 numbers reverseBySwapping digestInts
  where
  numbers count = randomInts 11 count 1000

pushEach :: Array Int -> Array Int
pushEach values = STArray.run do
  pushed <- STArray.new
  for_ values \value -> STArray.push (value * 2) pushed
  pure pushed

popUntilEmpty :: Array Int -> Int
popUntilEmpty values = ST.run do
  stack <- STArray.thaw values
  drain 0 stack
  where
  drain :: forall h. Int -> STArray h Int -> ST h Int
  drain total stack = STArray.pop stack >>= case _ of
    Just top -> drain (total + top) stack
    Nothing -> pure total

shiftUntilEmpty :: Array Int -> Int
shiftUntilEmpty values = ST.run do
  queue <- STArray.thaw values
  drain 0 queue
  where
  drain :: forall h. Int -> STArray h Int -> ST h Int
  drain total queue = STArray.shift queue >>= case _ of
    Just front -> drain ((total * 3 + front) `mod` 1000003) queue
    Nothing -> pure total

-- | A work queue: every value below 500 enqueues one follow-up value.
breadthFirstLike :: Array Int -> Int
breadthFirstLike values = ST.run do
  queue <- STArray.thaw values
  drain 0 queue
  where
  drain :: forall h. Int -> STArray h Int -> ST h Int
  drain total queue = STArray.shift queue >>= case _ of
    Just front -> do
      when (front < 500) (void (STArray.push (front + 500) queue))
      drain ((total + front) `mod` 1000003) queue
    Nothing -> pure total

unshiftEach :: Array Int -> Array Int
unshiftEach values = STArray.run do
  built <- STArray.new
  for_ values \value -> STArray.unshift value built
  pure built

bubblePass :: Array Int -> Array Int
bubblePass values = ST.run (STArray.withArray swapNeighbours values)
  where
  swapNeighbours :: forall h. STArray h Int -> ST h Unit
  swapNeighbours cells = do
    size <- STArray.length cells
    swapPairsUpTo size cells

swapPairsUpTo :: forall h. Int -> STArray h Int -> ST h Unit
swapPairsUpTo size cells = do
  for_ (Array.range 0 (size - 2)) \position -> do
    left <- STArray.peek position cells
    right <- STArray.peek (position + 1) cells
    case left, right of
      Just a, Just b | a > b -> do
        void (STArray.poke position b cells)
        void (STArray.poke (position + 1) a cells)
      _, _ -> pure unit

doubleEach :: Array Int -> Array Int
doubleEach values = ST.run (STArray.withArray doubleCells values)
  where
  doubleCells :: forall h. STArray h Int -> ST h Unit
  doubleCells cells = do
    size <- STArray.length cells
    ST.for 0 size \position -> void (STArray.modify position (_ * 2) cells)

spliceIntoMiddle :: Array Int -> Array Int
spliceIntoMiddle values = STArray.run do
  built <- STArray.new
  for_ values \value -> do
    size <- STArray.length built
    STArray.splice (size / 2) 0 [ value ] built
  pure built

thawPokeFreeze :: Array Int -> Array Int
thawPokeFreeze values = ST.run do
  cells <- STArray.thaw values
  void (STArray.poke 0 1 cells)
  STArray.freeze cells

sortDescendingInPlace :: Array Int -> Array Int
sortDescendingInPlace values = ST.run (STArray.withArray (void <<< STArray.sortBy (flip compare)) values)

sortInPlace :: Array Int -> Array Int
sortInPlace values = ST.run (STArray.withArray (void <<< STArray.sort) values)

squaresByFor :: Int -> Array Int
squaresByFor count = STArray.run do
  cells <- STArray.unsafeThaw (Array.replicate count 0)
  ST.for 0 count \position -> void (STArray.poke position (position `mod` 1000 * 3) cells)
  pure cells

evensByForeach :: Array Int -> Array Int
evensByForeach values = STArray.run do
  evens <- STArray.new
  ST.foreach values \value -> when (value `mod` 2 == 0) (void (STArray.push value evens))
  pure evens

countdownWithWhile :: Int -> Int
countdownWithWhile count = ST.run do
  remaining <- STRef.new count
  total <- STRef.new 0
  ST.while ((_ > 0) <$> STRef.read remaining) do
    left <- STRef.read remaining
    void (STRef.modify (\sum -> (sum + left) `mod` 1000003) total)
    STRef.write (left - 1) remaining
  STRef.read total

sumWithSTRef :: Array Int -> Int
sumWithSTRef values = ST.run do
  total <- STRef.new 0
  for_ values \value -> STRef.modify (_ + value) total
  STRef.read total

sumWalkingForward :: Array Int -> Int
sumWalkingForward values = withIndexed values \cells -> case first cells of
  Just start -> walk cells 0 start
  Nothing -> 0
  where
  walk :: forall s. Indexed s Int -> Int -> Index s -> Int
  walk cells total position = case next position cells of
    Just following -> walk cells (total + at position cells) following
    Nothing -> total + at position cells

sumWalkingBackward :: Array Int -> Int
sumWalkingBackward values = withIndexed values \cells -> case last cells of
  Just start -> walk cells 0 start
  Nothing -> 0
  where
  walk :: forall s. Indexed s Int -> Int -> Index s -> Int
  walk cells total position = case prev position cells of
    Just preceding -> walk cells ((total * 3 + at position cells) `mod` 1000003) preceding
    Nothing -> (total * 3 + at position cells) `mod` 1000003

prefixSumsWithIndex :: Array Int -> Array Int
prefixSumsWithIndex values = withIndexed values \cells -> STArray.run do
  sums <- STArray.new
  running <- STRef.new 0
  forWithIndex_ cells \_ value -> do
    total <- STRef.modify (_ + value) running
    STArray.push total sums
  pure sums

prefixSumsInPlace :: Array Int -> Array Int
prefixSumsInPlace = Fixed.withArray \cells -> for_ (Fixed.first cells) (accumulateFrom cells)
  where
  accumulateFrom :: forall s h. Fixed.Fixed s h Int -> Index s -> ST h Unit
  accumulateFrom cells position = for_ (Fixed.next position cells) \following -> do
    before <- Fixed.read position cells
    Fixed.modify following (_ + before) cells
    accumulateFrom cells following

reverseBySwapping :: Array Int -> Array Int
reverseBySwapping = Fixed.withArray \cells -> case Fixed.first cells, Fixed.last cells of
  Just left, Just right -> swapInwards cells left right
  _, _ -> pure unit
  where
  swapInwards :: forall s h. Fixed.Fixed s h Int -> Index s -> Index s -> ST h Unit
  swapInwards cells left right = when (left < right) do
    Fixed.swap left right cells
    case Fixed.next left cells, Fixed.prev right cells of
      Just left', Just right' -> swapInwards cells left' right'
      _, _ -> pure unit
