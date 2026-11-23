-- | Roc's Quicksort.roc: Lomuto partitioning, in place. Roc mutates its `List` in place because
-- | the list is unique; in PureScript that local mutation is spelled with `ST`.
module Bench.Quicksort (main, sortBy) where

import Prelude

import Bench.Input (inputSize)
import Bench.QuicksortInput (generated, rocInput)
import Bench.Summary (summary)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  n <- inputSize 1
  log case n of
    1 -> show (sortBy compare rocInput)
    _ -> summary (sortBy compare (generated n))

sortBy :: forall a. (a -> a -> Ordering) -> Array a -> Array a
sortBy order xs = ST.run (STArray.withArray (\arr -> quicksort arr 0 (Array.length xs - 1)) xs)
  where
  quicksort :: forall h. STArray h a -> Int -> Int -> ST h Unit
  quicksort arr low high = when (low < high) do
    pivotIndex <- partition arr low high
    quicksort arr low (pivotIndex - 1)
    quicksort arr (pivotIndex + 1) high

  partition :: forall h. STArray h a -> Int -> Int -> ST h Int
  partition arr low high = STArray.peek high arr >>= case _ of
    Just pivot -> do
      pivotIndex <- partitionFrom arr pivot high low low
      swap arr pivotIndex high
      pure pivotIndex
    Nothing -> pure low

  partitionFrom :: forall h. STArray h a -> a -> Int -> Int -> Int -> ST h Int
  partitionFrom arr pivot high i j
    | j < high = STArray.peek j arr >>= case _ of
        Just value
          | order value pivot /= GT -> do
              swap arr i j
              partitionFrom arr pivot high (i + 1) (j + 1)
          | otherwise -> partitionFrom arr pivot high i (j + 1)
        Nothing -> pure i
    | otherwise = pure i

  swap :: forall h. STArray h a -> Int -> Int -> ST h Unit
  swap arr i j = do
    atI <- STArray.peek i arr
    atJ <- STArray.peek j arr
    case atI, atJ of
      Just x, Just y -> do
        void (STArray.poke i y arr)
        void (STArray.poke j x arr)
      _, _ -> pure unit
