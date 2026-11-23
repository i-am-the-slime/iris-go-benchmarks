-- | The textbook functional quicksort on `List`: no mutation at all.
module Bench.QuicksortList (main) where

import Prelude

import Bench.Input (inputSize)
import Bench.QuicksortInput (generated, rocInput)
import Bench.Summary (summary)
import Data.Array as Array
import Data.List (List(..), partition, (:))
import Data.List as List
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  n <- inputSize 1
  log case n of
    1 -> show (sortList rocInput)
    _ -> summary (sortList (generated n))
  where
  sortList = Array.fromFoldable <<< quicksort <<< List.fromFoldable

quicksort :: forall a. Ord a => List a -> List a
quicksort = case _ of
  Nil -> Nil
  pivot : rest -> do
    let { yes: smaller, no: larger } = partition (_ <= pivot) rest
    quicksort smaller <> (pivot : quicksort larger)
