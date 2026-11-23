module Bench.Summary (summary) where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)

-- | Length, first, middle and last element, and how many neighbours are out of order.
summary :: Array Int -> String
summary xs = show
  [ Array.length xs
  , at 0
  , at (Array.length xs / 2)
  , at (Array.length xs - 1)
  , Array.length (Array.filter identity (Array.zipWith (>) xs (Array.drop 1 xs)))
  ]
  where
  at i = fromMaybe (-1) (Array.index xs i)
