-- | Times one section at a time: monotonic nanoseconds and heap allocations
-- | around the work, with the result's digest printed so nothing is dead code.
module Sweep.Harness
  ( section
  , sectionEffect
  ) where

import Prelude

import Data.Foldable (for_)
import Effect (Effect)

-- | Runs `work` on inputs of `size` and `10 * size`, timing only `work`.
section :: forall input output. String -> Int -> (Int -> input) -> (input -> output) -> (output -> Int) -> Effect Unit
section name size prepare work digest = for_ [ size, 10 * size ] \scaled -> do
  input <- prepared (prepare scaled)
  output <- measure \_ -> work input
  report name scaled (digest output)

-- | Like `section`, for work that is itself an effect.
sectionEffect :: forall input output. String -> Int -> (Int -> input) -> (input -> Effect output) -> (output -> Int) -> Effect Unit
sectionEffect name size prepare work digest = for_ [ size, 10 * size ] \scaled -> do
  input <- prepared (prepare scaled)
  output <- measureEffect (work input)
  report name scaled (digest output)

-- | Hands its argument back as an effect, so the input is built before the clock starts.
foreign import prepared :: forall a. a -> Effect a

-- | Collects garbage, then calls the thunk between two clock and allocation readings.
foreign import measure :: forall a. (Unit -> a) -> Effect a

-- | Collects garbage, then runs the effect between two clock and allocation readings.
foreign import measureEffect :: forall a. Effect a -> Effect a

-- | Prints `name size nanoseconds mallocs bytes digest` for the last measurement.
foreign import report :: String -> Int -> Int -> Effect Unit
