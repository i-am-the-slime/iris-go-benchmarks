module Sweep.Main (main) where

import Prelude

import Effect (Effect)
import Sweep.Arrays as Arrays
import Sweep.Effects as Effects
import Sweep.Folds as Folds
import Sweep.Maps as Maps
import Sweep.Numbers as Numbers
import Sweep.ST as ST
import Sweep.Strings as Strings

main :: Effect Unit
main = do
  Arrays.sections
  ST.sections
  Maps.sections
  Strings.sections
  Numbers.sections
  Folds.sections
  Effects.sections
