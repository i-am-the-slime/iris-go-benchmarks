module Holdout2.Input (inputSize) where

import Effect (Effect)

-- | The benchmark size from the first command-line argument, or the default.
foreign import inputSize :: Int -> Effect Int
