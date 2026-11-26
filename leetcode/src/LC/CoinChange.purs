-- | 322. Coin Change — the fewest coins for every amount up to the target, each built from a
-- | smaller amount plus one coin.
module LC.CoinChange (main, fewestCoins) where

import Prelude

import Control.Monad.ST (ST)
import Data.Array as Array
import Data.Array.Indexed (toInt)
import Data.Array.ST.Indexed (Fixed, index, indices, read, withArray, write)
import Data.Foldable (foldM, foldl, for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ fewestCoins [ 1, 2, 5 ] 11, fewestCoins [ 2 ] 3, fewestCoins [ 1 ] 0 ])
  cases <- inputSize 200
  let counts = Array.range 1 cases <#> \caseNumber -> fewestCoins (randomCoins caseNumber) 300000
  log (show (foldl checksumStep 0 counts))
  where
  randomCoins seed = randomInts seed 6 480 <#> (_ + 20)

-- | The fewest coins that add up to `amount`, or -1 when no combination does.
fewestCoins :: Array Int -> Int -> Int
fewestCoins coins amount = case Array.last counts of
  Just count | count <= amount -> count
  _ -> -1
  where
  unreachable = amount + 1
  counts = withArray fillUpwards (Array.cons 0 (Array.replicate amount unreachable))

  fillUpwards :: forall s h. Fixed s h Int -> ST h Unit
  fillUpwards fewest = for_ (Array.drop 1 (indices fewest)) \target -> do
    best <- foldM (withCoin fewest (toInt target)) unreachable coins
    write target best fewest

  withCoin :: forall s h. Fixed s h Int -> Int -> Int -> Int -> ST h Int
  withCoin fewest target best coin = case index (target - coin) fewest of
    Nothing -> pure best
    Just rest -> read rest fewest <#> \restCount -> min best (restCount + 1)
