-- | 200. Number of Islands — sink each island the first time we step on it.
module LC.NumberOfIslands (main, countIslands, Grid(..)) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.Indexed (Index, toInt)
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Indexed (Fixed, index, indices, read, withFixed, write)
import Data.Foldable (foldl, for_)
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  cases <- inputSize 10
  let islandsPerCase = Array.range 1 cases <#> \caseNumber -> countIslands (randomGrid caseNumber)
  log (show (foldl checksumStep 0 islandsPerCase))

newtype Grid = Grid { width :: Int, land :: Array Boolean }

countIslands :: Grid -> Int
countIslands (Grid { width, land }) = islands
  where
  _ /\ islands = ST.run (withFixed land \sea -> countAndSink width sea)

countAndSink :: forall s h. Int -> Fixed s h Boolean -> ST h Int
countAndSink width sea = do
  islands <- STRef.new 0
  for_ (indices sea) \cell -> do
    isLand <- read cell sea
    when isLand do
      void (STRef.modify (_ + 1) islands)
      sinkIslandAt cell width sea
  STRef.read islands

-- | Floods the island under `start` with sea, so it is never counted again.
sinkIslandAt :: forall s h. Index s -> Int -> Fixed s h Boolean -> ST h Unit
sinkIslandAt start width sea = do
  write start false sea
  pending <- STArray.new
  void (STArray.push start pending)
  sinkAll pending
  where
  sinkAll :: STArray h (Index s) -> ST h Unit
  sinkAll pending = STArray.pop pending >>= case _ of
    Nothing -> pure unit
    Just cell -> do
      for_ (neighboursOf cell width sea) \neighbour -> do
        isLand <- read neighbour sea
        when isLand do
          write neighbour false sea
          void (STArray.push neighbour pending)
      sinkAll pending

-- | Up, down, left and right, without wrapping around the edges of a row.
neighboursOf :: forall s h. Index s -> Int -> Fixed s h Boolean -> Array (Index s)
neighboursOf cell width sea = Array.catMaybes
  [ index (position - width) sea
  , index (position + width) sea
  , if column > 0 then index (position - 1) sea else Nothing
  , if column < width - 1 then index (position + 1) sea else Nothing
  ]
  where
  position = toInt cell
  column = position `mod` width

-- | A 1 500 × 1 500 grid that is 45 % land.
randomGrid :: Int -> Grid
randomGrid seed = Grid { width: 1500, land: randomInts seed (1500 * 1500) 100 <#> (_ < 45) }
