-- | An LFU cache in front of a slow store, replaying a trace of requests whose popular keys move
-- | halfway through. When full, the cache evicts the entry used least often, and of those the one
-- | used longest ago.
module Holdout2.LfuCache (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (checksumStep, draw, drawMany)

main :: Effect Unit
main = do
  requestCount <- inputSize 600000
  let trace = requestTrace requestCount
  log ("requests " <> show requestCount)
  for_ [ 64, 512, 4096 ] \capacity -> log (describe (replay capacity trace))
  where
  describe cache =
    "capacity " <> show cache.capacity
      <> ": hits " <> show cache.hits
      <> ", misses " <> show cache.misses
      <> ", evictions " <> show cache.evictions
      <> ", evicted checksum " <> show cache.evictedChecksum
      <> ", served checksum " <> show cache.servedChecksum

type Entry = { value :: Int, uses :: Int, lastUsed :: Int }

-- | Uses, then last use, then key: the smallest is the next to go.
type Rank = Int /\ Int /\ Int

type Cache =
  { capacity :: Int
  , entries :: Map Int Entry
  , evictionOrder :: Set Rank
  , clock :: Int
  , hits :: Int
  , misses :: Int
  , evictions :: Int
  , evictedChecksum :: Int
  , servedChecksum :: Int
  }

replay :: Int -> Array Int -> Cache
replay capacity = foldl request emptyCache
  where
  emptyCache =
    { capacity
    , entries: Map.empty
    , evictionOrder: Set.empty
    , clock: 0
    , hits: 0
    , misses: 0
    , evictions: 0
    , evictedChecksum: 0
    , servedChecksum: 0
    }

request :: Cache -> Int -> Cache
request cache key = case Map.lookup key cache.entries of
  Just entry -> do
    let used = entry { uses = entry.uses + 1, lastUsed = cache.clock }
    cache
      { entries = Map.insert key used cache.entries
      , evictionOrder = Set.insert (rank key used) (Set.delete (rank key entry) cache.evictionOrder)
      , clock = cache.clock + 1
      , hits = cache.hits + 1
      , servedChecksum = checksumStep cache.servedChecksum used.value
      }
  Nothing -> do
    let roomy = makeRoom cache
    let loaded = { value: slowStoreValue key, uses: 1, lastUsed: cache.clock }
    roomy
      { entries = Map.insert key loaded roomy.entries
      , evictionOrder = Set.insert (rank key loaded) roomy.evictionOrder
      , clock = roomy.clock + 1
      , misses = roomy.misses + 1
      , servedChecksum = checksumStep roomy.servedChecksum loaded.value
      }

-- | Evicts one entry if the cache is full.
makeRoom :: Cache -> Cache
makeRoom cache
  | Map.size cache.entries < cache.capacity = cache
  | otherwise = case Set.findMin cache.evictionOrder of
      Nothing -> cache
      Just victim@(_ /\ _ /\ key) -> cache
        { entries = Map.delete key cache.entries
        , evictionOrder = Set.delete victim cache.evictionOrder
        , evictions = cache.evictions + 1
        , evictedChecksum = checksumStep cache.evictedChecksum key
        }

rank :: Int -> Entry -> Rank
rank key entry = entry.uses /\ entry.lastUsed /\ key

slowStoreValue :: Int -> Int
slowStoreValue key = (key * 7919 + 13) `mod` 1000003

------------------------------------------------------------------------------------------------
-- The trace

-- | Small keys are asked for far more often than large ones, and in the second half every key
-- | moves up by 3000, so what was popular goes stale.
requestTrace :: Int -> Array Int
requestTrace count = Array.mapWithIndex shiftHalfway (drawMany count skewedKey 2024).value
  where
  skewedKey seed = do
    let spread = draw 8192 seed
    draw (spread.value + 1) spread.seed
  shiftHalfway index key = if index >= count / 2 then key + 3000 else key
