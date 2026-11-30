-- | A read-through cache in front of a slow store: entries expire after a time to live, and
-- | when the cache is full the least recently used entry makes room.
module Holdout4.TtlCache (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (checksumStep, randomRows)

type Key = Int

type Entry = { value :: Int, expiresAt :: Int, lastUsed :: Int }

type Stats = { hits :: Int, misses :: Int, expired :: Int, evicted :: Int, writes :: Int, invalidated :: Int, readChecksum :: Int }

type Cache =
  { entries :: Map Key Entry
  , recency :: Map Int Key
  , stats :: Stats
  }

data Request
  = Read Key
  | Write Key Int
  | Invalidate Key

main :: Effect Unit
main = do
  requestCount <- inputSize 4500000
  let cache = foldl serve emptyCache (Array.mapWithIndex (\now request -> now /\ request) (requests requestCount))
  log ("requests: " <> show requestCount)
  log ("hits: " <> show cache.stats.hits)
  log ("misses: " <> show cache.stats.misses)
  log ("expired: " <> show cache.stats.expired)
  log ("evicted: " <> show cache.stats.evicted)
  log ("writes: " <> show cache.stats.writes)
  log ("invalidated: " <> show cache.stats.invalidated)
  log ("cached at the end: " <> show (Map.size cache.entries))
  log ("read checksum: " <> show cache.stats.readChecksum)
  where
  serve cache (now /\ request) = handle now request cache

capacity :: Int
capacity = 4096

timeToLive :: Int
timeToLive = 20000

emptyCache :: Cache
emptyCache =
  { entries: Map.empty
  , recency: Map.empty
  , stats: { hits: 0, misses: 0, expired: 0, evicted: 0, writes: 0, invalidated: 0, readChecksum: 0 }
  }

handle :: Int -> Request -> Cache -> Cache
handle now request cache = case request of
  Read key -> case Map.lookup key cache.entries of
    Just entry
      | entry.expiresAt > now -> touch key entry (countRead entry.value cache { stats = cache.stats { hits = cache.stats.hits + 1 } })
      | otherwise -> load key (forget key entry cache { stats = cache.stats { expired = cache.stats.expired + 1 } })
    Nothing -> load key cache
  Write key value -> store key value cache { stats = cache.stats { writes = cache.stats.writes + 1 } }
  Invalidate key -> case Map.lookup key cache.entries of
    Just entry -> forget key entry cache { stats = cache.stats { invalidated = cache.stats.invalidated + 1 } }
    Nothing -> cache
  where
  touch key entry c = c
    { entries = Map.insert key entry { lastUsed = now } c.entries
    , recency = Map.insert now key (Map.delete entry.lastUsed c.recency)
    }

  load key c = do
    let value = slowStore key now
    countRead value (store key value c { stats = c.stats { misses = c.stats.misses + 1 } })

  store key value c = case Map.lookup key c.entries of
    Just old -> insertEntry key value (forget key old c)
    Nothing
      | Map.size c.entries >= capacity -> insertEntry key value (evictLeastRecent c)
      | otherwise -> insertEntry key value c

  insertEntry key value c = c
    { entries = Map.insert key { value, expiresAt: now + timeToLive, lastUsed: now } c.entries
    , recency = Map.insert now key c.recency
    }

  countRead value c = c { stats = c.stats { readChecksum = checksumStep c.stats.readChecksum value } }

forget :: Key -> Entry -> Cache -> Cache
forget key entry cache = cache
  { entries = Map.delete key cache.entries
  , recency = Map.delete entry.lastUsed cache.recency
  }

evictLeastRecent :: Cache -> Cache
evictLeastRecent cache = case Map.findMin cache.recency of
  Just { key: tick, value: key } -> cache
    { entries = Map.delete key cache.entries
    , recency = Map.delete tick cache.recency
    , stats = cache.stats { evicted = cache.stats.evicted + 1 }
    }
  Nothing -> cache

slowStore :: Key -> Int -> Int
slowStore key now = (key * 31 + now / 1000) `mod` 10007

requests :: Int -> Array Request
requests count = randomRows 99 count 3 1000000 <#> case _ of
  [ kind, which, value ] -> do
    let key = if which `mod` 4 == 0 then which `mod` 50000 else which `mod` 3000
    if kind `mod` 100 < 85 then Read key
    else if kind `mod` 100 < 97 then Write key (value `mod` 10007)
    else Invalidate key
  _ -> Read 0
