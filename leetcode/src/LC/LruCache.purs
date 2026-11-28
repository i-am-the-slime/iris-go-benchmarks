-- | 146. LRU Cache — the entries by key, and their keys by when they were last used, so the
-- | least recently used one is the smallest time.
module LC.LruCache (main, emptyCache, get, put, Cache, Entry, Operation(..), randomOperations) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show example)
  operationCount <- inputSize 2000000
  log (show (foldl perform { cache: emptyCache 1500, checksum: 0 } (randomOperations operationCount)).checksum)
  where
  perform { cache, checksum } = case _ of
    Get key -> do
      let found /\ touched = get key cache
      { cache: touched, checksum: checksumStep checksum (fromMaybe (-1) found + 1) }
    Put key value -> { cache: put key value cache, checksum }

-- | LeetCode's example: put 1, put 2, get 1, put 3, get 2, put 4, get 1, get 3, get 4.
example :: Array Int
example = do
  let cache = put 2 2 (put 1 1 (emptyCache 2))
  let one /\ afterOne = get 1 cache
  let two /\ afterTwo = get 2 (put 3 3 afterOne)
  let afterFour = put 4 4 afterTwo
  let oneAgain /\ _ = get 1 afterFour
  let three /\ _ = get 3 afterFour
  let four /\ _ = get 4 afterFour
  [ one, two, oneAgain, three, four ] <#> fromMaybe (-1)

type Cache = { capacity :: Int, clock :: Int, entries :: Map Int Entry, keysByLastUse :: Map Int Int }

type Entry = { value :: Int, lastUsed :: Int }

emptyCache :: Int -> Cache
emptyCache capacity = { capacity, clock: 0, entries: Map.empty, keysByLastUse: Map.empty }

get :: Int -> Cache -> Maybe Int /\ Cache
get key cache = case Map.lookup key cache.entries of
  Nothing -> Nothing /\ cache
  Just entry -> Just entry.value /\ remember key entry.value (forgetUse entry cache)

put :: Int -> Int -> Cache -> Cache
put key value cache = case Map.lookup key cache.entries of
  Just entry -> remember key value (forgetUse entry cache)
  Nothing
    | Map.size cache.entries < cache.capacity -> remember key value cache
    | otherwise -> remember key value (evictLeastRecentlyUsed cache)

remember :: Int -> Int -> Cache -> Cache
remember key value cache = cache
  { clock = cache.clock + 1
  , entries = Map.insert key { value, lastUsed: cache.clock } cache.entries
  , keysByLastUse = Map.insert cache.clock key cache.keysByLastUse
  }

forgetUse :: Entry -> Cache -> Cache
forgetUse { lastUsed } cache = cache { keysByLastUse = Map.delete lastUsed cache.keysByLastUse }

evictLeastRecentlyUsed :: Cache -> Cache
evictLeastRecentlyUsed cache = case Map.findMin cache.keysByLastUse of
  Nothing -> cache
  Just { key: lastUsed, value: key } -> cache { entries = Map.delete key cache.entries, keysByLastUse = Map.delete lastUsed cache.keysByLastUse }

data Operation = Get Int | Put Int Int

-- | Four in ten operations are gets, over 4 000 keys for a cache that holds 1 500.
randomOperations :: Int -> Array Operation
randomOperations count = Array.zipWith ($) (Array.zipWith operation (randomInts 1 count 10) (randomInts 2 count 4000)) (randomInts 3 count 1000000)
  where
  operation kind key value = if kind < 4 then Get key else Put key value
