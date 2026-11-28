-- | 146. LRU Cache, written the way the Go version is: a mutable map from each key to its slot, and
-- | the slots threaded into a doubly linked list by recency, most recent first. The list lives in
-- | arrays preallocated for the whole capacity, with one extra slot as the list's sentinel, so the
-- | front is the slot after the sentinel and the least recently used one the slot before it.
module LC.LruCacheST (main, newCache, get, put, Cache) where

import Prelude

import Control.Monad.ST.Class (liftST)
import Control.Monad.ST.Global (Global)
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Partial as Partial
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import Go.Map (GoMap)
import Go.Map as GoMap
import LC.Input (inputSize)
import LC.LruCache (Operation(..), randomOperations)
import LC.Random (checksumStep)
import Partial.Unsafe (unsafePartial)

main :: Effect Unit
main = do
  log <<< show =<< example
  operationCount <- inputSize 2000000
  cache <- newCache 1500
  checksum <- foldM (perform cache) 0 (randomOperations operationCount)
  log (show checksum)
  where
  perform cache checksum = case _ of
    Get key -> get key cache <#> \found -> checksumStep checksum (found + 1)
    Put key value -> put key value cache $> checksum

-- | LeetCode's example: put 1, put 2, get 1, put 3, get 2, put 4, get 1, get 3, get 4.
example :: Effect (Array Int)
example = do
  cache <- newCache 2
  put 1 1 cache
  put 2 2 cache
  one <- get 1 cache
  put 3 3 cache
  two <- get 2 cache
  put 4 4 cache
  oneAgain <- get 1 cache
  three <- get 3 cache
  four <- get 4 cache
  pure [ one, two, oneAgain, three, four ]

type Cache =
  { capacity :: Int
  , slotByKey :: GoMap Int Int
  , keys :: Slots
  , values :: Slots
  , previous :: Slots
  , following :: Slots
  }

-- | One number per slot, the sentinel's last.
type Slots = STArray Global Int

-- | An empty cache: every link points at the sentinel, which closes the empty list on itself.
newCache :: Int -> Effect Cache
newCache capacity = do
  slotByKey <- GoMap.newWithCapacity capacity
  keys <- unlinked
  values <- unlinked
  previous <- unlinked
  following <- unlinked
  pure { capacity, slotByKey, keys, values, previous, following }
  where
  unlinked = STArray.thaw (Array.replicate (capacity + 1) capacity) # liftST

-- | The value for `key`, or -1 if it is not cached. A hit becomes the most recently used.
get :: Int -> Cache -> Effect Int
get key cache = do
  found <- GoMap.lookup key cache.slotByKey
  case found of
    Nothing -> pure (-1)
    Just slot -> do
      moveToFront cache slot
      at cache.values slot

-- | Caches `value` for `key` as the most recently used, evicting the least recently used key
-- | when a new key finds the cache full.
put :: Int -> Int -> Cache -> Effect Unit
put key value cache = do
  found <- GoMap.lookup key cache.slotByKey
  case found of
    Just slot -> do
      write cache.values slot value
      moveToFront cache slot
    Nothing -> do
      used <- GoMap.size cache.slotByKey
      slot <- if used < cache.capacity then pure used else evictLeastRecentlyUsed cache
      write cache.keys slot key
      write cache.values slot value
      GoMap.insert key slot cache.slotByKey
      linkAtFront cache slot

-- | Frees the slot before the sentinel and hands it back for reuse.
evictLeastRecentlyUsed :: Cache -> Effect Int
evictLeastRecentlyUsed cache = do
  oldest <- at cache.previous (sentinel cache)
  oldestKey <- at cache.keys oldest
  GoMap.delete oldestKey cache.slotByKey
  unlink cache oldest
  pure oldest

moveToFront :: Cache -> Int -> Effect Unit
moveToFront cache slot = do
  unlink cache slot
  linkAtFront cache slot

-- | Joins the slot's neighbours to each other, leaving the slot out of the list.
unlink :: Cache -> Int -> Effect Unit
unlink cache slot = do
  before <- at cache.previous slot
  after <- at cache.following slot
  write cache.following before after
  write cache.previous after before

-- | Puts the slot between the sentinel and the current front.
linkAtFront :: Cache -> Int -> Effect Unit
linkAtFront cache slot = do
  front <- at cache.following (sentinel cache)
  write cache.previous slot (sentinel cache)
  write cache.following slot front
  write cache.previous front slot
  write cache.following (sentinel cache) slot

sentinel :: Cache -> Int
sentinel cache = cache.capacity

at :: Slots -> Int -> Effect Int
at slots slot = unsafePartial (Partial.peek slot slots) # liftST

write :: Slots -> Int -> Int -> Effect Unit
write slots slot number = unsafePartial (Partial.poke slot number slots) # liftST
