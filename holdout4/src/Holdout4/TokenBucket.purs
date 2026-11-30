-- | An API rate limiter: every client has a token bucket sized by its plan, and a global
-- | per-second window protects the backend as a whole.
module Holdout4.TokenBucket (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (randomRows)

data Tier = Free | Pro | Enterprise

derive instance Eq Tier
derive instance Ord Tier

instance Show Tier where
  show = case _ of
    Free -> "free"
    Pro -> "pro"
    Enterprise -> "enterprise"

class Plan a where
  burst :: a -> Int
  tokensPerSecond :: a -> Int

instance Plan Tier where
  burst = case _ of
    Free -> 5
    Pro -> 20
    Enterprise -> 100
  tokensPerSecond = case _ of
    Free -> 2
    Pro -> 10
    Enterprise -> 50

type Request = { at :: Int, client :: Int, cost :: Int }

-- | Tokens are counted in thousandths, so refilling per millisecond stays whole.
type Bucket = { milliTokens :: Int, updatedAt :: Int }

type Limiter =
  { buckets :: Map Int Bucket
  , window :: { second :: Int, used :: Int }
  , allowed :: Map Tier Int
  , denied :: Map Tier Int
  , throttled :: Int
  , denialsByClient :: Map Int Int
  }

main :: Effect Unit
main = do
  requestCount <- inputSize 9000000
  let limiter = foldl decide emptyLimiter (requests requestCount)
  log ("requests: " <> show requestCount)
  for_ [ Free, Pro, Enterprise ] \tier ->
    log (show tier <> ": " <> show (countFor tier limiter.allowed) <> " allowed, " <> show (countFor tier limiter.denied) <> " denied")
  log ("throttled globally: " <> show limiter.throttled)
  log ("clients with denials: " <> show (Map.size limiter.denialsByClient))
  case foldlWithIndex worst Nothing limiter.denialsByClient of
    Just (client /\ times) -> log ("most denied: client " <> show client <> " (" <> show (tierOf client) <> ") " <> show times <> " times")
    Nothing -> log "most denied: nobody"
  where
  countFor tier counts = fromMaybe 0 (Map.lookup tier counts)
  worst client best times = case best of
    Just (_ /\ most) | most >= times -> best
    _ -> Just (client /\ times)

globalLimitPerSecond :: Int
globalLimitPerSecond = 900

emptyLimiter :: Limiter
emptyLimiter = { buckets: Map.empty, window: { second: 0, used: 0 }, allowed: Map.empty, denied: Map.empty, throttled: 0, denialsByClient: Map.empty }

decide :: Limiter -> Request -> Limiter
decide limiter request
  = if overGlobalLimit then throttle else if affordable then admit else deny
  where
  overGlobalLimit = currentWindow.used >= globalLimitPerSecond
  affordable = refilled.milliTokens >= request.cost * 1000
  throttle = limiter { window = currentWindow, throttled = limiter.throttled + 1 }
  admit = limiter
      { window = currentWindow { used = currentWindow.used + 1 }
      , buckets = Map.insert request.client refilled { milliTokens = refilled.milliTokens - request.cost * 1000 } limiter.buckets
      , allowed = Map.insertWith (+) tier 1 limiter.allowed
      }
  deny = limiter
      { window = currentWindow { used = currentWindow.used + 1 }
      , buckets = Map.insert request.client refilled limiter.buckets
      , denied = Map.insertWith (+) tier 1 limiter.denied
      , denialsByClient = Map.insertWith (+) request.client 1 limiter.denialsByClient
      }
  tier = tierOf request.client
  second = request.at / 1000
  currentWindow = if second == limiter.window.second then limiter.window else { second, used: 0 }
  refilled = case Map.lookup request.client limiter.buckets of
    Nothing -> { milliTokens: burst tier * 1000, updatedAt: request.at }
    Just bucket -> refill tier request.at bucket

refill :: forall plan. Plan plan => plan -> Int -> Bucket -> Bucket
refill plan now bucket =
  { milliTokens: min (burst plan * 1000) (bucket.milliTokens + (now - bucket.updatedAt) * tokensPerSecond plan)
  , updatedAt: now
  }

tierOf :: Int -> Tier
tierOf client = case client `mod` 10 of
  0 -> Enterprise
  1 -> Pro
  2 -> Pro
  3 -> Pro
  _ -> Free

requests :: Int -> Array Request
requests count = Array.scanl next { at: 0, client: 0, cost: 0 } (randomRows 555 count 3 1000000)
  where
  next previous = case _ of
    [ gap, who, cost ] ->
      { at: previous.at + gap `mod` 3
      , client: if who `mod` 5 == 0 then (who / 5) `mod` 30 else who `mod` 3000
      , cost: 1 + cost `mod` 3
      }
    _ -> previous
