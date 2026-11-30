-- | `Services.LogStats` in one pass, the way Go does it: standard input line by line, counts in
-- | Go maps, latencies pushed onto a mutable array. The report is the same.
-- |
-- |   cli-log-stats-tuned [--top 10] [--since 2026-11-30T12:00:00Z] < access.log
module Services.LogStatsTuned where

import Prelude

import Control.Monad.ST.Global (Global, toEffect)
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (un)
import Data.Ord (comparing)
import Data.String as String
import Data.Tuple (fst, snd)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Go.Map (GoMap)
import Go.Map as GoMap
import Go.OS (Arg(..), ExitCode(..), args, exit)
import Go.OS.Stdio as Stdio
import Services.LogStats (Request, parseLine, parseOptions, padLeft)

main :: Effect Unit
main = do
  options <- args <#> map (un Arg) >>> parseOptions
  tally <- newTally
  read <- Stdio.forEachLine (count options.since tally)
  case read of
    Left _ -> log "can't read standard input" *> exit (ExitCode 1)
    Right _ -> report options.top tally >>= log

type Tally =
  { lines :: Ref Int
  , malformed :: Ref Int
  , bytes :: Ref Int
  , byClass :: GoMap String Int
  , byMethod :: GoMap String Int
  , byRoute :: GoMap String Int
  , serverErrors :: GoMap String Int
  , latencies :: STArray Global Int
  }

newTally :: Effect Tally
newTally = ado
  lines <- Ref.new 0
  malformed <- Ref.new 0
  bytes <- Ref.new 0
  byClass <- GoMap.new
  byMethod <- GoMap.new
  byRoute <- GoMap.new
  serverErrors <- GoMap.new
  latencies <- STArray.new # toEffect
  in { lines, malformed, bytes, byClass, byMethod, byRoute, serverErrors, latencies }

count :: String -> Tally -> String -> Effect Unit
count since tally line = do
  Ref.modify_ (_ + 1) tally.lines
  case parseLine line of
    Nothing -> Ref.modify_ (_ + 1) tally.malformed
    Just request | request.time >= since -> countRequest request
    Just _ -> pure unit
  where
  countRequest :: Request -> Effect Unit
  countRequest request = do
    bump (show (request.status / 100) <> "xx") tally.byClass
    bump request.method tally.byMethod
    bump request.route tally.byRoute
    when (request.status >= 500) (bump request.route tally.serverErrors)
    Ref.modify_ (_ + request.bytes) tally.bytes
    void (STArray.push request.latency tally.latencies # toEffect)

bump :: String -> GoMap String Int -> Effect Unit
bump = GoMap.alter (fromMaybe 0 >>> (_ + 1) >>> Just)

report :: Int -> Tally -> Effect String
report top tally = do
  lines <- Ref.read tally.lines
  malformed <- Ref.read tally.malformed
  bytes <- Ref.read tally.bytes
  latencies <- STArray.unsafeFreeze tally.latencies # toEffect <#> Array.sort
  classes <- GoMap.entries tally.byClass
  methods <- GoMap.entries tally.byMethod
  routes <- GoMap.entries tally.byRoute
  errors <- GoMap.entries tally.serverErrors
  let percentile rank = fromMaybe 0 (Array.index latencies (max 0 ((Array.length latencies * rank + 99) / 100 - 1)))
  pure $ String.joinWith "\n"
    ( [ "lines " <> show lines <> ", malformed " <> show malformed
      , "requests " <> show (Array.length latencies) <> ", bytes " <> show bytes
      , "status " <> counts classes
      , "methods " <> counts methods
      , "latency us p50 " <> show (percentile 50) <> ", p90 " <> show (percentile 90) <> ", p99 " <> show (percentile 99) <> ", max " <> show (percentile 100)
      , "top routes"
      ]
        <> busiest routes
        <> [ "server errors" ]
        <> busiest errors
    )
  where
  counts entries = entries <#> (\(name /\ n) -> name <> " " <> show n) # String.joinWith ", "
  busiest entries = entries
    # Array.sortBy (comparing (negate <<< snd) <> comparing fst)
    # Array.take top
    <#> \(name /\ n) -> "  " <> padLeft 8 (show n) <> "  " <> name
