-- | Access-log analysis: render a day of `key=value` log lines, parse them back, skip the
-- | malformed ones, and aggregate per service, status, route and hour.
module Holdout4.LogAggregator (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Ord.Down (Down(..))
import Data.String (Pattern(..))
import Data.String as String
import Data.Tuple (fst, snd)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (randomRows)

type Entry = { hour :: Int, service :: String, status :: Int, latency :: Int, route :: String }

type ServiceStats = { requests :: Int, errors :: Int, totalLatency :: Int, slowest :: Int }

type Report =
  { malformed :: Int
  , services :: Map String ServiceStats
  , statuses :: Map Int Int
  , routes :: Map String Int
  , errorsByHour :: Map Int Int
  }

main :: Effect Unit
main = do
  lineCount <- inputSize 700000
  let report = foldl record emptyReport (logLines lineCount <#> parseLine)
  log ("lines: " <> show lineCount)
  log ("malformed: " <> show report.malformed)
  for_ (Map.toUnfoldable report.services :: Array _) \(service /\ stats) ->
    log (service <> ": " <> show stats.requests <> " requests, " <> show stats.errors <> " errors, avg " <> show (stats.totalLatency / stats.requests) <> " ms, max " <> show stats.slowest <> " ms")
  for_ (Map.toUnfoldable report.statuses :: Array _) \(status /\ count) ->
    log ("status " <> show status <> ": " <> show count)
  for_ (topRoutes 3 report.routes) \(route /\ count) ->
    log ("route " <> route <> ": " <> show count)
  log ("worst hour: " <> worstHour report.errorsByHour)

------------------------------------------------------------------------------------------------
-- Parsing

parseLine :: String -> Maybe Entry
parseLine line = do
  let fields = Map.fromFoldable (Array.mapMaybe keyValue (String.split (Pattern " ") line))
  clock <- Map.lookup "t" fields
  hour <- Int.fromString =<< Array.head (String.split (Pattern ":") clock)
  service <- Map.lookup "service" fields
  status <- Int.fromString =<< Map.lookup "status" fields
  latency <- Int.fromString =<< String.stripSuffix (Pattern "ms") =<< Map.lookup "latency" fields
  path <- Map.lookup "path" fields
  pure { hour, service, status, latency, route: routeOf path }
  where
  keyValue field = String.indexOf (Pattern "=") field <#> \at ->
    String.take at field /\ String.drop (at + 1) field

routeOf :: String -> String
routeOf path = String.joinWith "/" (String.split (Pattern "/") path <#> placeholder)
  where
  placeholder segment
    | isJust (Int.fromString segment) = ":id"
    | otherwise = segment

------------------------------------------------------------------------------------------------
-- Aggregating

emptyReport :: Report
emptyReport = { malformed: 0, services: Map.empty, statuses: Map.empty, routes: Map.empty, errorsByHour: Map.empty }

record :: Report -> Maybe Entry -> Report
record report = case _ of
  Nothing -> report { malformed = report.malformed + 1 }
  Just entry -> report
    { services = Map.alter (Just <<< addTo entry) entry.service report.services
    , statuses = Map.insertWith (+) entry.status 1 report.statuses
    , routes = Map.insertWith (+) entry.route 1 report.routes
    , errorsByHour =
        if isError entry then Map.insertWith (+) entry.hour 1 report.errorsByHour
        else report.errorsByHour
    }
  where
  addTo entry existing = do
    let stats = fromMaybe { requests: 0, errors: 0, totalLatency: 0, slowest: 0 } existing
    { requests: stats.requests + 1
    , errors: stats.errors + if isError entry then 1 else 0
    , totalLatency: stats.totalLatency + entry.latency
    , slowest: max stats.slowest entry.latency
    }

isError :: Entry -> Boolean
isError entry = entry.status >= 500

topRoutes :: Int -> Map String Int -> Array (String /\ Int)
topRoutes count routes = Array.take count (Array.sortBy byCountThenName (Map.toUnfoldable routes))
  where
  byCountThenName = comparing (Down <<< snd) <> comparing fst

worstHour :: Map Int Int -> String
worstHour errors = case foldlWithIndex worse Nothing errors of
  Just (hour /\ count) -> show hour <> ":00 with " <> show count <> " errors"
  Nothing -> "none"
  where
  worse hour best count = case best of
    Just (_ /\ bestCount) | bestCount >= count -> best
    _ -> Just (hour /\ count)

------------------------------------------------------------------------------------------------
-- The log itself

logLines :: Int -> Array String
logLines count = randomRows 77 count 5 1000000 <#> case _ of
  [ clock, service, status, latency, path ] -> do
    let statusCode = statusFrom status
    "t=" <> clockFrom clock
      <> " service=" <> serviceFrom service
      <> (if path `mod` 211 == 0 then "" else " status=" <> show statusCode)
      <> " latency=" <> latencyFrom latency statusCode
      <> " path=" <> pathFrom path
  _ -> ""
  where
  clockFrom seconds = pad (seconds `mod` 86400 / 3600) <> ":" <> pad (seconds `mod` 3600 / 60) <> ":" <> pad (seconds `mod` 60)
  pad n = if n < 10 then "0" <> show n else show n
  serviceFrom n = fromMaybe "unknown" (Array.index services (n `mod` Array.length services))
  services = [ "auth", "billing", "search", "catalog", "cart", "shipping" ]
  statusFrom n
    | n `mod` 100 < 80 = 200
    | n `mod` 100 < 88 = 404
    | n `mod` 100 < 92 = 301
    | n `mod` 100 < 97 = 500
    | otherwise = 503
  latencyFrom n status
    | n `mod` 97 == 0 = "slow"
    | status >= 500 = show (1005 + n `mod` 2000) <> "ms"
    | otherwise = show (5 + n `mod` 2000) <> "ms"
  pathFrom n
    | n `mod` 10 == 0 = "/health"
    | otherwise = "/api/" <> fromMaybe "" (Array.index resources ((n / 10) `mod` 4)) <> "/" <> show ((n / 40) `mod` 10000)
  resources = [ "users", "orders", "items", "carts" ]
