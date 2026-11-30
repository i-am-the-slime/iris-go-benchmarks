-- | Reads an access log and reports requests by status class, method and route, bytes sent and
-- | latency percentiles.
-- |
-- |   cli-log-stats --input access.log [--top 10] [--since 2026-11-30T12:00:00Z]
module Services.LogStats where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (sum)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Newtype (un)
import Data.Ord (comparing)
import Data.String (Pattern(..))
import Data.String as String
import Data.Tuple (fst, snd)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Go.FilePath (FilePath(..))
import Go.OS (Arg(..), ExitCode(..), args, exit, readFile)
import Go.OS.Stdio as Stdio

main :: Effect Unit
main = do
  options <- args <#> map (un Arg) >>> parseOptions
  text <- readInput options.input
  let lines = linesOf text
  let parsed = lines <#> parseLine
  let requests = Array.catMaybes parsed # Array.filter (\request -> request.time >= options.since)
  log (report options.top { lines: Array.length lines, malformed: Array.length (Array.filter isNothing parsed), requests })

type Options = { input :: String, top :: Int, since :: String }

parseOptions :: Array String -> Options
parseOptions = go { input: "-", top: 10, since: "" }
  where
  go options = case _ of
    [] -> options
    given -> case Array.take 2 given of
      [ "--input", path ] -> go options { input = path } (Array.drop 2 given)
      [ "--top", count ] -> go options { top = fromMaybe options.top (Int.fromString count) } (Array.drop 2 given)
      [ "--since", time ] -> go options { since = time } (Array.drop 2 given)
      _ -> go options (Array.drop 1 given)

readInput :: String -> Effect String
readInput = case _ of
  "-" -> Stdio.readAll >>= orExit show
  path -> readFile (FilePath path) >>= orExit show

orExit :: forall error a. (error -> String) -> Either error a -> Effect a
orExit describe = case _ of
  Right value -> pure value
  Left error -> log (describe error) *> exit (ExitCode 1)

-- Reading lines: `time method path status bytes latency user`.

type Request = { time :: String, method :: String, route :: String, status :: Int, bytes :: Int, latency :: Int }

linesOf :: String -> Array String
linesOf text = String.split (Pattern "\n") text # dropFinalEmpty
  where
  dropFinalEmpty lines = if Array.last lines == Just "" then Array.dropEnd 1 lines else lines

parseLine :: String -> Maybe Request
parseLine line = case String.split (Pattern " ") line # Array.filter (_ /= "") of
  [ time, method, path, status, bytes, latency, _user ] -> do
    { time, method, route: routeOf path, status: _, bytes: _, latency: _ } <$> Int.fromString status <*> Int.fromString bytes <*> Int.fromString latency
  _ -> Nothing

-- | The path with its numbers replaced by `:id`.
routeOf :: String -> String
routeOf path = String.split (Pattern "/") path <#> idIfNumber # String.joinWith "/"
  where
  idIfNumber segment = if Int.fromString segment == Nothing then segment else ":id"

-- The report.

report :: Int -> { lines :: Int, malformed :: Int, requests :: Array Request } -> String
report top { lines, malformed, requests } = String.joinWith "\n"
  ( [ "lines " <> show lines <> ", malformed " <> show malformed
    , "requests " <> show (Array.length requests) <> ", bytes " <> show (sum (requests <#> _.bytes))
    , "status " <> counts (countBy statusClass requests)
    , "methods " <> counts (countBy _.method requests)
    , "latency us p50 " <> show (percentile 50) <> ", p90 " <> show (percentile 90) <> ", p99 " <> show (percentile 99) <> ", max " <> show (percentile 100)
    , "top routes"
    ]
      <> busiest (countBy _.route requests)
      <> [ "server errors" ]
      <> busiest (countBy _.route (Array.filter (\request -> request.status >= 500) requests))
  )
  where
  latencies = requests <#> _.latency # Array.sort
  percentile rank = fromMaybe 0 (Array.index latencies (max 0 ((Array.length latencies * rank + 99) / 100 - 1)))
  statusClass request = show (request.status / 100) <> "xx"
  counts byName = Map.toUnfoldable byName <#> (\(name /\ count) -> name <> " " <> show count) # String.joinWith ", "
  busiest byName = Map.toUnfoldable byName
    # Array.sortBy (comparing (negate <<< snd) <> comparing fst)
    # Array.take top
    <#> \(name /\ count) -> "  " <> padLeft 8 (show count) <> "  " <> name

countBy :: forall a. (a -> String) -> Array a -> Map String Int
countBy key items = Map.fromFoldableWith (+) (items <#> \item -> key item /\ 1)

padLeft :: Int -> String -> String
padLeft width text = String.joinWith "" (Array.replicate (width - String.length text) " ") <> text
