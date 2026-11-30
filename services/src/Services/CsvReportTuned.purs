-- | `Services.CsvReport` in one pass, as Go does it: standard input line by line into Go maps of
-- | totals, nothing kept per row. The report is the same.
-- |
-- |   cli-csv-report-tuned [--top 10] [--since 2026-01-01] < sales.csv
module Services.CsvReportTuned where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (un)
import Data.Ord (comparing)
import Data.String (Pattern(..))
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
import Services.CsvReport (Sale, Totals, addTotals, average, parseOptions, parseRow, totalsOf)
import Services.LogStats (padLeft)
import Services.TreeScan (padRight)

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
  , skipped :: Ref Int
  , byRegion :: GoMap String Totals
  , byProduct :: GoMap String Totals
  }

newTally :: Effect Tally
newTally = ado
  lines <- Ref.new 0
  skipped <- Ref.new 0
  byRegion <- GoMap.new
  byProduct <- GoMap.new
  in { lines, skipped, byRegion, byProduct }

-- | The first line is the header.
count :: String -> Tally -> String -> Effect Unit
count since tally line = do
  seen <- Ref.modify (_ + 1) tally.lines
  when (seen > 1) case parseRow line of
    Nothing -> Ref.modify_ (_ + 1) tally.skipped
    Just sale | sale.date >= since -> addSale sale
    Just _ -> pure unit
  where
  addSale :: Sale -> Effect Unit
  addSale sale = do
    GoMap.alter (add sale) sale.region tally.byRegion
    GoMap.alter (add sale) (sale.region <> "," <> sale.product) tally.byProduct
  add sale = maybe (totalsOf sale) (addTotals (totalsOf sale)) >>> Just

report :: Int -> Tally -> Effect String
report top tally = do
  lines <- Ref.read tally.lines
  skipped <- Ref.read tally.skipped
  regions <- GoMap.entries tally.byRegion
  products <- GoMap.entries tally.byProduct
  let topProducts = products # Array.sortBy (comparing (negate <<< _.revenue <<< snd) <> comparing fst) # Array.take top
  pure $ String.joinWith "\n"
    ( [ "rows " <> show (lines - 1) <> ", skipped " <> show skipped <> ", groups " <> show (Array.length products) <> ", revenue " <> show (sum (regions <#> snd >>> _.revenue))
      , "by region"
      ]
        <> (regions <#> \(region /\ totals) -> "  " <> padRight 8 region <> " " <> columns totals)
        <> [ "top products" ]
        <> (topProducts <#> \(key /\ totals) -> "  " <> regionAndProduct key <> " " <> columns totals)
    )
  where
  regionAndProduct key = case String.split (Pattern ",") key of
    [ region, product ] -> padRight 8 region <> " " <> padRight 12 product
    _ -> key
  columns totals = padLeft 8 (show totals.rows) <> " " <> padLeft 10 (show totals.units) <> " " <> padLeft 14 (show totals.revenue) <> " " <> padLeft 8 (average totals)
