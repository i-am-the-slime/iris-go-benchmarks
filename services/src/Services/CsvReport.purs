-- | Reads a sales CSV, groups the rows by region and by region and product, and prints the
-- | totals per region and the products that made the most revenue.
-- |
-- |   cli-csv-report --input sales.csv [--top 10] [--since 2026-01-01]
module Services.CsvReport where

import Prelude

import Data.Array as Array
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
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Go.FilePath (FilePath(..))
import Go.OS (Arg(..), args, readFile)
import Services.LogStats (linesOf, orExit, padLeft)
import Services.TreeScan (padRight)

main :: Effect Unit
main = do
  options <- args <#> map (un Arg) >>> parseOptions
  text <- readFile (FilePath options.input) >>= orExit show
  let rows = linesOf text # Array.drop 1 <#> parseRow
  let sales = Array.catMaybes rows # Array.filter (\sale -> sale.date >= options.since)
  log (report options.top { rows: Array.length rows, skipped: Array.length (Array.filter isNothing rows), sales })

type Options = { input :: String, top :: Int, since :: String }

parseOptions :: Array String -> Options
parseOptions = go { input: "sales.csv", top: 10, since: "" }
  where
  go options = case _ of
    [] -> options
    given -> case Array.take 2 given of
      [ "--input", path ] -> go options { input = path } (Array.drop 2 given)
      [ "--top", count ] -> go options { top = fromMaybe options.top (Int.fromString count) } (Array.drop 2 given)
      [ "--since", date ] -> go options { since = date } (Array.drop 2 given)
      _ -> go options (Array.drop 1 given)

type Sale = { date :: String, region :: String, product :: String, units :: Int, revenue :: Int }

-- | `date,region,store,product,channel,units,unit_cents,discount_pct`
parseRow :: String -> Maybe Sale
parseRow line = case String.split (Pattern ",") line of
  [ date, region, _store, product, _channel, units, unitCents, discount ] -> do
    sale <- { units: _, unitCents: _, discount: _ } <$> Int.fromString units <*> Int.fromString unitCents <*> Int.fromString discount
    pure { date, region, product, units: sale.units, revenue: sale.units * sale.unitCents * (100 - sale.discount) / 100 }
  _ -> Nothing

type Totals = { rows :: Int, units :: Int, revenue :: Int }

totalsOf :: Sale -> Totals
totalsOf sale = { rows: 1, units: sale.units, revenue: sale.revenue }

addTotals :: Totals -> Totals -> Totals
addTotals a b = { rows: a.rows + b.rows, units: a.units + b.units, revenue: a.revenue + b.revenue }

report :: Int -> { rows :: Int, skipped :: Int, sales :: Array Sale } -> String
report top { rows, skipped, sales } = String.joinWith "\n"
  ( [ "rows " <> show rows <> ", skipped " <> show skipped <> ", groups " <> show (Map.size byProduct) <> ", revenue " <> show (sum (Map.values byRegion <#> _.revenue))
    , "by region"
    ]
      <> (Map.toUnfoldable byRegion <#> \(region /\ totals) -> "  " <> padRight 8 region <> " " <> columns totals)
      <> [ "top products" ]
      <> (topProducts <#> \((region /\ product) /\ totals) -> "  " <> padRight 8 region <> " " <> padRight 12 product <> " " <> columns totals)
  )
  where
  byRegion :: Map String Totals
  byRegion = Map.fromFoldableWith addTotals (sales <#> \sale -> sale.region /\ totalsOf sale)
  byProduct :: Map (String /\ String) Totals
  byProduct = Map.fromFoldableWith addTotals (sales <#> \sale -> (sale.region /\ sale.product) /\ totalsOf sale)
  topProducts = Map.toUnfoldable byProduct # Array.sortBy (comparing (negate <<< _.revenue <<< snd) <> comparing fst) # Array.take top
  columns totals = padLeft 8 (show totals.rows) <> " " <> padLeft 10 (show totals.units) <> " " <> padLeft 14 (show totals.revenue) <> " " <> padLeft 8 (average totals)

-- | Units per row with two decimals, rounded down.
average :: Totals -> String
average { rows, units } = show (hundredths / 100) <> "." <> (if hundredths `mod` 100 < 10 then "0" else "") <> show (hundredths `mod` 100)
  where
  hundredths = units * 100 / rows
