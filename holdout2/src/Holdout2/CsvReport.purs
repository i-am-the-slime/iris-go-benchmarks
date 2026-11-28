-- | A sales export as CSV text, with quoted customer names that hold commas and doubled quotes,
-- | parsed back into orders and summed up by region and by product.
module Holdout2.CsvReport (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (Drawn, draw, drawMany)

main :: Effect Unit
main = do
  rowCount <- inputSize 400000
  let rows = parseCsv (salesExport rowCount)
  let orders = Array.mapMaybe toOrder rows
  log ("orders " <> show (Array.length orders) <> ", rejected " <> show (Array.length rows - Array.length orders) <> ", distinct customers " <> show (distinctCustomers orders))
  for_ (Map.toUnfoldable (byRegion orders) :: Array _) \(region /\ total) ->
    log ("region " <> region <> ": " <> show total.orders <> " orders, " <> show total.units <> " units, revenue " <> show total.revenue)
  for_ (topProducts 5 orders) \(product /\ revenue) -> log ("top " <> product <> " revenue " <> show revenue)
  for_ (largestOrder orders) \order -> log ("largest order: " <> order.product <> " for " <> order.customer <> ", " <> show (revenueOf order))
  where
  distinctCustomers orders = Set.size (Set.fromFoldable (orders <#> _.customer))

type Order = { region :: String, product :: String, customer :: String, quantity :: Int, priceCents :: Int }

type RegionTotal = { orders :: Int, units :: Int, revenue :: Int }

toOrder :: Array String -> Maybe Order
toOrder = case _ of
  [ region, product, customer, quantity, price ] -> do
    { region, product, customer, quantity: _, priceCents: _ } <$> Int.fromString quantity <*> Int.fromString price
  _ -> Nothing

revenueOf :: Order -> Int
revenueOf order = order.quantity * order.priceCents

byRegion :: Array Order -> Map String RegionTotal
byRegion = foldl addOrder Map.empty
  where
  addOrder totals order = Map.insertWith combine order.region { orders: 1, units: order.quantity, revenue: revenueOf order } totals
  combine earlier new = { orders: earlier.orders + new.orders, units: earlier.units + new.units, revenue: earlier.revenue + new.revenue }

topProducts :: Int -> Array Order -> Array (String /\ Int)
topProducts count orders = Array.take count (Array.sortBy byRevenueThenName (Map.toUnfoldable revenues))
  where
  revenues = foldl (\totals order -> Map.insertWith (+) order.product (revenueOf order) totals) Map.empty orders
  byRevenueThenName (nameA /\ revenueA) (nameB /\ revenueB) = compare revenueB revenueA <> compare nameA nameB

-- | The first of the orders with the most revenue.
largestOrder :: Array Order -> Maybe Order
largestOrder = foldl keepLarger Nothing
  where
  keepLarger best order = case best of
    Just larger | revenueOf larger >= revenueOf order -> best
    _ -> Just order

------------------------------------------------------------------------------------------------
-- Parsing

parseCsv :: String -> Array (Array String)
parseCsv text = String.split (Pattern "\n") text <#> fields

-- | The fields of one line. A quoted field runs to the next lone quote, and two quotes in it
-- | stand for one.
fields :: String -> Array String
fields line = fieldsFrom 0 []
  where
  fieldsFrom start found = case CodeUnits.charAt start line of
    Just '"' -> do
      let quoted = quotedField (start + 1) []
      continueAfter quoted.end (Array.snoc found quoted.text)
    _ -> do
      let end = fromMaybe (CodeUnits.length line) (CodeUnits.indexOf' (Pattern ",") start line)
      continueAfter end (Array.snoc found (CodeUnits.slice start end line))

  continueAfter end found
    | end < CodeUnits.length line = fieldsFrom (end + 1) found
    | otherwise = found

  quotedField position pieces = case CodeUnits.indexOf' (Pattern "\"") position line of
    Nothing -> { text: String.joinWith "" (Array.snoc pieces (CodeUnits.drop position line)), end: CodeUnits.length line }
    Just quote
      | CodeUnits.charAt (quote + 1) line == Just '"' -> quotedField (quote + 2) (Array.snoc pieces (CodeUnits.slice position (quote + 1) line))
      | otherwise -> { text: String.joinWith "" (Array.snoc pieces (CodeUnits.slice position quote line)), end: quote + 1 }

------------------------------------------------------------------------------------------------
-- The export

salesExport :: Int -> String
salesExport rowCount = String.joinWith "\n" (Array.cons "region,product,customer,quantity,price_cents" (drawMany rowCount salesRow 314).value)

salesRow :: Int -> Drawn String
salesRow seed = do
  let region = draw (Array.length regions) seed
  let product = draw 40 region.seed
  let first = draw (Array.length firstNames) product.seed
  let last = draw (Array.length lastNames) first.seed
  let style = draw 4 last.seed
  let quantity = draw 9 style.seed
  let price = draw 99 quantity.seed
  { value: String.joinWith ","
      [ pick regions region.value
      , "product-" <> show product.value
      , customer style.value (pick firstNames first.value) (pick lastNames last.value)
      , show (quantity.value + 1)
      , show (price.value + 1)
      ]
  , seed: price.seed
  }
  where
  customer style first last = case style of
    0 -> "\"" <> last <> ", " <> first <> "\""
    1 -> "\"" <> first <> " \"\"Ace\"\" " <> last <> "\""
    _ -> first <> " " <> last
  pick names index = fromMaybe "" (Array.index names index)
  regions = [ "north", "south", "east", "west", "central", "online" ]
  firstNames = [ "Ada", "Alan", "Grace", "Edsger", "Barbara", "Donald", "Frances", "John", "Margaret", "Tony", "Leslie", "Radia" ]
  lastNames = [ "Lovelace", "Turing", "Hopper", "Dijkstra", "Liskov", "Knuth", "Allen", "Backus", "Hamilton", "Hoare", "Lamport", "Perlman", "Ritchie", "Kay" ]
