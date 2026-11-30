-- | A sales report from two CSV exports: orders joined to customers, grouped by region and
-- | product category, with orphaned and malformed rows counted instead of crashing.
module Holdout4.SalesJoin (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_, sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String as String
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (randomRows)

type Customer = { id :: Int, name :: String, region :: String, tier :: String }

type Order = { id :: Int, customer :: Int, product :: String, quantity :: Int, unitCents :: Int }

type Totals = { revenue :: Int, orders :: Int }

type Report =
  { byRegionAndCategory :: Map (String /\ String) Totals
  , buyers :: Map String (Set Int)
  , byTier :: Map String Int
  , orphans :: Int
  }

main :: Effect Unit
main = do
  orderCount <- inputSize 700000
  let customerRows = csvRows (customersCsv customerCount)
  let orderRows = csvRows (ordersCsv orderCount)
  let customers = Map.fromFoldable (Array.mapMaybe parseCustomer customerRows <#> \customer -> customer.id /\ customer)
  let orders = Array.mapMaybe parseOrder orderRows
  let report = foldl (addOrder customers) emptyReport orders
  log ("customers: " <> show (Map.size customers) <> " of " <> show (Array.length customerRows) <> " rows")
  log ("orders: " <> show (Array.length orders) <> " of " <> show (Array.length orderRows) <> " rows")
  log ("orphaned orders: " <> show report.orphans)
  for_ (Map.toUnfoldable report.buyers :: Array _) \(region /\ buyers) ->
    log (region <> ": " <> show (Set.size buyers) <> " buyers, revenue " <> show (regionRevenue region report) <> ", best category " <> bestCategory region report)
  for_ (Map.toUnfoldable report.byTier :: Array _) \(tier /\ revenue) ->
    log ("tier " <> tier <> ": " <> show revenue)
  log ("gold share: " <> show (fromMaybe 0 (Map.lookup "gold" report.byTier) / max 1 (sum report.byTier / 1000)) <> " per mille")
  where
  customerCount = 20000

csvRows :: String -> Array String
csvRows = Array.drop 1 <<< String.split (Pattern "\n")

parseCustomer :: String -> Maybe Customer
parseCustomer line = case String.split (Pattern ",") line of
  [ id, name, region, tier ] -> Int.fromString id <#> \parsed -> { id: parsed, name, region, tier }
  _ -> Nothing

parseOrder :: String -> Maybe Order
parseOrder line = case String.split (Pattern ",") line of
  [ id, customer, product, quantity, unitCents ] -> ado
    parsedId <- Int.fromString id
    parsedCustomer <- Int.fromString customer
    parsedQuantity <- Int.fromString quantity
    parsedCents <- Int.fromString unitCents
    in { id: parsedId, customer: parsedCustomer, product, quantity: parsedQuantity, unitCents: parsedCents }
  _ -> Nothing

emptyReport :: Report
emptyReport = { byRegionAndCategory: Map.empty, buyers: Map.empty, byTier: Map.empty, orphans: 0 }

addOrder :: Map Int Customer -> Report -> Order -> Report
addOrder customers report order = case Map.lookup order.customer customers of
  Nothing -> report { orphans = report.orphans + 1 }
  Just customer -> report
    { byRegionAndCategory = Map.insertWith addTotals (customer.region /\ categoryOf order.product) { revenue, orders: 1 } report.byRegionAndCategory
    , buyers = Map.insertWith Set.union customer.region (Set.singleton customer.id) report.buyers
    , byTier = Map.insertWith (+) customer.tier revenue report.byTier
    }
  where
  revenue = order.quantity * order.unitCents
  addTotals a b = { revenue: a.revenue + b.revenue, orders: a.orders + b.orders }

categoryOf :: String -> String
categoryOf product = case String.indexOf (Pattern "-") product of
  Just at -> String.take at product
  Nothing -> product

regionRevenue :: String -> Report -> Int
regionRevenue region report = sum (Map.filterKeys (\(r /\ _) -> r == region) report.byRegionAndCategory <#> _.revenue)

bestCategory :: String -> Report -> String
bestCategory region report = case foldlWithIndex better Nothing report.byRegionAndCategory of
  Just (category /\ totals) -> category <> " (" <> show totals.orders <> " orders)"
  Nothing -> "none"
  where
  better (r /\ category) best totals
    | r /= region = best
    | otherwise = case best of
        Just (_ /\ bestTotals) | bestTotals.revenue >= totals.revenue -> best
        _ -> Just (category /\ totals)

------------------------------------------------------------------------------------------------
-- The exports

customersCsv :: Int -> String
customersCsv count = String.joinWith "\n" (Array.cons "id,name,region,tier" (Array.mapWithIndex row (randomRows 7 count 2 1000000)))
  where
  row id = case _ of
    [ region, tier ]
      | id `mod` 997 == 0 -> show id <> ",customer-" <> show id <> "," <> pick regions region
      | otherwise -> show id <> ",customer-" <> show id <> "," <> pick regions region <> "," <> pick tiers tier
    _ -> ""
  regions = [ "north", "south", "east", "west", "central" ]
  tiers = [ "bronze", "bronze", "bronze", "silver", "silver", "gold" ]

ordersCsv :: Int -> String
ordersCsv count = String.joinWith "\n" (Array.cons "order,customer,product,quantity,unit_cents" (Array.mapWithIndex row (randomRows 8 count 4 1000000)))
  where
  row id = case _ of
    [ customer, product, quantity, cents ] -> String.joinWith ","
      [ show (100000 + id)
      , show (customer `mod` 20500)
      , pick categories product <> "-" <> show ((product / 5) `mod` 40)
      , if quantity `mod` 613 == 0 then "n/a" else show (1 + quantity `mod` 5)
      , show (1 + cents `mod` 400)
      ]
    _ -> ""
  categories = [ "widget", "gadget", "gizmo", "doohickey", "sprocket" ]

pick :: Array String -> Int -> String
pick options n = fromMaybe "" (Array.index options (n `mod` Array.length options))
