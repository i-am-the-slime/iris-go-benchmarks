-- | Serves `Services.Pricing`: prices orders and streams price lists, over gRPC, gRPC-Web and
-- | Connect on one port.
module Services.PricingServer where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sum)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (fromMaybe, maybe)
import Data.Newtype (un)
import Data.String (Pattern(..))
import Data.String as String
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Go.IO (launchIO_)
import Go.IO.Console (log)
import Go.OS (Arg(..), args)
import Services.Pricing (Listing, Pricing, Quoting, Tier(..))
import Yoga.Connect.Om (Handler, Host(..), Port(..), ask, createServer, handle, listen, registerService, reject)
import Yoga.OmIO.Strom as Strom

main :: Effect Unit
main = do
  port <- args <#> \given -> fromMaybe 8096 (Array.head given >>= un Arg >>> Int.fromString)
  server <- createServer
  registerService @Pricing { quote, priceList } server
  launchIO_ do
    bound <- listen { host: Host "127.0.0.1", port: Port port } server
    log ("pricing on " <> bound.address <> ":" <> show bound.port)

quote :: Handler Quoting ()
quote = handle do
  { request: { customer, lines, coupons, attributes } } <- ask
  when (Array.null lines) do
    reject @"invalidArgument" "an order needs at least one line"
  for_ lines \line -> do
    when (line.quantity <= 0) do
      reject @"invalidArgument" ("line " <> line.sku <> ": quantity must be positive")
    when (line.unitCents < 0) do
      reject @"invalidArgument" ("line " <> line.sku <> ": price can't be negative")
  pure (priceOrder customer lines (Array.nub coupons) attributes)

priceList :: Handler Listing ()
priceList = handle do
  { request: { category, count, tier } } <- ask
  when (count < 0 || count > 10000) do
    reject @"invalidArgument" ("a price list has 0 to 10000 entries, not " <> show count)
  pure (Strom.range 1 (count + 1) <#> entry category tier)
  where
  entry category tier number = do
    let listCents = (number * 7919) `mod` 10000 + 100
    { sku: category <> "-" <> show number, listCents, yourCents: listCents - percent (tierDiscount tier) listCents }

-- Pricing, in whole cents, rounding every share down.

type Customer = { id :: String, tier :: Tier, country :: String }
type Line = { sku :: String, quantity :: Int, unitCents :: Int }
type PricedLine = { sku :: String, quantity :: Int, category :: String, lineCents :: Int, discountCents :: Int }
type PriceQuote =
  { subtotalCents :: Int
  , discountCents :: Int
  , shippingCents :: Int
  , taxCents :: Int
  , totalCents :: Int
  , lines :: Array PricedLine
  , appliedCoupons :: Array String
  , categoryTotals :: Array { key :: String, value :: Int }
  }

priceOrder :: Customer -> Array Line -> Array String -> Array { key :: String, value :: String } -> PriceQuote
priceOrder customer lines coupons attributes =
  { subtotalCents
  , discountCents
  , shippingCents
  , taxCents
  , totalCents: subtotalCents - discountCents + shippingCents + taxCents
  , lines: priced
  , appliedCoupons
  , categoryTotals: Map.toUnfoldable categoryTotals <#> \(key /\ value) -> { key, value }
  }
  where
  priced = lines <#> priceLine
  subtotalCents = sum (priced <#> _.lineCents)
  volumeDiscount = sum (priced <#> _.discountCents)
  tierCents = percent (tierDiscount customer.tier) (subtotalCents - volumeDiscount)
  appliedCoupons = coupons # Array.filter (_ `Array.elem` [ "SAVE10", "FREESHIP" ])
  couponCents
    | Array.elem "SAVE10" appliedCoupons = percent 10 (subtotalCents - volumeDiscount - tierCents)
    | otherwise = 0
  discountCents = volumeDiscount + tierCents + couponCents
  shippingCents = standardShipping + expressShipping
  standardShipping
    | Array.elem "FREESHIP" appliedCoupons || subtotalCents - discountCents >= 5000 = 0
    | otherwise = 499
  expressShipping
    | Array.any (_ == { key: "express", value: "true" }) attributes = 999
    | otherwise = 0
  taxCents = percent (taxRate customer.country) (subtotalCents - discountCents + shippingCents)
  categoryTotals = Map.fromFoldableWith (+) (priced <#> \line -> line.category /\ (line.lineCents - line.discountCents))

priceLine :: Line -> PricedLine
priceLine { sku, quantity, unitCents } =
  { sku, quantity, category: categoryOf sku, lineCents, discountCents: if quantity >= 10 then percent 5 lineCents else 0 }
  where
  lineCents = quantity * unitCents

categoryOf :: String -> String
categoryOf sku = String.indexOf (Pattern "-") sku # maybe sku (\at -> String.take at sku)

tierDiscount :: Tier -> Int
tierDiscount = case _ of
  Regular -> 0
  Silver -> 3
  Gold -> 7

taxRate :: String -> Int
taxRate = case _ of
  "DE" -> 19
  "FR" -> 20
  "NL" -> 21
  "US" -> 7
  _ -> 0

percent :: Int -> Int -> Int
percent rate cents = cents * rate / 100
