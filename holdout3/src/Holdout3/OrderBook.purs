-- | An event-sourced limit order book: a stream of placed orders, cancellations and market
-- | sweeps is replayed into price levels kept in `Data.Map`, matching price first and then time.
module Holdout3.OrderBook (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  eventCount <- inputSize 3000000
  let ledger = foldl replay emptyLedger (generateEvents eventCount)
  log ("events: " <> show eventCount)
  log ("trades: " <> show ledger.trades)
  log ("volume: " <> show ledger.volume)
  log ("trade checksum: " <> show ledger.tradeChecksum)
  log ("cancelled: " <> show ledger.cancelled)
  log ("cancels too late: " <> show ledger.cancelsTooLate)
  log ("pulled: " <> show ledger.pulled)
  log ("resting orders: " <> show (Map.size ledger.book.locations))
  log ("bid levels: " <> show (Map.size ledger.book.bids))
  log ("ask levels: " <> show (Map.size ledger.book.asks))
  log ("best bid: " <> show (maybe 0 _.key (Map.findMax ledger.book.bids)))
  log ("best ask: " <> show (maybe 0 _.key (Map.findMin ledger.book.asks)))

------------------------------------------------------------------------------------------------
-- The book

newtype OrderId = OrderId Int

derive instance Eq OrderId
derive instance Ord OrderId

data Side = Buy | Sell

type Price = Int

type RestingOrder = { id :: OrderId, quantity :: Int }

-- | Orders waiting at each price, oldest first.
type Levels = Map Price (Array RestingOrder)

type Book = { bids :: Levels, asks :: Levels, locations :: Map OrderId { side :: Side, price :: Price } }

type Ledger =
  { book :: Book
  , trades :: Int
  , volume :: Int
  , tradeChecksum :: Int
  , cancelled :: Int
  , cancelsTooLate :: Int
  , pulled :: Int
  }

emptyLedger :: Ledger
emptyLedger =
  { book: { bids: Map.empty, asks: Map.empty, locations: Map.empty }
  , trades: 0
  , volume: 0
  , tradeChecksum: 0
  , cancelled: 0
  , cancelsTooLate: 0
  , pulled: 0
  }

data Event
  = Place { id :: OrderId, side :: Side, price :: Price, quantity :: Int }
  | Cancel OrderId
  | MarketSweep Side Int
  | PullLevel Side Price

replay :: Ledger -> Event -> Ledger
replay ledger = case _ of
  Place order -> do
    let matched = matchAgainstBook order.side (Just order.price) order.quantity ledger
    if matched.unfilled > 0 then matched.ledger { book = rest order { quantity = matched.unfilled } matched.ledger.book }
    else matched.ledger
  Cancel orderId -> case Map.lookup orderId ledger.book.locations of
    Just { side, price } -> ledger { book = removeResting side price orderId ledger.book, cancelled = ledger.cancelled + 1 }
    Nothing -> ledger { cancelsTooLate = ledger.cancelsTooLate + 1 }
  MarketSweep side quantity -> (matchAgainstBook side Nothing quantity ledger).ledger
  PullLevel side price -> do
    let pulled = pullLevel side price ledger.book
    ledger { book = pulled.book, pulled = ledger.pulled + pulled.count }

-- | Fills an incoming order against the best opposite prices it is willing to pay, oldest
-- | resting order first, until it is filled or nothing acceptable is left.
matchAgainstBook :: Side -> Maybe Price -> Int -> Ledger -> { ledger :: Ledger, unfilled :: Int }
matchAgainstBook side limit quantity ledger = case bestOpposite of
  Just { key: price, value: level } | quantity > 0 && acceptable price -> case Array.uncons level of
    Just { head: oldest, tail: younger } -> do
      let traded = min quantity oldest.quantity
      let remainingLevel = if oldest.quantity > traded then Array.cons oldest { quantity = oldest.quantity - traded } younger else younger
      let afterTrade = ledger
            { book = replaceLevel price remainingLevel (if oldest.quantity > traded then ledger.book else forget oldest.id ledger.book)
            , trades = ledger.trades + 1
            , volume = ledger.volume + traded
            , tradeChecksum = checksumStep (checksumStep ledger.tradeChecksum price) traded
            }
      matchAgainstBook side limit (quantity - traded) afterTrade
    Nothing -> { ledger, unfilled: quantity }
  _ -> { ledger, unfilled: quantity }
  where
  bestOpposite = case side of
    Buy -> Map.findMin ledger.book.asks
    Sell -> Map.findMax ledger.book.bids

  acceptable price = case side, limit of
    _, Nothing -> true
    Buy, Just highest -> price <= highest
    Sell, Just lowest -> price >= lowest

  replaceLevel price level book = case side of
    Buy -> book { asks = withLevel price level book.asks }
    Sell -> book { bids = withLevel price level book.bids }

withLevel :: Price -> Array RestingOrder -> Levels -> Levels
withLevel price level levels = if Array.null level then Map.delete price levels else Map.insert price level levels

forget :: OrderId -> Book -> Book
forget orderId book = book { locations = Map.delete orderId book.locations }

rest :: { id :: OrderId, side :: Side, price :: Price, quantity :: Int } -> Book -> Book
rest order book = do
  let resting = { id: order.id, quantity: order.quantity }
  let joinLevel = Map.alter (Just <<< maybe [ resting ] (flip Array.snoc resting)) order.price
  let located = book { locations = Map.insert order.id { side: order.side, price: order.price } book.locations }
  case order.side of
    Buy -> located { bids = joinLevel book.bids }
    Sell -> located { asks = joinLevel book.asks }

removeResting :: Side -> Price -> OrderId -> Book -> Book
removeResting side price orderId book = do
  let withoutOrder levels = withLevel price (maybe [] (Array.filter (\order -> order.id /= orderId)) (Map.lookup price levels)) levels
  let forgotten = forget orderId book
  case side of
    Buy -> forgotten { bids = withoutOrder book.bids }
    Sell -> forgotten { asks = withoutOrder book.asks }

------------------------------------------------------------------------------------------------
-- Generating events

-- | Four random numbers per event; placed orders take the event's index as their id.
generateEvents :: Int -> Array Event
generateEvents eventCount = Array.range 0 (eventCount - 1) <#> eventAt
  where
  numbers = randomInts 9001 (4 * eventCount) 1000000

  numberAt index = fromMaybe 0 (Array.index numbers index)

  eventAt index = do
    let kind = numberAt (4 * index) `mod` 100
    let choice = numberAt (4 * index + 1)
    let level = numberAt (4 * index + 2) `mod` 30
    let size = numberAt (4 * index + 3)
    if kind < 30 then Cancel (OrderId (index - 1 - choice `mod` 300))
    else if kind < 33 then MarketSweep (sideOf choice) (50 + size `mod` 200)
    else if kind < 35 then PullLevel (sideOf choice) (priceOf (sideOf choice) level)
    else Place { id: OrderId index, side: sideOf choice, price: priceOf (sideOf choice) level, quantity: 1 + size `mod` 100 }

  sideOf choice = if choice `mod` 2 == 0 then Buy else Sell

  priceOf side level = case side of
    Buy -> 985 + level
    Sell -> 995 + level

-- | Takes every order at one price off the book, as a market maker withdrawing a quote.
pullLevel :: Side -> Price -> Book -> { book :: Book, count :: Int }
pullLevel side price book = do
  let levels = case side of
        Buy -> book.bids
        Sell -> book.asks
  let level = fromMaybe [] (Map.lookup price levels)
  let forgotten = foldl (\soFar order -> forget order.id soFar) book level
  let withoutLevel = case side of
        Buy -> forgotten { bids = Map.delete price book.bids }
        Sell -> forgotten { asks = Map.delete price book.asks }
  { book: withoutLevel, count: Array.length level }
