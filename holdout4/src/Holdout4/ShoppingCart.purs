-- | A web shop's cart as a state machine: customers add, remove, enter coupons, check out or
-- | walk away, the warehouse restocks, and every rejected action is counted by reason.
module Holdout4.ShoppingCart (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_, sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (randomInts)

type Sku = Int

type Product = { price :: Int, stock :: Int }

data Event
  = AddToCart Sku Int
  | RemoveFromCart Sku Int
  | EnterCoupon Int
  | Checkout
  | Restock Sku Int
  | Abandon

data Problem = UnknownProduct | OutOfStock | NotInCart | EmptyCart | InvalidCoupon

derive instance Eq Problem
derive instance Ord Problem

instance Show Problem where
  show = case _ of
    UnknownProduct -> "unknown product"
    OutOfStock -> "out of stock"
    NotInCart -> "not in cart"
    EmptyCart -> "empty cart"
    InvalidCoupon -> "invalid coupon"

type Shop =
  { inventory :: Map Sku Product
  , cart :: Map Sku Int
  , discountPercent :: Int
  , revenue :: Int
  , orders :: Int
  , itemsSold :: Int
  , problems :: Map Problem Int
  }

main :: Effect Unit
main = do
  eventCount <- inputSize 4500000
  let shop = foldl handle openShop (customerEvents eventCount)
  log ("events: " <> show eventCount)
  log ("orders: " <> show shop.orders)
  log ("items sold: " <> show shop.itemsSold)
  log ("revenue: " <> show shop.revenue)
  log ("stock left: " <> show (sum (shop.inventory <#> _.stock)))
  for_ (Map.toUnfoldable shop.problems :: Array _) \(problem /\ count) ->
    log (show problem <> ": " <> show count)

productCount :: Int
productCount = 2000

handle :: Shop -> Event -> Shop
handle shop event = case applyEvent event shop of
  Left problem -> shop { problems = Map.insertWith (+) problem 1 shop.problems }
  Right updated -> updated

applyEvent :: Event -> Shop -> Either Problem Shop
applyEvent event shop = case event of
  AddToCart sku quantity -> do
    product <- findProduct sku shop
    when (inCart sku shop + quantity > product.stock) (Left OutOfStock)
    pure shop { cart = Map.insertWith (+) sku quantity shop.cart }
  RemoveFromCart sku quantity -> case Map.lookup sku shop.cart of
    Nothing -> Left NotInCart
    Just held
      | held <= quantity -> Right shop { cart = Map.delete sku shop.cart }
      | otherwise -> Right shop { cart = Map.insert sku (held - quantity) shop.cart }
  EnterCoupon code
    | code `mod` 7 == 0 -> Right shop { discountPercent = 5 + code `mod` 20 }
    | otherwise -> Left InvalidCoupon
  Checkout
    | Map.isEmpty shop.cart -> Left EmptyCart
    | otherwise -> Right (checkout shop)
  Restock sku quantity -> do
    product <- findProduct sku shop
    pure shop { inventory = Map.insert sku product { stock = product.stock + quantity } shop.inventory }
  Abandon -> Right shop { cart = Map.empty, discountPercent = 0 }

findProduct :: Sku -> Shop -> Either Problem Product
findProduct sku shop = case Map.lookup sku shop.inventory of
  Just product -> Right product
  Nothing -> Left UnknownProduct

inCart :: Sku -> Shop -> Int
inCart sku shop = fromMaybe 0 (Map.lookup sku shop.cart)

checkout :: Shop -> Shop
checkout shop = shop
  { inventory = foldlWithIndex takeFromShelf shop.inventory shop.cart
  , cart = Map.empty
  , discountPercent = 0
  , revenue = shop.revenue + total - total * shop.discountPercent / 100
  , orders = shop.orders + 1
  , itemsSold = shop.itemsSold + sum shop.cart
  }
  where
  total = sum (Map.mapMaybeWithKey linePrice shop.cart)
  linePrice sku quantity = Map.lookup sku shop.inventory <#> \product -> product.price * quantity
  takeFromShelf sku inventory quantity = Map.update (\product -> Just product { stock = product.stock - quantity }) sku inventory

openShop :: Shop
openShop =
  { inventory
  , cart: Map.empty
  , discountPercent: 0
  , revenue: 0
  , orders: 0
  , itemsSold: 0
  , problems: Map.empty
  }
  where
  inventory = Map.fromFoldable (Array.mapWithIndex stocked (Array.zip prices stocks))
  stocked sku (price /\ stock) = sku /\ { price: price + 1, stock: stock + 10 }
  prices = randomInts 11 productCount 999
  stocks = randomInts 13 productCount 40

customerEvents :: Int -> Array Event
customerEvents count = zipWith3 toEvent (randomInts 21 count 20) (randomInts 22 count (productCount + 20)) (randomInts 23 count 140)
  where
  toEvent kind sku amount
    | kind < 9 = AddToCart sku (1 + amount `mod` 3)
    | kind < 12 = RemoveFromCart sku (1 + amount `mod` 2)
    | kind < 13 = EnterCoupon amount
    | kind < 16 = Checkout
    | kind < 17 = Restock sku (5 + amount `mod` 30)
    | kind < 18 = Abandon
    | otherwise = AddToCart (sku `mod` 50) 1
  zipWith3 f as bs cs = Array.zipWith ($) (Array.zipWith f as bs) cs
