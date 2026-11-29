-- | A shop's pricing rules as a type class with one instance per kind of product: each kind
-- | knows its unit price, its tax rate and its volume discount. Lines are quoted into receipts
-- | that add up as a `Monoid`, and a cart coupon applies on top.
module Holdout3.PricingRules (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.Maybe (fromMaybe)
import Data.Newtype (class Newtype, un)
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  cartCount <- inputSize 1000000
  let carts = generateCarts cartCount
  let checkouts = carts <#> checkout
  log ("carts: " <> show cartCount)
  log ("lines: " <> show (foldl (\total cart -> total + Array.length cart) 0 carts))
  log ("items: " <> show (foldl (\total receipt -> total + (un Receipt receipt).items) 0 checkouts))
  log ("coupons applied: " <> show (Array.length (Array.filter (un Receipt >>> _.couponApplied) checkouts)))
  log ("checksum: " <> show (foldl checksumReceipt 0 checkouts))
  where
  checksumReceipt checksum (Receipt receipt) =
    foldl checksumStep checksum [ un Cents receipt.subtotal, un Cents receipt.discount, un Cents receipt.tax, un Cents (amountDue (Receipt receipt)) ]

------------------------------------------------------------------------------------------------
-- Money

newtype Cents = Cents Int

derive instance Newtype Cents _
derive newtype instance Eq Cents
derive newtype instance Ord Cents

instance Semigroup Cents where
  append (Cents a) (Cents b) = Cents (a + b)

instance Monoid Cents where
  mempty = Cents 0

-- | Hundredths of a percent.
newtype BasisPoints = BasisPoints Int

times :: Int -> Cents -> Cents
times quantity (Cents amount) = Cents (quantity * amount)

minus :: Cents -> Cents -> Cents
minus (Cents a) (Cents b) = Cents (a - b)

portion :: BasisPoints -> Cents -> Cents
portion (BasisPoints rate) (Cents amount) = Cents ((amount * rate + 5000) / 10000)

newtype Receipt = Receipt { subtotal :: Cents, discount :: Cents, tax :: Cents, items :: Int, couponApplied :: Boolean }

derive instance Newtype Receipt _

instance Semigroup Receipt where
  append (Receipt a) (Receipt b) = Receipt
    { subtotal: a.subtotal <> b.subtotal
    , discount: a.discount <> b.discount
    , tax: a.tax <> b.tax
    , items: a.items + b.items
    , couponApplied: a.couponApplied || b.couponApplied
    }

instance Monoid Receipt where
  mempty = Receipt { subtotal: mempty, discount: mempty, tax: mempty, items: 0, couponApplied: false }

amountDue :: Receipt -> Cents
amountDue (Receipt receipt) = (receipt.subtotal `minus` receipt.discount) <> receipt.tax

------------------------------------------------------------------------------------------------
-- Products

class Priced product where
  unitPrice :: product -> Cents
  taxRate :: product -> BasisPoints
  volumeDiscount :: product -> Int -> Cents -> Cents

newtype Book = Book { listPrice :: Cents }

newtype Gadget = Gadget { listPrice :: Cents, warrantyYears :: Int }

newtype Grocery = Grocery { pricePerKilo :: Cents, grams :: Int }

newtype Subscription = Subscription { monthly :: Cents, months :: Int }

-- | Books are taxed lightly and three or more copies are ten percent off.
instance Priced Book where
  unitPrice (Book book) = book.listPrice
  taxRate _ = BasisPoints 700
  volumeDiscount _ quantity subtotal = if quantity >= 3 then portion (BasisPoints 1000) subtotal else mempty

-- | Gadgets carry a yearly warranty fee and five percent off from the third one.
instance Priced Gadget where
  unitPrice (Gadget gadget) = gadget.listPrice <> times gadget.warrantyYears (Cents 1500)
  taxRate _ = BasisPoints 1900
  volumeDiscount _ quantity subtotal = if quantity >= 3 then portion (BasisPoints 500) subtotal else mempty

-- | Groceries are sold by weight, and every third one is free.
instance Priced Grocery where
  unitPrice (Grocery grocery) = Cents ((un Cents grocery.pricePerKilo * grocery.grams + 500) / 1000)
  taxRate _ = BasisPoints 700
  volumeDiscount grocery quantity _ = times (quantity / 3) (unitPrice grocery)

-- | A year or more of a subscription gets one month free per copy.
instance Priced Subscription where
  unitPrice (Subscription subscription) = times subscription.months subscription.monthly
  taxRate _ = BasisPoints 1900
  volumeDiscount (Subscription subscription) quantity _ = if subscription.months >= 12 then times quantity subscription.monthly else mempty

quote :: forall product. Priced product => product -> Int -> Receipt
quote product quantity = do
  let subtotal = times quantity (unitPrice product)
  let discount = volumeDiscount product quantity subtotal
  let tax = portion (taxRate product) (subtotal `minus` discount)
  Receipt { subtotal, discount, tax, items: quantity, couponApplied: false }

------------------------------------------------------------------------------------------------
-- Carts

data LineItem
  = BookLine Book Int
  | GadgetLine Gadget Int
  | GroceryLine Grocery Int
  | SubscriptionLine Subscription Int

quoteLine :: LineItem -> Receipt
quoteLine = case _ of
  BookLine book quantity -> quote book quantity
  GadgetLine gadget quantity -> quote gadget quantity
  GroceryLine grocery quantity -> quote grocery quantity
  SubscriptionLine subscription quantity -> quote subscription quantity

-- | Every line quoted and added up, then five percent off the discounted amount of a cart over
-- | five hundred.
checkout :: Array LineItem -> Receipt
checkout cart = applyCoupon (foldMap quoteLine cart)
  where
  applyCoupon (Receipt receipt) = do
    let discounted = receipt.subtotal `minus` receipt.discount
    if discounted > Cents 50000 then Receipt receipt { discount = receipt.discount <> portion (BasisPoints 500) discounted, couponApplied = true }
    else Receipt receipt

------------------------------------------------------------------------------------------------
-- Generating carts

-- | One to twelve lines per cart; every line is decided by four random numbers.
generateCarts :: Int -> Array (Array LineItem)
generateCarts cartCount = Array.range 0 (cartCount - 1) <#> cartAt
  where
  numbersPerCart = 1 + 12 * 4
  numbers = randomInts 1999 (cartCount * numbersPerCart) 100000

  numberAt index = fromMaybe 0 (Array.index numbers index)

  cartAt index = do
    let start = index * numbersPerCart
    Array.range 0 (numberAt start `mod` 12) <#> \line -> lineAt (start + 1 + line * 4)

  lineAt start = do
    let kind = numberAt start `mod` 4
    let price = numberAt (start + 1)
    let detail = numberAt (start + 2)
    let quantity = numberAt (start + 3)
    case kind of
      0 -> BookLine (Book { listPrice: Cents (800 + price `mod` 5200) }) (1 + quantity `mod` 5)
      1 -> GadgetLine (Gadget { listPrice: Cents (5000 + price `mod` 55000), warrantyYears: detail `mod` 4 }) (1 + quantity `mod` 4)
      2 -> GroceryLine (Grocery { pricePerKilo: Cents (200 + price `mod` 2800), grams: 100 + detail `mod` 1900 }) (1 + quantity `mod` 7)
      _ -> SubscriptionLine (Subscription { monthly: Cents (500 + price `mod` 2000), months: 1 + detail `mod` 24 }) (1 + quantity `mod` 2)
