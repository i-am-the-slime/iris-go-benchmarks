-- | An order pricing service over Connect/gRPC: `quote` prices one order (nested messages,
-- | repeated lines, coupons, a map of attributes), `priceList` streams a category's price list.
-- | `main` prints the `.proto`.
module Services.Pricing where

import Prelude

import Data.Generic.Rep (class Generic)
import Effect (Effect)
import Go.IO (launchIO_)
import Go.IO.Console (log)
import Yoga.Connect.Om (type (:=), Message, Named, ServerStream, Service, Unary, printProto)

type Pricing = Service "shop.v1.Pricing"
  { quote :: Quoting
  , priceList :: Listing
  }

type Quoting = Unary QuoteRequest QuoteReply (invalidArgument :: String)

type Listing = ServerStream PriceListRequest PriceEntry (invalidArgument :: String)

data Tier = Regular | Silver | Gold

derive instance Generic Tier _
derive instance Eq Tier

type QuoteRequest = Named "QuoteRequest" (Message
  { customer :: 1 := Customer
  , lines :: 2 := Array Line
  , coupons :: 3 := Array String
  , attributes :: 4 := Array Attribute
  })

type Customer = Named "Customer" (Message { id :: 1 := String, tier :: 2 := Tier, country :: 3 := String })

type Line = Named "Line" (Message { sku :: 1 := String, quantity :: 2 := Int, unitCents :: 3 := Int })

-- | A `map<string, string>` entry: protocol buffers send a map as repeated key/value messages.
type Attribute = Named "Attribute" (Message { key :: 1 := String, value :: 2 := String })

type QuoteReply = Named "QuoteReply" (Message
  { subtotalCents :: 1 := Int
  , discountCents :: 2 := Int
  , shippingCents :: 3 := Int
  , taxCents :: 4 := Int
  , totalCents :: 5 := Int
  , lines :: 6 := Array PricedLine
  , appliedCoupons :: 7 := Array String
  , categoryTotals :: 8 := Array CategoryTotal
  })

type PricedLine = Named "PricedLine" (Message
  { sku :: 1 := String
  , quantity :: 2 := Int
  , category :: 3 := String
  , lineCents :: 4 := Int
  , discountCents :: 5 := Int
  })

-- | A `map<string, int32>` entry.
type CategoryTotal = Named "CategoryTotal" (Message { key :: 1 := String, value :: 2 := Int })

type PriceListRequest = Named "PriceListRequest" (Message { category :: 1 := String, count :: 2 := Int, tier :: 3 := Tier })

type PriceEntry = Named "PriceEntry" (Message { sku :: 1 := String, listCents :: 2 := Int, yourCents :: 3 := Int })

main :: Effect Unit
main = launchIO_ (log (printProto @Pricing))
