-- | Reads a JSON array of orders, keeps the paid ones at or above a total, writes a summary of
-- | each as a JSON array, and says how many it kept.
-- |
-- |   cli-json-transform --input orders.json --output paid.json [--min-total 0]
module Services.JsonTransform where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (sum)
import Data.Int as Int
import Data.Maybe (fromMaybe)
import Data.Newtype (un)
import Data.String as String
import Effect (Effect)
import Effect.Console (log)
import Go.FilePath (FilePath(..))
import Go.OS (Arg(..), ExitCode(..), args, exit, readFile, writeFile)
import Yoga.JSON (readJSON, writeJSON)

main :: Effect Unit
main = do
  options <- args <#> map (un Arg) >>> parseOptions
  text <- readFile (FilePath options.input) >>= orExit "can't read the orders"
  orders :: Array Order <- readJSON text # orExit "the orders aren't valid JSON"
  let kept = orders # Array.filter (_.status >>> eq "paid") <#> summarise # Array.filter (_.totalCents >>> (_ >= options.minTotal))
  writeFile (FilePath options.output) (writeJSON kept) >>= orExit "can't write the summaries"
  log ("kept " <> show (Array.length kept) <> " of " <> show (Array.length orders) <> " orders, " <> show (sum (kept <#> _.totalCents)) <> " cents")

type Order =
  { id :: Int
  , customer :: { id :: String, name :: String, country :: String }
  , status :: String
  , createdAt :: String
  , items :: Array { sku :: String, quantity :: Int, unitCents :: Int }
  , tags :: Array String
  , note :: String
  }

type Summary =
  { id :: Int
  , customer :: String
  , country :: String
  , month :: String
  , totalCents :: Int
  , itemCount :: Int
  , skus :: Array String
  , express :: Boolean
  }

summarise :: Order -> Summary
summarise order =
  { id: order.id
  , customer: order.customer.id
  , country: order.customer.country
  , month: String.take 7 order.createdAt
  , totalCents: sum (order.items <#> \item -> item.quantity * item.unitCents)
  , itemCount: sum (order.items <#> _.quantity)
  , skus: order.items <#> _.sku
  , express: Array.elem "express" order.tags
  }

type Options = { input :: String, output :: String, minTotal :: Int }

parseOptions :: Array String -> Options
parseOptions = go { input: "orders.json", output: "paid.json", minTotal: 0 }
  where
  go options = case _ of
    [] -> options
    given -> case Array.take 2 given of
      [ "--input", path ] -> go options { input = path } (Array.drop 2 given)
      [ "--output", path ] -> go options { output = path } (Array.drop 2 given)
      [ "--min-total", cents ] -> go options { minTotal = fromMaybe options.minTotal (Int.fromString cents) } (Array.drop 2 given)
      _ -> go options (Array.drop 1 given)

orExit :: forall error a. String -> Either error a -> Effect a
orExit problem = case _ of
  Right value -> pure value
  Left _ -> log problem *> exit (ExitCode 1)
