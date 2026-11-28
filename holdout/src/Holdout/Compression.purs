-- | Two compressors and their round trips: LZ77 over a server log, each token pointing back into
-- | a sliding window for the longest earlier match, and run-length encoding over the scanlines
-- | of an image. Both decompress back to exactly what went in.
module Holdout.Compression (main) where

import Prelude

import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Data.String.CodeUnits (toCharArray)
import Data.Tuple.Nested ((/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (Drawn, draw, drawMany)

main :: Effect Unit
main = do
  lineCount <- inputSize 20000
  let text = toCharArray (joinWith "\n" (drawMany lineCount randomLogLine 3).value)
  let tokens = compress text
  log ("log: " <> show (Array.length text) <> " characters in " <> show (Array.length tokens) <> " tokens, longest match " <> show (foldl (\longest token -> max longest token.length) 0 tokens) <> ", round trip " <> show (decompress tokens == text))
  let pixels = Array.concat (drawMany (lineCount * 5) randomRun 4).value
  let runs = encodeRuns pixels
  log ("image: " <> show (Array.length pixels) <> " pixels in " <> show (Array.length runs) <> " runs, round trip " <> show (decodeRuns runs == pixels))

------------------------------------------------------------------------------------------------
-- LZ77

-- | Repeat `length` characters starting `offset` back, then add `next`.
type Token = { offset :: Int, length :: Int, next :: Char }

windowSize :: Int
windowSize = 2048

longestMatch :: Int
longestMatch = 255

-- | Takes the longest match in the window, the nearest one of those that are as long, and always
-- | leaves a character over to end the token with.
compress :: Array Char -> Array Token
compress text = unfoldr tokenAt 0
  where
  tokenAt position
    | position >= Array.length text = Nothing
    | otherwise = do
        let match = bestMatch position
        Just ({ offset: match.offset, length: match.length, next: characterAt (position + match.length) } /\ (position + match.length + 1))

  bestMatch position = foldl (longer position) { offset: 0, length: 0 } (offsetsBack position)
  offsetsBack position = if position == 0 then [] else Array.range 1 (min position windowSize)
  longer position best offset = do
    let length = matchLength (position - offset) position 0
    if length > best.length then { offset, length } else best

  matchLength from position length
    | length < longestMatch && position + length < Array.length text - 1 && characterAt (from + length) == characterAt (position + length) =
        matchLength from position (length + 1)
    | otherwise = length

  characterAt index = fromMaybe ' ' (Array.index text index)

decompress :: Array Token -> Array Char
decompress tokens = STArray.run do
  output <- STArray.new
  ST.foreach tokens \token -> do
    start <- STArray.length output
    ST.for 0 token.length \index -> do
      character <- STArray.peek (start - token.offset + index) output
      STArray.push (fromMaybe ' ' character) output
    void (STArray.push token.next output)
  pure output

------------------------------------------------------------------------------------------------
-- Run-length encoding

type Run = { colour :: Int, count :: Int }

encodeRuns :: Array Int -> Array Run
encodeRuns pixels = Array.group pixels <#> \run -> { colour: NonEmptyArray.head run, count: NonEmptyArray.length run }

decodeRuns :: Array Run -> Array Int
decodeRuns runs = runs >>= \run -> Array.replicate run.count run.colour

------------------------------------------------------------------------------------------------
-- Random input

randomLogLine :: Int -> Drawn String
randomLogLine seed = do
  let method = draw (Array.length methods) seed
  let resource = draw (Array.length resources) method.seed
  let id = draw 1000 resource.seed
  let status = draw (Array.length statuses) id.seed
  let milliseconds = draw 300 status.seed
  { value: joinWith " " [ pick methods method.value, "/api/" <> pick resources resource.value <> "/" <> show id.value, pick statuses status.value, show milliseconds.value <> "ms" ]
  , seed: milliseconds.seed
  }
  where
  pick from index = fromMaybe "" (Array.index from index)
  methods = [ "GET", "GET", "POST", "DELETE" ]
  resources = [ "users", "orders", "invoices", "products", "sessions", "carts" ]
  statuses = [ "200", "200", "200", "201", "404", "500" ]

-- | One to thirty pixels of one of four colours.
randomRun :: Int -> Drawn (Array Int)
randomRun seed = do
  let colour = draw 4 seed
  let count = draw 30 colour.seed
  { value: Array.replicate (count.value + 1) colour.value, seed: count.seed }
