-- | Round trips through two encodings: generated messages are run-length encoded (`aaab` becomes
-- | `3a1b`), the result is base64 encoded, and both are decoded again and compared with the
-- | original. Every fiftieth base64 text is damaged on the way, which decoding must notice.
module Holdout3.EncodingRoundTrip (main) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Char (fromCharCode, toCharCode)
import Data.Foldable (foldl, sum)
import Data.Int.Bits (shl, shr, (.&.), (.|.))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Monoid (power)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  messageCount <- inputSize 120000
  let messages = generateMessages messageCount
  let trips = Array.mapWithIndex roundTrip messages
  log ("messages: " <> show messageCount)
  log ("characters: " <> show (sum (messages <#> String.length)))
  log ("run-length characters: " <> show (sum (trips <#> _.runLength >>> String.length)))
  log ("base64 characters: " <> show (sum (trips <#> _.base64 >>> String.length)))
  log ("intact: " <> show (Array.length (Array.filter (_.decoded >>> eq (Just true)) trips)))
  log ("damage detected: " <> show (Array.length (Array.filter (_.decoded >>> eq Nothing) trips)))
  log ("mismatches: " <> show (Array.length (Array.filter (_.decoded >>> eq (Just false)) trips)))
  log ("checksum: " <> show (foldl (\checksum trip -> foldl checksumStep checksum (codesOf trip.base64)) 0 trips))
  where
  roundTrip index message = do
    let runLength = runLengthEncode message
    let base64 = base64Encode (codesOf runLength)
    let received = if index `mod` 50 == 49 then damage base64 else base64
    let decoded = base64Decode received >>= traverse fromCharCode >>> map CodeUnits.fromCharArray >>= runLengthDecode
    { runLength, base64, decoded: decoded <#> eq message }

  damage text = CodeUnits.take 3 text <> "*" <> CodeUnits.drop 4 text

codesOf :: String -> Array Int
codesOf text = CodeUnits.toCharArray text <#> toCharCode

------------------------------------------------------------------------------------------------
-- Run-length encoding

runLengthEncode :: String -> String
runLengthEncode text = String.joinWith "" (Array.group (CodeUnits.toCharArray text) <#> encodeRun)
  where
  encodeRun run = show (NonEmptyArray.length run) <> CodeUnits.singleton (NonEmptyArray.head run)

type Decoding = { count :: Int, pieces :: Array String }

-- | Reads counts followed by the character to repeat; a character without a count, or a count
-- | left over at the end, means the text was not run-length encoded.
runLengthDecode :: String -> Maybe String
runLengthDecode encoded = do
  finished <- Array.foldM step { count: 0, pieces: [] } (CodeUnits.toCharArray encoded)
  if finished.count == 0 then Just (String.joinWith "" finished.pieces) else Nothing
  where
  step decoding character
    | character >= '0' && character <= '9' = Just decoding { count = decoding.count * 10 + toCharCode character - toCharCode '0' }
    | decoding.count == 0 = Nothing
    | otherwise = Just { count: 0, pieces: Array.snoc decoding.pieces (power (CodeUnits.singleton character) decoding.count) }

------------------------------------------------------------------------------------------------
-- Base64

alphabet :: String
alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

sextetOf :: Map Char Int
sextetOf = Map.fromFoldable (Array.mapWithIndex (\index character -> character /\ index) (CodeUnits.toCharArray alphabet))

chunksOf :: forall a. Int -> Array a -> Array (Array a)
chunksOf size items
  | Array.null items = []
  | otherwise = Array.range 0 ((Array.length items - 1) / size) <#> \chunk -> Array.slice (chunk * size) ((chunk + 1) * size) items

base64Encode :: Array Int -> String
base64Encode bytes = String.joinWith "" (chunksOf 3 bytes <#> encodeChunk)
  where
  encodeChunk chunk = do
    let group = foldl (\bits byte -> (bits `shl` 8) .|. byte) 0 chunk `shl` (8 * (3 - Array.length chunk))
    let characters = [ 18, 12, 6, 0 ] <#> \shift -> letter ((group `shr` shift) .&. 63)
    String.joinWith "" (Array.take (Array.length chunk + 1) characters) <> power "=" (3 - Array.length chunk)

  letter sextet = CodeUnits.singleton (fromMaybe '?' (CodeUnits.charAt sextet alphabet))

base64Decode :: String -> Maybe (Array Int)
base64Decode text = Array.concat <$> traverse decodeChunk (chunksOf 4 (CodeUnits.toCharArray text))
  where
  decodeChunk chunk = do
    sextets <- traverse (\character -> Map.lookup character sextetOf) (Array.filter (_ /= '=') chunk)
    let group = foldl (\bits sextet -> (bits `shl` 6) .|. sextet) 0 sextets `shl` (6 * (4 - Array.length sextets))
    pure (Array.take (Array.length sextets - 1) ([ 16, 8, 0 ] <#> \shift -> (group `shr` shift) .&. 255))

------------------------------------------------------------------------------------------------
-- Generating messages

-- | Five to forty runs of one to twelve letters each, drawn from a small alphabet.
generateMessages :: Int -> Array String
generateMessages messageCount = Array.range 0 (messageCount - 1) <#> messageAt
  where
  numbers = randomInts 6502 (messageCount * 81) 1000

  numberAt index = fromMaybe 0 (Array.index numbers index)

  messageAt index = do
    let start = index * 81
    let runCount = 5 + numberAt start `mod` 36
    String.joinWith "" (Array.range 0 (runCount - 1) <#> \run -> runOf (numberAt (start + 1 + 2 * run)) (numberAt (start + 2 + 2 * run)))

  runOf letter length = power (CodeUnits.singleton (fromMaybe 'a' (CodeUnits.charAt (letter `mod` 7) "abcdxyz"))) (1 + length `mod` 12)
