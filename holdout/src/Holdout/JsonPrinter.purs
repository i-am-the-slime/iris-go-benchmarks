-- | A JSON serializer: random documents of nested objects and arrays, written out both compact
-- | and pretty-printed with two-space indentation, with strings escaped on the way.
module Holdout.JsonPrinter (main) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl, sum)
import Data.Maybe (fromMaybe)
import Data.Monoid (power)
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split)
import Data.String.CodeUnits (toCharArray)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (Drawn, checksumStep, draw, drawMany)

main :: Effect Unit
main = do
  documentCount <- inputSize 20000
  let documents = (drawMany documentCount (randomJson 7) 99).value
  let pretty = documents <#> prettyPrint 0
  log (prettyPrint 0 (randomJson 2 13).value)
  log ("documents " <> show documentCount)
  log ("compact characters " <> show (sum (documents <#> (CodeUnits.length <<< render))))
  log ("pretty characters " <> show (sum (pretty <#> CodeUnits.length)) <> ", lines " <> show (sum (pretty <#> lineCount)))
  log ("checksum " <> show (foldl checksumStep 0 (pretty <#> textChecksum)))
  where
  lineCount text = Array.length (split (Pattern "\n") text)
  textChecksum text = foldl (\checksum character -> checksumStep checksum (toCharCode character)) 0 (toCharArray text)

data Json
  = JsonNull
  | JsonBoolean Boolean
  | JsonNumber Int
  | JsonString String
  | JsonArray (Array Json)
  | JsonObject (Array (String /\ Json))

-- | On one line, without any spaces.
render :: Json -> String
render = case _ of
  JsonArray items -> "[" <> joinWith "," (items <#> render) <> "]"
  JsonObject fields -> "{" <> joinWith "," (fields <#> \(key /\ value) -> quote key <> ":" <> render value) <> "}"
  scalar -> renderScalar scalar

-- | One item or field per line, indented by two spaces a level; empty ones stay `[]` and `{}`.
prettyPrint :: Int -> Json -> String
prettyPrint level = case _ of
  JsonArray [] -> "[]"
  JsonObject [] -> "{}"
  JsonArray items -> block "[" "]" (items <#> prettyPrint (level + 1))
  JsonObject fields -> block "{" "}" (fields <#> \(key /\ value) -> quote key <> ": " <> prettyPrint (level + 1) value)
  scalar -> renderScalar scalar
  where
  block open close lines = open <> "\n" <> joinWith ",\n" (lines <#> (indentation (level + 1) <> _)) <> "\n" <> indentation level <> close
  indentation depth = power "  " depth

renderScalar :: Json -> String
renderScalar = case _ of
  JsonNull -> "null"
  JsonBoolean true -> "true"
  JsonBoolean false -> "false"
  JsonNumber number -> show number
  JsonString text -> quote text
  container -> render container

quote :: String -> String
quote text = "\"" <> escape text <> "\""
  where
  escape = replaceAll (Pattern "\\") (Replacement "\\\\")
    >>> replaceAll (Pattern "\"") (Replacement "\\\"")
    >>> replaceAll (Pattern "\n") (Replacement "\\n")
    >>> replaceAll (Pattern "\t") (Replacement "\\t")

------------------------------------------------------------------------------------------------
-- Random documents

-- | Below `depth` levels only scalars; above, half of the values are arrays or objects of up to
-- | six entries.
randomJson :: Int -> Int -> Drawn Json
randomJson depth seed = do
  let kind = draw (if depth == 0 then 4 else 8) seed
  case kind.value of
    0 -> { value: JsonNull, seed: kind.seed }
    1 -> drawnAs (JsonBoolean <<< (_ == 1)) (draw 2 kind.seed)
    2 -> drawnAs (\number -> JsonNumber (number - 1000000)) (draw 2000001 kind.seed)
    3 -> drawnAs JsonString (randomText kind.seed)
    4 -> randomContainer JsonArray (randomJson (depth - 1)) kind.seed
    5 -> randomContainer JsonArray (randomJson (depth - 1)) kind.seed
    _ -> randomContainer JsonObject randomField kind.seed
  where
  randomContainer :: forall entry. (Array entry -> Json) -> (Int -> Drawn entry) -> Int -> Drawn Json
  randomContainer wrap randomEntry seed' = do
    let count = draw 7 seed'
    drawnAs wrap (drawMany count.value randomEntry count.seed)

  randomField seed' = do
    let key = draw (Array.length keys) seed'
    let value = randomJson (depth - 1) key.seed
    { value: wordAt keys key.value /\ value.value, seed: value.seed }

-- | Two words with something between them that may need escaping.
randomText :: Int -> Drawn String
randomText seed = do
  let first = draw (Array.length words) seed
  let separator = draw (Array.length separators) first.seed
  let second = draw (Array.length words) separator.seed
  { value: wordAt words first.value <> wordAt separators separator.value <> wordAt words second.value, seed: second.seed }

drawnAs :: forall a b. (a -> b) -> Drawn a -> Drawn b
drawnAs wrap drawn = { value: wrap drawn.value, seed: drawn.seed }

wordAt :: Array String -> Int -> String
wordAt from index = fromMaybe "" (Array.index from index)

keys :: Array String
keys = [ "id", "name", "type", "tags", "price", "items", "owner", "created", "status", "children", "meta", "value" ]

words :: Array String
words = [ "alpha", "bravo", "charlie", "delta", "echo", "foxtrot", "golf", "hotel", "india", "juliett" ]

separators :: Array String
separators = [ " ", " ", "-", "\"", "\n", "\\", "\t", "/" ]
