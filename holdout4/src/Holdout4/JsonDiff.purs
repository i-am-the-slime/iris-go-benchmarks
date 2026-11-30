-- | JSON documents as a tree: generate them, edit them a little, pretty-print both versions
-- | and report a structural diff of what was added, removed and changed.
module Holdout4.JsonDiff (main) where

import Prelude

import Control.Monad.State (State, evalState, get, put)
import Data.Array as Array
import Data.Foldable (foldl, for_, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (replicateA)
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (belowFromSeed, checksumStep, checksumString, nextSeed)

data Json
  = JNull
  | JBool Boolean
  | JNumber Int
  | JString String
  | JArray (Array Json)
  | JObject (Map String Json)

derive instance Eq Json

data Change
  = Added String
  | Removed String
  | Changed String

instance Show Change where
  show = case _ of
    Added path -> "added " <> path
    Removed path -> "removed " <> path
    Changed path -> "changed " <> path

class Pretty a where
  pretty :: String -> a -> String

instance Pretty Json where
  pretty indent = case _ of
    JNull -> "null"
    JBool true -> "true"
    JBool false -> "false"
    JNumber n -> show n
    JString text -> quote text
    JArray [] -> "[]"
    JArray items -> "[\n" <> String.joinWith ",\n" (items <#> \item -> inner <> pretty inner item) <> "\n" <> indent <> "]"
    JObject fields
      | Map.isEmpty fields -> "{}"
      | otherwise -> "{\n" <> String.joinWith ",\n" (Map.toUnfoldable fields <#> \(key /\ value) -> inner <> quote key <> ": " <> pretty inner value) <> "\n" <> indent <> "}"
    where
    inner = indent <> "  "
    quote text = "\"" <> text <> "\""

main :: Effect Unit
main = do
  documentCount <- inputSize 25000
  let pairs = Array.range 1 documentCount <#> \seed -> do
        let original = evalState generateDocument seed
        original /\ evalState (edit original) (seed * 7 + 3)
  let originals = pairs <#> \(original /\ _) -> original
  let changes = pairs >>= \(original /\ edited) -> diff "$" original edited
  log ("documents: " <> show documentCount)
  log ("nodes: " <> show (sum (originals <#> nodeCount)))
  log ("pretty characters: " <> show (sum (pairs <#> \(original /\ edited) -> String.length (pretty "" original) + String.length (pretty "" edited))))
  log ("pretty checksum: " <> show (foldl (\total document -> checksumStep total (checksumString (pretty "" document))) 0 originals))
  log ("added: " <> show (Array.length (Array.filter isAdded changes)))
  log ("removed: " <> show (Array.length (Array.filter isRemoved changes)))
  log ("changed: " <> show (Array.length (Array.filter isChanged changes)))
  for_ (Array.take 4 changes) \change -> log ("  " <> show change)
  where
  isAdded = case _ of
    Added _ -> true
    _ -> false
  isRemoved = case _ of
    Removed _ -> true
    _ -> false
  isChanged = case _ of
    Changed _ -> true
    _ -> false

nodeCount :: Json -> Int
nodeCount = case _ of
  JArray items -> 1 + sum (items <#> nodeCount)
  JObject fields -> 1 + sum (fields <#> nodeCount)
  _ -> 1

diff :: String -> Json -> Json -> Array Change
diff path before after = case before, after of
  JObject old, JObject new -> Array.fromFoldable (Set.union (Map.keys old) (Map.keys new)) >>= \key ->
    compareAt (path <> "." <> key) (Map.lookup key old) (Map.lookup key new)
  JArray old, JArray new -> indices (max (Array.length old) (Array.length new)) >>= \index ->
    compareAt (path <> "[" <> show index <> "]") (Array.index old index) (Array.index new index)
  _, _
    | before == after -> []
    | otherwise -> [ Changed path ]
  where
  compareAt at = case _, _ of
    Just old, Just new -> diff at old new
    Just _, Nothing -> [ Removed at ]
    Nothing, Just _ -> [ Added at ]
    Nothing, Nothing -> []
  indices count = if count == 0 then [] else Array.range 0 (count - 1)

------------------------------------------------------------------------------------------------
-- Generating and editing

type Generator = State Int

draw :: Int -> Generator Int
draw bound = do
  seed <- get
  let next = nextSeed seed
  put next
  pure (belowFromSeed bound next)

generateDocument :: Generator Json
generateDocument = do
  fieldCount <- draw 6
  objectOf <$> replicateA (fieldCount + 4) field
  where
  field = (/\) <$> (keyName <$> draw 30) <*> generate 1

generate :: Int -> Generator Json
generate depth = do
  kind <- draw (if depth >= 4 then 4 else 6)
  case kind of
    0 -> pure JNull
    1 -> JBool <<< (_ == 0) <$> draw 2
    2 -> JNumber <$> draw 10000
    3 -> JString <<< wordName <$> draw 50
    4 -> do
      count <- draw 6
      JArray <$> replicateA count (generate (depth + 1))
    _ -> do
      count <- draw 7
      objectOf <$> replicateA count ((/\) <$> (keyName <$> draw 30) <*> generate (depth + 1))

edit :: Json -> Generator Json
edit json = do
  roll <- draw 20
  case roll, json of
    0, _ -> generate 3
    1, JNumber n -> pure (JNumber (n + 1))
    2, JObject fields -> do
      key <- keyName <$> draw 30
      pure (JObject (Map.delete key fields))
    3, JObject fields -> do
      key <- keyName <$> draw 30
      value <- generate 3
      pure (JObject (Map.insert key value fields))
    4, JArray items -> pure (JArray (Array.drop 1 items))
    _, JArray items -> JArray <$> traverse edit items
    _, JObject fields -> JObject <$> traverse edit fields
    _, other -> pure other

keyName :: Int -> String
keyName n = "field" <> show n

wordName :: Int -> String
wordName n = "word-" <> show (n * 37)

objectOf :: Array (String /\ Json) -> Json
objectOf fields = JObject (Map.fromFoldable fields)
