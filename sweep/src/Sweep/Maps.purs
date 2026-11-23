-- | Data.Map, Data.Set and Foreign.Object with Int and String keys.
module Sweep.Maps (sections) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Sweep.Data (checksumStep, digestIntMap, digestIntSet, digestInts, digestObject, digestPairs, digestStringMap, digestStringSet, digestStrings, randomInts, randomWords)
import Sweep.Harness (section)

sections :: Effect Unit
sections = do
  section "map.insert-int" 10000 keys (foldl (\built key -> Map.insert key key built) Map.empty) digestIntMap
  section "map.lookup-int" 10000 mapAndQueries (\(table /\ queries) -> foldl (lookupInto table) 0 queries) identity
  section "map.member-int" 10000 mapAndQueries (\(table /\ queries) -> Array.length (Array.filter (\query -> Map.member query table) queries)) identity
  section "map.delete-int" 10000 mapAndKeys (\(table /\ toDelete) -> foldl (flip Map.delete) table (Array.take (Array.length toDelete / 2) toDelete)) digestIntMap
  section "map.alter-int" 10000 keys (foldl (\counts key -> Map.alter increment (key `mod` 1000) counts) Map.empty) digestIntMap
  section "map.insertWith-int" 10000 keys (foldl (\counts key -> Map.insertWith (+) (key `mod` 1000) 1 counts) Map.empty) digestIntMap
  section "map.fromFoldable-int" 10000 keys (\all -> Map.fromFoldable (all <#> \key -> key /\ key)) digestIntMap
  section "map.toUnfoldable-int" 10000 intMap (Map.toUnfoldable :: Map Int Int -> Array (Int /\ Int)) digestPairs
  section "map.foldl" 10000 intMap (foldl (\total value -> (total + value) `mod` 1000003) 0) identity
  section "map.union" 10000 twoIntMaps (\(left /\ right) -> Map.union left right) digestIntMap
  section "map.unionWith" 10000 twoIntMaps (\(left /\ right) -> Map.unionWith (+) left right) digestIntMap
  section "map.filter" 10000 intMap (Map.filter \value -> value `mod` 2 == 0) digestIntMap
  section "map.keys-values" 10000 intMap (\table -> Array.fromFoldable (Map.keys table) /\ Array.fromFoldable (Map.values table)) \(ks /\ vs) -> digestInts ks + digestInts vs
  section "map.size-per-insert" 10000 keys sizesWhileInserting digestInts
  section "map.insert-tuple-key" 10000 keys (foldl (\built key -> Map.insert (key `mod` 300 /\ key / 300) key built) Map.empty) digestTupleMap
  section "map.insert-string" 10000 words (foldl (\built word -> Map.insert word 1 built) Map.empty) digestStringMap
  section "map.lookup-string" 10000 stringMapAndQueries (\(table /\ queries) -> foldl (lookupInto table) 0 queries) identity
  section "map.insertWith-string" 10000 words (foldl (\counts word -> Map.insertWith (+) word 1 counts) Map.empty) digestStringMap
  section "map.fromFoldable-string" 10000 words (\all -> Map.fromFoldable (all <#> \word -> word /\ 1)) digestStringMap
  section "set.insert-int" 10000 keys (foldl (flip Set.insert) Set.empty) digestIntSet
  section "set.member-int" 10000 setAndQueries (\(set /\ queries) -> Array.length (Array.filter (\query -> Set.member query set) queries)) identity
  section "set.delete-int" 10000 setAndQueries (\(set /\ queries) -> foldl (flip Set.delete) set queries) digestIntSet
  section "set.fromFoldable-int" 10000 keys (Set.fromFoldable :: Array Int -> Set Int) digestIntSet
  section "set.toUnfoldable-int" 10000 intSet (Set.toUnfoldable :: Set Int -> Array Int) digestInts
  section "set.union" 10000 twoIntSets (\(left /\ right) -> Set.union left right) digestIntSet
  section "set.filter" 10000 intSet (Set.filter \value -> value `mod` 2 == 0) digestIntSet
  section "set.insert-string" 10000 words (foldl (flip Set.insert) Set.empty) digestStringSet
  section "set.member-string" 10000 stringSetAndQueries (\(set /\ queries) -> Array.length (Array.filter (\query -> Set.member query set) queries)) identity
  section "set.fromFoldable-string" 10000 words (Set.fromFoldable :: Array String -> Set String) digestStringSet
  section "object.insert" 2000 words (foldl (\built word -> Object.insert word 1 built) Object.empty) digestObject
  section "object.lookup" 10000 objectAndQueries (\(table /\ queries) -> foldl (lookupInObject table) 0 queries) identity
  section "object.fromFoldableWith" 10000 words (\all -> Object.fromFoldableWith (+) (all <#> \word -> word /\ 1)) digestObject
  section "object.fromFoldable" 10000 words (\all -> Object.fromFoldable (all <#> \word -> word /\ 1)) digestObject
  section "object.foldl" 10000 wordObject (foldl (+) 0) identity
  section "object.keys" 10000 wordObject (Array.sort <<< Object.keys) digestStrings
  where
  keys count = randomInts 21 count (4 * count)
  queries count = randomInts 22 count (4 * count)
  words count = randomWords 23 count
  intMap count = Map.fromFoldable (keys count <#> \key -> key /\ key)
  intSet count = Set.fromFoldable (keys count)
  mapAndQueries count = intMap count /\ queries count
  mapAndKeys count = intMap count /\ keys count
  twoIntMaps count = intMap count /\ Map.fromFoldable (queries count <#> \key -> key /\ 1)
  twoIntSets count = intSet count /\ Set.fromFoldable (queries count)
  setAndQueries count = intSet count /\ queries count
  stringMap count = Map.fromFoldable (words count <#> \word -> word /\ 1)
  stringMapAndQueries count = stringMap count /\ randomWords 24 count
  stringSetAndQueries count = Set.fromFoldable (words count) /\ randomWords 24 count
  wordObject count = Object.fromFoldableWith (+) (words count <#> \word -> word /\ 1)
  objectAndQueries count = wordObject count /\ randomWords 24 count

lookupInto :: forall key. Ord key => Map key Int -> Int -> key -> Int
lookupInto table total query = case Map.lookup query table of
  Just value -> (total + value) `mod` 1000003
  Nothing -> total

lookupInObject :: Object Int -> Int -> String -> Int
lookupInObject table total query = case Object.lookup query table of
  Just value -> total + value
  Nothing -> total

increment :: Maybe Int -> Maybe Int
increment (Just count) = Just (count + 1)
increment Nothing = Just 1

sizesWhileInserting :: Array Int -> Array Int
sizesWhileInserting all = (foldl step { table: Map.empty, sizes: [] } all).sizes
  where
  step { table, sizes } key = do
    let grown = Map.insert key unit table
    { table: grown, sizes: if key `mod` 100 == 0 then Array.snoc sizes (Map.size grown) else sizes }

digestTupleMap :: Map (Int /\ Int) Int -> Int
digestTupleMap table = checksumStep (Map.size table) (foldl (\total value -> (total + value) `mod` 1000003) 0 table)
