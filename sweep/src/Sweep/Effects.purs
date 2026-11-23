-- | Effect loops, Refs, Maybe/Either traversals, records, newtypes, sum
-- | types, Lists, type-class-polymorphic helpers and closures.
module Sweep.Effects (sections) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (foldM, foldl, for_)
import Data.List (List(..), (:))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Traversable (for, sequence, traverse)
import Data.Tuple.Nested ((/\))
import Effect (Effect, forE, foreachE, whileE)
import Effect.Ref as Ref
import Sweep.Data (digestInts, digestNumber, randomInts, randomNumbers)
import Sweep.Harness (section, sectionEffect)

sections :: Effect Unit
sections = do
  sectionEffect "effect.ref-modify-for_" 100000 numbers sumWithRef identity
  sectionEffect "effect.ref-read-write" 100000 numbers rollingWithReadWrite identity
  sectionEffect "effect.forE" 100000 identity sumIndicesWithForE identity
  sectionEffect "effect.whileE" 100000 identity countdownWithWhileE identity
  sectionEffect "effect.foreachE" 100000 numbers sumWithForeachE identity
  sectionEffect "effect.foldM" 100000 numbers (foldM (\total number -> pure (total + number)) 0) identity
  sectionEffect "effect.for-array" 100000 numbers (\all -> for all \number -> pure (number * 2)) digestInts
  section "maybe.traverse" 100000 numbers (traverse \number -> if number >= 0 then Just (number * 2) else Nothing) (maybe (-1) digestInts)
  section "maybe.sequence" 100000 (map Just <<< numbers) sequence (maybe (-1) digestInts)
  section "maybe.bind-chain" 100000 numbers followTwice digestInts
  section "either.traverse" 100000 numbers (traverse validate) (either (const (-1)) digestInts)
  section "either.foldM" 100000 numbers (foldM (\total number -> if number < 0 then Left number else Right (total + number)) 0) (either (const (-1)) identity)
  section "record.update-fold" 100000 numbers summarise \{ count, total, largest } -> count + total + largest
  section "record.three-field-loop" 100000 numbers walkThree identity
  section "record.five-field-loop" 100000 numbers walkFive identity
  section "newtype.fold" 100000 numbers (map Meters >>> foldl addMeters (Meters 0)) \(Meters total) -> total
  section "adt.shape-area" 100000 shapes (foldl (\total shape -> total + area shape) 0.0) digestNumber
  section "list.cons-reverse" 100000 numbers (List.reverse <<< foldl (flip Cons) Nil) (digestInts <<< Array.fromFoldable)
  section "list.foldl" 100000 (List.fromFoldable <<< numbers) (foldl (+) 0) identity
  section "list.map" 100000 (List.fromFoldable <<< numbers) (map (_ * 2)) (digestInts <<< Array.fromFoldable)
  section "list.non-tail-sum" 10000 (List.fromFoldable <<< numbers) sumList identity
  section "tuple.state-fold" 100000 numbers (foldl (\(older /\ newer) number -> newer /\ ((older + number) `mod` 1000003)) (0 /\ 0)) \(older /\ newer) -> older + newer
  section "class.semiring-sum" 100000 numbers addAll identity
  section "class.ord-largest" 100000 numbers (largestOr 0) identity
  section "closure.adders" 100000 numbers applyAdders digestInts
  section "compose.pipeline" 100000 numbers (map (add 3 >>> (_ * 2) >>> (_ `mod` 1000) >>> sub 1)) digestInts
  section "tree.insert-fold" 10000 numbersWide (sumTree <<< foldl (flip insert) Leaf) identity
  where
  numbers count = randomInts 61 count 1000
  numbersWide count = randomInts 62 count (4 * count)
  shapes count = Array.zipWith shapeFor (randomInts 63 count 3) (randomNumbers 64 count)
  shapeFor 0 size = Circle size
  shapeFor 1 size = Square size
  shapeFor _ size = Rectangle size (size / 2.0)

sumWithRef :: Array Int -> Effect Int
sumWithRef all = do
  total <- Ref.new 0
  for_ all \number -> Ref.modify_ (_ + number) total
  Ref.read total

rollingWithReadWrite :: Array Int -> Effect Int
rollingWithReadWrite all = do
  rolling <- Ref.new 0
  for_ all \number -> do
    current <- Ref.read rolling
    Ref.write ((current * 31 + number) `mod` 1000003) rolling
  Ref.read rolling

sumIndicesWithForE :: Int -> Effect Int
sumIndicesWithForE count = do
  total <- Ref.new 0
  forE 0 count \position -> Ref.modify_ (\sum -> (sum + position) `mod` 1000003) total
  Ref.read total

countdownWithWhileE :: Int -> Effect Int
countdownWithWhileE count = do
  remaining <- Ref.new count
  total <- Ref.new 0
  whileE ((_ > 0) <$> Ref.read remaining) do
    left <- Ref.read remaining
    Ref.modify_ (\sum -> (sum + left) `mod` 1000003) total
    Ref.write (left - 1) remaining
  Ref.read total

sumWithForeachE :: Array Int -> Effect Int
sumWithForeachE all = do
  total <- Ref.new 0
  foreachE all \number -> Ref.modify_ (_ + number) total
  Ref.read total

followTwice :: Array Int -> Array Int
followTwice all = Array.range 0 (Array.length all - 1) <#> \position -> fromMaybe 0 do
  first <- Array.index all position
  second <- Array.index all first
  third <- Array.index all second
  pure (first + second + third)

validate :: Int -> Either String Int
validate number
  | number < 0 = Left "negative"
  | otherwise = Right (number + 1)

type Summary = { count :: Int, total :: Int, largest :: Int }

summarise :: Array Int -> Summary
summarise = foldl step { count: 0, total: 0, largest: 0 }
  where
  step summary number = summary { count = summary.count + 1, total = summary.total + number, largest = max summary.largest number }

type WalkThree = { position :: Int, total :: Int, largest :: Int }

-- | A self-recursive walk whose state is a three-field record.
walkThree :: Array Int -> Int
walkThree values = finish (step { position: 0, total: 0, largest: 0 })
  where
  step :: WalkThree -> WalkThree
  step walk = case Array.index values walk.position of
    Just value -> step walk { position = walk.position + 1, total = walk.total + value, largest = max walk.largest value }
    Nothing -> walk
  finish walk = walk.total + walk.largest

type WalkFive = { position :: Int, smallest :: Int, largest :: Int, total :: Int, above :: Int }

-- | The same walk with a five-field record, like LeetCode 42's `Pour`.
walkFive :: Array Int -> Int
walkFive values = finish (step { position: 0, smallest: 1000, largest: 0, total: 0, above: 0 })
  where
  step :: WalkFive -> WalkFive
  step walk = case Array.index values walk.position of
    Just value -> step walk
      { position = walk.position + 1
      , smallest = min walk.smallest value
      , largest = max walk.largest value
      , total = walk.total + value
      , above = walk.above + (if value > 500 then 1 else 0)
      }
    Nothing -> walk
  finish walk = walk.smallest + walk.largest + walk.total + walk.above

newtype Meters = Meters Int

addMeters :: Meters -> Meters -> Meters
addMeters (Meters left) (Meters right) = Meters (left + right)

data Shape = Circle Number | Square Number | Rectangle Number Number

area :: Shape -> Number
area (Circle radius) = 3.0 * radius * radius
area (Square side) = side * side
area (Rectangle width height) = width * height

sumList :: List Int -> Int
sumList Nil = 0
sumList (number : rest) = number + sumList rest

addAll :: forall a. Semiring a => Array a -> a
addAll = foldl (+) zero

largestOr :: forall a. Ord a => a -> Array a -> a
largestOr = foldl max

applyAdders :: Array Int -> Array Int
applyAdders all = Array.zipWith (#) all adders
  where
  adders = all <#> \offset -> (_ + offset)

data Tree = Leaf | Node Tree Int Tree

insert :: Int -> Tree -> Tree
insert value Leaf = Node Leaf value Leaf
insert value node@(Node left here right)
  | value < here = Node (insert value left) here right
  | value > here = Node left here (insert value right)
  | otherwise = node

sumTree :: Tree -> Int
sumTree Leaf = 0
sumTree (Node left here right) = (sumTree left + here + sumTree right) `mod` 1000003
