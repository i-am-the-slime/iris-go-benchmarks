-- | Data.Array, one idiomatic operation per section.
module Sweep.Arrays (sections) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (foldl, foldr, intercalate)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List)
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord (comparing)
import Data.String as String
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Sweep.Data (digestBool, digestInts, digestMaybeInt, digestNumbers, digestPairs, digestString, digestStrings, randomInts, randomNumbers, randomWords)
import Sweep.Harness (section)

sections :: Effect Unit
sections = do
  section "array.cons-build" 2000 numbers (foldl (flip Array.cons) []) digestInts
  section "array.snoc-build" 2000 numbers (foldl Array.snoc []) digestInts
  section "array.uncons-walk" 2000 numbers (sumByUncons 0) identity
  section "array.unsnoc-stack" 2000 numbers (sumByUnsnoc 0) identity
  section "array.head-tail-walk" 2000 numbers (sumByHeadTail 0) identity
  section "array.last-init-walk" 2000 numbers (sumByLastInit 0) identity
  section "array.index-random" 100000 numbersWithPositions sumAtPositions identity
  section "array.updateAt-loop" 2000 numbersWithPositions updateAtEach digestInts
  section "array.modifyAt-loop" 2000 numbersWithPositions modifyAtEach digestInts
  section "array.insertAt-loop" 2000 numbers insertAtEach digestInts
  section "array.deleteAt-loop" 2000 numbers deleteHalf digestInts
  section "array.insert-sorted" 2000 numbers (foldl (flip Array.insert) []) digestInts
  section "array.filter" 100000 numbers (Array.filter isEven) digestInts
  section "array.partition" 100000 numbers (Array.partition (_ < 500)) \{ yes, no } -> digestInts yes + digestInts no
  section "array.map" 100000 numbers (map (\number -> number * 3 + 1)) digestInts
  section "array.mapWithIndex" 100000 numbers (Array.mapWithIndex (+)) digestInts
  section "array.concatMap" 100000 numbers (Array.concatMap \number -> [ number, number + 1 ]) digestInts
  section "array.concat" 100000 chunksOfTen Array.concat digestInts
  section "array.zipWith" 100000 twoNumberArrays (\(left /\ right) -> Array.zipWith (+) left right) digestInts
  section "array.zip-unzip" 100000 twoNumberArrays (\(left /\ right) -> Array.unzip (Array.zip left right)) \(left /\ right) -> digestInts left + digestInts right
  section "array.foldr" 100000 numbers (foldr (\number total -> (total * 7 + number) `mod` 1000003) 0) identity
  section "array.foldlWithIndex" 100000 numbers (foldlWithIndex (\position total number -> (total + position * number) `mod` 1000003) 0) identity
  section "array.scanl" 100000 numbers (Array.scanl (+) 0) digestInts
  section "array.reverse" 100000 numbers Array.reverse digestInts
  section "array.sort-int" 100000 numbers Array.sort digestInts
  section "array.sortBy-descending" 100000 numbers (Array.sortBy (flip compare)) digestInts
  section "array.sortWith-record" 100000 keyedRecords (Array.sortWith _.key) (digestInts <<< map _.value)
  section "array.sortBy-two-keys" 100000 keyedRecords (Array.sortBy (comparing _.group <> comparing _.key)) (digestInts <<< map _.value)
  section "array.sort-number" 100000 (randomNumbers 3) Array.sort digestNumbers
  section "array.sort-string" 100000 (randomWords 4) Array.sort digestStrings
  section "array.nub" 100000 numbers Array.nub digestInts
  section "array.nubBy" 100000 numbers (Array.nubBy (comparing (_ `mod` 100))) digestInts
  section "array.group" 100000 sortedNumbers (map NonEmptyArray.length <<< Array.group) digestInts
  section "array.groupBy" 100000 sortedNumbers (map NonEmptyArray.length <<< Array.groupBy sameTen) digestInts
  section "array.slice-windows" 100000 numbers sumOfWindows identity
  section "array.take-drop" 100000 numbers takeAndDropHalf \(front /\ back) -> digestInts front + digestInts back
  section "array.span" 100000 sortedNumbers (Array.span (_ < 500)) \{ init, rest } -> digestInts init + digestInts rest
  section "array.takeWhile-dropWhile" 100000 sortedNumbers (\all -> Array.takeWhile (_ < 500) all /\ Array.dropWhile (_ < 500) all) \(front /\ back) -> digestInts front + digestInts back
  section "array.find" 100000 numbers findEachTarget digestInts
  section "array.findIndex" 100000 numbers findIndexOfEachTarget digestInts
  section "array.elem" 100000 numbers countPresentTargets identity
  section "array.range" 100000 identity (Array.range 0) digestInts
  section "array.replicate" 100000 identity (\count -> Array.replicate count 7) digestInts
  section "array.mapMaybe" 100000 numbers (Array.mapMaybe halfOfEven) digestInts
  section "array.joinWith-show" 100000 numbers (String.joinWith "," <<< map show) digestString
  section "array.intercalate" 2000 (randomWords 5) (intercalate ", ") digestString
  section "array.fromFoldable-list" 100000 (List.fromFoldable <<< numbers) Array.fromFoldable digestInts
  section "array.toUnfoldable-list" 100000 numbers (Array.toUnfoldable :: Array Int -> List Int) (digestInts <<< Array.fromFoldable)
  section "array.head-last-index" 100000 numbers endsAndMiddle digestInts
  section "array.length-nested" 100000 chunksOfTen (foldl (\total chunk -> total + Array.length chunk) 0) identity
  section "array.zip-pairs" 100000 twoNumberArrays (\(left /\ right) -> Array.zip left right) digestPairs
  section "array.number-map" 100000 (randomNumbers 6) (map (_ * 1.5)) digestNumbers
  section "array.all-any" 100000 numbers (\all -> Array.all (_ >= 0) all /\ Array.any (_ > 999) all) \(everyOne /\ someOne) -> digestBool everyOne + digestBool someOne
  section "array.findLast" 100000 numbers (Array.findLastIndex (_ == 0)) digestMaybeInt
  where
  numbers count = randomInts 1 count 1000
  sortedNumbers count = Array.sort (numbers count)
  numbersWithPositions count = numbers count /\ randomInts 2 count count
  twoNumberArrays count = numbers count /\ randomInts 9 count 1000
  chunksOfTen count = Array.range 0 (count / 10 - 1) <#> \chunk -> Array.range (chunk * 10) (chunk * 10 + 9)
  keyedRecords count = Array.mapWithIndex (\position number -> { key: number, group: number `mod` 10, value: position }) (numbers count)
  isEven number = number `mod` 2 == 0
  sameTen left right = left / 10 == right / 10
  halfOfEven number
    | isEven number = Just (number / 2)
    | otherwise = Nothing

-- | The classic pattern-matching walk: take the first element off until nothing is left.
sumByUncons :: Int -> Array Int -> Int
sumByUncons total remaining = case Array.uncons remaining of
  Just { head, tail } -> sumByUncons (total + head) tail
  Nothing -> total

-- | A stack popped from its end.
sumByUnsnoc :: Int -> Array Int -> Int
sumByUnsnoc total stack = case Array.unsnoc stack of
  Just { init, last } -> sumByUnsnoc (total + last) init
  Nothing -> total

sumByHeadTail :: Int -> Array Int -> Int
sumByHeadTail total remaining = case Array.head remaining, Array.tail remaining of
  Just first, Just rest -> sumByHeadTail (total + first) rest
  _, _ -> total

sumByLastInit :: Int -> Array Int -> Int
sumByLastInit total remaining = case Array.last remaining, Array.init remaining of
  Just final, Just rest -> sumByLastInit (total + final) rest
  _, _ -> total

sumAtPositions :: Array Int /\ Array Int -> Int
sumAtPositions (values /\ positions) = foldl addValueAt 0 positions
  where
  addValueAt total position = total + fromMaybe 0 (Array.index values position)

updateAtEach :: Array Int /\ Array Int -> Array Int
updateAtEach (values /\ positions) = foldl overwrite values positions
  where
  overwrite current position = fromMaybe current (Array.updateAt position (position * 3) current)

modifyAtEach :: Array Int /\ Array Int -> Array Int
modifyAtEach (values /\ positions) = foldl bump values positions
  where
  bump current position = fromMaybe current (Array.modifyAt position (_ + 1) current)

insertAtEach :: Array Int -> Array Int
insertAtEach = foldl insertNumber []
  where
  insertNumber current number = fromMaybe current (Array.insertAt (number `mod` (Array.length current + 1)) number current)

deleteHalf :: Array Int -> Array Int
deleteHalf values = foldl deleteNumber values (Array.take (Array.length values / 2) values)
  where
  deleteNumber current number = fromMaybe current (Array.deleteAt (number `mod` Array.length current) current)

sumOfWindows :: Array Int -> Int
sumOfWindows values = foldl addWindow 0 (Array.range 0 (Array.length values / 16 - 1))
  where
  addWindow total window = total + foldl (+) 0 (Array.slice (window * 16) (window * 16 + 16) values)

takeAndDropHalf :: Array Int -> Array Int /\ Array Int
takeAndDropHalf values = do
  let half = Array.length values / 2
  Array.take half values /\ Array.drop half values

targets :: Array Int
targets = Array.range 1000 1019

findEachTarget :: Array Int -> Array Int
findEachTarget values = targets <#> \target -> fromMaybe 0 (Array.find (_ == target) values)

findIndexOfEachTarget :: Array Int -> Array Int
findIndexOfEachTarget values = targets <#> \target -> fromMaybe (-1) (Array.findIndex (_ == target) values)

countPresentTargets :: Array Int -> Int
countPresentTargets values = Array.length (Array.filter (\target -> Array.elem target values) targets)

endsAndMiddle :: Array Int -> Array Int
endsAndMiddle values = Array.range 0 (Array.length values - 1) <#> \position -> do
  let first = fromMaybe 0 (Array.head values)
  let final = fromMaybe 0 (Array.last values)
  first + final + fromMaybe 0 (Array.index values position)
