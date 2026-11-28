-- | A diff of two DNA sequences: the longest common subsequence by dynamic programming over the
-- | whole table, then walked back from the corner into an edit script of kept, deleted and
-- | inserted letters.
module Holdout.SequenceDiff (main) where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldl, sum)
import Data.Maybe (Maybe(..), fromMaybe)

import Data.Tuple.Nested ((/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (Drawn, checksumStep, draw, drawMany)

main :: Effect Unit
main = do
  pairCount <- inputSize 30
  let diffs = Array.range 1 pairCount <#> \pairNumber -> diff (randomPair pairNumber)
  log ("pairs " <> show pairCount <> ", common letters " <> show (sum (diffs <#> Array.length <<< keptLetters)) <> ", hunks " <> show (sum (diffs <#> hunkCount)))
  log ("checksum " <> show (foldl checksumStep 0 (diffs >>= \edits -> keptLetters edits <#> toCharCode)))
  where
  keptLetters = Array.mapMaybe case _ of
    Keep letter -> Just letter
    _ -> Nothing

data Edit = Keep Char | Delete Char | Insert Char

-- | Stretches of deletions and insertions between kept letters.
hunkCount :: Array Edit -> Int
hunkCount edits = Array.length (Array.filter identity (Array.zipWith startsHunk (Array.cons (Keep ' ') edits) edits))
  where
  startsHunk (Keep _) (Keep _) = false
  startsHunk (Keep _) _ = true
  startsHunk _ _ = false

-- | Prefers deleting from the old sequence over inserting from the new one when both keep the
-- | common subsequence as long.
diff :: { old :: Array Char, new :: Array Char } -> Array Edit
diff { old, new } = Array.reverse (unfoldr stepBack (Array.length old /\ Array.length new))
  where
  table = Array.cons firstRow (Array.scanl nextRow firstRow old)
  firstRow = Array.replicate (Array.length new + 1) 0

  nextRow above letter = Array.cons 0 (Array.scanl (cell letter) 0 (Array.zip (Array.zip above (Array.drop 1 above)) new))
  cell letter left ((diagonal /\ up) /\ other)
    | letter == other = diagonal + 1
    | otherwise = max up left

  stepBack (i /\ j)
    | i > 0 && j > 0 && oldAt i == newAt j = Just (Keep (oldAt i) /\ ((i - 1) /\ (j - 1)))
    | i > 0 && (j == 0 || lengthAt (i - 1) j >= lengthAt i (j - 1)) = Just (Delete (oldAt i) /\ ((i - 1) /\ j))
    | j > 0 = Just (Insert (newAt j) /\ (i /\ (j - 1)))
    | otherwise = Nothing

  lengthAt i j = fromMaybe 0 (Array.index table i >>= \row -> Array.index row j)
  oldAt i = fromMaybe ' ' (Array.index old (i - 1))
  newAt j = fromMaybe ' ' (Array.index new (j - 1))

------------------------------------------------------------------------------------------------
-- Random sequences

-- | A sequence of two thousand bases and a copy of it in which about three bases in twenty are
-- | deleted, changed, or have another inserted before them.
randomPair :: Int -> { old :: Array Char, new :: Array Char }
randomPair seed = do
  let old = drawMany 2000 randomBase seed
  let changes = drawMany 2000 randomChange old.seed
  { old: old.value, new: Array.concat (Array.zipWith applied old.value changes.value) }
  where
  randomChange seed' = do
    let kind = draw 20 seed'
    let base = randomBase kind.seed
    { value: { kind: kind.value, base: base.value }, seed: base.seed }

  applied letter change = case change.kind of
    0 -> []
    1 -> [ change.base ]
    2 -> [ change.base, letter ]
    _ -> [ letter ]

randomBase :: Int -> Drawn Char
randomBase seed = do
  let index = draw 4 seed
  { value: fromMaybe 'A' (Array.index bases index.value), seed: index.seed }
  where
  bases = [ 'A', 'C', 'G', 'T' ]
