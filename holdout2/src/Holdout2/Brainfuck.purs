-- | A Brainfuck interpreter running a generated program of nested counting loops. The source is
-- | compiled first: runs of `+ - < >` fold into one instruction each, and every bracket learns
-- | where its partner is.
module Holdout2.Brainfuck (main) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Monoid (power)
import Data.String as String
import Data.String.CodeUnits (toCharArray)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (Drawn, checksumStep, draw, drawMany)

main :: Effect Unit
main = do
  blockCount <- inputSize 25000
  let source = String.joinWith "" (drawMany blockCount (loopAt 3) 4242).value
  let program = compile source
  let finished = run program
  log ("program " <> show (String.length source) <> " characters, " <> show (Array.length program) <> " instructions")
  log ("executed " <> show finished.executed <> ", outputs " <> show finished.outputs <> ", output checksum " <> show finished.checksum)

data Instruction
  = Add Int
  | Move Int
  | Output
  | OpenLoop Int
  | CloseLoop Int

compile :: String -> Array Instruction
compile source = Array.mapWithIndex withPartner instructions
  where
  instructions = Array.group (toCharArray source) >>= \sameChars -> do
    let count = NonEmptyArray.length sameChars
    case NonEmptyArray.head sameChars of
      '+' -> [ Add count ]
      '-' -> [ Add (negate count) ]
      '>' -> [ Move count ]
      '<' -> [ Move (negate count) ]
      '.' -> Array.replicate count Output
      '[' -> Array.replicate count (OpenLoop 0)
      ']' -> Array.replicate count (CloseLoop 0)
      _ -> []

  partners = (foldl pairUp { open: [], pairs: Map.empty } (Array.mapWithIndex (/\) instructions)).pairs
  pairUp state (index /\ instruction) = case instruction of
    OpenLoop _ -> state { open = Array.cons index state.open }
    CloseLoop _ -> case Array.uncons state.open of
      Just { head: opening, tail } -> { open: tail, pairs: Map.insert opening index (Map.insert index opening state.pairs) }
      Nothing -> state
    _ -> state

  withPartner index = case _ of
    OpenLoop _ -> OpenLoop (partnerOf index)
    CloseLoop _ -> CloseLoop (partnerOf index)
    other -> other
  partnerOf index = fromMaybe index (Map.lookup index partners)

type Machine = { counter :: Int, pointer :: Int, executed :: Int, outputs :: Int, checksum :: Int }

-- | Runs on a tape of 30000 byte cells until the program counter runs off the end.
run :: Array Instruction -> Machine
run program = ST.run do
  tape <- STArray.thaw (Array.replicate 30000 0)
  tailRecM (step tape) { counter: 0, pointer: 0, executed: 0, outputs: 0, checksum: 0 }
  where
  step :: forall r. STArray r Int -> Machine -> ST r (Step Machine Machine)
  step tape machine = case Array.index program machine.counter of
    Nothing -> pure (Done machine)
    Just instruction -> Loop <$> execute tape instruction machine { counter = machine.counter + 1, executed = machine.executed + 1 }

execute :: forall r. STArray r Int -> Instruction -> Machine -> ST r Machine
execute tape instruction machine = case instruction of
  Add amount -> do
    _ <- STArray.modify machine.pointer (\cell -> (cell + amount) `mod` 256) tape
    pure machine
  Move distance -> pure machine { pointer = machine.pointer + distance }
  Output -> currentCell <#> \cell -> machine { outputs = machine.outputs + 1, checksum = checksumStep machine.checksum cell }
  OpenLoop partner -> currentCell <#> \cell -> if cell == 0 then machine { counter = partner + 1 } else machine
  CloseLoop partner -> currentCell <#> \cell -> if cell /= 0 then machine { counter = partner + 1 } else machine
  where
  currentCell = fromMaybe 0 <$> STArray.peek machine.pointer tape

------------------------------------------------------------------------------------------------
-- A generated program

-- | A loop that counts its cell down from 2 to 9. Its body works on the three cells to the right
-- | and may hold loops of its own on the fourth, so every loop ends and leaves its counter at 0.
loopAt :: Int -> Int -> Drawn String
loopAt depth seed = do
  let times = draw 8 seed
  let inside = loopBody depth times.seed
  { value: power "+" (times.value + 2) <> "[>" <> inside.value <> "<-]", seed: inside.seed }

-- | Two to five steps, each touching a cell one to three to the right of the counter, or nesting a
-- | loop four to the right. It starts and ends one to the right.
loopBody :: Int -> Int -> Drawn String
loopBody depth seed = do
  let stepCount = draw 4 seed
  let steps = foldl (\written _ -> addStep written) { text: "", offset: 1, seed: stepCount.seed } (Array.replicate (stepCount.value + 2) unit)
  { value: steps.text <> moveBetween steps.offset 1, seed: steps.seed }
  where
  addStep written = do
    let kind = draw (if depth > 0 then 4 else 3) written.seed
    case kind.value of
      3 -> do
        let nested = loopAt (depth - 1) kind.seed
        { text: written.text <> moveBetween written.offset 4 <> nested.value, offset: 4, seed: nested.seed }
      2 -> do
        let target = draw 3 kind.seed
        { text: written.text <> moveBetween written.offset (target.value + 1) <> ".", offset: target.value + 1, seed: target.seed }
      _ -> do
        let target = draw 3 kind.seed
        let amount = draw 4 target.seed
        let change = power (if kind.value == 0 then "+" else "-") (amount.value + 1)
        { text: written.text <> moveBetween written.offset (target.value + 1) <> change, offset: target.value + 1, seed: amount.seed }

moveBetween :: Int -> Int -> String
moveBetween from to
  | to >= from = power ">" (to - from)
  | otherwise = power "<" (from - to)
