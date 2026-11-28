-- | A small stack machine: bytecode with local variables and jumps, interpreted one instruction
-- | at a time, running a program that adds up the lengths of the Collatz sequences of 1 to n.
module Holdout.StackMachine (main) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)

main :: Effect Unit
main = do
  limit <- inputSize 50000
  log ("collatz steps below 10: " <> show (totalSteps (run (collatzSteps 10))))
  let finished = run (collatzSteps limit)
  log ("collatz steps below " <> show limit <> ": " <> show (totalSteps finished))
  log ("instructions executed " <> show finished.executed)
  where
  totalSteps machine = local 3 machine

data Instruction
  = Push Int
  | Load Int
  | Store Int
  | Add
  | Multiply
  | Divide
  | Modulo
  | LessThan
  | Equal
  | Jump Int
  | JumpIfZero Int
  | Halt

type Machine = { counter :: Int, stack :: Array Int, locals :: Array Int, executed :: Int }

-- | Runs a program from its first instruction until it halts or runs off its end.
run :: Array Instruction -> Machine
run program = continue { counter: 0, stack: [], locals: Array.replicate 8 0, executed: 0 }
  where
  continue machine = case Array.index program machine.counter of
    Nothing -> machine
    Just Halt -> machine
    Just instruction -> continue (execute instruction machine { counter = machine.counter + 1, executed = machine.executed + 1 })

execute :: Instruction -> Machine -> Machine
execute instruction machine = case instruction of
  Push value -> push value machine
  Load index -> push (local index machine) machine
  Store index -> popInto \value rest -> rest { locals = fromMaybe rest.locals (Array.updateAt index value rest.locals) }
  Add -> arithmetic (+)
  Multiply -> arithmetic (*)
  Divide -> arithmetic div
  Modulo -> arithmetic mod
  LessThan -> arithmetic \a b -> if a < b then 1 else 0
  Equal -> arithmetic \a b -> if a == b then 1 else 0
  Jump target -> machine { counter = target }
  JumpIfZero target -> popInto \value rest -> if value == 0 then rest { counter = target } else rest
  Halt -> machine
  where
  popInto continue = case Array.uncons machine.stack of
    Just { head, tail } -> continue head machine { stack = tail }
    Nothing -> machine
  arithmetic operation = popInto \b afterB -> case Array.uncons afterB.stack of
    Just { head: a, tail } -> afterB { stack = Array.cons (operation a b) tail }
    Nothing -> afterB

push :: Int -> Machine -> Machine
push value machine = machine { stack = Array.cons value machine.stack }

local :: Int -> Machine -> Int
local index machine = fromMaybe 0 (Array.index machine.locals index)

-- | Locals: 0 is n, 1 the sequence's current number, 2 its steps so far, 3 the running total.
collatzSteps :: Int -> Array Instruction
collatzSteps limit =
  [ Push 1, Store 0 --                                    0: n = 1
  , Push 0, Store 3 --                                    2: total = 0
  , Load 0, Push limit, LessThan, JumpIfZero 46 --        4: while n < limit
  , Load 0, Store 1 --                                    8:   x = n
  , Push 0, Store 2 --                                   10:   steps = 0
  , Load 1, Push 1, Equal, JumpIfZero 17 --              12:   while x /= 1
  , Jump 37
  , Load 1, Push 2, Modulo, JumpIfZero 28 --             17:     if x is odd
  , Load 1, Push 3, Multiply, Push 1, Add, Store 1 --    21:       x = 3 x + 1
  , Jump 32
  , Load 1, Push 2, Divide, Store 1 --                   28:     else x = x / 2
  , Load 2, Push 1, Add, Store 2 --                      32:     steps = steps + 1
  , Jump 12
  , Load 3, Load 2, Add, Store 3 --                      37:   total = total + steps
  , Load 0, Push 1, Add, Store 0 --                      41:   n = n + 1
  , Jump 4
  , Halt --                                              46
  ]
