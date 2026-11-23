module Bench.NQueens (main) where

import Prelude

import Bench.Input (inputSize)
import Data.Foldable (foldl)
import Data.List (List(..), length, (:))
import Effect (Effect)
import Effect.Console (logShow)

main :: Effect Unit
main = do
  n <- inputSize 13
  logShow (queens n)

queens :: Int -> Int
queens n = length (findSolutions n n)

findSolutions :: Int -> Int -> List (List Int)
findSolutions n k
  | k <= 0 = Nil : Nil
  | otherwise = foldl extend Nil (findSolutions n (k - 1))
      where
      extend solutions soln = appendSafe n soln solutions

appendSafe :: Int -> List Int -> List (List Int) -> List (List Int)
appendSafe k soln solutions
  | k <= 0 = solutions
  | safe k 1 soln = appendSafe (k - 1) soln ((k : soln) : solutions)
  | otherwise = appendSafe (k - 1) soln solutions

safe :: Int -> Int -> List Int -> Boolean
safe queen diagonal = case _ of
  Nil -> true
  q : rest -> queen /= q && queen /= q + diagonal && queen /= q - diagonal && safe queen (diagonal + 1) rest
