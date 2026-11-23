module Bench.CFold (main) where

import Prelude

import Bench.Input (inputSize)
import Effect (Effect)
import Effect.Console (log)

data Expr
  = Add Expr Expr
  | Mul Expr Expr
  | Val Int
  | Var Int

main :: Effect Unit
main = do
  n <- inputSize 20
  let e = mkExpr n 1
  log (show (eval e) <> " & " <> show (eval (constFolding (reassoc e))))

mkExpr :: Int -> Int -> Expr
mkExpr n v
  | n == 0 = if v == 0 then Var 1 else Val v
  | otherwise = Add (mkExpr (n - 1) (v + 1)) (mkExpr (n - 1) (max (v - 1) 0))

appendAdd :: Expr -> Expr -> Expr
appendAdd e1 e2 = case e1 of
  Add a1 a2 -> Add a1 (appendAdd a2 e2)
  _ -> Add e1 e2

appendMul :: Expr -> Expr -> Expr
appendMul e1 e2 = case e1 of
  Mul a1 a2 -> Mul a1 (appendMul a2 e2)
  _ -> Mul e1 e2

eval :: Expr -> Int
eval = case _ of
  Var _ -> 0
  Val v -> v
  Add l r -> eval l + eval r
  Mul l r -> eval l * eval r

reassoc :: Expr -> Expr
reassoc = case _ of
  Add e1 e2 -> appendAdd (reassoc e1) (reassoc e2)
  Mul e1 e2 -> appendMul (reassoc e1) (reassoc e2)
  e -> e

constFolding :: Expr -> Expr
constFolding = case _ of
  Add e1 e2 -> foldAdd (constFolding e1) (constFolding e2)
  Mul e1 e2 -> foldMul (constFolding e1) (constFolding e2)
  e -> e
  where
  foldAdd = case _, _ of
    Val a, Val b -> Val (a + b)
    Val a, Add (Val b) x -> Add (Val (a + b)) x
    Val a, Add x (Val b) -> Add (Val (a + b)) x
    x1, x2 -> Add x1 x2
  foldMul = case _, _ of
    Val a, Val b -> Val (a * b)
    Val a, Mul (Val b) x -> Mul (Val (a * b)) x
    Val a, Mul x (Val b) -> Mul (Val (a * b)) x
    x1, x2 -> Mul x1 x2
