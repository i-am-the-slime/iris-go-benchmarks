module Bench.Deriv (main) where

import Prelude

import Bench.Input (inputSize)
import Data.Array ((..))
import Data.Foldable (foldM)
import Effect (Effect)
import Effect.Console (log)

data Expr
  = Val Int
  | Var String
  | Add Expr Expr
  | Mul Expr Expr
  | Pow Expr Expr
  | Ln Expr

main :: Effect Unit
main = do
  n <- inputSize 10
  let x = Var "x"
  void (foldM step (pow x x) (0 .. (n - 1)))
  where
  step f i = do
    let f' = d "x" f
    log (show (i + 1) <> " count: " <> show (count f'))
    pure f'

pown :: Int -> Int -> Int
pown a = case _ of
  0 -> 1
  1 -> a
  n -> do
    let b = pown a (n `div` 2)
    b * b * (if n `mod` 2 == 0 then 1 else a)

add :: Expr -> Expr -> Expr
add = case _, _ of
  Val n, Val m -> Val (n + m)
  Val 0, f -> f
  f, Val 0 -> f
  f, Val n -> add (Val n) f
  Val n, Add (Val m) f -> add (Val (n + m)) f
  f, Add (Val n) g -> add (Val n) (add f g)
  Add f g, h -> add f (add g h)
  f, g -> Add f g

mul :: Expr -> Expr -> Expr
mul = case _, _ of
  Val n, Val m -> Val (n * m)
  Val 0, _ -> Val 0
  _, Val 0 -> Val 0
  Val 1, f -> f
  f, Val 1 -> f
  f, Val n -> mul (Val n) f
  Val n, Mul (Val m) f -> mul (Val (n * m)) f
  f, Mul (Val n) g -> mul (Val n) (mul f g)
  Mul f g, h -> mul f (mul g h)
  f, g -> Mul f g

pow :: Expr -> Expr -> Expr
pow = case _, _ of
  Val m, Val n -> Val (pown m n)
  _, Val 0 -> Val 1
  f, Val 1 -> f
  Val 0, _ -> Val 0
  f, g -> Pow f g

ln :: Expr -> Expr
ln = case _ of
  Val 1 -> Val 0
  f -> Ln f

d :: String -> Expr -> Expr
d x = case _ of
  Val _ -> Val 0
  Var y -> if x == y then Val 1 else Val 0
  Add f g -> add (d x f) (d x g)
  Mul f g -> add (mul f (d x g)) (mul g (d x f))
  Pow f g -> mul (pow f g) (add (mul (mul g (d x f)) (pow f (Val (-1)))) (mul (ln f) (d x g)))
  Ln f -> mul (d x f) (pow f (Val (-1)))

count :: Expr -> Int
count = case _ of
  Val _ -> 1
  Var _ -> 1
  Add f g -> count f + count g
  Mul f g -> count f + count g
  Pow f g -> count f + count g
  Ln f -> count f
