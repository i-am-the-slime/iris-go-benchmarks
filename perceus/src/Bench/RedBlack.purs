-- | The red-black tree of Koka's rbtree benchmark (and Roc's r_b_tree_ck).
module Bench.RedBlack (Color(..), Tree(..), insert, foldTree) where

import Prelude

data Color = Red | Black

data Tree k v = Leaf | Node Color (Tree k v) k v (Tree k v)

insert :: forall k v. Ord k => k -> v -> Tree k v -> Tree k v
insert k v tree
  | isRed tree = setBlack (ins k v tree)
  | otherwise = ins k v tree

foldTree :: forall k v b. (k -> v -> b -> b) -> b -> Tree k v -> b
foldTree f acc = case _ of
  Leaf -> acc
  Node _ l k v r -> foldTree f (f k v (foldTree f acc l)) r

ins :: forall k v. Ord k => k -> v -> Tree k v -> Tree k v
ins kx vx = case _ of
  Leaf -> Node Red Leaf kx vx Leaf
  Node Red a ky vy b -> case compare kx ky of
    LT -> Node Red (ins kx vx a) ky vy b
    GT -> Node Red a ky vy (ins kx vx b)
    EQ -> Node Red a kx vx b
  Node Black a ky vy b -> case compare kx ky of
    LT
      | isRed a -> balanceLeft (ins kx vx a) ky vy b
      | otherwise -> Node Black (ins kx vx a) ky vy b
    GT
      | isRed b -> balanceRight a ky vy (ins kx vx b)
      | otherwise -> Node Black a ky vy (ins kx vx b)
    EQ -> Node Black a kx vx b

-- | Rebalances a black node whose left child just became a red node.
balanceLeft :: forall k v. Tree k v -> k -> v -> Tree k v -> Tree k v
balanceLeft left kv vv right = case left of
  Node _ (Node Red l kx vx r1) ky vy r2 -> Node Red (Node Black l kx vx r1) ky vy (Node Black r2 kv vv right)
  Node _ l1 ky vy (Node Red l2 kx vx r) -> Node Red (Node Black l1 ky vy l2) kx vx (Node Black r kv vv right)
  Node _ l ky vy r -> Node Black (Node Red l ky vy r) kv vv right
  Leaf -> Leaf

-- | Rebalances a black node whose right child just became a red node.
balanceRight :: forall k v. Tree k v -> k -> v -> Tree k v -> Tree k v
balanceRight left kv vv right = case right of
  Node _ (Node Red l kx1 vx1 r1) ky vy r2 -> Node Red (Node Black left kv vv l) kx1 vx1 (Node Black r1 ky vy r2)
  Node _ l1 ky vy (Node Red l2 kx2 vx2 r2) -> Node Red (Node Black left kv vv l1) ky vy (Node Black l2 kx2 vx2 r2)
  Node _ l ky vy r -> Node Black left kv vv (Node Red l ky vy r)
  Leaf -> Leaf

isRed :: forall k v. Tree k v -> Boolean
isRed = case _ of
  Node Red _ _ _ _ -> true
  Node Black _ _ _ _ -> false
  Leaf -> false

setBlack :: forall k v. Tree k v -> Tree k v
setBlack = case _ of
  Node _ l k v r -> Node Black l k v r
  Leaf -> Leaf
