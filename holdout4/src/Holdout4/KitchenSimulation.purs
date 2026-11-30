-- | A restaurant kitchen as a discrete-event simulation: orders arrive, free cooks pick them
-- | up (VIP orders first), and an agenda kept in a leftist heap says what happens next.
module Holdout4.KitchenSimulation (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (randomRows)

------------------------------------------------------------------------------------------------
-- A leftist heap

data Heap a = Leaf | Node Int a (Heap a) (Heap a)

rank :: forall a. Heap a -> Int
rank = case _ of
  Leaf -> 0
  Node r _ _ _ -> r

merge :: forall a. Ord a => Heap a -> Heap a -> Heap a
merge Leaf heap = heap
merge heap Leaf = heap
merge left@(Node _ x leftChild rightChild) right@(Node _ y _ _)
  | x <= y = node x leftChild (merge rightChild right)
  | otherwise = merge right left

-- | The child with the shorter right spine goes right.
node :: forall a. a -> Heap a -> Heap a -> Heap a
node value a b
  | rank a >= rank b = Node (rank b + 1) value a b
  | otherwise = Node (rank a + 1) value b a

push :: forall a. Ord a => a -> Heap a -> Heap a
push value = merge (Node 1 value Leaf Leaf)

pop :: forall a. Ord a => Heap a -> Maybe (a /\ Heap a)
pop = case _ of
  Leaf -> Nothing
  Node _ value left right -> Just (value /\ merge left right)

------------------------------------------------------------------------------------------------
-- The kitchen

data Dish = Salad | Soup | Pasta | Steak | Dessert

derive instance Eq Dish
derive instance Ord Dish

instance Show Dish where
  show = case _ of
    Salad -> "salad"
    Soup -> "soup"
    Pasta -> "pasta"
    Steak -> "steak"
    Dessert -> "dessert"

class Recipe a where
  preparationTime :: a -> Int

instance Recipe Dish where
  preparationTime = case _ of
    Salad -> 6
    Soup -> 10
    Pasta -> 20
    Steak -> 40
    Dessert -> 8

type Order = { id :: Int, dish :: Dish, vip :: Boolean, arrivedAt :: Int }

data Event
  = OrderArrives Int
  | CookFinishes Int Order

data Scheduled = Scheduled Int Int Event

instance Eq Scheduled where
  eq (Scheduled at sequence _) (Scheduled otherAt otherSequence _) = at == otherAt && sequence == otherSequence

instance Ord Scheduled where
  compare (Scheduled at sequence _) (Scheduled otherAt otherSequence _) = compare at otherAt <> compare sequence otherSequence

type Stats = { served :: Int, totalWait :: Int, longestWait :: Int, vipServed :: Int, vipWait :: Int, longestQueue :: Int, dishes :: Map Dish Int }

type Kitchen =
  { now :: Int
  , agenda :: Heap Scheduled
  , scheduled :: Int
  , idleCooks :: Set Int
  , waiting :: Map (Int /\ Int) Order
  , stats :: Stats
  }

main :: Effect Unit
main = do
  orderCount <- inputSize 1600000
  let tickets = randomRows 4242 orderCount 3 1000000
  let kitchen = simulate tickets (schedule 0 (OrderArrives 0) (openKitchen 6))
  log ("orders: " <> show orderCount)
  log ("served: " <> show kitchen.stats.served)
  log ("average wait: " <> show (kitchen.stats.totalWait / max 1 kitchen.stats.served))
  log ("longest wait: " <> show kitchen.stats.longestWait)
  log ("average VIP wait: " <> show (kitchen.stats.vipWait / max 1 kitchen.stats.vipServed))
  log ("longest queue: " <> show kitchen.stats.longestQueue)
  for_ (Map.toUnfoldable kitchen.stats.dishes :: Array _) \(dish /\ count) ->
    log (show dish <> ": " <> show count)
  log ("kitchen closed at: " <> show kitchen.now)

openKitchen :: Int -> Kitchen
openKitchen cooks =
  { now: 0
  , agenda: Leaf
  , scheduled: 0
  , idleCooks: Set.fromFoldable (Array.range 1 cooks)
  , waiting: Map.empty
  , stats: { served: 0, totalWait: 0, longestWait: 0, vipServed: 0, vipWait: 0, longestQueue: 0, dishes: Map.empty }
  }

simulate :: Array (Array Int) -> Kitchen -> Kitchen
simulate tickets kitchen = case pop kitchen.agenda of
  Nothing -> kitchen
  Just (Scheduled at _ event /\ rest) -> simulate tickets (happen tickets event kitchen { now = at, agenda = rest })

schedule :: Int -> Event -> Kitchen -> Kitchen
schedule at event kitchen = kitchen
  { agenda = push (Scheduled at kitchen.scheduled event) kitchen.agenda
  , scheduled = kitchen.scheduled + 1
  }

happen :: Array (Array Int) -> Event -> Kitchen -> Kitchen
happen tickets event kitchen = case event of
  OrderArrives index -> do
    let order = orderFrom index kitchen.now (fromMaybe [] (Array.index tickets index))
    let next = if index + 1 < Array.length tickets then schedule (kitchen.now + gapBefore (index + 1)) (OrderArrives (index + 1)) kitchen else kitchen
    case Set.findMin next.idleCooks of
      Just cook -> startCooking cook order next { idleCooks = Set.delete cook next.idleCooks }
      Nothing -> enqueue order next
  CookFinishes cook order -> do
    let done = kitchen { stats = kitchen.stats { served = kitchen.stats.served + 1, dishes = Map.insertWith (+) order.dish 1 kitchen.stats.dishes } }
    case Map.findMin done.waiting of
      Just { key, value: nextOrder } -> startCooking cook nextOrder done { waiting = Map.delete key done.waiting }
      Nothing -> done { idleCooks = Set.insert cook done.idleCooks }
  where
  gapBefore index = case Array.index tickets index of
    Just [ gap, _, _ ] -> 1 + gap `mod` 4
    _ -> 1

enqueue :: Order -> Kitchen -> Kitchen
enqueue order kitchen = do
  let waiting = Map.insert ((if order.vip then 0 else 1) /\ order.id) order kitchen.waiting
  kitchen { waiting = waiting, stats = kitchen.stats { longestQueue = max kitchen.stats.longestQueue (Map.size waiting) } }

startCooking :: Int -> Order -> Kitchen -> Kitchen
startCooking cook order kitchen = schedule (kitchen.now + preparationTime order.dish) (CookFinishes cook order) kitchen
  { stats = kitchen.stats
      { totalWait = kitchen.stats.totalWait + wait
      , longestWait = max kitchen.stats.longestWait wait
      , vipServed = kitchen.stats.vipServed + if order.vip then 1 else 0
      , vipWait = kitchen.stats.vipWait + if order.vip then wait else 0
      }
  }
  where
  wait = kitchen.now - order.arrivedAt

orderFrom :: Int -> Int -> Array Int -> Order
orderFrom id now ticket = case ticket of
  [ _, dish, vip ] -> { id, dish: dishFrom (dish `mod` 10), vip: vip `mod` 10 == 0, arrivedAt: now }
  _ -> { id, dish: Salad, vip: false, arrivedAt: now }
  where
  dishFrom n
    | n < 3 = Salad
    | n < 5 = Soup
    | n < 7 = Pasta
    | n < 8 = Steak
    | otherwise = Dessert
