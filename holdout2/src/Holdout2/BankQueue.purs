-- | A bank with six tellers of three speeds, simulated event by event. Customers queue in one of
-- | two lines, VIPs ahead of everyone, and a regular customer who finds 25 people waiting walks
-- | out again.
module Holdout2.BankQueue (main) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.Tuple (fst)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout2.Input (inputSize)
import Holdout2.Random (randomInts)

main :: Effect Unit
main = do
  customerCount <- inputSize 1500000
  let closed = simulate (opening (randomCustomers customerCount))
  log ("customers " <> show customerCount <> ", last one left at " <> show closed.clock)
  log ("served " <> show closed.served <> ", of them VIPs " <> show closed.vipServed <> ", walked out " <> show closed.walkedOut)
  log ("waited " <> show closed.totalWait <> " in all, longest " <> show closed.longestWait <> ", longest line " <> show closed.longestLine)
  log ("served by teller " <> String.joinWith " " (Array.fromFoldable closed.servedBy <#> show))

type Customer = { number :: Int, arrival :: Int, service :: Int, vip :: Boolean }

data Event
  = Arrival Int
  | Departure Int

type Bank =
  { customers :: Array Customer
  , clock :: Int
  , events :: Map (Int /\ Int) Event
  , scheduled :: Int
  , regularLine :: Map Int Customer
  , vipLine :: Map Int Customer
  , idleTellers :: Set Int
  , servedBy :: Map Int Int
  , served :: Int
  , vipServed :: Int
  , walkedOut :: Int
  , totalWait :: Int
  , longestWait :: Int
  , longestLine :: Int
  }

tellerCount :: Int
tellerCount = 6

patience :: Int
patience = 25

opening :: Array Customer -> Bank
opening customers = scheduleArrival 0
  { customers
  , clock: 0
  , events: Map.empty
  , scheduled: 0
  , regularLine: Map.empty
  , vipLine: Map.empty
  , idleTellers: Set.fromFoldable (Array.range 0 (tellerCount - 1))
  , servedBy: Map.fromFoldable (Array.range 0 (tellerCount - 1) <#> \teller -> teller /\ 0)
  , served: 0
  , vipServed: 0
  , walkedOut: 0
  , totalWait: 0
  , longestWait: 0
  , longestLine: 0
  }

-- | Handles the earliest event until there are none left.
simulate :: Bank -> Bank
simulate bank = case Map.findMin bank.events of
  Nothing -> bank
  Just next -> simulate (assignTellers (handle next.value bank { clock = fst next.key, events = Map.delete next.key bank.events }))

handle :: Event -> Bank -> Bank
handle event bank = case event of
  Departure teller -> bank { idleTellers = Set.insert teller bank.idleTellers }
  Arrival number -> case Array.index bank.customers number of
    Nothing -> bank
    Just customer -> joinALine customer (scheduleArrival (number + 1) bank)

joinALine :: Customer -> Bank -> Bank
joinALine customer bank
  | customer.vip = measureLines bank { vipLine = Map.insert customer.number customer bank.vipLine }
  | Map.size bank.regularLine >= patience = bank { walkedOut = bank.walkedOut + 1 }
  | otherwise = measureLines bank { regularLine = Map.insert customer.number customer bank.regularLine }

measureLines :: Bank -> Bank
measureLines lined = lined { longestLine = max lined.longestLine (Map.size lined.regularLine + Map.size lined.vipLine) }

-- | Gives the next customer to the lowest numbered idle teller, for as long as both are there.
assignTellers :: Bank -> Bank
assignTellers bank = case Set.findMin bank.idleTellers, nextCustomer bank of
  Just teller, Just (customer /\ rest) -> assignTellers (serve teller customer rest)
  _, _ -> bank

nextCustomer :: Bank -> Maybe (Customer /\ Bank)
nextCustomer bank = case Map.findMin bank.vipLine, Map.findMin bank.regularLine of
  Just vip, _ -> Just (vip.value /\ bank { vipLine = Map.delete vip.key bank.vipLine })
  Nothing, Just regular -> Just (regular.value /\ bank { regularLine = Map.delete regular.key bank.regularLine })
  Nothing, Nothing -> Nothing

serve :: Int -> Customer -> Bank -> Bank
serve teller customer bank = do
  let wait = bank.clock - customer.arrival
  schedule (bank.clock + serviceTime teller customer) (Departure teller) bank
    { idleTellers = Set.delete teller bank.idleTellers
    , servedBy = Map.insertWith (+) teller 1 bank.servedBy
    , served = bank.served + 1
    , vipServed = if customer.vip then bank.vipServed + 1 else bank.vipServed
    , totalWait = bank.totalWait + wait
    , longestWait = max bank.longestWait wait
    }

-- | Tellers 0 and 3 work at full speed, 1 and 4 take one and a half times as long, 2 and 5 twice.
serviceTime :: Int -> Customer -> Int
serviceTime teller customer = customer.service * (2 + teller `mod` 3) / 2

scheduleArrival :: Int -> Bank -> Bank
scheduleArrival number bank = case Array.index bank.customers number of
  Just customer -> schedule customer.arrival (Arrival number) bank
  Nothing -> bank

-- | Events at the same time happen in the order they were scheduled.
schedule :: Int -> Event -> Bank -> Bank
schedule time event bank = bank { events = Map.insert (time /\ bank.scheduled) event bank.events, scheduled = bank.scheduled + 1 }

------------------------------------------------------------------------------------------------
-- Customers

-- | Arriving 0 to 11 minutes apart, needing 5 to 44 minutes at the counter, one in ten a VIP.
randomCustomers :: Int -> Array Customer
randomCustomers count = Array.zipWith toCustomer (Array.zip arrivals services) (Array.zip vipRolls (Array.range 0 (count - 1)))
  where
  arrivals = Array.scanl (+) 0 (randomInts 1 count 12)
  services = randomInts 2 count 40 <#> (_ + 5)
  vipRolls = randomInts 3 count 10
  toCustomer (arrival /\ service) (vipRoll /\ number) = { number, arrival, service, vip: vipRoll == 0 }
