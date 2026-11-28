-- | A bank ledger: a day's deposits, withdrawals and transfers folded into a map of accounts,
-- | refusing anything that would overdraw, and summed up in a report.
module Holdout.Ledger (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (power)
import Data.Ord.Down (Down(..))
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout.Input (inputSize)
import Holdout.Random (Drawn, draw, drawMany)

main :: Effect Unit
main = do
  transactionCount <- inputSize 4000000
  let transactions = (drawMany transactionCount randomTransaction 31).value
  let ledger = foldl record { accounts: Map.empty, rejected: 0 } transactions
  let accounts = Map.toUnfoldable ledger.accounts <#> \(name /\ account) -> { name, account }
  log ("accounts " <> show (Map.size ledger.accounts) <> ", transactions " <> show transactionCount <> ", rejected " <> show ledger.rejected)
  log ("deposited " <> money (total _.deposited accounts) <> ", withdrawn " <> money (total _.withdrawn accounts) <> ", transferred " <> money (total _.transferredOut accounts))
  log ("held " <> money (total _.balance accounts))
  log "richest:"
  for_ (Array.take 5 (Array.sortBy (comparing (Down <<< _.account.balance) <> comparing _.name) accounts)) \{ name, account } ->
    log (name <> " " <> money account.balance)
  log "most refused:"
  for_ (Array.take 5 (Array.sortBy (comparing (Down <<< _.account.rejected) <> comparing _.name) accounts)) \{ name, account } ->
    log (name <> " " <> show account.rejected)
  where
  total field accounts = sum (accounts <#> \{ account } -> field account)

data Kind = Deposit | Withdrawal | Transfer String

type Transaction = { kind :: Kind, account :: String, cents :: Int }

type Account =
  { balance :: Int
  , deposited :: Int
  , withdrawn :: Int
  , transferredIn :: Int
  , transferredOut :: Int
  , rejected :: Int
  }

type Ledger = { accounts :: Map String Account, rejected :: Int }

-- | Books one transaction, or counts it as refused when the money isn't there.
record :: Ledger -> Transaction -> Ledger
record ledger { kind, account, cents } = case kind of
  Deposit ->
    updated account (\a -> a { balance = a.balance + cents, deposited = a.deposited + cents }) ledger
  Withdrawal
    | balanceOf account < cents -> refused
    | otherwise -> updated account (\a -> a { balance = a.balance - cents, withdrawn = a.withdrawn + cents }) ledger
  Transfer recipient
    | recipient == account || balanceOf account < cents -> refused
    | otherwise -> ledger
        # updated account (\a -> a { balance = a.balance - cents, transferredOut = a.transferredOut + cents })
        # updated recipient (\a -> a { balance = a.balance + cents, transferredIn = a.transferredIn + cents })
  where
  balanceOf name = (accountNamed name ledger).balance
  refused = updated account (\a -> a { rejected = a.rejected + 1 }) ledger { rejected = ledger.rejected + 1 }

updated :: String -> (Account -> Account) -> Ledger -> Ledger
updated name change ledger = ledger { accounts = Map.insert name (change (accountNamed name ledger)) ledger.accounts }

accountNamed :: String -> Ledger -> Account
accountNamed name ledger = fromMaybe newAccount (Map.lookup name ledger.accounts)
  where
  newAccount = { balance: 0, deposited: 0, withdrawn: 0, transferredIn: 0, transferredOut: 0, rejected: 0 }

-- | Cents as dollars, like 1234.05.
money :: Int -> String
money cents = show (cents / 100) <> "." <> zeroPadded 2 (cents `mod` 100)

zeroPadded :: Int -> Int -> String
zeroPadded width number = power "0" (width - CodeUnits.length (show number)) <> show number

------------------------------------------------------------------------------------------------
-- Random transactions

-- | Four in ten are deposits, three withdrawals and three transfers, of up to 10 dollars, between
-- | two thousand accounts.
randomTransaction :: Int -> Drawn Transaction
randomTransaction seed = do
  let kind = draw 10 seed
  let account = draw accountCount kind.seed
  let cents = draw 1000 account.seed
  let transaction = { kind: Deposit, account: accountName account.value, cents: cents.value + 1 }
  if kind.value < 4 then { value: transaction, seed: cents.seed }
  else if kind.value < 7 then { value: transaction { kind = Withdrawal }, seed: cents.seed }
  else do
    let recipient = draw accountCount cents.seed
    { value: transaction { kind = Transfer (accountName recipient.value) }, seed: recipient.seed }
  where
  accountCount = Array.length accountNames
  accountName index = fromMaybe "" (Array.index accountNames index)

accountNames :: Array String
accountNames = Array.range 0 1999 <#> \number -> "acct-" <> zeroPadded 4 number
