-- | A bank ledger driven by events: accounts open, take deposits and withdrawals, transfer
-- | between each other, freeze and close. Every event is validated, rejected events are
-- | tallied by reason, and interest is credited now and then.
module Holdout4.BankLedger (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Ord.Down (Down(..))
import Data.Tuple (fst, snd)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (randomRows)

type AccountId = Int

data Status = Active | Frozen | Closed

derive instance Eq Status

type Account = { balance :: Int, status :: Status, postings :: Int }

data Event
  = Open AccountId
  | Deposit AccountId Int
  | Withdraw AccountId Int
  | Transfer AccountId AccountId Int
  | Freeze AccountId
  | Unfreeze AccountId
  | Close AccountId
  | CreditInterest

data LedgerError
  = NoSuchAccount AccountId
  | AlreadyOpen AccountId
  | AccountFrozen AccountId
  | AccountClosed AccountId
  | InsufficientFunds { needed :: Int, available :: Int }
  | InvalidAmount Int
  | SameAccount

type Ledger =
  { accounts :: Map AccountId Account
  , deposited :: Int
  , withdrawn :: Int
  , transferred :: Int
  , interest :: Int
  , rejected :: Map String Int
  , shortfall :: Int
  }

main :: Effect Unit
main = do
  eventCount <- inputSize 4000000
  let ledger = foldl record emptyLedger (events eventCount)
  let accounts = Map.values ledger.accounts
  log ("events: " <> show eventCount)
  log ("accounts: " <> show (Map.size ledger.accounts) <> " (" <> show (count Frozen accounts) <> " frozen, " <> show (count Closed accounts) <> " closed)")
  log ("deposited: " <> show ledger.deposited)
  log ("withdrawn: " <> show ledger.withdrawn)
  log ("transferred: " <> show ledger.transferred)
  log ("interest: " <> show ledger.interest)
  log ("held: " <> show (sum (accounts <#> _.balance)))
  log ("postings: " <> show (sum (accounts <#> _.postings)))
  log ("missing for rejected payouts: " <> show ledger.shortfall)
  for_ (Map.toUnfoldable ledger.rejected :: Array _) \(why /\ times) ->
    log ("rejected, " <> why <> ": " <> show times)
  for_ (richest 3 ledger.accounts) \(id /\ balance) ->
    log ("richest #" <> show id <> ": " <> show balance)
  where
  count status = Array.length <<< Array.filter (\account -> account.status == status) <<< Array.fromFoldable

record :: Ledger -> Event -> Ledger
record ledger event = case applyEvent event ledger of
  Right updated -> updated
  Left error -> ledger
    { rejected = Map.insertWith (+) (reason error) 1 ledger.rejected
    , shortfall = ledger.shortfall + case error of
        InsufficientFunds { needed, available } -> needed - available
        _ -> 0
    }

reason :: LedgerError -> String
reason = case _ of
  NoSuchAccount _ -> "no such account"
  AlreadyOpen _ -> "already open"
  AccountFrozen _ -> "frozen"
  AccountClosed _ -> "closed"
  InsufficientFunds _ -> "insufficient funds"
  InvalidAmount _ -> "invalid amount"
  SameAccount -> "same account"

applyEvent :: Event -> Ledger -> Either LedgerError Ledger
applyEvent event ledger = case event of
  Open id -> case Map.lookup id ledger.accounts of
    Just account | account.status == Closed -> Right ledger { accounts = Map.insert id account { status = Active } ledger.accounts }
    Just _ -> Left (AlreadyOpen id)
    Nothing -> Right ledger { accounts = Map.insert id { balance: 0, status: Active, postings: 0 } ledger.accounts }
  Deposit id amount -> do
    validAmount amount
    account <- active id
    pure ledger { accounts = Map.insert id (post amount account) ledger.accounts, deposited = ledger.deposited + amount }
  Withdraw id amount -> do
    validAmount amount
    account <- active id
    covered amount account
    pure ledger { accounts = Map.insert id (post (negate amount) account) ledger.accounts, withdrawn = ledger.withdrawn + amount }
  Transfer from to amount -> do
    validAmount amount
    when (from == to) (Left SameAccount)
    source <- active from
    target <- active to
    covered amount source
    pure ledger
      { accounts = Map.insert to (post amount target) (Map.insert from (post (negate amount) source) ledger.accounts)
      , transferred = ledger.transferred + amount
      }
  Freeze id -> do
    account <- active id
    pure ledger { accounts = Map.insert id account { status = Frozen } ledger.accounts }
  Unfreeze id -> case Map.lookup id ledger.accounts of
    Just account | account.status == Frozen -> Right ledger { accounts = Map.insert id account { status = Active } ledger.accounts }
    Just account | account.status == Closed -> Left (AccountClosed id)
    Just _ -> Right ledger
    Nothing -> Left (NoSuchAccount id)
  Close id -> do
    account <- active id
    pure ledger
      { accounts = Map.insert id { balance: 0, status: Closed, postings: account.postings + 1 } ledger.accounts
      , withdrawn = ledger.withdrawn + account.balance
      }
  CreditInterest -> do
    let credited = ledger.accounts <#> payInterest
    let paid = sum (Map.values credited <#> _.balance) - sum (Map.values ledger.accounts <#> _.balance)
    pure ledger { accounts = credited, interest = ledger.interest + paid }
  where
  active id = case Map.lookup id ledger.accounts of
    Nothing -> Left (NoSuchAccount id)
    Just account -> case account.status of
      Active -> Right account
      Frozen -> Left (AccountFrozen id)
      Closed -> Left (AccountClosed id)
  validAmount amount = when (amount <= 0) (Left (InvalidAmount amount))
  covered amount account = when (account.balance < amount) (Left (InsufficientFunds { needed: amount, available: account.balance }))
  post amount account = account { balance = account.balance + amount, postings = account.postings + 1 }
  payInterest account
    | account.status == Active && account.balance >= 100 = account { balance = account.balance + account.balance / 100 }
    | otherwise = account

richest :: Int -> Map AccountId Account -> Array (AccountId /\ Int)
richest count accounts = Array.take count (Array.sortBy (comparing (Down <<< snd) <> comparing fst) (Map.toUnfoldable (accounts <#> _.balance)))

emptyLedger :: Ledger
emptyLedger = { accounts: Map.empty, deposited: 0, withdrawn: 0, transferred: 0, interest: 0, rejected: Map.empty, shortfall: 0 }

events :: Int -> Array Event
events count = randomRows 2024 count 4 1000000 # Array.mapWithIndex toEvent
  where
  toEvent index row
    | index `mod` 50000 == 49999 = CreditInterest
    | otherwise = case row of
        [ kind, a, b, amount ] -> fromKind (kind `mod` 100) (a `mod` accountCount) (b `mod` accountCount) (amount `mod` 501)
        _ -> CreditInterest
  fromKind kind a b amount
    | kind < 4 = Open a
    | kind < 34 = Deposit a amount
    | kind < 59 = Withdraw a amount
    | kind < 94 = Transfer a b amount
    | kind < 96 = Freeze a
    | kind < 99 = Unfreeze a
    | otherwise = Close a
  accountCount = 6000
