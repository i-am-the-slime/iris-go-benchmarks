-- | A chess move generator over random positions: pseudo-legal moves for every piece, the
-- | captures they make, how many replies the opponent has after each, and which moves check.
module Holdout4.ChessMoves (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (randomRows)

data Color = White | Black

derive instance Eq Color

data Kind = King | Queen | Rook | Bishop | Knight | Pawn

derive instance Eq Kind
derive instance Ord Kind

instance Show Kind where
  show = case _ of
    King -> "king"
    Queen -> "queen"
    Rook -> "rook"
    Bishop -> "bishop"
    Knight -> "knight"
    Pawn -> "pawn"

type Piece = { color :: Color, kind :: Kind }

type Square = { file :: Int, rank :: Int }

type Board = Map Square Piece

type Move = { from :: Square, to :: Square, captured :: Maybe Kind }

type Tally = { moves :: Int, replies :: Int, checks :: Int, captures :: Map Kind Int }

main :: Effect Unit
main = do
  positionCount <- inputSize 16000
  let tally = foldl analyse { moves: 0, replies: 0, checks: 0, captures: Map.empty } (positions positionCount)
  log ("positions: " <> show positionCount)
  log ("white moves: " <> show tally.moves)
  log ("black replies: " <> show tally.replies)
  log ("checking moves: " <> show tally.checks)
  for_ (Map.toUnfoldable tally.captures :: Array _) \(kind /\ count) ->
    log ("captures " <> show kind <> ": " <> show count)

analyse :: Tally -> Board -> Tally
analyse tally board = foldl countMove tally (movesFor White board)
  where
  countMove counts move = do
    let after = play move board
    counts
      { moves = counts.moves + 1
      , replies = counts.replies + Array.length (movesFor Black after)
      , checks = counts.checks + if Array.any capturesKing (movesFor White after) then 1 else 0
      , captures = case move.captured of
          Just kind -> Map.insertWith (+) kind 1 counts.captures
          Nothing -> counts.captures
      }
  capturesKing move = move.captured == Just King

play :: Move -> Board -> Board
play move board = case Map.lookup move.from board of
  Just piece -> Map.insert move.to piece (Map.delete move.from board)
  Nothing -> board

------------------------------------------------------------------------------------------------
-- Move generation

movesFor :: Color -> Board -> Array Move
movesFor color board = Map.toUnfoldable board >>= \(from /\ piece) ->
  if piece.color == color then pieceMoves from piece.kind else []
  where
  pieceMoves from = case _ of
    King -> Array.mapMaybe (step from) (straight <> diagonal)
    Knight -> Array.mapMaybe (step from) knightJumps
    Rook -> straight >>= ray from (shift from)
    Bishop -> diagonal >>= ray from (shift from)
    Queen -> (straight <> diagonal) >>= ray from (shift from)
    Pawn -> pawnMoves from

  step from offset = do
    let to = shift from offset
    if not (onBoard to) then Nothing
    else case Map.lookup to board of
      Nothing -> Just { from, to, captured: Nothing }
      Just other
        | other.color /= color -> Just { from, to, captured: Just other.kind }
        | otherwise -> Nothing

  ray from next offset = do
    let to = next offset
    if not (onBoard to) then []
    else case Map.lookup to board of
      Nothing -> Array.cons { from, to, captured: Nothing } (ray from (shift to) offset)
      Just other
        | other.color /= color -> [ { from, to, captured: Just other.kind } ]
        | otherwise -> []

  pawnMoves from = pushes <> Array.mapMaybe capture [ -1 /\ forward, 1 /\ forward ]
    where
    forward = if color == White then 1 else -1
    startRank = if color == White then 1 else 6
    one = shift from (0 /\ forward)
    two = shift from (0 /\ (2 * forward))
    pushes
      | not (onBoard one) || Map.member one board = []
      | from.rank == startRank && not (Map.member two board) = [ { from, to: one, captured: Nothing }, { from, to: two, captured: Nothing } ]
      | otherwise = [ { from, to: one, captured: Nothing } ]
    capture offset = do
      let to = shift from offset
      other <- Map.lookup to board
      if other.color /= color then Just { from, to, captured: Just other.kind } else Nothing

shift :: Square -> Int /\ Int -> Square
shift square (df /\ dr) = { file: square.file + df, rank: square.rank + dr }

onBoard :: Square -> Boolean
onBoard { file, rank } = file >= 0 && file < 8 && rank >= 0 && rank < 8

straight :: Array (Int /\ Int)
straight = [ 1 /\ 0, -1 /\ 0, 0 /\ 1, 0 /\ -1 ]

diagonal :: Array (Int /\ Int)
diagonal = [ 1 /\ 1, 1 /\ -1, -1 /\ 1, -1 /\ -1 ]

knightJumps :: Array (Int /\ Int)
knightJumps = [ 1 /\ 2, 2 /\ 1, 2 /\ -1, 1 /\ -2, -1 /\ -2, -2 /\ -1, -2 /\ 1, -1 /\ 2 ]

------------------------------------------------------------------------------------------------
-- Positions

positions :: Int -> Array Board
positions count = randomRows 64 count 30 1000000 <#> position

position :: Array Int -> Board
position row = foldl place kings (pairs (Array.drop 2 row))
  where
  whiteKing = squareOf (at 0)
  blackKing = squareOf (if at 1 `mod` 64 == at 0 `mod` 64 then at 1 + 1 else at 1)
  kings = Map.fromFoldable [ whiteKing /\ { color: White, kind: King }, blackKing /\ { color: Black, kind: King } ]
  at index = fromMaybe 0 (Array.index row index)
  pairs numbers = Array.range 0 (Array.length numbers / 2 - 1) <#> \i ->
    fromMaybe 0 (Array.index numbers (2 * i)) /\ fromMaybe 0 (Array.index numbers (2 * i + 1))
  place board (where_ /\ what) = do
    let square = squareOf where_
    let piece = { color: if (what / 10) `mod` 2 == 0 then White else Black, kind: kindOf (what `mod` 10) }
    if Map.member square board || piece.kind == Pawn && (square.rank == 0 || square.rank == 7) then board
    else Map.insert square piece board
  kindOf code
    | code == 0 = Queen
    | code < 3 = Rook
    | code < 5 = Bishop
    | code < 7 = Knight
    | otherwise = Pawn

squareOf :: Int -> Square
squareOf n = { file: n `mod` 8, rank: (n / 8) `mod` 8 }
