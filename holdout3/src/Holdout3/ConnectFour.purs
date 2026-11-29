-- | Connect four played by two identical engines: negamax with alpha-beta pruning to a fixed
-- | depth, trying centre columns first and scoring quiet positions by counting open lines of
-- | four. Every game starts from a short random opening.
module Holdout3.ConnectFour (main) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (all, any, foldl, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  gameCount <- inputSize 6
  let openings = randomInts 1984 (gameCount * openingPlies) columnCount
  let games = Array.range 0 (gameCount - 1) <#> \game -> playGame (Array.slice (game * openingPlies) ((game + 1) * openingPlies) openings)
  log ("games: " <> show gameCount)
  log ("red wins: " <> show (Array.length (Array.filter (\game -> game.outcome == Won Red) games)))
  log ("yellow wins: " <> show (Array.length (Array.filter (\game -> game.outcome == Won Yellow) games)))
  log ("draws: " <> show (Array.length (Array.filter (\game -> game.outcome == Drawn) games)))
  log ("plies: " <> show (sum (games <#> _.moves >>> Array.length)))
  log ("positions searched: " <> show (sum (games <#> _.positionsSearched)))
  log ("checksum: " <> show (foldl (\checksum game -> foldl checksumStep checksum game.moves) 0 games))
  where
  openingPlies = 4

------------------------------------------------------------------------------------------------
-- The board

data Player = Red | Yellow

derive instance Eq Player

data Outcome = Won Player | Drawn

derive instance Eq Outcome

type Board = { cells :: Array (Maybe Player), toMove :: Player, plies :: Int, lastMove :: Maybe Int }

columnCount :: Int
columnCount = 7

rowCount :: Int
rowCount = 6

emptyBoard :: Board
emptyBoard = { cells: Array.replicate (columnCount * rowCount) Nothing, toMove: Red, plies: 0, lastMove: Nothing }

opponent :: Player -> Player
opponent = case _ of
  Red -> Yellow
  Yellow -> Red

cellIndex :: Int -> Int -> Int
cellIndex row column = row * columnCount + column

cellAt :: Board -> Int -> Maybe Player
cellAt board index = join (Array.index board.cells index)

-- | The board after the player to move drops a disc into a column, unless the column is full.
dropInto :: Int -> Board -> Maybe Board
dropInto column board = do
  row <- Array.find (\row -> cellAt board (cellIndex row column) == Nothing) (Array.range 0 (rowCount - 1))
  let index = cellIndex row column
  cells <- Array.updateAt index (Just board.toMove) board.cells
  pure { cells, toMove: opponent board.toMove, plies: board.plies + 1, lastMove: Just index }

-- | Every line of four cells on the board: across, up and both diagonals.
linesOfFour :: Array (Array Int)
linesOfFour = do
  row <- Array.range 0 (rowCount - 1)
  column <- Array.range 0 (columnCount - 1)
  direction <- [ { up: 0, right: 1 }, { up: 1, right: 0 }, { up: 1, right: 1 }, { up: 1, right: -1 } ]
  let cells = Array.range 0 3 <#> \step -> { row: row + step * direction.up, column: column + step * direction.right }
  guard (all onBoard cells)
  pure (cells <#> \cell -> cellIndex cell.row cell.column)
  where
  onBoard { row, column } = row >= 0 && row < rowCount && column >= 0 && column < columnCount

linesThrough :: Array (Array (Array Int))
linesThrough = Array.range 0 (columnCount * rowCount - 1) <#> \index -> Array.filter (Array.elem index) linesOfFour

-- | Whether the last disc dropped completed a line for the player who dropped it.
lastMoveWon :: Board -> Boolean
lastMoveWon board = case board.lastMove of
  Nothing -> false
  Just index -> any (all (\cell -> cellAt board cell == Just (opponent board.toMove))) (fromMaybe [] (Array.index linesThrough index))

------------------------------------------------------------------------------------------------
-- Search

type Searched = { score :: Int, positions :: Int }

winScore :: Int
winScore = 100000

infinity :: Int
infinity = 1000000

searchDepth :: Int
searchDepth = 7

centreFirst :: Array Int
centreFirst = [ 3, 2, 4, 1, 5, 0, 6 ]

-- | Open lines of four, from the view of the player to move: lines only one side has discs in
-- | count for that side, more so the fuller they are.
heuristic :: Board -> Int
heuristic board = sum (linesOfFour <#> lineScore)
  where
  lineScore line = do
    let mine = Array.length (Array.filter (\cell -> cellAt board cell == Just board.toMove) line)
    let theirs = Array.length (Array.filter (\cell -> cellAt board cell == Just (opponent board.toMove)) line)
    if mine > 0 && theirs > 0 then 0 else weight mine - weight theirs
  weight = case _ of
    3 -> 50
    2 -> 5
    1 -> 1
    _ -> 0

negamax :: Int -> Int -> Int -> Board -> Searched
negamax depth alpha beta board =
  if lastMoveWon board then { score: -(winScore + depth), positions: 1 }
  else if board.plies == columnCount * rowCount then { score: 0, positions: 1 }
  else if depth == 0 then { score: heuristic board, positions: 1 }
  else searchFrom 0 alpha { score: -infinity, positions: 1 }
  where
  searchFrom moveIndex raisedAlpha best = case Array.index centreFirst moveIndex of
    Nothing -> best
    Just column -> case dropInto column board of
      Nothing -> searchFrom (moveIndex + 1) raisedAlpha best
      Just child -> do
        let reply = negamax (depth - 1) (-beta) (-raisedAlpha) child
        let score = -reply.score
        let improved = { score: max best.score score, positions: best.positions + reply.positions }
        if max raisedAlpha score >= beta then improved
        else searchFrom (moveIndex + 1) (max raisedAlpha score) improved

type Choice = { column :: Int, score :: Int, positions :: Int }

-- | The best column for the player to move; on equal scores the more central column wins.
bestMove :: Board -> Choice
bestMove board = foldl consider { column: -1, score: -infinity, positions: 0 } centreFirst
  where
  consider best column = case dropInto column board of
    Nothing -> best
    Just child -> do
      let reply = negamax (searchDepth - 1) (-infinity) (-best.score) child
      let score = -reply.score
      if score > best.score then { column, score, positions: best.positions + reply.positions }
      else best { positions = best.positions + reply.positions }

------------------------------------------------------------------------------------------------
-- Games

type Game = { outcome :: Outcome, moves :: Array Int, positionsSearched :: Int }

playGame :: Array Int -> Game
playGame opening = continue { board: openedBoard, moves: opening, positionsSearched: 0 }
  where
  openedBoard = foldl (\board column -> fromMaybe board (dropInto column board)) emptyBoard opening

  continue game
    | lastMoveWon game.board = { outcome: Won (opponent game.board.toMove), moves: game.moves, positionsSearched: game.positionsSearched }
    | game.board.plies == columnCount * rowCount = { outcome: Drawn, moves: game.moves, positionsSearched: game.positionsSearched }
    | otherwise = do
        let choice = bestMove game.board
        continue
          { board: fromMaybe game.board (dropInto choice.column game.board)
          , moves: Array.snoc game.moves choice.column
          , positionsSearched: game.positionsSearched + choice.positions
          }
