-- | 913. Cat and Mouse — solve the game backwards from the positions whose
-- | outcome is obvious, the way endgame tables are built.
module LC.CatAndMouse (main, catMouseGame) where

import Prelude

import Control.Monad.ST (ST)
import Data.Array as Array
import Data.Array.Indexed as Indexed
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Array.ST.Indexed (Fixed, index, read, withFixed, write)
import Data.Foldable (foldl, for_)
import Control.Monad.ST as ST
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)
import LC.Input (inputSize)
import LC.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  log (show [ catMouseGame [ [ 2, 5 ], [ 3 ], [ 0, 4, 5 ], [ 1, 4, 5 ], [ 2, 3 ], [ 0, 2, 3 ] ], catMouseGame [ [ 1, 3 ], [ 0 ], [ 3 ], [ 0, 2 ] ] ])
  games <- inputSize 3000
  let outcomes = Array.range 1 games <#> \gameNumber -> catMouseGame (randomGraph gameNumber)
  log (show (foldl checksumStep 0 outcomes))

data Turn = MouseTurn | CatTurn

derive instance Eq Turn

data Outcome = Undecided | MouseWins | CatWins

derive instance Eq Outcome

-- | Who is where and who moves next.
type Position = { mouse :: Int, cat :: Int, turn :: Turn }

-- | What we know about a position: its outcome, and how many moves the
-- | player to move has left that we have not yet seen lose.
type Knowledge = { outcome :: Outcome, unexploredMoves :: Int }

catMouseGame :: Array (Array Int) -> Int
catMouseGame graph = case outcome of
  MouseWins -> 1
  CatWins -> 2
  Undecided -> 0
  where
  nodeCount = Array.length graph
  keyOf { mouse, cat, turn } = (mouse * nodeCount + cat) * 2 + (if turn == MouseTurn then 0 else 1)
  initialKnowledge = do
    mouse <- Array.range 0 (nodeCount - 1)
    cat <- Array.range 0 (nodeCount - 1)
    turn <- [ MouseTurn, CatTurn ]
    pure { outcome: Undecided, unexploredMoves: movesFor graph { mouse, cat, turn } }
  _ /\ outcome = ST.run (withFixed initialKnowledge \table -> solveBackwards graph keyOf table)

solveBackwards :: forall s h. Array (Array Int) -> (Position -> Int) -> Fixed s h Knowledge -> ST h Outcome
solveBackwards graph keyOf table = do
  pending <- STArray.new
  for_ (obviousPositions graph) \(position /\ outcome) -> decide pending position outcome
  propagate pending
  outcomeAt { mouse: 1, cat: 2, turn: MouseTurn }
  where
  decide :: STArray h (Position /\ Outcome) -> Position -> Outcome -> ST h Unit
  decide pending position outcome = for_ (index (keyOf position) table) \key -> do
    write key { outcome, unexploredMoves: 0 } table
    void (STArray.push (position /\ outcome) pending)

  outcomeAt position = case index (keyOf position) table of
    Just key -> _.outcome <$> read key table
    Nothing -> pure Undecided

  propagate :: STArray h (Position /\ Outcome) -> ST h Unit
  propagate pending = STArray.pop pending >>= case _ of
    Nothing -> pure unit
    Just (position /\ outcome) -> do
      for_ (previousPositions graph position) \previous -> learnFrom pending previous outcome
      propagate pending

  -- | A player who can move into a win takes it; one whose every move loses has lost.
  learnFrom pending previous outcome = for_ (index (keyOf previous) table) \key -> do
    known <- read key table
    when (known.outcome == Undecided) do
      if winsFor previous.turn outcome then decide pending previous outcome
      else if known.unexploredMoves == 1 then decide pending previous outcome
      else write key (known { unexploredMoves = known.unexploredMoves - 1 }) table

winsFor :: Turn -> Outcome -> Boolean
winsFor MouseTurn outcome = outcome == MouseWins
winsFor CatTurn outcome = outcome == CatWins

-- | The mouse in the hole has won; the cat on the mouse has won.
obviousPositions :: Array (Array Int) -> Array (Position /\ Outcome)
obviousPositions graph = do
  cat <- Array.range 1 (Array.length graph - 1)
  turn <- [ MouseTurn, CatTurn ]
  [ { mouse: 0, cat, turn } /\ MouseWins, { mouse: cat, cat, turn } /\ CatWins ]

-- | The positions one move earlier: the other player just moved here.
previousPositions :: Array (Array Int) -> Position -> Array Position
previousPositions graph { mouse, cat, turn } = case turn of
  MouseTurn -> neighboursOf cat graph # Array.filter (_ /= 0) <#> \from -> { mouse, cat: from, turn: CatTurn }
  CatTurn -> neighboursOf mouse graph <#> \from -> { mouse: from, cat, turn: MouseTurn }

-- | The cat may never enter the hole.
movesFor :: Array (Array Int) -> Position -> Int
movesFor graph { mouse, cat, turn } = case turn of
  MouseTurn -> Array.length (neighboursOf mouse graph)
  CatTurn -> Array.length (Array.filter (_ /= 0) (neighboursOf cat graph))

neighboursOf :: Int -> Array (Array Int) -> Array Int
neighboursOf node graph = Indexed.withIndexed graph \nodes -> case Indexed.index node nodes of
  Just at -> Indexed.at at nodes
  Nothing -> []

-- | Fifty nodes, each linked to three random others.
randomGraph :: Int -> Array (Array Int)
randomGraph seed = Array.range 0 (nodeCount - 1) <#> \node -> Set.toUnfoldable (fromMaybe Set.empty (Map.lookup node linked))
  where
  nodeCount = 50
  draws = randomInts seed (nodeCount * 3) nodeCount
  edges = Array.mapWithIndex (\drawNumber other -> (drawNumber / 3) /\ other) draws # Array.filter \(node /\ other) -> node /= other
  linked :: Map Int (Set Int)
  linked = Map.fromFoldableWith Set.union (edges >>= \(node /\ other) -> [ node /\ Set.singleton other, other /\ Set.singleton node ])
