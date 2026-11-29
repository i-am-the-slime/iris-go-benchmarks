-- | An Elm-architecture to-do list: a long stream of generated messages is folded through
-- | `update` into a record model, and every so often the model is rendered with `view` into a
-- | summary that goes into a checksum.
module Holdout3.TodoReducer (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, foldl, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Effect (Effect)
import Effect.Console (log)
import Holdout3.Input (inputSize)
import Holdout3.Random (checksumStep, randomInts)

main :: Effect Unit
main = do
  messageCount <- inputSize 800000
  let messages = generateMessages messageCount
  let run = foldl step { model: initialModel, checksum: 0, renders: 0 } (Array.mapWithIndex (\index message -> { index, message }) messages)
  let model = run.model
  log ("messages: " <> show messageCount)
  log ("todos: " <> show (Map.size model.todos))
  log ("done: " <> show (Map.size (Map.filter _.done model.todos)))
  log ("next id: " <> show model.nextId)
  log ("clock: " <> show model.clock)
  log ("renamed: " <> show model.renamed)
  log ("cleared: " <> show model.cleared)
  log ("renders: " <> show run.renders)
  log ("checksum: " <> show run.checksum)
  where
  step run { index, message } = do
    let model = update message run.model
    if index `mod` renderEvery == 0 then run { model = model, checksum = checksumView run.checksum (view model), renders = run.renders + 1 }
    else run { model = model }

  renderEvery = 250

------------------------------------------------------------------------------------------------
-- Model

newtype TodoId = TodoId Int

derive instance Eq TodoId
derive instance Ord TodoId

data Priority = Low | Normal | Urgent

derive instance Eq Priority

data Visibility = ShowAll | ShowActive | ShowCompleted

type Todo = { title :: String, done :: Boolean, createdAt :: Int, priority :: Priority }

type Model =
  { todos :: Map TodoId Todo
  , nextId :: Int
  , visibility :: Visibility
  , clock :: Int
  , renamed :: Int
  , cleared :: Int
  }

initialModel :: Model
initialModel = { todos: Map.empty, nextId: 0, visibility: ShowAll, clock: 0, renamed: 0, cleared: 0 }

------------------------------------------------------------------------------------------------
-- Update

data Msg
  = AddTodo String Priority
  | Toggle TodoId
  | Remove TodoId
  | Rename TodoId String
  | SetVisibility Visibility
  | ClearCompleted
  | ToggleAll
  | BumpPriority TodoId
  | Tick

update :: Msg -> Model -> Model
update message model = case message of
  AddTodo title priority -> model
    { todos = Map.insert (TodoId model.nextId) { title, done: false, createdAt: model.clock, priority } model.todos
    , nextId = model.nextId + 1
    }
  Toggle todoId -> model { todos = Map.update (\todo -> Just todo { done = not todo.done }) todoId model.todos }
  Remove todoId -> model { todos = Map.delete todoId model.todos }
  Rename todoId title -> case Map.lookup todoId model.todos of
    Just todo -> model { todos = Map.insert todoId todo { title = title } model.todos, renamed = model.renamed + 1 }
    Nothing -> model
  SetVisibility visibility -> model { visibility = visibility }
  ClearCompleted -> do
    let remaining = Map.filter (not _.done) model.todos
    model { todos = remaining, cleared = model.cleared + Map.size model.todos - Map.size remaining }
  ToggleAll -> do
    let everythingDone = all _.done model.todos
    model { todos = model.todos <#> _ { done = not everythingDone } }
  BumpPriority todoId -> model { todos = Map.update (\todo -> Just todo { priority = raise todo.priority }) todoId model.todos }
  Tick -> model { clock = model.clock + 1 }
  where
  raise = case _ of
    Low -> Normal
    _ -> Urgent

------------------------------------------------------------------------------------------------
-- View

type ViewSummary = { visibleCount :: Int, urgentVisible :: Int, titleLetters :: Int, oldestAge :: Int }

view :: Model -> ViewSummary
view model = do
  let visible = Array.filter shown (Array.fromFoldable (Map.values model.todos))
  { visibleCount: Array.length visible
  , urgentVisible: Array.length (Array.filter (\todo -> todo.priority == Urgent) visible)
  , titleLetters: sum (visible <#> _.title >>> String.length)
  , oldestAge: foldl (\oldest todo -> max oldest (model.clock - todo.createdAt)) 0 visible
  }
  where
  shown todo = case model.visibility of
    ShowAll -> true
    ShowActive -> not todo.done
    ShowCompleted -> todo.done

checksumView :: Int -> ViewSummary -> Int
checksumView checksum summary =
  foldl checksumStep checksum [ summary.visibleCount, summary.urgentVisible, summary.titleLetters, summary.oldestAge ]

------------------------------------------------------------------------------------------------
-- Generating messages

-- | Each message comes from two random numbers: one picks the kind, the other its details.
generateMessages :: Int -> Array Msg
generateMessages messageCount = Array.range 0 (messageCount - 1) <#> messageAt
  where
  numbers = randomInts 777 (2 * messageCount) 1000000

  messageAt index = do
    let kind = fromMaybe 0 (Array.index numbers (2 * index)) `mod` 1000
    let detail = fromMaybe 0 (Array.index numbers (2 * index + 1))
    let someTodo = TodoId (max 0 (index * 3 / 10 - detail `mod` 2000))
    if kind < 300 then AddTodo (titleFrom detail) (priorityFrom detail)
    else if kind < 500 then Toggle someTodo
    else if kind < 600 then Remove someTodo
    else if kind < 700 then Rename someTodo (titleFrom (detail / 7))
    else if kind < 750 then SetVisibility (visibilityFrom detail)
    else if kind < 753 then ClearCompleted
    else if kind < 754 && detail `mod` 50 == 0 then ToggleAll
    else if kind < 880 then BumpPriority someTodo
    else Tick

  titleFrom detail = wordAt detail <> " " <> wordAt (detail / 16)

  wordAt n = fromMaybe "" (Array.index titleWords (n `mod` 16))

  titleWords = [ "buy", "milk", "call", "mum", "fix", "bike", "write", "report", "water", "plants", "book", "flights", "pay", "rent", "clean", "garage" ]

  priorityFrom detail = case detail `mod` 3 of
    0 -> Low
    1 -> Normal
    _ -> Urgent

  visibilityFrom detail = case detail `mod` 3 of
    0 -> ShowAll
    1 -> ShowActive
    _ -> ShowCompleted
