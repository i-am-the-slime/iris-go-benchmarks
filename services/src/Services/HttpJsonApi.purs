-- | A small to-do REST service: create, get, list with a filter and pages, update, and a
-- | request counter every handler bumps on the way in. The items live in an `IORef (Map Int Item)`.
module Services.HttpJsonApi where

import Prelude

import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Int as Int
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (un)
import Data.String as String
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Class (liftEffect)
import Go.IO (IO, launchIO_)
import Go.IO.Console (log)
import Go.IO.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Go.OS (Arg(..), args)
import Yoga.Go.HTTP.Om (Handler, Host(..), OmIO, Port(..), createServer, defaultServerOptions, handle, listen, liftIO, registerAPIWith, reject, respond)
import Yoga.Go.HTTP.Om.Route (GET, JSON, POST, PUT, Response, Route)
import Yoga.HTTP.API.Path (type (/), type (:), type (:?))
import Yoga.Om (ask)

type TodoAPI =
  { createItem :: CreateItem
  , getItem :: GetItem
  , listItems :: ListItems
  , updateItem :: UpdateItem
  , stats :: Stats
  }

type CreateItem = Route POST "items"
  { body :: JSON NewItem }
  (created :: { body :: Item }, badRequest :: { body :: Problem })

type GetItem = Route GET ("items" / "id" : Int)
  {}
  (ok :: { body :: Item }, notFound :: { body :: Problem })

type ListItems = Route GET ("items" :? { tag :: String, done :: String, offset :: Int, limit :: Int })
  {}
  (ok :: { body :: Page })

type UpdateItem = Route PUT ("items" / "id" : Int)
  { body :: JSON ItemChange }
  (ok :: { body :: Item }, badRequest :: { body :: Problem }, notFound :: { body :: Problem })

type Stats = Route GET "stats"
  {}
  (ok :: { body :: { requests :: Int } })

main :: Effect Unit
main = launchIO_ do
  port <- portFromArguments 8091 # liftEffect
  store <- newIORef { nextId: 1, items: Map.empty }
  requests <- newIORef 0
  server <- createServer defaultServerOptions # liftEffect
  registerAPIWith @TodoAPI { store, requests } { createItem, getItem, listItems, updateItem, stats } server # liftEffect
  address <- listen { host: Host "127.0.0.1", port: Port port } server
  log ("http-json-api on " <> show (un Port address.port))

createItem :: Handler CreateItem Context
createItem = handle do
  { body, store } <- ask
  countRequest
  details <- validDetails body # orBadRequest
  item <- addItem details store # liftIO
  respond @"created" item

getItem :: Handler GetItem Context
getItem = handle do
  { path, store } <- ask
  countRequest
  found <- readIORef store <#> _.items >>> Map.lookup path.id # liftIO
  maybe (reject @"notFound" (unknown path.id)) (respond @"ok") found

listItems :: Handler ListItems Context
listItems = handle do
  { query, store } <- ask
  countRequest
  items <- readIORef store <#> _.items >>> Map.values >>> Array.fromFoldable # liftIO
  let matching = items # Array.filter (wanted query)
  respond @"ok" { items: matching # Array.slice (offsetOf query) (offsetOf query + limitOf query), total: Array.length matching }
  where
  wanted query item = maybe true (_ `Array.elem` item.tags) query.tag && maybe true (_ == show item.done) query.done
  offsetOf query = max 0 (fromMaybe 0 query.offset)
  limitOf query = clamp 1 100 (fromMaybe 20 query.limit)

updateItem :: Handler UpdateItem Context
updateItem = handle do
  { path, body, store } <- ask
  countRequest
  details <- validDetails { title: body.title, tags: body.tags, priority: body.priority } # orBadRequest
  updated <- replaceItem path.id details body.done store # liftIO
  maybe (reject @"notFound" (unknown path.id)) (respond @"ok") updated

stats :: Handler Stats Context
stats = handle do
  { requests } <- ask
  countRequest
  count <- readIORef requests # liftIO
  respond @"ok" { requests: count }

-- The items: what's in the store went past validation.

type Item = { id :: Int, title :: String, tags :: Array String, priority :: Int, done :: Boolean }
type NewItem = { title :: String, tags :: Array String, priority :: Int }
type ItemChange = { title :: String, tags :: Array String, priority :: Int, done :: Boolean }
type Page = { items :: Array Item, total :: Int }
type Problem = { error :: String }
type Store = IORef { nextId :: Int, items :: Map Int Item }
type Context = (store :: Store, requests :: IORef Int)

validDetails :: NewItem -> Either String NewItem
validDetails { title, tags, priority } = { title: _, tags: _, priority: _ } <$> validTitle title <*> validTags tags <*> validPriority priority
  where
  validTitle text
    | String.trim text == "" = Left "title is required"
    | String.length (String.trim text) > 100 = Left "title is longer than 100 characters"
    | otherwise = Right (String.trim text)
  validTags given
    | Array.length given > 10 = Left "at most 10 tags"
    | Array.any (_ == "") given = Left "tags can't be empty"
    | otherwise = Right given
  validPriority number
    | between 1 5 number = Right number
    | otherwise = Left ("priority must be between 1 and 5, got " <> show number)

addItem :: NewItem -> Store -> IO Item
addItem { title, tags, priority } store = atomicModifyIORef' store \{ nextId, items } -> do
  let item = { id: nextId, title, tags, priority, done: false }
  { nextId: nextId + 1, items: Map.insert nextId item items } /\ item

replaceItem :: Int -> NewItem -> Boolean -> Store -> IO (Maybe Item)
replaceItem id { title, tags, priority } done store = atomicModifyIORef' store \state ->
  if Map.member id state.items then do
    let item = { id, title, tags, priority, done }
    state { items = Map.insert id item state.items } /\ Just item
  else state /\ Nothing

-- The middleware: every request bumps the counter.

countRequest :: forall ctx err. OmIO { requests :: IORef Int | ctx } err Unit
countRequest = do
  { requests } <- ask
  atomicModifyIORef' requests (\count -> (count + 1) /\ unit) # liftIO

orBadRequest :: forall ctx err a. Either String a -> OmIO ctx (badRequest :: Response () Problem | err) a
orBadRequest = either (\error -> reject @"badRequest" { error }) pure

unknown :: Int -> Problem
unknown id = { error: "no item " <> show id }

portFromArguments :: Int -> Effect Int
portFromArguments fallback = args <#> \given -> fromMaybe fallback (Array.head given >>= un Arg >>> Int.fromString)
