-- | A network's routing table as a graph: hop counts by breadth-first search from a few
-- | gateways, then the loop-free "upstream" links in dependency order and the slowest chain
-- | of hops through them.
module Holdout4.RoutePlanner (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_, maximum, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)
import Holdout4.Input (inputSize)
import Holdout4.Random (checksum, randomRows)

type Router = Int

type Link = { to :: Router, latency :: Int }

type RoutingTable = Map Router (Array Link)

main :: Effect Unit
main = do
  routerCount <- inputSize 260000
  let table = routingTable routerCount
  let fromGateway = hopCounts table 0
  let histogram = Map.fromFoldableWith (+) (Map.values fromGateway <#> \hops -> hops /\ 1)
  let order = dependencyOrder routerCount (upstreamLinks routerCount table)
  log ("routers: " <> show routerCount)
  log ("links: " <> show (sum (Array.length <$> table)))
  log ("reachable from gateway 0: " <> show (Map.size fromGateway))
  log ("deepest router: " <> show (fromMaybe 0 (maximum fromGateway)) <> " hops")
  for_ (Map.toUnfoldable histogram :: Array _) \(hops /\ count) ->
    log ("  " <> show hops <> " hops: " <> show count)
  log ("total hops from 24 gateways: " <> show (sum (gateways routerCount <#> \gateway -> sum (hopCounts table gateway))))
  log ("upstream order: " <> show (Array.length order) <> " routers, checksum " <> show (checksum order))
  log ("slowest upstream chain: " <> show (slowestChain (upstreamLinks routerCount table) order) <> " ms")

gateways :: Int -> Array Router
gateways routerCount = Array.range 0 23 <#> \k -> (k * 7919) `mod` routerCount

routingTable :: Int -> RoutingTable
routingTable routerCount = Map.fromFoldableWith (<>) (randomRows 404 (3 * routerCount) 2 1000000 # Array.mapWithIndex link)
  where
  link index row = case row of
    [ target, latency ] -> (index / 3) /\ [ { to: target `mod` routerCount, latency: 1 + latency `mod` 20 } ]
    _ -> (index / 3) /\ []

-- | Breadth-first, one ring of neighbours at a time.
hopCounts :: RoutingTable -> Router -> Map Router Int
hopCounts table start = explore (Map.singleton start 0) [ start ] 1
  where
  explore seen frontier hops
    | Array.null frontier = seen
    | otherwise = do
        let next = Array.nub (Array.filter (\router -> not (Map.member router seen)) (frontier >>= neighbours))
        explore (foldl (\visited router -> Map.insert router hops visited) seen next) next (hops + 1)
  neighbours router = fromMaybe [] (Map.lookup router table) <#> _.to

-- | Links that go "upstream" by rank, which can never form a loop.
upstreamLinks :: Int -> RoutingTable -> RoutingTable
upstreamLinks routerCount table = Map.mapMaybeWithKey keepUpstream table
  where
  keepUpstream from links = Just (Array.filter (\link -> rank from < rank link.to) links)
  rank router = (router * 31) `mod` routerCount

-- | Kahn's algorithm, always taking the lowest-numbered router that is ready.
dependencyOrder :: Int -> RoutingTable -> Array Router
dependencyOrder routerCount table = unfoldr pick { ready: Set.fromFoldable (Array.filter isSource routers), waiting: incoming }
  where
  routers = Array.range 0 (routerCount - 1)
  incoming = Map.fromFoldableWith (+) (Array.concat (Array.fromFoldable (Map.values table)) <#> \link -> link.to /\ 1)
  isSource router = not (Map.member router incoming)
  pick :: { ready :: Set Router, waiting :: Map Router Int } -> Maybe (Router /\ { ready :: Set Router, waiting :: Map Router Int })
  pick { ready, waiting } = Set.findMin ready <#> \router -> do
    let targets = fromMaybe [] (Map.lookup router table) <#> _.to
    let lowered = foldl (\counts target -> Map.update (\n -> Just (n - 1)) target counts) waiting targets
    let freed = Array.filter (\target -> Map.lookup target lowered == Just 0) targets
    router /\ { ready: Set.union (Set.delete router ready) (Set.fromFoldable freed), waiting: lowered }

-- | The longest latency along any upstream path, in dependency order.
slowestChain :: RoutingTable -> Array Router -> Int
slowestChain table order = fromMaybe 0 (maximum (foldl relax Map.empty order))
  where
  relax arrival router = do
    let here = fromMaybe 0 (Map.lookup router arrival)
    let links = fromMaybe [] (Map.lookup router table)
    foldl (\best link -> Map.insertWith max link.to (here + link.latency) best) (Map.insert router here arrival) links
