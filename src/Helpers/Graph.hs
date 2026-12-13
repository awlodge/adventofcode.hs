module Helpers.Graph (Graph, fromList, fromListUnweighted, size, nodes, edges, edgeCount, neighbours, remove, shortestPath) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set

type GraphMap a = Map a (Map a Integer)

newtype Graph a = Graph (GraphMap a) deriving (Show, Eq)

-- Insert a node with its neighbours into the graph.
-- If a path to the node is already in the graph, replace it if the new path is shorter
insert :: (Ord a) => a -> [(a, Integer)] -> GraphMap a -> GraphMap a
insert node es g = foldr (uncurry (addEdge node)) (Map.insertWith Map.union node Map.empty g) es

-- Insert an edge into the graph.
-- If the edge is already in the graph, replace it if the new weight is lower
addEdge :: (Ord a) => a -> a -> Integer -> GraphMap a -> GraphMap a
addEdge e1 e2 weight = insertEdge e2 e1 weight . insertEdge e1 e2 weight
  where
    insertEdge a b w = Map.insertWith (Map.unionWith min) a (Map.singleton b w)

fromList :: (Ord a) => [(a, [(a, Integer)])] -> Graph a
fromList = Graph . foldr (uncurry insert) Map.empty

fromListUnweighted :: (Ord a) => [(a, [a])] -> Graph a
fromListUnweighted ns = fromList [(n, [(e, 1) | e <- ues]) | (n, ues) <- ns]

size :: Graph a -> Int
size (Graph g) = Map.size g

nodes :: Graph a -> [a]
nodes (Graph g) = Map.keys g

edges :: (Ord a) => Graph a -> a -> Maybe [a]
edges (Graph g) n = fmap Map.keys (g Map.!? n)

edgeCount :: (Ord a) => Graph a -> a -> Int
edgeCount (Graph g) n = maybe 0 Map.size (g Map.!? n)

neighbours :: (Ord a) => Graph a -> a -> [(a, Integer)]
neighbours (Graph g) n = maybe [] Map.toList (g Map.!? n)

removeInner :: (Ord a) => GraphMap a -> a -> GraphMap a
removeInner g node = Map.delete node (foldl' removeEdge g (maybe [] Map.keys (g Map.!? node)))
  where
    removeEdge g' e = Map.adjust (Map.delete node) e g'

remove :: (Ord a) => Graph a -> a -> Graph a
remove (Graph g) node = Graph (removeInner g node)

data Distance = Dist Integer | Inf deriving (Show, Eq, Ord)

dst :: Distance -> Integer
dst (Dist a) = a
dst Inf = error "Infinite!"

increaseDist :: Integer -> Distance -> Distance
increaseDist _ Inf = Inf
increaseDist x (Dist y) = Dist (x + y)

shortestPath :: (Ord a) => Graph a -> a -> a -> Maybe Integer
shortestPath (Graph g) x y =
  let unvisited = Set.fromList [(Inf, n) | n <- Map.keys g, n /= x]
      -- Initialize all nodes to Inf, with start node x at Dist 0
      distances = Map.insert x (Dist 0) $ Map.fromSet (const Inf) (Map.keysSet g)
   in go (x, Dist 0, unvisited, distances)
  where
    go (curr, currDist, uv, dist)
      | curr == y = Just (dst currDist)
      | otherwise =
          let nbrs = map (\(e, w) -> (e, increaseDist w currDist)) (Map.toList (Map.findWithDefault Map.empty curr g))
              updates = mapMaybe (\(e, w) -> Map.lookup e dist >>= \d -> if w < d then Just (e, w) else Nothing) nbrs
              dist' = Map.fromList updates `Map.union` dist
              uv' = foldl' (\q (e, newDist) -> Set.insert (newDist, e) q) uv updates
           in case popValidMin dist' uv' of
                Just (nextDist, nextNode, uv'') -> go (nextNode, nextDist, uv'', dist')
                Nothing -> Nothing -- Target y is unreachable

    -- Recursively discard stale entries where d > best known distance
    popValidMin dist' q = case Set.minView q of
      Nothing -> Nothing
      Just ((d, u), qRest)
        | d > (dist' Map.! u) -> popValidMin dist' qRest
        | otherwise -> Just (d, u, qRest)