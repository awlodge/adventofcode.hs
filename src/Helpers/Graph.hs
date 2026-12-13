module Helpers.Graph (Graph, fromList, fromListUnweighted, size, nodes, edges, edgeCount, neighbours, remove, shortestPath) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

type GraphMap a = Map a (Map a Integer)

newtype Graph a = Graph (GraphMap a) deriving (Show, Eq)

-- Insert a node with its neighbours into the graph.
-- If a path to the node is already in the graph, replace it if the new path is shorter
insert :: (Ord a) => a -> [(a, Integer)] -> GraphMap a -> GraphMap a
insert node es g = foldr (uncurry (addEdge node)) (Map.insertWith (Map.unionWith min) node Map.empty g) es

addEdge :: (Ord a) => a -> a -> Integer -> GraphMap a -> GraphMap a
addEdge e1 e2 weight = insertEdge e2 e1 weight . insertEdge e1 e2 weight
  where
    insertEdge a b w = Map.insertWith Map.union a (Map.singleton b w)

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

shortestPath :: (Ord a) => Graph a -> a -> a -> Integer
shortestPath (Graph g) x y =
  let unvisited = Set.fromList [(Inf, n) | n <- Map.keys g, n /= x]
      (_, d, _) = until (\(c, _, _) -> c == y) findCandidate (x, Dist 0, unvisited)
   in dst d
  where
    findCandidate (curr, currDist, uv) =
      let uv' = Map.foldrWithKey (\e w -> Set.map (\(d, e') -> if e == e' then (min (increaseDist w currDist) d, e') else (d, e'))) uv (g Map.! curr)
          ((currDist', curr'), uv'') = Set.deleteFindMin uv'
       in (curr', currDist', uv'')
