module Helpers.Graph (Graph, fromList, fromListUnweighted, size, nodes, edges, edgeCount, neighbours, maxNode, remove, shortestPath) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

type GraphMap a = Map a (Map a Integer)

newtype Graph a = Graph (GraphMap a) deriving (Show, Eq)

-- Insert a node with its neighbours into the graph.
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

maxNode :: (Ord a) => Graph a -> a
maxNode = maximum . nodes

removeInner :: (Ord a) => GraphMap a -> a -> GraphMap a
removeInner g node = Map.delete node (foldl' removeEdge g (maybe [] Map.keys (g Map.!? node)))
  where
    removeEdge g' e = Map.adjust (Map.delete node) e g'

remove :: (Ord a) => Graph a -> a -> Graph a
remove (Graph g) node = Graph (removeInner g node)

-- Assumes all weights are non-negative
shortestPath :: (Ord a) => (a -> Bool) -> [a] -> Graph a -> Maybe Integer
shortestPath found startPoints (Graph g) =
  loop (Set.fromList [(0, s) | s <- startPoints]) (Map.fromList [(s, 0) | s <- startPoints])
  where
    loop uv dist = popValidMin dist uv >>= \(d, curr, uv') -> visit curr d uv' dist
    visit curr currDist uv dist
      | found curr = Just currDist
      | otherwise = loop uv' dist'
      where
        updates =
          [ (e, nd)
          | (e, w) <- Map.toList (Map.findWithDefault Map.empty curr g),
            let nd = w + currDist,
            maybe True (nd <) (Map.lookup e dist)
          ]
        dist' = Map.fromList updates `Map.union` dist
        uv' = uv `Set.union` Set.fromList [(nd, e) | (e, nd) <- updates]

    -- Recursively discard stale entries where d > best known distance
    popValidMin dist' q = case Set.minView q of
      Nothing -> Nothing
      Just ((d, u), qRest)
        | d > (dist' Map.! u) -> popValidMin dist' qRest
        | otherwise -> Just (d, u, qRest)