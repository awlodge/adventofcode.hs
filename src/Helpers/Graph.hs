module Helpers.Graph (Graph, fromList, nodes, edges, edgeCount, remove) where

import qualified Data.Map
import Data.Map.Strict (Map, adjust, empty, insertWithKey, keys, (!), (!?))
import Data.Set (Set)
import qualified Data.Set

type SetMap a = Map a (Set a)

newtype (Ord a) => Graph a = Graph (SetMap a) deriving (Show, Eq)

insert :: (Ord a) => a -> [a] -> Map a (Set a) -> SetMap a
insert node es g = foldl' (pushNode node) g es
  where
    pushNode n g' e = addEdge n e g'

addEdge :: (Ord a) => a -> a -> SetMap a -> SetMap a
addEdge e1 e2 = insertWithKey updateEdge e2 (Data.Set.singleton e1) . insertWithKey updateEdge e1 (Data.Set.singleton e2)
  where
    updateEdge _ as bs = as `Data.Set.union` bs

fromListInner :: (Ord a) => [(a, [a])] -> SetMap a
fromListInner [] = empty
fromListInner ((n, es) : xs) = insert n es (fromListInner xs)

fromList :: (Ord a) => [(a, [a])] -> Graph a
fromList x = Graph (fromListInner x)

nodes :: (Ord a) => Graph a -> [a]
nodes (Graph g) = keys g

edges :: (Ord a) => Graph a -> a -> Maybe (Set a)
edges (Graph g) n = g !? n

edgeCount :: (Ord a) => Graph a -> a -> Int
edgeCount g n = maybe 0 length (edges g n)

removeInner :: (Ord a) => SetMap a -> a -> SetMap a
removeInner g node = Data.Map.delete node (foldl' removeEdge g (g ! node))
  where
    removeEdge g' e = adjust (Data.Set.delete node) e g'

remove :: (Ord a) => Graph a -> a -> Graph a
remove (Graph g) node = Graph (removeInner g node)