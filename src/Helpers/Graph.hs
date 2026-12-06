-- module Helpers.Graph (Graph, fromList, size, nodes, edges, edgeCount, remove, shortestPath) where
module Helpers.Graph where

import Data.List (minimumBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set

type SetMap a = Map a (Set a)

newtype Graph a = Graph (SetMap a) deriving (Show, Eq)

insert :: (Ord a) => a -> [a] -> Map a (Set a) -> SetMap a
insert node es g = foldr (addEdge node) (Map.insertWith Set.union node Set.empty g) es

addEdge :: (Ord a) => a -> a -> SetMap a -> SetMap a
addEdge e1 e2 = insertEdge e2 e1 . insertEdge e1 e2
  where
    insertEdge a b = Map.insertWith Set.union a (Set.singleton b)

fromList :: (Ord a) => [(a, [a])] -> Graph a
fromList = Graph . foldr (uncurry insert) Map.empty

size :: Graph a -> Int
size (Graph g) = Map.size g

nodes :: Graph a -> [a]
nodes (Graph g) = Map.keys g

edges :: (Ord a) => Graph a -> a -> Maybe (Set a)
edges (Graph g) n = g Map.!? n

edgeCount :: (Ord a) => Graph a -> a -> Int
edgeCount g n = maybe 0 Set.size (edges g n)

removeInner :: (Ord a) => SetMap a -> a -> SetMap a
removeInner g node = Map.delete node (foldl' removeEdge g (Map.findWithDefault Set.empty node g))
  where
    removeEdge g' e = Map.adjust (Set.delete node) e g'

remove :: (Ord a) => Graph a -> a -> Graph a
remove (Graph g) node = Graph (removeInner g node)

data Distance = Dist Integer | Inf deriving (Show, Eq)

dst :: Distance -> Integer
dst (Dist a) = a
dst Inf = error "Infinite!"

instance Ord Distance where
  compare Inf Inf = EQ
  compare _ Inf = LT
  compare Inf _ = GT
  compare (Dist x) (Dist y) = compare x y

instance Num Distance where
  Inf + _ = Inf
  _ + Inf = Inf
  Dist x + Dist y = Dist (x + y)
  Inf * _ = Inf
  _ * Inf = Inf
  Dist x * Dist y = Dist (x * y)
  abs Inf = Inf
  abs (Dist x) = Dist (abs x)
  signum Inf = Inf
  signum (Dist x) = Dist (signum x)
  fromInteger = Dist
  negate Inf = Inf
  negate (Dist x) = Dist (negate x)

shortestPath :: (Ord a) => Graph a -> a -> a -> Integer
shortestPath (Graph g) x y =
  let unvisited = Map.fromList [(n, Inf) | n <- Map.keys g, n /= x]
   in dst (snd (fst (until (\c -> fst (fst c) == y) findCandidate ((x, Dist 0), unvisited))))
  where
    findCandidate ((curr, currDist), uv) =
      let uv' = foldr (Map.adjustWithKey (\_ d -> min (currDist + Dist 1) d)) uv (g Map.! curr)
          (curr', currDist') = minimumBy (comparing snd) (Map.toList uv')
       in ((curr', currDist'), Map.delete curr' uv')
