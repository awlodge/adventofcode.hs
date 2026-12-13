-- module Helpers.Graph (Graph, fromList, size, nodes, edges, edgeCount, remove, shortestPath) where
module Helpers.Graph where

import Data.List (minimumBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)

type GraphMap a = Map a (Map a Integer)

newtype Graph a = Graph (GraphMap a) deriving (Show, Eq)

insert :: (Ord a) => a -> [(a, Integer)] -> GraphMap a -> GraphMap a
insert node es g = foldr (uncurry (addEdge node)) (Map.insertWith Map.union node Map.empty g) es

addEdge :: (Ord a) => a -> a -> Integer -> GraphMap a -> GraphMap a
addEdge e1 e2 weight = insertEdge e2 e1 weight . insertEdge e1 e2 weight
  where
    insertEdge a b w = Map.insertWith Map.union a (Map.fromList [(b, w)])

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
edgeCount g n = maybe 0 length (edges g n)

removeInner :: (Ord a) => GraphMap a -> a -> GraphMap a
removeInner g node = Map.delete node (foldl' removeEdge g (maybe [] Map.keys (g Map.!? node)))
  where
    removeEdge g' e = Map.adjust (Map.delete node) e g'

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
      let uv' = foldr (\(e, w) -> Map.adjustWithKey (\_ d -> min (currDist + Dist w) d) e) uv (Map.toList (g Map.! curr))
          (curr', currDist') = minimumBy (comparing snd) (Map.toList uv')
       in ((curr', currDist'), Map.delete curr' uv')
