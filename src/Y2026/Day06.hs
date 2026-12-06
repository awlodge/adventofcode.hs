{-# LANGUAGE TypeFamilies #-}

module Y2026.Day06 where

import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Helpers.Graph (Graph, edgeCount, fromList, nodes, remove, shortestPath, size)
import Helpers.Grid (Point (Point))
import Helpers.Parse (Parse (parser), char, sepBy, sepLines)
import Helpers.Runner (DayRunner, Run (Answer2, rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @LightGrid

type IntegerGraph = Graph Integer

newtype LightGrid = LightGrid IntegerGraph deriving (Show, Eq)

instance Parse LightGrid where
  parser = toGrid <$> sepLines parser

instance Run LightGrid where
  type Answer2 LightGrid = Point
  rPart1 (LightGrid g) = fromMaybe (error "Could not find centre") (findCentre g)
  rPart2 (LightGrid g) = findPoint g inputStartPoints inputTarget

data GridInstruction = GridInstruction Integer [Integer] deriving (Show, Eq)

instance Parse GridInstruction where
  parser = GridInstruction <$> parser <* char '-' <*> parser `sepBy` char ','

toGrid :: [GridInstruction] -> LightGrid
toGrid instructions = LightGrid (fromList [(n, es) | GridInstruction n es <- instructions])

removeOuterEdge :: IntegerGraph -> IntegerGraph
removeOuterEdge g =
  let edgeNodes = filter (\n -> edgeCount g n <= 3) (nodes g)
   in foldl' remove g edgeNodes

findCentre :: IntegerGraph -> Maybe Integer
findCentre g = listToMaybe (nodes (until ((<= 1) . size) removeOuterEdge g))

data Beacon = Beacon Point Int

triangulate :: Beacon -> Beacon -> Beacon -> Point
triangulate (Beacon pa a) (Beacon pb b) (Beacon pc c) =
  let as = diamond pa a
      bs = diamond pb b
      cs = diamond pc c
      candidates = Set.intersection (Set.intersection as bs) cs
   in fromMaybe (error "Not found") (Set.lookupMin candidates)
  where
    diamond (Point x y) d = Set.fromList ([Point (x + x') (y + d - x') | x' <- [-d .. d]] ++ [Point (x + x') (y + d + x') | x' <- [-d .. d]])

findPoint :: IntegerGraph -> ((Integer, Point), (Integer, Point), (Integer, Point)) -> Integer -> Point
findPoint g (a, b, c) n = triangulate (toBeacon a) (toBeacon b) (toBeacon c)
  where
    toBeacon (node, pt) = Beacon pt (fromIntegral (shortestPath g n node))

inputStartPoints :: ((Integer, Point), (Integer, Point), (Integer, Point))
inputStartPoints = ((1, Point 47 30), (2, Point 29 59), (3, Point 56 35))

inputTarget :: Integer
inputTarget = 2026
