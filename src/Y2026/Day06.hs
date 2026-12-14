{-# LANGUAGE TypeFamilies #-}

module Y2026.Day06 (runner, LightGrid (..), findPoint) where

import Data.List (find, minimumBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import Helpers.Graph (Graph, edgeCount, fromListUnweighted, nodes, remove, shortestPath, size)
import Helpers.Grid (Point (Point), (<+>), (<->))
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
toGrid instructions = LightGrid (fromListUnweighted [(n, es) | GridInstruction n es <- instructions])

removeOuterEdge :: IntegerGraph -> IntegerGraph
removeOuterEdge g =
  let edgeNodes = filter (\n -> edgeCount g n <= 3) (nodes g)
   in foldl' remove g edgeNodes

findCentre :: IntegerGraph -> Maybe Integer
findCentre g = listToMaybe (nodes (until ((<= 1) . size) removeOuterEdge g))

findPoint :: IntegerGraph -> ((Integer, Point), (Integer, Point), (Integer, Point)) -> Integer -> Point
findPoint g (a, b, c) n =
  let base = findBase g
      t = findTransformation g base (a, b, c)
      p = coordinatesInBase g base n
   in t p

data CoordinateBase = CoordinateBase Integer Integer Int deriving (Show, Eq)

findDistance :: IntegerGraph -> Integer -> Integer -> Int
findDistance g start end =
  fromIntegral
    ( fromMaybe
        (error ("No path from " ++ show start ++ " to " ++ show end))
        (shortestPath (== end) [start] g)
    )

coordinatesInBase :: IntegerGraph -> CoordinateBase -> Integer -> Point
coordinatesInBase g (CoordinateBase base corner width) target =
  let distFromBase = findDistance g base target
      distFromCorner = findDistance g corner target
   in Point ((width + distFromBase - distFromCorner) `div` 2) ((distFromBase + distFromCorner - width) `div` 2)

corners :: IntegerGraph -> [Integer]
corners g = filter (\n -> edgeCount g n == 2) (nodes g)

findBase :: IntegerGraph -> CoordinateBase
findBase g =
  let (base, cs) = case corners g of
        [] -> error "No corners in grid"
        (x : xs) -> (x, xs)
      (corner, width) = minimumBy (comparing snd) (map (\c -> (c, findDistance g base c)) cs)
   in CoordinateBase base corner width

transformations :: [Point -> Point]
transformations =
  [ id,
    \(Point x y) -> Point (-x) y,
    \(Point x y) -> Point x (-y),
    \(Point x y) -> Point (-x) (-y),
    \(Point x y) -> Point y x,
    \(Point x y) -> Point (-y) x,
    \(Point x y) -> Point y (-x),
    \(Point x y) -> Point (-y) (-x)
  ]

findTransformation :: IntegerGraph -> CoordinateBase -> ((Integer, Point), (Integer, Point), (Integer, Point)) -> (Point -> Point)
findTransformation g base ((na, pa), (nb, pb), (nc, pc)) = f (fromMaybe (error "No valid transformation") (find testTransformation transformations))
  where
    pa' = coordinatesInBase g base na
    pb' = coordinatesInBase g base nb
    pc' = coordinatesInBase g base nc
    tr t = pa <-> t pa'
    f t p = t p <+> tr t
    testTransformation t = (f t pb' == pb) && (f t pc' == pc)

inputStartPoints :: ((Integer, Point), (Integer, Point), (Integer, Point))
inputStartPoints = ((1, Point 47 30), (2, Point 29 59), (3, Point 56 35))

inputTarget :: Integer
inputTarget = 2026
