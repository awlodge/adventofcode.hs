{-# LANGUAGE TypeFamilies #-}

module Y2026.Day06 where

import Data.Maybe (fromMaybe, listToMaybe)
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
  rPart1 (LightGrid g) = fromMaybe (error "Could not find centre") (findCentre g)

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