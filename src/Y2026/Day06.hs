module Y2026.Day06 (runner) where

import Data.Maybe (fromMaybe)
import Helpers.Graph (Graph, edgeCount, fromList, nodes, remove)
import Helpers.Parse (Parse (parser), char, sepBy, sepLines)
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)

runner :: DayRunner
runner = mkRunner @LightGrid

type IntegerGraph = Graph Integer

newtype LightGrid = LightGrid IntegerGraph deriving (Show, Eq)

instance Parse LightGrid where
  parser = do
    instructions <- sepLines parser
    pure (toGrid instructions)

instance Run LightGrid where
  rPart1 (LightGrid g) = fromMaybe (error "Could not find centre") (findCentre g)

data GridInstruction = GridInstruction {insNode :: Integer, insEdges :: [Integer]} deriving (Show, Eq)

instance Parse GridInstruction where
  parser = GridInstruction <$> parser <* char '-' <*> parser `sepBy` char ','

toGrid :: [GridInstruction] -> LightGrid
toGrid instructions = LightGrid (fromList (map (\i -> (insNode i, insEdges i)) instructions))

removeOuterEdge :: IntegerGraph -> IntegerGraph
removeOuterEdge g =
  let edgeNodes = filter (\n -> edgeCount g n <= 3) (nodes g)
   in foldl' remove g edgeNodes

findCentre :: IntegerGraph -> Maybe Integer
findCentre g = case nodes (until isSingleton removeOuterEdge g) of
  [] -> Nothing
  (x : _) -> Just x
  where
    isSingleton g' = length (nodes g') <= 1