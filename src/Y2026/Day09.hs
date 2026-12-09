module Y2026.Day09 (runner, Motherboard (Motherboard), resolve) where

import Data.Set (Set)
import qualified Data.Set as Set
import Helpers.Grid (Cell (charMap), Direction (East, North, South, West), Grid, Point (Point), at, mapGrid, move, opposite, primaryDirections, walk, (<!>))
import Helpers.Parse (Parse (parser))
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)
import Helpers.Search (fixPoint)

runner :: DayRunner
runner = mkRunner @Motherboard

instance Run Motherboard where
  rPart1 (Motherboard g) = totalCost g

data Trace
  = Obstruction
  | Damaged
  | Vertical
  | Horizontal
  | BRCorner
  | BLCorner
  | ARCorner
  | ALCorner
  deriving (Show, Eq, Ord)

instance Cell Trace where
  charMap =
    [ ('#', Obstruction),
      ('.', Damaged),
      ('|', Vertical),
      ('-', Horizontal),
      ('F', BRCorner),
      ('7', BLCorner),
      ('L', ARCorner),
      ('J', ALCorner)
    ]

traceCost :: Trace -> Integer
traceCost Vertical = 2
traceCost Horizontal = 3
traceCost BRCorner = 5
traceCost BLCorner = 7
traceCost ARCorner = 11
traceCost ALCorner = 13
traceCost _ = 0

validTraces :: Set Trace
validTraces = Set.fromList [Horizontal, Vertical, BRCorner, BLCorner, ARCorner, ALCorner]

connections :: Trace -> [Direction]
connections Vertical = [North, South]
connections Horizontal = [East, West]
connections BRCorner = [South, East]
connections BLCorner = [South, West]
connections ARCorner = [North, East]
connections ALCorner = [North, West]
connections _ = []

validTracesFrom :: Direction -> Maybe Trace -> Set Trace
validTracesFrom _ (Just Damaged) = validTraces
validTracesFrom d neighbour = Set.filter (\t -> (d `elem` connections t) == linked) validTraces
  where
    linked = maybe False ((opposite d `elem`) . connections) neighbour

type MotherboardGrid = Grid Trace

newtype Motherboard = Motherboard MotherboardGrid deriving (Show, Eq)

instance Parse Motherboard where
  parser = Motherboard <$> parser

resolveTrace :: MotherboardGrid -> Point -> Trace
resolveTrace g p
  | g <!> p /= Damaged = g <!> p
  | otherwise = case Set.toList candidates of
      [t] -> t
      _ -> Damaged
  where
    candidates = foldl' Set.intersection validTraces [validTracesFrom d (findNeighbor d) | d <- primaryDirections]
    findNeighbor d = at g =<< move g d p

resolve :: MotherboardGrid -> MotherboardGrid
resolve = fixPoint (\g -> mapGrid (resolveTrace g) g)

pointCost :: (Point, Trace) -> Integer
pointCost (Point r c, t) = traceCost t * (1 + fromIntegral r + (1000 * fromIntegral c))

totalCost :: MotherboardGrid -> Integer
totalCost g = sum (map pointCost (walk (resolve g)))