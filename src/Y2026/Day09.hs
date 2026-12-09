{-# LANGUAGE InstanceSigs #-}

module Y2026.Day09 (runner, Motherboard(Motherboard), resolve ) where

import Helpers.Grid (Cell (charMap), Direction (East, North, South, West), Grid, Point (Point), at, mapGrid, move, (<!>), walk)
import Helpers.Parse (Parse (tryParse))
import Data.Set (Set)
import qualified Data.Set as Set
import Helpers.Runner (Run (rPart1), mkRunner, DayRunner)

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

validTracesFrom :: Direction -> Maybe Trace -> Set Trace
validTracesFrom d (Just Damaged)
  | d == North || d == South || d == East || d == West = validTraces
validTracesFrom North Nothing = Set.fromList [Horizontal, BRCorner, BLCorner]
validTracesFrom North (Just c)
  | c == Vertical || c == BRCorner || c == BLCorner = Set.fromList [Vertical, ARCorner, ALCorner]
  | otherwise = Set.fromList [Horizontal, BRCorner, BLCorner]
validTracesFrom South Nothing = Set.fromList [Horizontal, ARCorner, ALCorner]
validTracesFrom South (Just c)
  | c == Vertical || c == ALCorner || c == ARCorner = Set.fromList [Vertical, BRCorner, BLCorner]
  | otherwise = Set.fromList [Horizontal, ARCorner, ALCorner]
validTracesFrom East Nothing = Set.fromList [Vertical, ALCorner, BLCorner]
validTracesFrom East (Just c)
  | c == Horizontal || c == BLCorner || c == ALCorner = Set.fromList [Horizontal, BRCorner, ARCorner]
  | otherwise = Set.fromList [Vertical, ALCorner, BLCorner]
validTracesFrom West Nothing = Set.fromList [Vertical, ARCorner, BRCorner]
validTracesFrom West (Just c)
  | c == Horizontal || c == ARCorner || c == BRCorner = Set.fromList [Horizontal, ALCorner, BLCorner]
  | otherwise = Set.fromList [Vertical, ARCorner, BRCorner]
validTracesFrom d _ = error ("Cannot call validTracesFrom on " ++ show d)

type MotherboardGrid = Grid Trace

newtype Motherboard = Motherboard MotherboardGrid deriving (Show, Eq)

instance Parse Motherboard where
  tryParse :: String -> Maybe Motherboard
  tryParse input = Motherboard <$> tryParse input

resolveTrace :: MotherboardGrid -> Point -> Trace
resolveTrace g p =
  let t = g <!> p
   in case t of
        Damaged -> case Set.minView allValidTraces of
          Just (x, rest) | Set.null rest -> x
          _ -> t
        _ -> t
  where
    findNeighbor d x = at g =<< move g d x
    allValidTraces = intersectList [validTracesFrom d (findNeighbor d p) | d <- [North, South, East, West]]

intersectList :: Ord a => [Set.Set a] -> Set.Set a
intersectList []     = Set.empty
intersectList (s:ss) = foldl' Set.intersection s ss

resolve :: MotherboardGrid -> MotherboardGrid
resolve g
  | g' == g = g
  | otherwise = resolve g'
  where g' = mapGrid (resolveTrace g) g

pointCost :: (Point, Trace) -> Integer
pointCost (Point r c, t) = traceCost t * (1 + fromIntegral r + (1000 * fromIntegral c))

totalCost :: MotherboardGrid -> Integer
totalCost g = sum (map pointCost (walk (resolve g)))