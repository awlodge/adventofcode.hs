module Y2026.Day09 (runner, Motherboard (Motherboard), resolve, fullyResolve) where

import Data.Foldable (asum)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Helpers.Grid (Cell (charMap), Direction (East, North, South, West), Grid, Point (Point), at, mapGrid, move, opposite, plusD, primaryDirections, update, walk, (<!>))
import Helpers.Parse (Parse (parser))
import Helpers.Runner (DayRunner, Run (rPart1, rPart2), mkRunner)
import Helpers.Search (fixPoint)

runner :: DayRunner
runner = mkRunner @Motherboard

instance Run Motherboard where
  rPart1 (Motherboard g) = totalCost (resolve g)
  rPart2 (Motherboard g) = totalCost (fullyResolve g)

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

connections :: Trace -> (Direction, Direction)
connections Vertical = (North, South)
connections Horizontal = (East, West)
connections BRCorner = (South, East)
connections BLCorner = (South, West)
connections ARCorner = (North, East)
connections ALCorner = (North, West)
connections t = error ("No connections for " ++ show t)

connectsTo :: Direction -> Trace -> Bool
connectsTo d t = let (a, b) = connections t in d == a || d == b

validTracesFrom :: Direction -> Maybe Trace -> Set Trace
validTracesFrom _ (Just Damaged) = validTraces
validTracesFrom d neighbour = Set.filter (\t -> connectsTo d t == linked) validTraces
  where
    linked = maybe False (\n -> n /= Obstruction && connectsTo (opposite d) n) neighbour

followFrom :: Direction -> (Point, Trace) -> (Point, Direction)
followFrom d (p, t)
  | d == a = (plusD b p, opposite b)
  | d == b = (plusD a p, opposite a)
  | otherwise = error ("Invalid path: cannot follow from " ++ show d ++ " on " ++ show t)
  where
    (a, b) = connections t

type MotherboardGrid = Grid Trace

newtype Motherboard = Motherboard MotherboardGrid deriving (Show, Eq)

instance Parse Motherboard where
  parser = Motherboard <$> parser

resolveTrace :: MotherboardGrid -> Point -> Trace -> Trace
resolveTrace g p t = case t of
  Damaged -> case Set.toList (candidates g p) of
    [t'] -> t'
    _ -> Damaged
  _ -> t

candidates :: MotherboardGrid -> Point -> Set Trace
candidates g p = foldl' Set.intersection validTraces [validTracesFrom d (findNeighbor d) | d <- primaryDirections]
  where
    findNeighbor d = at g =<< move g d p

resolve :: MotherboardGrid -> MotherboardGrid
resolve = fixPoint (\g -> mapGrid (resolveTrace g) g)

pointCost :: (Point, Trace) -> Integer
pointCost (Point r c, t) = traceCost t * (1 + fromIntegral r + (1000 * fromIntegral c))

totalCost :: MotherboardGrid -> Integer
totalCost g = sum (map pointCost (walk g))

allDamagedOptions :: MotherboardGrid -> [(Point, Set Trace)]
allDamagedOptions g = sortOn (Set.size . snd) [(p, candidates g p) | (p, Damaged) <- walk g]

fullyResolve :: MotherboardGrid -> MotherboardGrid
fullyResolve grid = fromMaybe (error "Motherboard is not fully resolvable") (tryFullyResolve (resolve grid))
  where
    tryFullyResolve g
      | hasLoops g = Nothing
      | otherwise = case allDamagedOptions g of
          [] -> Just g
          (p, ts) : _ -> asum [tryFullyResolve (resolve (update p t g)) | t <- Set.toList ts]

hasLoops :: MotherboardGrid -> Bool
hasLoops g = innerHasLoops [p | (p, v) <- walk g, v /= Damaged && v /= Obstruction] Set.empty
  where
    nonObstructionCount = length [() | (_, t) <- walk g, t /= Obstruction]
    innerHasLoops unvisited visited = case unvisited of
      [] -> False
      (x : xs) ->
        if x `Set.member` visited
          then innerHasLoops xs visited
          else
            let t = g <!> x
                startDirection = fst (connections t)
                (isLoop, v') = checkLoops (x, t) x Set.empty startDirection
             in isLoop || innerHasLoops xs (Set.union visited v')
    checkLoops (p, v) startPoint pathVisited d = case toNext d (p, v) of
      Nothing -> (False, Set.insert p pathVisited)
      Just (q, t, d') ->
        if q == startPoint
          then ((Set.size pathVisited + 1) < nonObstructionCount, Set.insert p pathVisited)
          else checkLoops (q, t) startPoint (Set.insert p pathVisited) d'
    toNext d (p, v) =
      let (q, d') = followFrom d (p, v)
       in case at g q of
            Just Damaged -> Nothing
            Just Obstruction -> error "Invalid path: can't move to obstruction"
            Just t -> Just (q, t, d')
            Nothing -> error "Invalid path: can't move off grid"
