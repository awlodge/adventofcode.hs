module Y2026.Day10 (runner, CrystalGrid, CrystalMaps (CrystalMaps), sumShortestPathsToShelter, shortestPathsToShelterMovingAllRobots) where

import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Helpers.Grid (Cell (charMap), Grid, Point, distancesFrom, findAll, move, primaryDirections, shortestPath, (<!>))
import Helpers.Parse (Parse (parser), sepBy, string)
import Helpers.Runner (DayRunner, Run (rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @CrystalMaps

newtype CrystalMaps = CrystalMaps [CrystalGrid] deriving (Show, Eq)

instance Parse CrystalMaps where
  parser = CrystalMaps <$> (parser `sepBy` string "\n\n")

instance Run CrystalMaps where
  rPart1 (CrystalMaps gs) = product (map sumShortestPathsToShelter gs)
  rPart2 (CrystalMaps gs) = product (map shortestPathsToShelterMovingAllRobots gs)

data Tile = Path | Crystal | Robot | Shelter deriving (Show, Eq)

instance Cell Tile where
  charMap =
    [ ('.', Path),
      ('#', Crystal),
      ('@', Robot),
      ('S', Shelter)
    ]

canMoveTo :: Tile -> Bool
canMoveTo Crystal = False
canMoveTo _ = True -- In the inputs robots are segregated, so no need to worry about their paths crossing.

type CrystalGrid = Grid Tile

shortestPathToShelter :: CrystalGrid -> Point -> Integer
shortestPathToShelter g start =
  fromMaybe
    (error "No shelter found")
    (shortestPath g canMoveTo found start)
  where
    found x = g <!> x == Shelter

robots :: CrystalGrid -> [Point]
robots = findAll (== Robot)

sumShortestPathsToShelter :: CrystalGrid -> Integer
sumShortestPathsToShelter g = sum (map (shortestPathToShelter g) (robots g))

shortestPathsToShelterMovingAllRobots :: CrystalGrid -> Integer
shortestPathsToShelterMovingAllRobots g = search (Set.singleton (h start, 0, start)) (Map.singleton start 0)
  where
    start = robots g
    dists = distancesFrom g canMoveTo (findAll (== Shelter) g)
    h state = maximum [dists Map.! p | p <- state]
    search queue best = case Set.minView queue of
      Nothing -> error "No paths found!" -- no reachable goal
      Just ((_, stepCount, st), rest)
        | stepCount > best Map.! st -> search rest best -- out of date, skip
        | allOnShelters st -> stepCount -- goal check when popped
        | otherwise -> search queue' best'
        where
          stepCount' = stepCount + 1
          sts' = filter isBetter (moves st)
          isBetter s = case Map.lookup s best of
            Just n -> stepCount' < n
            Nothing -> True
          queue' = rest `Set.union` Set.fromList [(stepCount' + h st', stepCount', st') | st' <- sts']
          best' = Map.fromList [(st', stepCount') | st' <- sts'] `Map.union` best
    moves ps = map (moveAll ps) primaryDirections
    moveAll ps d = map (tryMove d) ps
    tryMove d p = case move g d p of
      Just q -> if canMoveTo (g <!> q) then q else p
      Nothing -> p
    allOnShelters ps = all (== Shelter) [g <!> p | p <- ps]
