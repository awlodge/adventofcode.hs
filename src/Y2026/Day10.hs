module Y2026.Day10 (runner, CrystalGrid, CrystalMaps (CrystalMaps), sumShortestPathsToShelter, shortestPathsToShelterMovingAllRobots) where

import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Helpers.Grid (Cell (charMap), Grid, Point, findAll, move, primaryDirections, shortestPath, (<!>))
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
shortestPathsToShelterMovingAllRobots g = getLength (until done inner (0, Set.empty, Set.singleton (robots g)))
  where
    inner (stepCount, seen, frontier) =
      let seen' = seen `Set.union` frontier
          frontier' = Set.unions [next ps seen' | ps <- Set.toList frontier]
       in (stepCount + 1, seen', frontier')
    next ps s = Set.fromList [xs | xs <- moves ps, not (Set.member xs s)]
    moves ps = map (moveAll ps) primaryDirections
    moveAll ps d = map (tryMove d) ps
    tryMove d p = case move g d p of
      Just q -> if canMoveTo (g <!> q) then q else p
      Nothing -> p
    done (_, _, frontier) = Set.null frontier || not (Set.null (Set.filter found frontier))
    found ps = all (== Shelter) [g <!> p | p <- ps]
    getLength (stepCount, _, frontier) =
      if Set.null frontier
        then error "No paths found!"
        else stepCount
