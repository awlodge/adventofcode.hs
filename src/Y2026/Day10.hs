module Y2026.Day10 (runner, CrystalGrid, CrystalMaps (CrystalMaps), sumShortestPathsToShelter) where

import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Helpers.Grid (Cell (charMap), Grid, Point, at, findAll, move, primaryDirections, (<!>))
import Helpers.Parse (Parse (parser), sepBy, string)
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)

runner :: DayRunner
runner = mkRunner @CrystalMaps

newtype CrystalMaps = CrystalMaps [CrystalGrid] deriving (Show, Eq)

instance Parse CrystalMaps where
  parser = CrystalMaps <$> (parser `sepBy` string "\n\n")

instance Run CrystalMaps where
  rPart1 (CrystalMaps gs) = product (map sumShortestPathsToShelter gs)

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

possibleMoves :: CrystalGrid -> Point -> [Point]
possibleMoves g p = filter canReach (mapMaybe (\d -> move g d p) primaryDirections)
  where
    canReach q = maybe False canMoveTo (at g q)

shortestPathToShelter :: CrystalGrid -> Point -> Integer
shortestPathToShelter g start = getLength (until done inner (0, Set.empty, Set.singleton start))
  where
    inner (stepCount, seen, frontier) =
      let seen' = seen `Set.union` frontier
          frontier' = Set.unions [next p seen' | p <- Set.toList frontier]
       in (stepCount + 1, seen', frontier')
    next p s = Set.fromList [x | x <- possibleMoves g p, not (Set.member x s)]
    findShelter = Set.filter (\x -> g <!> x == Shelter)
    done (_, _, frontier) = Set.null frontier || not (Set.null (findShelter frontier))
    getLength (stepCount, _, frontier) =
      if Set.null (findShelter frontier)
        then error "No shelter found in the frontier"
        else stepCount

robots :: CrystalGrid -> [Point]
robots = findAll (== Robot)

sumShortestPathsToShelter :: CrystalGrid -> Integer
sumShortestPathsToShelter g = sum (map (shortestPathToShelter g) (robots g))