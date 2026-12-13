module Y2026.Day10 (runner, CrystalGrid, CrystalMaps (CrystalMaps), sumShortestPathsToShelter) where

import Data.Maybe (fromMaybe)
import Helpers.Grid (Cell (charMap), Grid, Point, findAll, shortestPath, (<!>))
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