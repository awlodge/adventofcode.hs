module Y2026.Day10 where

import Data.Foldable (minimumBy)
import Data.Maybe (catMaybes)
import Data.Ord (comparing)
import qualified Data.Set as Set
import Helpers.Grid (Cell (charMap), Grid, Point, at, filterGrid, move, primaryDirections, (<!>))
import Helpers.Parse (Parse (parser), sepBy, string)
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)

runner :: DayRunner
runner = mkRunner @CrystalMaps

newtype CrystalMaps = CrystalMaps [CrystalMap] deriving (Show, Eq)

instance Parse CrystalMaps where
  parser = CrystalMaps <$> (parser `sepBy` string "\n\n")

instance Run CrystalMaps where
  rPart1 (CrystalMaps ms) = product [sumShortestPathsToShelter g | CrystalMap g <- ms]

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

newtype CrystalMap = CrystalMap CrystalGrid deriving (Show, Eq)

instance Parse CrystalMap where
  parser = CrystalMap <$> parser

possibleMoves :: CrystalGrid -> Point -> [Point]
possibleMoves g p = filter canReach (catMaybes [move g d p | d <- primaryDirections])
  where
    canReach q = maybe False canMoveTo (at g q)

shortestPathToShelter :: CrystalGrid -> Point -> Integer
shortestPathToShelter g start = getLength (until done inner (Set.empty, Set.singleton (start, 0)))
  where
    inner (seen, frontier) =
      let seen' = seen `Set.union` Set.map fst frontier
          frontier' = Set.unions [next p n seen' | (p, n) <- Set.toList frontier]
       in (seen', frontier')
    next p n s = Set.fromList [(x, n + 1) | x <- possibleMoves g p, not (Set.member x s)]
    findShelter = Set.filter (\(x, _) -> g <!> x == Shelter)
    done (_, frontier) = not (Set.null (findShelter frontier))
    getLength (_, frontier) =
      case Set.toList (findShelter frontier) of
        [] -> error "No shelter found in the frontier"
        xs -> snd (minimumBy (comparing snd) xs)

robots :: CrystalGrid -> [Point]
robots = filterGrid (== Robot)

sumShortestPathsToShelter :: CrystalGrid -> Integer
sumShortestPathsToShelter g = sum (map (shortestPathToShelter g) (robots g))