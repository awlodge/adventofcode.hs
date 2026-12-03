module Y2026.Day03 (runner) where

import Data.Ix (range)
import Helpers.Grid (Cell (fromChar, toChar), Direction (East, SouthEast), Grid, Point, at, inside, maxPoint, offset, plusD, turnRight, walk, (<+>), (<->))
import Helpers.Parse (Parse (..))
import Helpers.Runner (DayRunner, Run (rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @Forest

data Tile = Tree | Ground deriving (Show, Eq)

instance Cell Tile where
  toChar Tree = '#'
  toChar Ground = '.'
  fromChar '#' = Just Tree
  fromChar '.' = Just Ground
  fromChar _ = Nothing

type TileGrid = Grid Tile

newtype Forest = Forest TileGrid deriving (Show, Eq)

instance Parse Forest where
  tryParse s = Forest <$> tryParse s

instance Run Forest where
  rPart1 (Forest g) = toInteger (countAlignedSquares g)
  rPart2 (Forest g) = toInteger (countAllSquares g)

trees :: TileGrid -> [Point]
trees g = [p | (p, Tree) <- walk g]

countAlignedSquares :: Grid Tile -> Int
countAlignedSquares g =
  length [() | p <- trees g, n <- takeWhile (fits p) [1 ..], hasSquareAt g p (offset East n p)]
  where
    fits p n = inside g (offset SouthEast n p)

hasSquareAt :: TileGrid -> Point -> Point -> Bool
hasSquareAt g p q =
  all isTree [p, q, p <+> t, q <+> t]
  where
    t = turnRight (q <-> p)
    isTree x = at g x == Just Tree

countAllSquares :: TileGrid -> Int
countAllSquares g =
  length [() | p <- trees g, q <- range (plusD East p, maxPoint g), hasSquareAt g p q]