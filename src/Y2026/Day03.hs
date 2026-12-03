module Y2026.Day03 (runner) where

import Data.Array (range)
import Helpers.Grid (Cell (fromChar, toChar), Direction (East, SouthEast), Grid, Point, at, end, inside, offset, plusD, reflect, walk, (<+>), (<->))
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

hasAlignedSquareAt :: TileGrid -> Point -> Int -> Bool
hasAlignedSquareAt g p n = hasSquareAt g p (offset East n p)

countAlignedSquaresAt :: TileGrid -> Point -> Int
countAlignedSquaresAt g p = length [n | n <- takeWhile fits [1 ..], hasAlignedSquareAt g p n]
  where
    fits n = inside g (offset SouthEast n p)

trees :: TileGrid -> [Point]
trees g = [p | (p, Tree) <- walk g]

countAlignedSquares :: TileGrid -> Int
countAlignedSquares g = sum [countAlignedSquaresAt g p | p <- trees g]

hasSquareAt :: TileGrid -> Point -> Point -> Bool
hasSquareAt g p q =
  all isTree [p, q, p <+> t, q <+> t]
  where
    t = reflect (q <-> p)
    isTree x = at g x == Just Tree

countAllSquaresAt :: TileGrid -> Point -> Int
countAllSquaresAt g p = length [q | q <- range (plusD East p, end g), hasSquareAt g p q]

countAllSquares :: TileGrid -> Int
countAllSquares g = sum [countAllSquaresAt g p | p <- trees g]