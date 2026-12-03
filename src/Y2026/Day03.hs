module Y2026.Day03 (runner) where

import Helpers.Grid (Cell (fromChar, toChar), Direction (East, South, SouthEast), Grid, Point, at, inside, offset, sMul, toPoint, walk, (<!>), (<+>))
import Helpers.Parse (Parse (..))
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)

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
  rPart1 (Forest g) = toInteger (countSquares g)

hasSquareAt :: TileGrid -> Point -> Int -> Bool
hasSquareAt g p n =
  all isTree [p, mv East, mv SouthEast, mv South]
  where
    mv d = offset d n p
    isTree q = at g q == Just Tree

countSquaresAt :: Grid Tile -> Point -> Int
countSquaresAt g p = length [n | n <- takeWhile fits [1 ..], hasSquareAt g p n]
  where
    fits n = inside g (p <+> sMul n (toPoint SouthEast))

trees :: TileGrid -> [Point]
trees g = [p | (p, Tree) <- walk g]

countSquares :: TileGrid -> Int
countSquares g = sum [countSquaresAt g p | p <- trees g]