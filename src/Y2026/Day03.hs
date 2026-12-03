module Y2026.Day03 where

import Helpers.Grid (Cell (fromChar, toChar), Direction (East, South, SouthEast), Grid, Point, inside, sMul, toPoint, walk, (<!>), (<+>))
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

newtype Forest = Forest (Grid Tile) deriving (Show, Eq)

instance Parse Forest where
  tryParse s = Forest <$> tryParse s

instance Run Forest where
  rPart1 = toInteger . countSquares

hasSquareAt :: Forest -> Point -> Int -> Bool
hasSquareAt (Forest g) p n =
  all isTree [p, mv East, mv SouthEast, mv South]
  where
    mv d = sMul n (toPoint d) <+> p
    isTree q = inside g q && g <!> q == Tree

countSquaresAt :: Forest -> Point -> Int
countSquaresAt (Forest g) p = length (filter (hasSquareAt (Forest g) p) (takeWhile (\n -> inside g (p <+> sMul n (toPoint East))) (iterate (+ 1) 1)))

trees :: Forest -> [Point]
trees (Forest g) = map fst (filter (\x -> snd x == Tree) (walk g))

countSquares :: Forest -> Int
countSquares f = sum (map (countSquaresAt f) (trees f))