{-# LANGUAGE DeriveTraversable #-}

module Helpers.Grid
  ( Point (..),
    (<+>),
    (<->),
    turnRight,
    sMul,
    midpoint,
    project,
    Direction (..),
    primaryDirections,
    primaryDirectionPairs,
    toPoint,
    plusD,
    offset,
    opposite,
    Cell (..),
    Grid,
    fromMap,
    fromMapBnds,
    mapGrid,
    fromPointList,
    expandGrid,
    update,
    maxPoint,
    inside,
    at,
    (<!>),
    walk,
    findAll,
    move,
    moveN,
    walkFrom,
    edgePoints,
    shortestPath,
    distancesFrom,
  )
where

import Control.Applicative (empty, some)
import Data.Array
  ( Array,
    Ix (inRange),
    assocs,
    bounds,
    listArray,
    range,
    (!),
    (//),
  )
import Data.List (tails)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Tuple (swap)
import Helpers.Display (Display (display))
import Helpers.Parse (Parse (parser), char, satisfy, sepBy)

data Point = Point Int Int deriving (Show, Eq, Ord, Ix)

instance Display Point where
  display (Point x y) = show x ++ "," ++ show y

instance Parse Point where
  parser = Point <$> parser <* char ',' <*> parser

(<+>) :: Point -> Point -> Point
(Point x1 y1) <+> (Point x2 y2) = Point (x1 + x2) (y1 + y2)

(<->) :: Point -> Point -> Point
(Point x1 y1) <-> (Point x2 y2) = Point (x1 - x2) (y1 - y2)

turnRight :: Point -> Point
turnRight (Point x y) = Point y (-x)

sMul :: Int -> Point -> Point
sMul n (Point x y) = Point (x * n) (y * n)

midpoint :: Point -> Point -> Point
midpoint (Point x1 y1) (Point x2 y2)
  | odd (x1 + x2) || odd (y1 + y2) = error "midpoint is not on the grid"
  | otherwise = Point ((x1 + x2) `div` 2) ((y1 + y2) `div` 2)

project :: Point -> Point -> Point
project p q = sMul 2 p <-> q

data Direction = North | NorthEast | East | SouthEast | South | SouthWest | West | NorthWest deriving (Show, Eq, Enum, Bounded, Ord)

primaryDirections :: [Direction]
primaryDirections = [North, East, South, West]

primaryDirectionPairs :: [(Direction, Direction)]
primaryDirectionPairs = [(a, b) | (a : bs) <- tails primaryDirections, b <- bs]

toPoint :: Direction -> Point
toPoint North = Point (-1) 0
toPoint NorthEast = Point (-1) 1
toPoint East = Point 0 1
toPoint SouthEast = Point 1 1
toPoint South = Point 1 0
toPoint SouthWest = Point 1 (-1)
toPoint West = Point 0 (-1)
toPoint NorthWest = Point (-1) (-1)

plusD :: Direction -> Point -> Point
plusD d p = p <+> toPoint d

offset :: Direction -> Int -> Point -> Point
offset d n p = p <+> sMul n (toPoint d)

opposite :: Direction -> Direction
opposite North = South
opposite South = North
opposite East = West
opposite West = East
opposite NorthEast = SouthWest
opposite SouthWest = NorthEast
opposite NorthWest = SouthEast
opposite SouthEast = NorthWest

class (Eq a) => Cell a where
  {-# MINIMAL charMap | (toChar, fromChar) #-}
  toChar :: a -> Char
  toChar x = fromMaybe (error "toChar: not in charMap") (lookup x (map swap charMap))
  fromChar :: Char -> Maybe a
  fromChar c = lookup c charMap
  charMap :: [(Char, a)]
  charMap = error "charMap not defined"

instance Cell Char where
  toChar = id
  fromChar = Just

newtype Grid a = Grid (Array Point a) deriving (Eq, Show, Functor, Foldable, Traversable)

maxPoint :: Grid a -> Point
maxPoint (Grid arr) = snd (bounds arr)

inside :: Grid a -> Point -> Bool
inside (Grid arr) = inRange (bounds arr)

at :: Grid a -> Point -> Maybe a
at g p
  | inside g p = Just (g <!> p)
  | otherwise = Nothing

(<!>) :: Grid a -> Point -> a
Grid arr <!> p = arr ! p

walk :: Grid a -> [(Point, a)]
walk (Grid arr) = assocs arr

findAll :: (a -> Bool) -> Grid a -> [Point]
findAll f grid = [p | (p, x) <- walk grid, f x]

move :: Grid a -> Direction -> Point -> Maybe Point
move grid d = moveN grid d 1

moveN :: Grid a -> Direction -> Int -> Point -> Maybe Point
moveN grid d n p
  | inside grid x = Just x
  | otherwise = Nothing
  where
    x = offset d n p

walkFrom :: Grid a -> Direction -> Point -> [(Point, a)]
walkFrom grid d p =
  [(q, grid <!> q) | q <- takeWhile (inside grid) (drop 1 (iterate (plusD d) p))]

edgePoints :: Direction -> Grid a -> [Point]
edgePoints d g =
  case d of
    North -> range (Point 0 0, Point 0 maxCol)
    East -> range (Point 0 maxCol, Point maxRow maxCol)
    South -> range (Point maxRow 0, Point maxRow maxCol)
    West -> range (Point 0 0, Point maxRow 0)
    _ -> error "Can only get edges for primary direction"
  where
    Point maxRow maxCol = maxPoint g

fromMap :: (Cell a) => (Point -> a) -> Int -> Int -> Grid a
fromMap f rows cols = fromMapBnds f (Point 0 0, Point (rows - 1) (cols - 1))

fromMapBnds :: (Cell a) => (Point -> a) -> (Point, Point) -> Grid a
fromMapBnds f bnds = Grid (listArray bnds (map f (range bnds)))

mapGrid :: (Cell a) => (Point -> a) -> Grid a -> Grid a
mapGrid f (Grid arr) = fromMapBnds f (bounds arr)

fromPointList :: (Cell a) => a -> a -> [Point] -> Grid a
fromPointList inCell outCell ps = fromMap (\p -> if tr p `elem` ps then inCell else outCell) rows cols
  where
    minRow = minimum [r | (Point r _) <- ps]
    minCol = minimum [c | (Point _ c) <- ps]
    tr (Point r c) = Point (r + minRow) (c + minCol)
    rows = maximum [r | (Point r _) <- ps] - minRow + 1
    cols = maximum [c | (Point _ c) <- ps] - minCol + 1

-- Assumes grid starts from (0,0) and every inner grid has the same size
expandGrid :: (Cell a) => (a -> Grid a) -> Grid a -> Grid a
expandGrid f g = fromMap newMap rows cols
  where
    Point innerRows innerCols = maxPoint (f (g <!> Point 0 0))
    Point outerRows outerCols = maxPoint g
    rows = (innerRows + 1) * (outerRows + 1)
    cols = (innerCols + 1) * (outerCols + 1)
    newMap (Point r c) =
      let (outerRow, innerRow) = r `divMod` (innerRows + 1)
          (outerCol, innerCol) = c `divMod` (innerCols + 1)
          outerVal = g <!> Point outerRow outerCol
       in f outerVal <!> Point innerRow innerCol

update :: Point -> a -> Grid a -> Grid a
update p v (Grid arr) = Grid (arr // [(p, v)])

neighboursWhere :: (a -> Bool) -> Grid a -> Point -> [Point]
neighboursWhere canMoveTo g p = filter canReach (mapMaybe (\d -> move g d p) primaryDirections)
  where
    canReach q = maybe False canMoveTo (at g q)

shortestPath :: Grid a -> (a -> Bool) -> (Point -> Bool) -> Point -> Maybe Integer
shortestPath g canMoveTo found start = getLength (until done inner (0, Set.empty, Set.singleton start))
  where
    inner (stepCount, seen, frontier) =
      let seen' = seen `Set.union` frontier
          frontier' = Set.unions [next p seen' | p <- Set.toList frontier]
       in (stepCount + 1, seen', frontier')
    next p s = Set.fromList [x | x <- moves p, not (Set.member x s)]
    moves = neighboursWhere canMoveTo g
    done (_, _, frontier) = Set.null frontier || not (Set.null (Set.filter found frontier))
    getLength (stepCount, _, frontier) =
      if Set.null frontier
        then Nothing
        else Just stepCount

distancesFrom :: Grid a -> (a -> Bool) -> [Point] -> Map Point Integer
distancesFrom g canMoveTo startPoints = getMap (until done inner (0, Map.empty, Set.fromList startPoints))
  where
    inner (stepCount, mappedPoints, frontier) =
      let mappedPoints' = Map.fromList [(x, stepCount) | x <- Set.toList frontier] `Map.union` mappedPoints
          frontier' = Set.unions [next p mappedPoints' | p <- Set.toList frontier]
       in (stepCount + 1, mappedPoints', frontier')
    next p s = Set.fromList [x | x <- moves p, not (Map.member x s)]
    moves = neighboursWhere canMoveTo g
    done (_, _, frontier) = Set.null frontier
    getMap (_, m, _) = m

instance (Cell a) => Parse (Grid a) where
  parser = rows >>= maybe empty pure . fromRows
    where
      cell = do
        c <- satisfy (const True)
        maybe empty pure (fromChar c)
      rows = some cell `sepBy` char '\n'
      fromRows rs = case rs of
        (r : _)
          | all ((== w) . length) rs ->
              Just (Grid (listArray (Point 0 0, Point (h - 1) (w - 1)) (concat rs)))
          where
            w = length r
            h = length rs
        _ -> Nothing

instance (Cell a) => Display (Grid a) where
  display (Grid arr) =
    unlines [[toChar (arr ! Point r c) | c <- [c0 .. c1]] | r <- [r0 .. r1]]
    where
      (Point r0 c0, Point r1 c1) = bounds arr
