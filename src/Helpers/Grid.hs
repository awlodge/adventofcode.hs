{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE InstanceSigs #-}
module Helpers.Grid (
    Point(..),
    (<+>),
    sMul,
    Direction(..),
    toPoint,
    plusD,
    Cell(..),
    Grid,
    inside,
    at,
    walk,
    move,
    moveN,
    walkFrom,
    render
) where

import Data.Array
import Helpers.Parse (Parse (tryParse))
import Data.Maybe (fromJust)

data Point = Point Int Int deriving (Show, Eq, Ord, Ix)

(<+>) :: Point -> Point -> Point
(<+>) (Point x1 y1) (Point x2 y2) = Point (x1 + x2) (y1 + y2)

sMul :: Int -> Point -> Point
sMul n (Point x y) = Point (x * n) (y * n)

data Direction = North | NorthEast | East | SouthEast | South | SouthWest | West | NorthWest deriving (Show, Eq, Enum)

toPoint :: Direction -> Point
toPoint North     = Point (-1) 0
toPoint NorthEast = Point (-1) 1
toPoint East      = Point 0    1
toPoint SouthEast = Point 1    1
toPoint South     = Point 1    0
toPoint SouthWest = Point 1    (-1)
toPoint West      = Point 0    (-1)
toPoint NorthWest = Point (-1) (-1)

plusD :: Direction -> Point -> Point
plusD d p = p <+> toPoint d

class Cell a where
    toChar :: a -> Char
    fromChar :: Char -> Maybe a

instance Cell Char where
    toChar = id
    fromChar = Just

newtype Grid a = Grid (Array Point a) deriving (Eq, Show, Functor, Foldable, Traversable)

inside :: Grid a -> Point -> Bool
inside (Grid arr) = inRange (bounds arr)

at :: Grid a -> Point -> Maybe a
at (Grid arr) p = if inside (Grid arr) p
    then Just (arr ! p)
    else Nothing

walk :: Grid a -> [(Point, a)]
walk (Grid arr) = map (\p -> (p, arr ! p)) (range (bounds arr))

move :: Grid a -> Direction -> Point -> Maybe Point
move grid d p = if inside grid n
    then Just n
    else Nothing
    where n = plusD d p

moveN :: Grid a -> Direction -> Int -> Point -> Maybe Point
moveN grid d n p = if inside grid x
    then Just x
    else Nothing
    where x = p <+> sMul n (toPoint d)

walkFrom :: Grid a -> Direction -> Point -> [(Point, a)]
walkFrom grid d p = case n' of
    Just n -> (n, fromJust (at grid p)) : walkFrom grid d n
    _ -> []
    where n' = move grid d p

instance (Cell a) => Parse (Grid a) where
    tryParse :: Cell a => String -> Maybe (Grid a)
    tryParse input = case lines input of
        rows@(r : _)
            | all ((== w) . length) rows, Just cells <- traverse (traverse fromChar) rows ->
                Just (Grid (listArray (Point 0 0, Point (h - 1) (w - 1)) (concat cells)))
            where
                w = length r
                h = length rows
        _ -> Nothing

render :: (Cell a) => Grid a -> String
render (Grid arr) =
    unlines [[toChar (arr ! Point x y) | x <- [c0 .. c1]] | y <- [r0 .. r1]]
    where
        (Point r0 c0, Point r1 c1) = bounds arr
