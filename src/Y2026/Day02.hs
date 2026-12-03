module Y2026.Day02 (runner) where

import Data.Char (isSpace)
import Data.List (delete, maximumBy, nub)
import Data.Ord (comparing)
import Helpers.Runner (DayRunner, Run (..), mkRunner)
import Helpers.Parse (Parse (tryParse))

runner :: DayRunner
runner = mkRunner @Program

newtype Program = Program [Waypoint] deriving (Show, Eq)

instance Parse Program where
  tryParse s = case traverse toWaypoint (filter (not . isSpace) s) of
    Just ws -> Just (Program ws)
    Nothing -> Nothing

instance Run Program where
  rPart1 = toInteger . totalDistance
  rPart2 = toInteger . totalMaxDistance

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet deriving (Show, Eq, Enum)

toWaypoint :: Char -> Maybe Waypoint
toWaypoint 'r' = Just Red
toWaypoint 'o' = Just Orange
toWaypoint 'y' = Just Yellow
toWaypoint 'g' = Just Green
toWaypoint 'b' = Just Blue
toWaypoint 'v' = Just Violet
toWaypoint _ = Nothing

next :: Waypoint -> Waypoint
next Violet = Red
next w = succ w

waypointsFrom :: Waypoint -> [Waypoint]
waypointsFrom w = w : waypointsFrom (next w)

distance :: Waypoint -> Waypoint -> Int
distance w1 w2 = 1 + length (takeWhile (/= w2) $ waypointsFrom (next w1))

distances :: Program -> [Int]
distances (Program ws) = zipWith distance (Red : ws) ws

totalDistance :: Program -> Int
totalDistance p = sum (distances p)

maxDistanceFromStart :: Program -> Waypoint -> (Waypoint, Int)
maxDistanceFromStart (Program ws) w = maximumBy (comparing snd) [(w', distance w w') | w' <- nub ws]

maxDistancesFromStart :: Program -> Waypoint -> [Int]
maxDistancesFromStart (Program []) _ = []
maxDistancesFromStart (Program ws) s =
  let (w', d) = maxDistanceFromStart (Program ws) s
   in d : maxDistancesFromStart (Program (delete w' ws)) w'

totalMaxDistance :: Program -> Int
totalMaxDistance p = sum (maxDistancesFromStart p Red)