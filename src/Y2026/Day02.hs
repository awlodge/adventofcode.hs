module Y2026.Day02 (runner) where

import Data.List
import Data.Ord
import Helpers.Runner

runner :: DayRunner
runner =
  baseDayRunner
    { inputFileName = "day02.txt",
      part1 = toInteger . totalDistance . read,
      part2 = toInteger . totalMaxDistance . read
    }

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

newtype Program = Program [Waypoint] deriving (Show, Eq)

readsProgram :: ReadS Program
readsProgram s = case traverse toWaypoint s of
  Just ws -> [(Program ws, "")]
  Nothing -> []

instance Read Program where
  readsPrec _ = readsProgram

distancesFromStart :: Program -> Waypoint -> [Int]
distancesFromStart (Program []) _ = []
distancesFromStart (Program (w : ws)) s = distance s w : distancesFromStart (Program ws) w

distances :: Program -> [Int]
distances p = distancesFromStart p Red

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