module Y2026.Day02 (runner) where

import Control.Applicative (Alternative (many), (<|>))
import Data.List (delete, maximumBy, nub)
import Data.Ord (comparing)
import Helpers.Parse (Parse (parser), char)
import Helpers.Runner (DayRunner, Run (..), mkRunner)

runner :: DayRunner
runner = mkRunner @Program

newtype Program = Program [Waypoint] deriving (Show, Eq)

instance Parse Program where
  parser = Program <$> many parser

instance Run Program where
  rPart1 = toInteger . totalDistance
  rPart2 = toInteger . totalMaxDistance

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet deriving (Show, Eq, Enum)

instance Parse Waypoint where
  parser =
    Red <$ char 'r'
      <|> Orange <$ char 'o'
      <|> Yellow <$ char 'y'
      <|> Green <$ char 'g'
      <|> Blue <$ char 'b'
      <|> Violet <$ char 'v'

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