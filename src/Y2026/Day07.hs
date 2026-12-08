{-# LANGUAGE TypeFamilies #-}

module Y2026.Day07 (runner) where

import Control.Applicative (Alternative ((<|>)), some)
import Control.Monad (guard)
import Data.Char (isAsciiUpper)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ratio (denominator, numerator)
import Helpers.Grid (Point (Point))
import Helpers.Parse (Parse (parser), satisfy, sepLines, string)
import Helpers.Runner (DayRunner, Run (Answer1, Answer2, rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @Instructions

instance Run Instructions where
  type Answer1 Instructions = Point
  type Answer2 Instructions = Point
  rPart1 = solveFor (Location "SHOVEL")
  rPart2 = solveFor (Location "X")

newtype Location = Location String deriving (Show, Eq, Ord)

instance Parse Location where
  parser = Location <$> some (satisfy isAsciiUpper)

type PointMap = Map Location Point

data Constraint
  = Offset Location Point Location -- l = a + p
  | Mid Location Location Location -- l = midpoint a b
  deriving (Show, Eq)

data Instruction = Known Location Point | Constraint Constraint deriving (Show, Eq)

instance Parse Instruction where
  parser = do
    l <- parser <* string " is "
    Known l <$> (string "at " *> parser)
      <|> Constraint <$> (Mid l <$> (string "between " *> parser) <*> (string " and " *> parser))
      <|> Constraint <$> (Offset l <$> parser <*> (string " from " *> parser))

data Instructions = Instructions PointMap [Constraint] deriving (Show, Eq)

instance Parse Instructions where
  parser = toInstructions <$> sepLines parser

toInstructions :: [Instruction] -> Instructions
toInstructions instructions = Instructions knownPoints constraints
  where
    knownPoints = Map.fromList [(l, p) | Known l p <- instructions]
    constraints = [c | Constraint c <- instructions]

-- A linear equation: sum of (coefficient * location) = constant
type Equation = (Map Location Rational, Rational)

equations :: (Point -> Int) -> Instructions -> [Equation]
equations coord (Instructions known cs) =
  [(Map.singleton l 1, fromIntegral (coord p)) | (l, p) <- Map.toList known]
    ++ map toEquation cs
  where
    toEquation (Offset l p a) = (coeffs [(l, 1), (a, -1)], fromIntegral (coord p))
    toEquation (Mid l a b) = (coeffs [(l, 2), (a, -1), (b, -1)], 0)
    coeffs = Map.filter (/= 0) . Map.fromListWith (+)

-- Use pivot equation p (coefficient 1 on v) to remove v from equation e
eliminate :: Location -> Equation -> Equation -> Equation
eliminate v (cp, kp) e@(ce, ke) = case Map.lookup v ce of
  Nothing -> e
  Just c -> (Map.filter (/= 0) (Map.unionWith (+) ce (Map.map (* negate c) cp)), ke - c * kp)

-- Pivots: each location maps to the equation that defines it.
-- Invariant: no pivot equation mentions any other pivot location.
addEquation :: Map Location Equation -> Equation -> Map Location Equation
addEquation pivots e =
  case Map.lookupMin ce of
    Nothing -> pivots -- 0 = k: redundant (or contradictory)
    Just (v, c) ->
      let p = (Map.map (/ c) ce, k / c)
       in Map.insert v p (Map.map (eliminate v p) pivots)
  where
    (ce, k) = Map.foldrWithKey eliminate e pivots

solveCoord :: Location -> [Equation] -> Maybe Rational
solveCoord x eqs = do
  (ce, k) <- Map.lookup x (foldl' addEquation Map.empty eqs)
  guard (Map.keys ce == [x])
  pure k

solveFor :: Location -> Instructions -> Point
solveFor x instructions =
  case (solveCoord x (equations px instructions), solveCoord x (equations py instructions)) of
    (Just a, Just b) -> Point (toInt a) (toInt b)
    _ -> error ("Could not determine " ++ show x)
  where
    px (Point a _) = a
    py (Point _ b) = b
    toInt r
      | denominator r == 1 = fromInteger (numerator r)
      | otherwise = error ("Not on the grid: " ++ show r)