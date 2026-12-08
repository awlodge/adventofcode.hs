{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Y2026.Day07 where

import Control.Applicative (Alternative ((<|>)), some)
import Data.Char (isAsciiUpper)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Helpers.Grid (Point, midpoint, project, (<+>), (<->))
import Helpers.Parse (Parse (parser), satisfy, sepLines, string)
import Helpers.Runner (DayRunner, Run (Answer1, Answer2, rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @Instructions

instance Run Instructions where
  type Answer1 Instructions = Point
  type Answer2 Instructions = Point
  rPart1 instructions = compute instructions (Location "SHOVEL")
  rPart2 instructions = compute instructions (Location "X")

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

compute :: Instructions -> Location -> Point
compute (Instructions known cs) l = case Map.lookup l (solve known cs) of
  Just p -> p
  Nothing -> error ("Could not find " ++ show l)

toInstructions :: [Instruction] -> Instructions
toInstructions instructions = Instructions knownPoints constraints
  where
    knownPoints = Map.fromList [(l, p) | Known l p <- instructions]
    constraints = [c | Constraint c <- instructions]

derive :: PointMap -> Constraint -> [(Location, Point)]
derive known (Offset l p a) =
  case (Map.lookup l known, Map.lookup a known) of
    (Nothing, Just pa) -> [(l, pa <+> p)]
    (Just pl, Nothing) -> [(a, pl <-> p)]
    _ -> []
derive known (Mid l a b) =
  case (Map.lookup l known, Map.lookup a known, Map.lookup b known) of
    (Nothing, Just pa, Just pb) -> [(l, midpoint pa pb)]
    (Just pl, Nothing, Just pb) -> [(a, project pl pb)]
    (Just pl, Just pa, Nothing) -> [(b, project pl pa)]
    _ -> []

solve :: PointMap -> [Constraint] -> PointMap
solve known cs
  | null new = known
  | otherwise = solve (Map.union known (Map.fromList new)) cs
  where
    new = concatMap (derive known) cs
