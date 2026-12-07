{-# LANGUAGE TypeFamilies #-}

module Y2026.Day07 (runner) where

import Control.Applicative (Alternative ((<|>)), some)
import Data.Char (isAsciiUpper)
import qualified Data.Map.Lazy as LazyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Helpers.Grid (Point, midpoint, (<+>))
import Helpers.Parse (Parse (parser), satisfy, sepLines, string)
import Helpers.Runner (DayRunner, Run (Answer1, Answer2, rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @Instructions

instance Run Instructions where
  type Answer1 Instructions = Point
  type Answer2 Instructions = Point
  rPart1 (Instructions instructions) = compute instructions shovel
  rPart2 (Instructions instructions) = compute instructions (Location "X")

newtype Location = Location String deriving (Show, Eq, Ord)

instance Parse Location where
  parser = Location <$> some (satisfy isAsciiUpper)

data Where = At Point | From Point Location | Between Location Location deriving (Show, Eq)

data Instruction = Instruction Location Where deriving (Show, Eq)

instance Parse Instruction where
  parser =
    Instruction
      <$> (parser <* string " is ")
      <*> ( At <$> (string "at " *> parser)
              <|> Between <$> (string "between " *> parser) <*> (string " and " *> parser)
              <|> From <$> parser <*> (string " from " *> parser)
          )

type InstructionMap = Map Location Where

newtype Instructions = Instructions InstructionMap deriving (Show, Eq)

instance Parse Instructions where
  parser = toInstructions <$> sepLines parser

toInstructions :: [Instruction] -> Instructions
toInstructions instructions = Instructions (Map.fromList [(l, w) | Instruction l w <- instructions])

compute :: InstructionMap -> Location -> Point
compute instructions l = case LazyMap.lookup l (resolveAll instructions) of
  Just p -> p
  Nothing -> error ("Failed to find location of " ++ show l)

resolveAll :: InstructionMap -> Map Location Point
resolveAll instructions = resolved
  where
    resolved = LazyMap.map resolve instructions
    resolve (At p) = p
    resolve (From p a) = (resolved Map.! a) <+> p
    resolve (Between a b) = midpoint (resolved Map.! a) (resolved Map.! b)

shovel :: Location
shovel = Location "SHOVEL"