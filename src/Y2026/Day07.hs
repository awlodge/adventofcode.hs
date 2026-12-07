{-# LANGUAGE TypeFamilies #-}

module Y2026.Day07 (runner) where

import Control.Applicative (Alternative ((<|>)), optional, some)
import Data.Char (isAsciiUpper)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Helpers.Grid (Point (Point), midpoint, (<+>))
import Helpers.Parse (Parse (parser), Parser, char, parser, satisfy, sepLines, string)
import Helpers.Runner (DayRunner, Run (Answer1, rPart1), mkRunner)

runner :: DayRunner
runner = mkRunner @Instructions

instance Run Instructions where
  type Answer1 Instructions = Point
  rPart1 (Instructions instructions) = compute instructions shovel

newtype Location = Location String deriving (Show, Eq, Ord)

instance Parse Location where
  parser = Location <$> some (satisfy isAsciiUpper)

data Where = At Point | From Point Location | Between Location Location deriving (Show, Eq)

data Instruction = Instruction Location Where deriving (Show, Eq)

instance Parse Instruction where
  parser =
    Instruction
      <$> (parser <* string " is ")
      <*> ( At <$> (string "at " *> parsePoint)
              <|> Between <$> (string "between " *> parser) <*> (string " and " *> parser)
              <|> From <$> parsePoint <*> (string " from " *> parser)
          )

parsePoint :: Parser Point
parsePoint = Point <$> (optional (char '+') *> parser) <* char ',' <*> (optional (char '+') *> parser)

type InstructionMap = Map Location Where

newtype Instructions = Instructions InstructionMap deriving (Show, Eq)

instance Parse Instructions where
  parser = fromList <$> sepLines parser

fromList :: [Instruction] -> Instructions
fromList instructions = Instructions (Map.fromList [(l, w) | Instruction l w <- instructions])

compute :: InstructionMap -> Location -> Point
compute instructions l =
  case Map.lookup l instructions of
    Nothing -> error (show l ++ " is not in map")
    Just (At p) -> p
    Just (From p a) -> compute instructions a <+> p
    Just (Between a b) -> midpoint (compute instructions a) (compute instructions b)

shovel :: Location
shovel = Location "SHOVEL"