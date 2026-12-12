module Y2026.Day11 (runner) where

import Control.Applicative (optional, (<|>))
import Helpers.Parse (Parse (parser), sepLines, string)
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)

runner :: DayRunner
runner = mkRunner @InstructionSet

instance Run InstructionSet where
  rPart1 ins = run ins 2026

data Acc = Add Integer | Sub Integer deriving (Show, Eq)

data Condition = LessThan Integer | GreaterThan Integer deriving (Show, Eq)

data Instruction = Instruction Acc (Maybe Condition) deriving (Show, Eq)

instance Parse Instruction where
  parser = string "acc = " *> (Instruction <$> parseAcc <*> parseCondition)
    where
      parseAcc = Add <$> (string "acc + " *> parser) <|> Sub <$> parser <* string " - acc"
      parseCondition =
        optional
          ( string " if acc "
              *> ( LessThan <$> (string "< " *> parser)
                     <|> GreaterThan <$> (string "> " *> parser)
                 )
          )

execute :: Instruction -> Integer -> Integer
execute (Instruction acc cond) x =
  case cond of
    Just (LessThan c) -> if x < c then runAcc x else x
    Just (GreaterThan c) -> if x > c then runAcc x else x
    Nothing -> runAcc x
  where
    runAcc = case acc of
      Add y -> (+ y)
      Sub y -> (y -)

newtype InstructionSet = InstructionSet [Instruction] deriving (Show, Eq)

instance Parse InstructionSet where
  parser = InstructionSet <$> sepLines parser

run :: InstructionSet -> Integer -> Integer
run (InstructionSet instructions) input = foldl (flip ($)) input [execute i | i <- instructions]