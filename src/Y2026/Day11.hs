module Y2026.Day11 (runner, findInputs) where

import Control.Applicative (optional, (<|>))
import Data.Foldable (foldr')
import Data.List (nub)
import Helpers.Parse (Parse (parser), sepLines, string)
import Helpers.Runner (DayRunner, Run (rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @InstructionSet

instance Run InstructionSet where
  rPart1 ins = run ins 2026
  rPart2 ins = toInteger $ length $ findInputs ins 2026

data Acc = Add Integer | SubFrom Integer deriving (Show, Eq)

apply :: Acc -> Integer -> Integer
apply (Add y) = (y +)
apply (SubFrom y) = (y -)

rev :: Acc -> Integer -> Integer
rev (Add y) = (+ (-y))
rev (SubFrom y) = apply (SubFrom y)

data Condition = LessThan Integer | GreaterThan Integer deriving (Show, Eq)

holds :: Condition -> Integer -> Bool
holds (LessThan c) = (c >)
holds (GreaterThan c) = (c <)

data Instruction = Instruction Acc (Maybe Condition) deriving (Show, Eq)

instance Parse Instruction where
  parser = string "acc = " *> (Instruction <$> parseAcc <*> parseCondition)
    where
      parseAcc =
        (Add <$> (string "acc + " *> parser))
          <|> (SubFrom <$> parser <* string " - acc")
      parseCondition =
        optional
          ( string " if acc "
              *> ( LessThan <$> (string "< " *> parser)
                     <|> GreaterThan <$> (string "> " *> parser)
                 )
          )

execute :: Instruction -> Integer -> Integer
execute (Instruction acc cond) x
  | maybe True (`holds` x) cond = apply acc x
  | otherwise = x

revExecute :: Instruction -> Integer -> [Integer]
revExecute (Instruction acc Nothing) x = [rev acc x]
revExecute (Instruction (Add y) (Just (LessThan c))) x = [rev (Add y) x | x < apply (Add y) c] ++ [x | x >= c]
revExecute (Instruction (Add y) (Just (GreaterThan c))) x = [rev (Add y) x | x > apply (Add y) c] ++ [x | x <= c]
revExecute (Instruction (SubFrom y) (Just (LessThan c))) x = [rev (SubFrom y) x | x > apply (SubFrom y) c] ++ [x | x >= c]
revExecute (Instruction (SubFrom y) (Just (GreaterThan c))) x = [rev (SubFrom y) x | x < apply (SubFrom y) c] ++ [x | x <= c]

newtype InstructionSet = InstructionSet [Instruction] deriving (Show, Eq)

instance Parse InstructionSet where
  parser = InstructionSet <$> sepLines parser

run :: InstructionSet -> Integer -> Integer
run (InstructionSet instructions) input = foldl' (flip execute) input instructions

findInputs :: InstructionSet -> Integer -> [Integer]
findInputs (InstructionSet instructions) target =
  foldr' (\f acc -> nub (f =<< acc)) [target] [revExecute i | i <- instructions]