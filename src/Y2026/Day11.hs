module Y2026.Day11 (runner, findInputs) where

import Control.Applicative (optional, (<|>))
import Data.Foldable (foldr')
import Data.List (sort)
import Data.Maybe (catMaybes)
import Helpers.Parse (Parse (parser), sepLines, string)
import Helpers.Runner (DayRunner, Run (rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @InstructionSet

instance Run InstructionSet where
  rPart1 ins = run ins 2026
  rPart2 ins = countInputs ins 2026

data Acc = Add Integer | SubFrom Integer deriving (Show, Eq)

apply :: Acc -> Integer -> Integer
apply (Add y) = (y +)
apply (SubFrom y) = (y -)

revRange :: Acc -> (Integer, Integer) -> (Integer, Integer)
revRange (Add y) (lo, hi) = (lo - y, hi - y)
revRange (SubFrom y) (lo, hi) = (y - hi, y - lo)

data Condition = LessThan Integer | GreaterThan Integer deriving (Show, Eq)

holds :: Condition -> Integer -> Bool
holds (LessThan c) = (c >)
holds (GreaterThan c) = (c <)

clip :: Integer -> Integer -> (Integer, Integer) -> Maybe (Integer, Integer)
clip lo' hi' (lo, hi)
  | a <= b = Just (a, b)
  | otherwise = Nothing
  where
    a = max lo lo'
    b = min hi hi'

cut :: Condition -> (Integer, Integer) -> Maybe (Integer, Integer)
cut (LessThan c) r@(lo, _) = clip lo (c - 1) r
cut (GreaterThan c) r@(_, hi) = clip (c + 1) hi r

exc :: Condition -> (Integer, Integer) -> Maybe (Integer, Integer)
exc (LessThan c) r@(_, hi) = clip c hi r
exc (GreaterThan c) r@(lo, _) = clip lo c r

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

revExecuteRange :: Instruction -> (Integer, Integer) -> [(Integer, Integer)]
revExecuteRange (Instruction acc Nothing) r = [revRange acc r]
revExecuteRange (Instruction acc (Just cond)) (lo, hi) =
  catMaybes (cut cond (revRange acc (lo, hi)) : [exc cond (lo, hi)])

newtype InstructionSet = InstructionSet [Instruction] deriving (Show, Eq)

instance Parse InstructionSet where
  parser = InstructionSet <$> sepLines parser

run :: InstructionSet -> Integer -> Integer
run (InstructionSet instructions) input = foldl' (flip execute) input instructions

findInputRanges :: InstructionSet -> Integer -> [(Integer, Integer)]
findInputRanges (InstructionSet instructions) target =
  foldr' step [(target, target)] [revExecuteRange i | i <- instructions]
  where
    step f rs = joinRanges (sort (f =<< rs))
    joinRanges ((lo, hi) : (lo', hi') : rest)
      | hi + 1 >= lo' = joinRanges ((lo, max hi hi') : rest)
      | otherwise = (lo, hi) : joinRanges ((lo', hi') : rest)
    joinRanges rs = rs

findInputs :: InstructionSet -> Integer -> [Integer]
findInputs ins target = expand (findInputRanges ins target)
  where
    expand [] = []
    expand ((lo, hi) : rs) = [lo .. hi] ++ expand rs

countInputs :: InstructionSet -> Integer -> Integer
countInputs ins target = sum [rangeSize lo hi | (lo, hi) <- findInputRanges ins target]
  where
    rangeSize lo hi = hi - lo + 1