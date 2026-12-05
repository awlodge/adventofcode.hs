{-# LANGUAGE ViewPatterns #-}

module Y2026.Day05 where

import Control.Monad (replicateM)
import Data.List (nub)
import Helpers.Digits (digits, fromDigits)
import Helpers.Parse (Parse (tryParse))
import Helpers.Regex (Regex, isMatch, makeRegex)
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)
import Numeric (showOct)

runner :: DayRunner
runner = mkRunner @Buttons

newtype Buttons = Buttons [Button] deriving (Show, Eq)

instance Parse Buttons where
  tryParse input = Buttons <$> traverse tryParse (words input)

instance Run Buttons where
  rPart1 (Buttons bs) = (sum . resultsNPresses 3) bs

data Button = Append Integer | Mul Integer | Div Integer | Map Integer Integer | Oct | Bksp deriving (Show, Eq)

instance Parse Button where
  tryParse (isMatch rAppend -> Just [x]) = Just (Append (read x))
  tryParse (isMatch rMul -> Just [x]) = Just (Mul (read x))
  tryParse (isMatch rDiv -> Just [x]) = Just (Div (read x))
  tryParse (isMatch rMap -> Just [x, y]) = Just (Map (read x) (read y))
  tryParse (isMatch rOct -> Just []) = Just Oct
  tryParse (isMatch rBksp -> Just []) = Just Bksp
  tryParse _ = Nothing

rAppend, rMul, rDiv, rMap, rOct, rBksp :: Regex
rAppend = makeRegex "^\\[([0-9]+)\\]$"
rMul = makeRegex "^\\[\\*([0-9]+)\\]$"
rDiv = makeRegex "^\\[/([0-9]+)\\]$"
rMap = makeRegex "^\\[([0-9]+)->([0-9]+)\\]$"
rOct = makeRegex "^\\[oct]$"
rBksp = makeRegex "^\\[bksp]$"

press :: Button -> Integer -> Integer
press (Append n) x = fromDigits (digits n ++ digits x)
press (Mul n) x = n * x
press (Div n) x = x `div` n
press (Map a b) x = fromDigits (map (\y -> if y == a then b else y) (digits x))
press Oct x = read (showOct x "")
press Bksp x = x `div` 10

pressSeq :: [Button] -> Integer
pressSeq = foldr press 0

resultsNPresses :: Int -> [Button] -> [Integer]
resultsNPresses n bs = nub (map pressSeq (replicateM n bs))