{-# LANGUAGE ViewPatterns #-}

module Y2026.Day05 where

import Data.List (find)
import Data.Set (Set)
import qualified Data.Set as Set
import Helpers.Digits (digits, digitsIn, fromDigits)
import Helpers.Parse (Parse (tryParse))
import Helpers.Regex (Regex, makeRegex, matchGroups)
import Helpers.Runner (DayRunner, Run (rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @Buttons

newtype Buttons = Buttons [Button] deriving (Show, Eq)

instance Parse Buttons where
  tryParse input = Buttons <$> traverse tryParse (words input)

instance Run Buttons where
  rPart1 (Buttons bs) = sum (reachableNPresses 3 bs)
  rPart2 (Buttons bs) = sum (allReachable bs)

data Button = Append Integer | Mul Integer | Div Integer | Map Integer Integer | Oct | Bksp deriving (Show, Eq)

instance Parse Button where
  tryParse (matchGroups rAppend -> Just [x]) = Just (Append (read x))
  tryParse (matchGroups rMul -> Just [x]) = Just (Mul (read x))
  tryParse (matchGroups rDiv -> Just [x]) = Just (Div (read x))
  tryParse (matchGroups rMap -> Just [x, y]) = Just (Map (read x) (read y))
  tryParse (matchGroups rOct -> Just []) = Just Oct
  tryParse (matchGroups rBksp -> Just []) = Just Bksp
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
press (Map a b) x = fromDigits (concatMap (\y -> if y == a then digits b else [y]) (digits x))
press Oct x = fromDigits (digitsIn 8 x)
press Bksp x = x `div` 10

pressMax :: Button -> Integer -> Integer
pressMax b x
  | p > 9999 = x
  | otherwise = p
  where
    p = press b x

reachableNPresses :: Int -> [Button] -> Set Integer
reachableNPresses n bs = iterate step (Set.singleton 0) !! n
  where
    step xs = Set.fromList [press b x | x <- Set.toList xs, b <- bs]

allReachable :: [Button] -> [Integer]
allReachable bs = case find (\(_, n) -> null n) (iterate step (Set.empty, Set.singleton 0)) of
  Just (s, _) -> Set.toList s
  Nothing -> error "Unreachable: will always hit a limit"
  where
    step (seen, next) = let nSeen = Set.union seen next in (nSeen, Set.difference (Set.fromList [pressMax b x | x <- Set.toList next, b <- bs]) nSeen)
