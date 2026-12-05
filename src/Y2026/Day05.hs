{-# LANGUAGE ViewPatterns #-}

module Y2026.Day05 (runner) where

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

pressAll :: [Button] -> Set Integer -> Set Integer
pressAll bs xs = Set.unions [Set.map (press b) xs | b <- bs]

reachableNPresses :: Int -> [Button] -> Set Integer
reachableNPresses n bs = iterate (pressAll bs) (Set.singleton 0) !! n

displayLimit :: Integer
displayLimit = 9999

allReachable :: [Button] -> Set Integer
allReachable bs = fst (until (Set.null . snd) step (Set.empty, Set.singleton 0))
  where
    step (seen, frontier) =
      let seen' = Set.union seen frontier
          next = Set.filter (<= displayLimit) (pressAll bs frontier)
       in (seen', next `Set.difference` seen')
