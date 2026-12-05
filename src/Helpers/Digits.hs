module Helpers.Digits (digits, fromDigits, digitsIn, fromDigitsIn) where

digits :: (Integral a) => a -> [a]
digits = digitsIn 10

fromDigits :: (Integral a) => [a] -> a
fromDigits = fromDigitsIn 10

digitsIn :: (Integral a) => a -> a -> [a]
digitsIn base x
  | x < 0 = error "Cannot call digitsIn on negative numbers"
  | x == 0 = [0]
  | otherwise = go x
  where
    go 0 = []
    go n = let (q, r) = n `divMod` base in r : go q

fromDigitsIn :: (Integral a) => a -> [a] -> a
fromDigitsIn _ [] = error "Cannot call fromDigitsIn on empty list"
fromDigitsIn base (x : xs) = x + base * (if null xs then 0 else fromDigitsIn base xs)
