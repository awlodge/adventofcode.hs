module Helpers.Digits (digits, fromDigits) where

digits :: (Integral a) => a -> [a]
digits 0 = [0]
digits x = go x
  where
    go 0 = []
    go n = let (q, r) = n `divMod` 10 in r : go q

fromDigits :: (Integral a) => [a] -> a
fromDigits [] = 0
fromDigits (x : xs) = x + 10 * fromDigits xs
