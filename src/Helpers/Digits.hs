module Helpers.Digits (digits, fromDigits) where

digits :: Int -> [Int]
digits 0 = []
digits x = x `mod` 10 : digits (x `div` 10)

fromDigits :: [Int] -> Int
fromDigits [] = 0
fromDigits (x : xs) = x + 10 * fromDigits xs
