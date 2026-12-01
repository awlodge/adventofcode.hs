module Y2026.Day01 (runner) where

import Data.List (sort, sortBy)
import Helpers.Runner
import Data.Ord

runner :: DayRunner
runner = baseDayRunner
  { inputFileName = "day01.txt"
  , part1 = productTop3 . parse
  , part2 = productBottom3 . parse
  }

productTop3 :: [Integer] -> Integer
productTop3 xs = product (map snd (top 3 (counters xs)))

productBottom3 :: [Integer] -> Integer
productBottom3 xs = product (map snd (bottom 3 (counters xs)))

parse :: String -> [Integer]
parse input = map read (lines input)

counters :: (Eq a) => [a] -> [(Int, a)]
counters [] = []
counters (x : xs) =
  let count = length (filter (== x) (x : xs))
      rest = filter (/= x) xs
   in (count, x) : counters rest

top :: (Ord a) => Int -> [a] -> [a]
top n xs = take n (sortBy (comparing Data.Ord.Down) xs)

bottom :: (Ord a) => Int -> [a] -> [a]
bottom n xs = take n (sort xs)
