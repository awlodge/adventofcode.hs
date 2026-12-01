module Y2026.Day01 (Day1(..), DayRunner(runPart1, runPart2)) where

import Data.List (sort, sortBy)
import Helpers.Runner
import Data.Ord

data Day1 = Day1Runner

instance DayRunner Day1 where
  runPart1 _ input = toInteger (product (map snd (top 3 (counters (parse input)))))
  runPart2 _ input = toInteger (product (map snd (bottom 3 (counters (parse input)))))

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
