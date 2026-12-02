module Y2026.Day01 (runner) where

import Data.List (sort, sortBy)
import Data.Ord
import Helpers.Runner

runner :: DayRunner
runner = mkRunner @Inventory

instance Run Inventory where
  rPart1 = productTop3
  rPart2 = productBottom3

newtype Inventory = Inventory [Integer] deriving (Show, Eq)

instance Read Inventory where
  readsPrec _ s = [(parse s, "")]

productTop3 :: Inventory -> Integer
productTop3 (Inventory xs) = product (map snd (top 3 (counters xs)))

productBottom3 :: Inventory -> Integer
productBottom3 (Inventory xs) = product (map snd (bottom 3 (counters xs)))

parse :: String -> Inventory
parse input = Inventory (map read (lines input))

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
