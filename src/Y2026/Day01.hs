module Y2026.Day01 (runner) where

import Data.List (sort, sortOn)
import Data.Ord (Down (Down))
import Helpers.Parse (Parse (tryParse))
import Helpers.Runner (DayRunner, Run (..), mkRunner)
import Text.Read (readMaybe)

runner :: DayRunner
runner = mkRunner @Inventory

newtype Inventory = Inventory [Integer] deriving (Show, Eq)

instance Run Inventory where
  rPart1 = productTop3
  rPart2 = productBottom3

instance Parse Inventory where
  tryParse input = Inventory <$> traverse readMaybe (lines input)

productTop3 :: Inventory -> Integer
productTop3 (Inventory xs) = product (map snd (top 3 (counters xs)))

productBottom3 :: Inventory -> Integer
productBottom3 (Inventory xs) = product (map snd (bottom 3 (counters xs)))

counters :: (Eq a) => [a] -> [(Int, a)]
counters [] = []
counters (x : xs) =
  let count = length (filter (== x) (x : xs))
      rest = filter (/= x) xs
   in (count, x) : counters rest

top :: (Ord a) => Int -> [a] -> [a]
top n xs = take n (sortOn Down xs)

bottom :: (Ord a) => Int -> [a] -> [a]
bottom n xs = take n (sort xs)
