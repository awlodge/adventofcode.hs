module Helpers.Search (firstTrue, fixPoint) where

import Control.Monad (guard)

-- Only works if the predicate is monotonic: false for all values below x, true for all values >= x
firstTrue :: (Integral a) => (a -> Bool) -> a -> a -> Maybe a
firstTrue p low high
  | low == high = low <$ guard (p low)
  | p mid = firstTrue p low mid
  | otherwise = firstTrue p (mid + 1) high
  where
    mid = (low + high) `div` 2

-- Apply a function until the output is equal to the input
fixPoint :: (Eq a) => (a -> a) -> a -> a
fixPoint f x
  | x' == x = x
  | otherwise = fixPoint f x'
  where
    x' = f x