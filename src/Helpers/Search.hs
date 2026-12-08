module Helpers.Search where

firstTrue :: (Integral a) => (a -> Bool) -> a -> a -> a
firstTrue p low high
  | low == high = if p low then low else error "firstTrue: no result"
  | p mid = firstTrue p low mid
  | otherwise = firstTrue p (mid + 1) high
  where
    mid = (low + high) `div` 2