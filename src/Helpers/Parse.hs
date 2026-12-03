module Helpers.Parse (Parse(..)) where

class Parse a where
  tryParse :: String -> Maybe a
  parse :: String -> a
  parse x = case tryParse x of
    Just y  -> y
    Nothing -> error "Parse failed"