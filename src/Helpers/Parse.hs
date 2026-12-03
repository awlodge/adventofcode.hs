module Helpers.Parse (Parse (..), parse) where

import Data.Maybe (fromMaybe)

class Parse a where
  tryParse :: String -> Maybe a

parse :: (Parse a) => String -> a
parse = fromMaybe (error "Parse failed") . tryParse