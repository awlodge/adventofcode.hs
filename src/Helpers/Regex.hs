module Helpers.Regex (isMatch, Regex, makeRegex) where

import Text.Regex.TDFA (Regex, makeRegex, match)

isMatch :: Regex -> String -> Maybe [String]
isMatch r s = case match r s :: (String, String, String, [String]) of
  (_, "", _, _) -> Nothing
  (_, _, _, sm) -> Just sm
