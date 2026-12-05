module Helpers.Regex (matchGroups, Regex, makeRegex) where

import Text.Regex.TDFA (Regex, makeRegex, matchM)

matchGroups :: Regex -> String -> Maybe [String]
matchGroups r s = (\(_, _, _, groups) -> groups) <$> (matchM r s :: Maybe (String, String, String, [String]))