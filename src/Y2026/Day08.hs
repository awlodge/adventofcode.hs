{-# LANGUAGE TypeFamilies #-}

module Y2026.Day08 where

import Control.Applicative (some)
import Data.Char (isAsciiLower)
import Helpers.Parse (Parse (parser), char, satisfy, string)
import Helpers.Runner (DayRunner, Run (Answer1, Answer2, rPart1, rPart2), mkRunner)

data PasswordGenerator = PasswordGenerator {seed :: String, pStart :: Integer, pLength :: Integer} deriving (Show, Eq)

runner :: DayRunner
runner = mkRunner @PasswordGenerator

instance Run PasswordGenerator where
  type Answer1 PasswordGenerator = String
  type Answer2 PasswordGenerator = String
  rPart1 = calculatePassword 0
  rPart2 = calculatePassword 100000000000000

instance Parse PasswordGenerator where
  parser = PasswordGenerator <$> parseSeed <*> (char '\n' *> parseStart) <*> (char '\n' *> parseLen)
    where
      parseSeed = string "Seed: " *> some (satisfy isAsciiLower)
      parseStart = string "Password start: " *> parser
      parseLen = string "Password length: " *> parser

calculatePassword :: Integer -> PasswordGenerator -> String
calculatePassword offset pg = substring (start - 1) len (fst (until isLongEnough step (seed pg, 0)))
  where
    start = pStart pg + offset
    len = pLength pg
    isLongEnough (s, _) = toInteger (length s) >= (start + len)
    step (s, stepCount) =
      let n = stepCount + 1
       in (s ++ reverse (substring stepCount n s), n)

substring :: Integer -> Integer -> String -> String
substring start len = take (fromIntegral len) . drop (fromIntegral start)
