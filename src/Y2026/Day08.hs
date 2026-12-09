{-# LANGUAGE TypeFamilies #-}

module Y2026.Day08 (runner) where

import Control.Applicative (some)
import Data.Char (isAsciiLower)
import Data.Maybe (fromMaybe)
import Helpers.Parse (Parse (parser), char, satisfy, string)
import Helpers.Runner (DayRunner, Run (Answer1, Answer2, rPart1, rPart2), mkRunner)
import Helpers.Search (firstTrue)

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
calculatePassword offset pg = map (charAt pg) [start .. end]
  where
    start = offset + pStart pg - 1
    end = start + pLength pg - 1

charAt :: PasswordGenerator -> Integer -> Char
charAt pg pos = seed pg !! fromInteger (until (< seedLen) source pos)
  where
    seedLen = seedLength pg
    blockStart stepNum = seedLen + stepNum * (stepNum + 1) `div` 2
    stepContaining p =
      fromMaybe
        (error ("No step found containing " ++ show p))
        (firstTrue (\k -> p < blockStart (k + 1)) 0 p)
    source p = let c = stepContaining p in 2 * c - (p - blockStart c)

seedLength :: PasswordGenerator -> Integer
seedLength pg = fromIntegral (length (seed pg))
