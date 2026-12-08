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
calculatePassword offset pg = map (charAt pg) [start..end]
  where
    start = offset + pStart pg
    end = start + pLength pg - 1

substring :: Integer -> Integer -> String -> String
substring start len = take (fromIntegral len) . drop (fromIntegral start)

charAt :: PasswordGenerator -> Integer -> Char
charAt pg pos = seed pg !! fromInteger (until (< seedLen) source' pos)
  where
    seedLen = seedLength pg
    source' p = source seedLen (step seedLen p) p

blockStart :: Integer -> Integer -> Integer
blockStart seedLen stepNum = seedLen + stepNum * (stepNum + 1) `div` 2

source :: Integer -> Integer -> Integer -> Integer
source seedLen stepNum pos = 2 * stepNum - (pos - blockStart seedLen stepNum)

step :: Integer -> Integer -> Integer
step seedLen pos = binarySearch afterStep 0 pos
  where
    afterStep k = pos <= blockStart seedLen k

seedLength :: PasswordGenerator -> Integer
seedLength pg = fromIntegral (length (seed pg))

binarySearch :: (Integral a) => (a -> Bool) -> a -> a -> a
binarySearch p low high =
  if low == high
    then if p low then low else error "No result found"
    else
      let mid = (low + high) `div` 2
      in if p mid then binarySearch p low mid else binarySearch p (mid + 1) high
