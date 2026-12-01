module Main (main) where

import Helpers.Runner
import System.Environment
import Y2026

parseArgs :: [String] -> (Day, Part)
parseArgs [dayStr, partStr] = (dayFromInteger (read dayStr), partFromInteger (read partStr))
parseArgs _ = error "Usage: aoc-hs <day> <part>"

input :: Day -> IO String
input Day1 = readFile "input/day01.txt"

main :: IO ()
main = do
  (day, part) <- parseArgs <$> getArgs
  inputData <- input day
  let result = Y2026.run day part inputData
  print result