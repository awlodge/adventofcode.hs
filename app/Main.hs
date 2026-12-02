module Main (main) where

import Helpers.Runner (Part, partFromInt)
import System.Environment (getArgs)
import Y2026 (Day, dayFromInt, readInput, run)

parseArgs :: [String] -> (Day, Part)
parseArgs [dayStr, partStr] = (dayFromInt (read dayStr), partFromInt (read partStr))
parseArgs _ = error "Usage: aoc-hs <day> <part>"

inputDir :: FilePath
inputDir = "input"

main :: IO ()
main = do
  (day, part) <- parseArgs <$> getArgs
  inputData <- readInput inputDir day
  print (Y2026.run day part inputData)
