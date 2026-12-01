module Main (main) where

import Helpers.Runner
import System.Environment
import Y2026

parseArgs :: [String] -> (Day, Part)
parseArgs [dayStr, partStr] = (dayFromInteger (read dayStr), partFromInteger (read partStr))
parseArgs _ = error "Usage: aoc-hs <day> <part>"

inputDir :: FilePath
inputDir = "input"

main :: IO ()
main = do
  (day, part) <- parseArgs <$> getArgs
  inputData <- readInput inputDir day
  let result = Y2026.run day part inputData
  print result