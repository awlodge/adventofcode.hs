module Main (main) where

import Helpers.Runner (Day, Part, partFromInt, readInput, run)
import System.Environment (getArgs)
import Y2026 (baseDir, dayFromInt)

parseArgs :: [String] -> (Day, Part)
parseArgs [dayStr, partStr] = (Y2026.dayFromInt (read dayStr), partFromInt (read partStr))
parseArgs _ = error "Usage: aoc-hs <day> <part>"

inputDir :: FilePath
inputDir = Y2026.baseDir "input"

main :: IO ()
main = do
  (day, part) <- parseArgs <$> getArgs
  inputData <- readInput inputDir day
  putStrLn (run day part inputData)
