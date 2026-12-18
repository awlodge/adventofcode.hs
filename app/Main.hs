module Main (main) where

import Helpers.Runner (Day, Part (Part1, Part2), partFromInt, readInput, run)
import System.Environment (getArgs)
import Y2026 (allDays, baseDir, dayFromInt)

data Args = RunAll | RunPart Day Part

parseArgs :: [String] -> Args
parseArgs ["all"] = RunAll
parseArgs [dayStr, partStr] = RunPart (Y2026.dayFromInt (read dayStr)) (partFromInt (read partStr))
parseArgs _ = error "Usage: aoc-hs (all|<day> <part>)"

inputDir :: FilePath
inputDir = Y2026.baseDir "input"

runOne :: Day -> Part -> IO ()
runOne day part = do
  inputData <- readInput inputDir day
  putStrLn (run day part inputData)

runAll :: IO ()
runAll = mapM_ runDayPart [(d, p) | d <- Y2026.allDays, p <- [Part1, Part2]]
  where
    runDayPart (d, p) = do
      inputData <- readInput inputDir d
      putStrLn (show d ++ " " ++ show p ++ " " ++ run d p inputData)

main :: IO ()
main =
  do
    args <- parseArgs <$> getArgs
    runArgs args
  where
    runArgs (RunPart day part) = runOne day part
    runArgs RunAll = runAll