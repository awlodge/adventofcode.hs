module Y2026 (Day, dayFromInteger, Y2026.run, readInput) where

import Helpers.Runner
import Text.Printf
import Y2026.Day01
import Y2026.Day02

newtype Day = Day Int deriving (Eq, Show)

dayFromInteger :: Integer -> Day
dayFromInteger 1 = Day 1
dayFromInteger 2 = Day 2
dayFromInteger x = error ("No solution for day: " ++ show x)

runner :: Day -> DayRunner
runner (Day 1) = Y2026.Day01.runner
runner (Day 2) = Y2026.Day02.runner
runner day = error ("No runner for: " ++ show day)

inputFileName :: Day -> FilePath
inputFileName (Day x) = printf "day%02d.txt" x

run :: Day -> Part -> Runner
run = Helpers.Runner.run . Y2026.runner

inputFilePath :: FilePath -> Day -> FilePath
inputFilePath baseDir day = baseDir ++ "/2026/" ++ inputFileName day

readInput :: FilePath -> Day -> IO String
readInput baseDir day = readFile $ inputFilePath baseDir day
