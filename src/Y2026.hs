module Y2026 (Day (..), dayFromInteger, Y2026.run, readInput) where

import Helpers.Runner
import Y2026.Day01
import Y2026.Day02

data Day = Day1 | Day2 deriving (Eq, Show, Enum)

dayFromInteger :: Integer -> Day
dayFromInteger 1 = Day1
dayFromInteger 2 = Day2
dayFromInteger x = error ("No solution for day: " ++ show x)

runner :: Day -> DayRunner
runner Day1 = Y2026.Day01.runner
runner Day2 = Y2026.Day02.runner

run :: Day -> Part -> Runner
run = Helpers.Runner.run . Y2026.runner

inputFilePath :: FilePath -> Day -> FilePath
inputFilePath baseDir day = baseDir ++ "/2026/" ++ inputFileName (Y2026.runner day)

readInput :: FilePath -> Day -> IO String
readInput baseDir day = readFile $ inputFilePath baseDir day
