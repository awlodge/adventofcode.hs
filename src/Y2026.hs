module Y2026(Day(..), dayFromInteger, Y2026.run, Y2026.input) where

import Helpers.Runner
import Y2026.Day01

data Day = Day1

dayFromInteger :: Integer -> Day
dayFromInteger 1 = Day1
dayFromInteger _ = error "Invalid day"

run :: Day -> Part -> Runner
run Day1 = Helpers.Runner.run Day1Runner

inputFilePath :: FilePath -> Day -> FilePath
inputFilePath baseDir day =
    let fileName = case day of Day1 -> "day01.txt"
  in baseDir ++ "/2026/" ++ fileName

input :: FilePath -> Day -> IO String
input baseDir day = readFile $ inputFilePath baseDir day
