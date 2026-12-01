module Main (main) where

import Helpers.Runner (Runner)
import System.Environment
import Y2026.Day01

data Day = Day1

dayFromInteger :: Integer -> Day
dayFromInteger 1 = Day1
dayFromInteger _ = error "Invalid day"

data Part = Part1 | Part2

partFromInteger :: Integer -> Part
partFromInteger 1 = Part1
partFromInteger 2 = Part2
partFromInteger _ = error "Invalid part"

parseArgs :: [String] -> (Day, Part)
parseArgs [dayStr, partStr] = (dayFromInteger (read dayStr), partFromInteger (read partStr))
parseArgs _ = error "Usage: aoc-hs <day> <part>"

run :: Day -> Part -> Runner
run Day1 Part1 = Y2026.Day01.runPart1
run Day1 Part2 = Y2026.Day01.runPart2

input :: Day -> IO String
input Day1 = readFile "input/day01.txt"

main :: IO ()
main = do
  (day, part) <- parseArgs <$> getArgs
  inputData <- input day
  let result = run day part inputData
  print result