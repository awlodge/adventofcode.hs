module Main (main) where

import Helpers.Runner (Runner)
import System.Environment
import Y2026.Day01

data Day = Day1

dayFromInteger :: Integer -> Day
dayFromInteger 1 = Day1
dayFromInteger _ = error "Invalid day"

data Part = One | Two

partFromInteger :: Integer -> Part
partFromInteger 1 = One
partFromInteger 2 = Two
partFromInteger _ = error "Invalid part"

parseArgs :: [String] -> (Day, Part)
parseArgs [dayStr, partStr] = (dayFromInteger (read dayStr), partFromInteger (read partStr))
parseArgs _ = error "Usage: aoc-hs <day> <part>"

run :: Day -> Part -> Runner
run Day1 One = Y2026.Day01.runPart1
run Day1 Two = Y2026.Day01.runPart2

input :: Day -> IO String
input Day1 = readFile "input/day01.txt"

main :: IO ()
main = do
  (day, part) <- parseArgs <$> getArgs
  inputData <- input day
  let result = run day part inputData
  print result