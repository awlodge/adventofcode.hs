module Helpers.Runner (Runner, DayRunner(runPart1, runPart2, run), Part(..), partFromInteger) where

type Runner = String -> Integer

data Part = Part1 | Part2

partFromInteger :: Integer -> Part
partFromInteger 1 = Part1
partFromInteger 2 = Part2
partFromInteger _ = error "Invalid part"

class DayRunner w where
  runPart1 :: w -> Runner
  runPart2 :: w -> Runner
  run :: w -> Part -> Runner
  run w Part1 = runPart1 w
  run w Part2 = runPart2 w
