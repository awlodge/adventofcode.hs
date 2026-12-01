module Helpers.Runner (Runner, DayRunner(..), baseDayRunner, run, Part(..), partFromInteger) where

type Runner = String -> Integer

data Part = Part1 | Part2 deriving (Eq, Show, Enum)

partFromInteger :: Integer -> Part
partFromInteger 1 = Part1
partFromInteger 2 = Part2
partFromInteger x = error ("Invalid part: " ++ show x)

data DayRunner = DayRunner
  { inputFileName :: String
  , part1      :: Runner
  , part2      :: Runner
  }

baseDayRunner :: DayRunner
baseDayRunner = DayRunner
  { inputFileName = error "Input file name not specified"
  , part1         = error "Part 1 not implemented"
  , part2         = error "Part 2 not implemented"
  }

run :: DayRunner -> Part -> Runner
run dr Part1 = part1 dr
run dr Part2 = part2 dr
