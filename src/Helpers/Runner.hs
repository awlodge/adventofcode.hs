module Helpers.Runner (Runner, DayRunner(..), run, Part(..), partFromInteger) where

type Runner = String -> Integer

data Part = Part1 | Part2 deriving (Eq, Show, Enum)

partFromInteger :: Integer -> Part
partFromInteger 1 = Part1
partFromInteger 2 = Part2
partFromInteger _ = error "Invalid part"

data DayRunner = DayRunner
  { inputFileName :: String
  , part1      :: Runner
  , part2      :: Runner
  }

run :: DayRunner -> Part -> Runner
run dr Part1 = part1 dr
run dr Part2 = part2 dr
