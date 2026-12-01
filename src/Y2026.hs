module Y2026(Day(..), dayFromInteger, Y2026.run) where

import Helpers.Runner
import Y2026.Day01

data Day = Day1

dayFromInteger :: Integer -> Day
dayFromInteger 1 = Day1
dayFromInteger _ = error "Invalid day"

run :: Day -> Part -> Runner
run Day1 = Helpers.Runner.run Y2026.Day01.Day1Runner
