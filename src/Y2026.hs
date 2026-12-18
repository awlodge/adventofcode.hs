module Y2026 (dayFromInt, allDays, baseDir) where

import Helpers.Runner (Day (Day), DayRunner, mkDays)
import qualified Y2026.Day01
import qualified Y2026.Day02
import qualified Y2026.Day03
import qualified Y2026.Day04
import qualified Y2026.Day05
import qualified Y2026.Day06
import qualified Y2026.Day07
import qualified Y2026.Day08
import qualified Y2026.Day09
import qualified Y2026.Day10
import qualified Y2026.Day11
import qualified Y2026.Day12

dayMap :: [(Int, DayRunner)]
dayMap =
  [ (1, Y2026.Day01.runner),
    (2, Y2026.Day02.runner),
    (3, Y2026.Day03.runner),
    (4, Y2026.Day04.runner),
    (5, Y2026.Day05.runner),
    (6, Y2026.Day06.runner),
    (7, Y2026.Day07.runner),
    (8, Y2026.Day08.runner),
    (9, Y2026.Day09.runner),
    (10, Y2026.Day10.runner),
    (11, Y2026.Day11.runner),
    (12, Y2026.Day12.runner)
  ]

dayFromInt :: Int -> Day
dayFromInt = mkDays dayMap

allDays :: [Day]
allDays = [Day n r | (n, r) <- dayMap]

baseDir :: FilePath -> FilePath
baseDir d = d ++ "/2026/"