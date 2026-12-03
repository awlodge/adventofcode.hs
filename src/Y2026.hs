module Y2026 (dayFromInt, baseDir) where

import Helpers.Runner (Day, mkDays)
import Y2026.Day01 (runner)
import Y2026.Day02 (runner)

dayFromInt :: Int -> Day
dayFromInt =
  mkDays
    [ (1, Y2026.Day01.runner),
      (2, Y2026.Day02.runner)
    ]

baseDir :: FilePath -> FilePath
baseDir d = d ++ "/2026/"