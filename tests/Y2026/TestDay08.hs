module Y2026.TestDay08 (tests) where

import Y2026.TestRunner (DayTestCase (DayTestCase), Part (Part1, Part2), TestTree, dayTestGroup)

tests :: TestTree
tests =
  dayTestGroup
    8
    [ DayTestCase Part1 testInput "dceacbed",
      DayTestCase Part2 testInput "edebcaac"
    ]

testInput :: String
testInput =
  """
  Seed: abcde
  Password start: 60
  Password length: 8
  """