module Y2026.TestDay01 (tests) where

import Y2026.TestRunner
  ( DayTestCase (DayTestCase),
    Part (Part1, Part2),
    TestTree,
    dayTestGroup,
  )

tests :: TestTree
tests =
  dayTestGroup
    1
    [ DayTestCase Part1 testInput (186276 :: Integer),
      DayTestCase Part2 testInput (193050 :: Integer)
    ]

testInput :: String
testInput =
  """
  57
  57
  55
  57
  76
  78
  57
  45
  43
  78
  43
  76
  43
  78
  57
  45
  57
  76
  43
  43
  76
  """
