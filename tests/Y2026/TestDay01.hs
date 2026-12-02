module Y2026.TestDay01 (tests) where

import Y2026.TestRunner

day = dayFromInteger 1

tests :: TestTree
tests =
  dayTestGroup
    day
    [ testRunner day Part1 testInput 186276,
      testRunner day Part2 testInput 193050
    ]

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
