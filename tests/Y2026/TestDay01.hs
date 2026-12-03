module Y2026.TestDay01 (tests) where

import Y2026.TestRunner
  ( Part (Part1, Part2),
    TestTree,
    dayTestGroup,
    testRunner,
  )

tests :: TestTree
tests =
  dayTestGroup
    1
    [ testRunner 1 Part1 testInput 186276,
      testRunner 1 Part2 testInput 193050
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
