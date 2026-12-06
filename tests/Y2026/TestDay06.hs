module Y2026.TestDay06 (tests, testInput) where

import Y2026.TestRunner (Part (Part1), TestTree, dayTestGroup, int)

tests :: TestTree
tests =
  dayTestGroup
    6
    [int Part1 testInput 6]

testInput :: String
testInput =
  """
  7-8
  6-9,8
  1-4,6
  5-7,6,2
  9-2,4
  3-1
  8-3
  """