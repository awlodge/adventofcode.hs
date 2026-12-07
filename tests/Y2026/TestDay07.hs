module Y2026.TestDay07 (tests) where

import Helpers.Grid (Point (Point))
import Y2026.TestRunner (DayTestCase (DayTestCase), Part (Part1), TestTree, dayTestGroup)

tests :: TestTree
tests =
  dayTestGroup
    7
    [DayTestCase Part1 testInput (Point 10185 13797)]

testInput :: String
testInput =
  """
  A is at 10606,13707
  B is +17,-161 from A
  C is -91,+60 from D
  E is at 10379,13888
  G is +0,-0 from H
  SHOVEL is between F and C
  F is at 9960,13817
  D is between E and B
  """