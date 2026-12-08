module Y2026.TestDay07 (tests) where

import Helpers.Grid (Point (Point))
import Y2026.TestRunner (DayTestCase (DayTestCase), Part (Part1, Part2), TestTree, dayTestGroup)

tests :: TestTree
tests =
  dayTestGroup
    7
    [ DayTestCase Part1 testInput (Point 10185 13797),
      DayTestCase Part2 smallX (Point 8 9),
      DayTestCase Part2 equalMidpoints (Point 5 2)
    ]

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

smallX :: String
smallX =
  """
  W is at 10,10
  Y is +4,+2 from X
  W is between Y and X
  """

equalMidpoints :: String
equalMidpoints =
  """
  P is at 0,0
  Q is at 10,4
  R is at 3,3
  A is between M and N
  B is between N and M
  B is between P and Q
  Y is +1,+1 from X
  Y is +1,+1 from A
  """