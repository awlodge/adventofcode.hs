module Y2026.TestDay06 (tests) where

import Helpers.Grid (Point (Point))
import Helpers.Parse (parse)
import Test.Tasty (testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Y2026.Day06 (LightGrid (LightGrid), findPoint)
import Y2026.TestRunner (Part (Part1), TestTree, dayTestGroup, int)

tests :: TestTree
tests =
  testGroup
    "Day 6"
    [ dayTestGroup 6 [int Part1 testInput 6],
      testCase "Part 2" (let LightGrid g = parse testInput in findPoint g testWaypoints 7 @?= Point 12 22)
    ]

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

testWaypoints :: ((Integer, Point), (Integer, Point), (Integer, Point))
testWaypoints = ((1, Point 11 20), (2, Point 10 22), (3, Point 12 20))