module Y2026.TestDay05 (tests) where

import Y2026.TestRunner (DayTestCase (DayTestCase), Part (Part1), TestTree, dayTestGroup)

tests :: TestTree
tests =
  dayTestGroup
    5
    [DayTestCase Part1 testInput 4268]

testInput :: String
testInput = "[9] [*9] [/2] [1->9] [oct] [bksp]"