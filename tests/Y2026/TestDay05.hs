module Y2026.TestDay05 (tests) where

import Y2026.TestRunner (Part (Part1, Part2), TestTree, dayTestGroup, int)

tests :: TestTree
tests =
  dayTestGroup
    5
    [ int Part1 testInput 4268,
      int Part2 testInput 35332647
    ]

testInput :: String
testInput = "[9] [*9] [/2] [1->9] [oct] [bksp]"