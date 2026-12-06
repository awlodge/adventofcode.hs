module Y2026.TestDay02 (tests) where

import Y2026.TestRunner
  ( Part (Part1, Part2),
    TestTree,
    dayTestGroup,
    int,
  )

tests :: TestTree
tests =
  dayTestGroup
    2
    [ int Part1 "obbvb" 16,
      int Part1 "roygbv" 11,
      int Part1 "vbgyor" 30,
      int Part1 "vvvvvv" 35,
      int Part2 "rybryb" 32,
      int Part2 "vrvbvg" 33,
      int Part2 "groovyyoyo" 55,
      int Part2 "roygbvroygbvroygbv" 103
    ]
