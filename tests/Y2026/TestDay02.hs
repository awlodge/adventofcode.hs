module Y2026.TestDay02 (tests) where

import Y2026.TestRunner
  ( DayTestRunner (DayTestRunner),
    Part (Part1, Part2),
    TestTree,
    dayTestGroup,
  )

tests :: TestTree
tests =
  dayTestGroup
    2
    [ DayTestRunner Part1 "obbvb" 16,
      DayTestRunner Part1 "roygbv" 11,
      DayTestRunner Part1 "vbgyor" 30,
      DayTestRunner Part1 "vvvvvv" 35,
      DayTestRunner Part2 "rybryb" 32,
      DayTestRunner Part2 "vrvbvg" 33,
      DayTestRunner Part2 "groovyyoyo" 55,
      DayTestRunner Part2 "roygbvroygbvroygbv" 103
    ]
