module Y2026.TestDay02 (tests) where

import Y2026.TestRunner
  ( DayTestCase (DayTestCase),
    Part (Part1, Part2),
    TestTree,
    dayTestGroup,
  )

tests :: TestTree
tests =
  dayTestGroup
    2
    [ DayTestCase Part1 "obbvb" 16,
      DayTestCase Part1 "roygbv" 11,
      DayTestCase Part1 "vbgyor" 30,
      DayTestCase Part1 "vvvvvv" 35,
      DayTestCase Part2 "rybryb" 32,
      DayTestCase Part2 "vrvbvg" 33,
      DayTestCase Part2 "groovyyoyo" 55,
      DayTestCase Part2 "roygbvroygbvroygbv" 103
    ]
