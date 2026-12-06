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
    [ DayTestCase Part1 "obbvb" (16 :: Integer),
      DayTestCase Part1 "roygbv" (11 :: Integer),
      DayTestCase Part1 "vbgyor" (30 :: Integer),
      DayTestCase Part1 "vvvvvv" (35 :: Integer),
      DayTestCase Part2 "rybryb" (32 :: Integer),
      DayTestCase Part2 "vrvbvg" (33 :: Integer),
      DayTestCase Part2 "groovyyoyo" (55 :: Integer),
      DayTestCase Part2 "roygbvroygbvroygbv" (103 :: Integer)
    ]
