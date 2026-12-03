module Y2026.TestDay02 (tests) where

import Y2026.TestRunner
  ( Part (Part1, Part2),
    TestTree,
    dayTestGroup,
    testRunner,
  )

tests :: TestTree
tests =
  dayTestGroup
    2
    [ testRunner 2 Part1 "obbvb" 16,
      testRunner 2 Part1 "roygbv" 11,
      testRunner 2 Part1 "vbgyor" 30,
      testRunner 2 Part1 "vvvvvv" 35,
      testRunner 2 Part2 "rybryb" 32,
      testRunner 2 Part2 "vrvbvg" 33,
      testRunner 2 Part2 "groovyyoyo" 55,
      testRunner 2 Part2 "roygbvroygbvroygbv" 103
    ]
