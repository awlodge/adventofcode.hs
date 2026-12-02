module Y2026.TestDay02 (tests) where

import Y2026.TestRunner

day :: Day
day = dayFromInt 2

tests :: TestTree
tests =
  dayTestGroup
    day
    [ testRunner day Part1 "obbvb" 16,
      testRunner day Part1 "roygbv" 11,
      testRunner day Part1 "vbgyor" 30,
      testRunner day Part1 "vvvvvv" 35,
      testRunner day Part2 "rybryb" 32,
      testRunner day Part2 "vrvbvg" 33,
      testRunner day Part2 "groovyyoyo" 55,
      testRunner day Part2 "roygbvroygbvroygbv" 103
    ]
