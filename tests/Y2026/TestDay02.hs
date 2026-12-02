module Y2026.TestDay02 (tests) where

import Test.HUnit
import Y2026.TestRunner

day = dayFromInteger 2

testProgram1 = "obbvb"

testProgram2 = "roygbv"

testProgram3 = "vbgyor"

testProgram4 = "vvvvvv"

testProgram5 = "rybryb"

testProgram6 = "vrvbvg"

testProgram7 = "groovyyoyo"

testProgram8 = "roygbvroygbvroygbv"

tests =
  TestList
    [ testRunner day Part1 testProgram1 16,
      testRunner day Part1 testProgram2 11,
      testRunner day Part1 testProgram3 30,
      testRunner day Part1 testProgram4 35,
      testRunner day Part2 testProgram5 32,
      testRunner day Part2 testProgram6 33,
      testRunner day Part2 testProgram7 55,
      testRunner day Part2 testProgram8 103
    ]