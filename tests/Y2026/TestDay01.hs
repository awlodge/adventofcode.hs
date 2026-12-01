module Y2026.TestDay01 (tests) where

import Test.HUnit
import Y2026
import qualified Helpers.Runner

tests = TestList [
    TestLabel "Day 1 Part 1" testPart1,
    TestLabel "Day 1 Part 2" testPart2]

testInput =
    """
    57
    57
    55
    57
    76
    78
    57
    45
    43
    78
    43
    76
    43
    78
    57
    45
    57
    76
    43
    43
    76
    """

testPart1 :: Test
testPart1 = TestCase (assertEqual "runPart1" 186276 (Y2026.run Y2026.Day1 Helpers.Runner.Part1 testInput))

testPart2 :: Test
testPart2 = TestCase (assertEqual "runPart2" 193050 (Y2026.run Y2026.Day1 Helpers.Runner.Part2 testInput))