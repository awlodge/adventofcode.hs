module Y2026.TestDay01 (tests) where

import Test.HUnit
import Y2026.Day01 (runPart1, runPart2)

tests = TestList [
    TestLabel "Day 1 Part 1" testPart1,
    TestLabel "Day 1 Part 2" testPart2]

input =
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
testPart1 = TestCase (assertEqual "runPart1" 186276 (runPart1 input))

testPart2 :: Test
testPart2 = TestCase (assertEqual "runPart1" 193050 (runPart2 input))