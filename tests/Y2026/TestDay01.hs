module Y2026.TestDay01 (tests) where

import Test.HUnit
import Y2026.Day01 (runPart1, runPart2)

tests = TestList [
    TestLabel "Day 1 Part 1" testPart1,
    TestLabel "Day 1 Part 2" testPart2]

input = ""

testPart1 :: Test
testPart1 = TestCase (assertEqual "runPart1" 42 (runPart1 input))

testPart2 :: Test
testPart2 = TestCase (assertEqual "runPart1" 84 (runPart2 input))
