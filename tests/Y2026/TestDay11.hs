module Y2026.TestDay11 (tests) where

import Data.List (sort)
import Helpers.Parse (parse)
import Test.Tasty (testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Y2026.Day11 (findInputs)
import Y2026.TestRunner (Part (Part1, Part2), TestTree, dayTestGroup, int)

tests :: TestTree
tests =
  testGroup
    "Day 11"
    [ testCase "find inputs" $ sort (findInputs (parse testInput) 2026) @?= expectedInputs,
      dayTestGroup
        11
        [int Part1 testInput 3545, int Part2 testInput 40]
    ]

testInput :: String
testInput =
  """
  acc = acc + 48 if acc < 460
  acc = 1538 - acc
  acc = 2109 - acc if acc > 1055
  acc = acc + 513
  acc = acc + -8 if acc > 1554
  acc = 3937 - acc
  acc = 4773 - acc if acc > 2385
  acc = acc + 1 if acc > 2380
  acc = 4765 - acc if acc < 2382
  acc = acc + -1 if acc < 2384
  acc = 4769 - acc if acc < 2385
  acc = acc + -359
  """

expectedInputs :: [Integer]
expectedInputs =
  [ 412,
    415,
    416,
    421,
    422,
    423,
    424,
    429,
    430,
    433,
    438,
    441,
    442,
    447,
    448,
    449,
    450,
    455,
    456,
    459,
    460,
    463,
    464,
    469,
    470,
    471,
    472,
    477,
    478,
    481,
    486,
    489,
    490,
    495,
    496,
    497,
    498,
    503,
    504,
    507
  ]