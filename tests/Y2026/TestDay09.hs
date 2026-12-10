module Y2026.TestDay09 (tests) where

import Helpers.Parse (parse)
import Test.Tasty (testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Y2026.Day09 (Motherboard (Motherboard), fullyResolve, resolve)
import Y2026.TestRunner (Part (Part1, Part2), TestTree, dayTestGroup, int)

tests :: TestTree
tests =
  testGroup
    "Day 9"
    [ testCase "resolve motherboard" (testResolve (parse testInput) (parse expectedResolveOutput)),
      testCase "fully resolve motherboard" (testFullyResolve (parse testInput) (parse expectedFullyResolved)),
      testCase "fully resolve motherboard 3" (testFullyResolve (parse testInput3) (parse expectedFullyResolved3)),
      dayTestGroup
        9
        [ int Part1 testInput 290521,
          int Part1 testInput2 50104,
          int Part1 testInput3 1853455,
          int Part2 testInput 662985,
          int Part2 testInput2 50104,
          int Part2 testInput3 2663193
        ]
    ]

testResolve :: Motherboard -> Motherboard -> Assertion
testResolve (Motherboard input) (Motherboard expected) = resolve input @?= expected

testFullyResolve :: Motherboard -> Motherboard -> Assertion
testFullyResolve (Motherboard input) (Motherboard expected) = fullyResolve input @?= expected

testInput :: String
testInput =
  """
  ...#..
  ......
  F...F.
  L..7..
  ......
  ...#..
  """

expectedResolveOutput :: String
expectedResolveOutput =
  """
  F-7#F7
  L.....
  F..JF.
  L..7..
  F.....
  L-J#LJ
  """

expectedFullyResolved :: String
expectedFullyResolved =
  """
  F-7#F7
  L7|FJ|
  FJLJFJ
  L7F7L7
  FJ|L7|
  L-J#LJ
  """

testInput2 :: String
testInput2 =
  """
  F-7
  |#|
  L-J
  """

testInput3 :: String
testInput3 =
  """
  ..........
  .|.F..|...
  ..|....-..
  ...L.F-..J
  L...#...-.
  .....-...|
  ..7#L..|..
  |.........
  ..||..-.-.
  ..........
  """

expectedFullyResolved3 :: String
expectedFullyResolved3 =
  """
  F7F-7F7F-7
  |||FJ||L7|
  ||||FJL-J|
  |LJLJF---J
  L--7#L---7
  F--JF-7F7|
  |F7#L7||||
  |||F7|LJLJ
  |||||L---7
  LJLJL----J
  """