module Y2026.TestDay09 (tests) where
import Test.Tasty (testGroup)
import Test.Tasty.HUnit (testCase, Assertion, (@?=))
import Y2026.Day09 ( Motherboard(Motherboard), resolve )
import Helpers.Parse (parse)
import Y2026.TestRunner (dayTestGroup, int, Part (Part1), TestTree)

tests :: TestTree
tests = testGroup
    "Day 6"
    [ testCase "resolve motherboard" (testResolve (parse testInput) (parse expectedResolveOutput)),
      dayTestGroup 9 [
        int Part1 testInput 290521,
        int Part1 testInput2 50104,
        int Part1 testInput3 1853455
      ]
    ]

testResolve :: Motherboard -> Motherboard -> Assertion
testResolve (Motherboard input) (Motherboard expected) = resolve input @?= expected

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