module Y2026.TestDay03 (tests, testGrid1) where

import Test.Tasty (TestTree)
import Y2026.TestRunner (DayTestCase (DayTestCase), Part (..), dayTestGroup)

tests :: TestTree
tests =
  dayTestGroup
    3
    [ DayTestCase Part1 testGrid1 1,
      DayTestCase Part1 testGrid2 1,
      DayTestCase Part1 testGrid3 1,
      DayTestCase Part1 testGrid4 1,
      DayTestCase Part1 testGrid5 2,
      DayTestCase Part1 testGrid6 2,
      DayTestCase Part1 testGrid7 2,
      DayTestCase Part1 testGrid8 2,
      DayTestCase Part1 testGrid9 5,
      DayTestCase Part1 testGrid10 30
    ]

testGrid1 :: String
testGrid1 =
  """
  #...#
  .....
  .....
  .....
  #...#
  """

testGrid2 :: String
testGrid2 =
  """
  .#..#
  .....
  .....
  .#..#
  .....
  """

testGrid3 :: String
testGrid3 =
  """
  .....
  .....
  .##..
  .##..
  .....
  """

testGrid4 :: String
testGrid4 =
  """
  #.###
  .##.#
  ##.##
  .#.#.
  .##.#
  """

testGrid5 :: String
testGrid5 =
  """
  #..#
  .##.
  .##.
  #..#
  """

testGrid6 :: String
testGrid6 =
  """
  #...#
  .....
  ..#.#
  .....
  #.#.#
  """

testGrid7 :: String
testGrid7 =
  """
  #...#..
  .......
  ..#...#
  .......
  #...#..
  .......
  ..#...#
  """

testGrid8 :: String
testGrid8 =
  """
  .##..
  .##.#
  .....
  #.##.
  ..##.
  """

testGrid9 :: String
testGrid9 =
  """
  #.#.#
  .....
  #.#.#
  .....
  #.#.#
  """

testGrid10 :: String
testGrid10 =
  """
  #####
  #####
  #####
  #####
  #####
  """