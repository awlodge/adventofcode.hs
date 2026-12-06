module Y2026.TestDay03 (tests) where

import Test.Tasty (TestTree)
import Y2026.TestRunner (DayTestCase (DayTestCase), Part (..), dayTestGroup)

tests :: TestTree
tests =
  dayTestGroup
    3
    [ DayTestCase Part1 testGrid1 (1 :: Integer),
      DayTestCase Part1 testGrid2 (1 :: Integer),
      DayTestCase Part1 testGrid3 (1 :: Integer),
      DayTestCase Part1 testGrid4 (1 :: Integer),
      DayTestCase Part1 testGrid5 (2 :: Integer),
      DayTestCase Part1 testGrid6 (2 :: Integer),
      DayTestCase Part1 testGrid7 (2 :: Integer),
      DayTestCase Part1 testGrid8 (2 :: Integer),
      DayTestCase Part1 testGrid9 (5 :: Integer),
      DayTestCase Part1 testGrid10 (30 :: Integer),
      DayTestCase Part2 testGrid1 (1 :: Integer),
      DayTestCase Part2 testGrid11 (1 :: Integer),
      DayTestCase Part2 testGrid12 (1 :: Integer),
      DayTestCase Part2 testGrid13 (1 :: Integer),
      DayTestCase Part2 testGrid14 (6 :: Integer),
      DayTestCase Part2 testGrid15 (6 :: Integer),
      DayTestCase Part2 testGrid16 (5 :: Integer),
      DayTestCase Part2 testGrid17 (196 :: Integer)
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

testGrid11 :: String
testGrid11 =
  """
  .#...
  ....#
  .....
  #....
  ...#.
  """

testGrid12 :: String
testGrid12 =
  """
  ..#..
  .....
  #...#
  .....
  ..#..
  """

testGrid13 :: String
testGrid13 =
  """
  ....#..
  .......
  #......
  .......
  ......#
  .......
  ..#....
  """

testGrid14 :: String
testGrid14 =
  """
  #..#..#
  .......
  .......
  #..#..#
  .......
  .......
  #..#..#
  """

testGrid15 :: String
testGrid15 =
  """
  ..#....
  ....#..
  .#....#
  ...#...
  #....#.
  ..#....
  ....#..
  """

testGrid16 :: String
testGrid16 =
  """
  #.###
  .##.#
  ##.##
  .#.#.
  .##.#
  """

testGrid17 :: String
testGrid17 =
  """
  #######
  #######
  #######
  #######
  #######
  #######
  #######
  """