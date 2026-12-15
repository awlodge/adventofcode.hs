module Y2026.TestDay10 (tests) where

import Helpers.Parse (parse)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Y2026.Day10 (CrystalGrid, CrystalMaps (CrystalMaps), shortestPathsToShelterMovingAllRobots, sumShortestPathsToShelter)
import Y2026.TestRunner (Part (Part1, Part2), abbreviate, dayTestGroup, int)

tests :: TestTree
tests =
  testGroup
    "Day 10"
    [ shortestPathTests,
      moveAllRobotsTests,
      dayTestGroup
        10
        [ int Part1 testInput 48384,
          int Part2 testInput 11424
        ]
    ]

shortestPathTests :: TestTree
shortestPathTests =
  testGroup
    "Sum shortest paths"
    ( zipWith
        (\g e -> testCase (abbreviate 25 (show g)) (testSumShortestPaths g e))
        testMaps
        [28, 36, 48]
    )

moveAllRobotsTests :: TestTree
moveAllRobotsTests =
  testGroup
    "Shortest path moving all robots"
    ( zipWith
        (\g e -> testCase (abbreviate 25 (show g)) (testMoveAllRobots g e))
        testMaps
        [21, 16, 34]
    )

testSumShortestPaths :: CrystalGrid -> Integer -> Assertion
testSumShortestPaths grid expected = sumShortestPathsToShelter grid @?= expected

testMoveAllRobots :: CrystalGrid -> Integer -> Assertion
testMoveAllRobots grid expected = shortestPathsToShelterMovingAllRobots grid @?= expected

testMaps :: [CrystalGrid]
CrystalMaps testMaps = parse testInput

testInput :: String
testInput =
  """
  ###################
  #@#...#@....#@....#
  #.#.#.#.###.#.#####
  #...#.#.#.#.#.#...#
  #.#####.#.#.#.#.#.#
  #....S#...#S#...#S#
  ###################

  #########################
  #@..#.#@....#@..#.#@....#
  #.###.#.#####.#.#.#####.#
  #.....#.#...#.#.#.#.#...#
  #####.#.#.###.###.#.#.###
  #....S#....S#....S#....S#
  #########################

  #########################
  #@..#...#@....#.#@......#
  #.#.#.#.#.#####.#.#.#####
  #.#...#.#.#.....#.#.....#
  #.#######.#.###.#.#####.#
  #...#...#.#...#.#.#...#.#
  #.#.#.###.###.#.#.###.#.#
  #.#....S#.....#S#...#..S#
  #########################
  """