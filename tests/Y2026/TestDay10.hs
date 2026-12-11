module Y2026.TestDay10 where

import Helpers.Parse (parse)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Y2026.Day10 (CrystalMap (CrystalMap), CrystalMaps (CrystalMaps), sumShortestPathsToShelter)
import Y2026.TestRunner (Part (Part1), abbreviate, dayTestGroup, int)

tests :: TestTree
tests =
  testGroup
    "Day 10"
    [ shortestPathTests,
      dayTestGroup 10 [int Part1 testInput 48384]
    ]

shortestPathTests :: TestTree
shortestPathTests = testGroup "shortestPaths" (zipWith (\g e -> testCase (abbreviate 25 (show g)) (testSumShortestPaths g e)) testMaps [28, 36, 48])

testSumShortestPaths :: CrystalMap -> Integer -> Assertion
testSumShortestPaths (CrystalMap grid) expected = sumShortestPathsToShelter grid @?= expected

testMaps :: [CrystalMap]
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