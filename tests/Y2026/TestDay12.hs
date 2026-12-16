module Y2026.TestDay12 (tests) where

import Helpers.Grid (primaryDirectionPairs)
import Helpers.Parse (parse)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Y2026.Day12
  ( RoomGraph,
    RoomKey (RoomKey),
    Rooms,
    recurseExpand,
    roomKeys,
    shortestCrossing,
    shortestPathBetweenMidpointsOfSides,
    shortestPathBetweenSides,
  )
import Y2026.TestRunner (Part (Part1), dayTestGroup, int)

tests :: TestTree
tests =
  testGroup
    "Day 12"
    [ dayTestGroup 12 [int Part1 testInput 19472200],
      testGroup
        "Shortest Crossing"
        [ testCase ("recurse (" ++ show n ++ ") Room T") (testShortestCrossing (recurseExpand n testRooms (RoomKey 'T')) expected)
        | (n, expected) <- zip [0 .. 8] [40, 222, 1168, 6006, 30520, 154062, 774688, 3886566, 19472200]
        ],
      testGroup
        "Compare Shortest Crossings"
        [testGroup ("recurse (" ++ show n ++ ")") [testGroup (show k) (compareShortestCrossings (recurseExpand n testRooms k)) | k <- roomKeys testRooms] | n <- [1 .. 8]]
    ]

testShortestCrossing :: RoomGraph -> Integer -> Assertion
testShortestCrossing graph expected = shortestCrossing graph @?= expected

compareShortestCrossings :: RoomGraph -> [TestTree]
compareShortestCrossings graph = [testCase (show s ++ " -> " ++ show e) (comp s e) | (s, e) <- primaryDirectionPairs]
  where
    comp startSide endSide = shortestPathBetweenSides startSide endSide graph @?= shortestPathBetweenMidpointsOfSides startSide endSide graph

testRooms :: Rooms
testRooms = parse testInput

testInput :: String
testInput =
    """
    Room \"T\":

    92tt9
    2929t
    TTt2T
    ttt29
    99t9t

    ##.##
    ##..#
    ..#..
    #...#
    ##.##


    Room \"t\":

    t9tt9
    9t2tt
    t9t9t
    tt22t
    9tt29

    ##.##
    ##..#
    ..#..
    #..##
    ##.##


    Room \"9\":

    92229
    ttt9t
    t2ttt
    t9t29
    9tt9t

    ##.##
    ###.#
    ..#..
    #.###
    ##.##


    Room \"2\":

    92299
    222t2
    222t2
    9t222
    29229

    ##.##
    #..##
    ..#..
    ##..#
    ##.##
    """
