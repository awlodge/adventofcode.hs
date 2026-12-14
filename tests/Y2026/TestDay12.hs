module Y2026.TestDay12 where
import Y2026.Day12 (Rooms, RoomKey(RoomKey), RecursiveGrid, shortestCrossing, Room (recursiveMap), lookupRoom)
import Test.Tasty.HUnit (Assertion, (@?=), testCase)
import Test.Tasty (TestTree, testGroup)
import Helpers.Parse (parse)
import Data.Maybe (fromMaybe)

tests :: TestTree
tests =
    testGroup
        "Day 12"
        [testGroup
            "Shortest Crosing"
            [testCase "Room T" $ testShortestCrossing testRooms (recursiveMap roomT) 40]]

testShortestCrossing :: Rooms -> RecursiveGrid -> Integer -> Assertion
testShortestCrossing rooms g expected = shortestCrossing rooms g @?= expected

testRooms :: Rooms
testRooms = parse testInput

roomT :: Room
roomT = fromMaybe (error "No Room T in test input") $ lookupRoom (RoomKey 'T') testRooms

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