{-# LANGUAGE TypeFamilies #-}

module Y2026.Day12
  ( runner,
    RoomGraph,
    RoomKey (RoomKey),
    Room (roomKey),
    Rooms,
    recurseExpand,
    recurseExpandFromLevels,
    roomMap,
    roomList,
    roomKeys,
    shortestCrossing,
    shortestPathBetweenMidpointsOfSides,
    shortestPathBetweenSides,
    levels,
  )
where

import Data.Char (isSpace)
import Data.Foldable (find)
import Data.Map (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Helpers.Graph (Graph, fromList)
import Helpers.Graph qualified as Graph
import Helpers.Grid (Cell (charMap, fromChar, toChar), Direction (East, North, South, West), Grid, Point (Point), edgePoints, maxPoint, move, opposite, primaryDirectionPairs, primaryDirections, shortestPath, walk, (<!>))
import Helpers.Parse (Parse (parser), sepBy, string)
import Helpers.Runner (DayRunner, Run (Answer2, rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @Rooms

instance Run Rooms where
  rPart1 rooms = shortestCrossing (recurseExpand 8 rooms (RoomKey 'T'))
  type Answer2 Rooms = String
  rPart2 _ = "🎉 Advent of Code 2026 complete! 🎉"

newtype RoomKey = RoomKey Char deriving (Show, Eq, Ord)

instance Cell RoomKey where
  toChar (RoomKey c) = c
  fromChar c
    | not (isSpace c) = Just (RoomKey c)
    | otherwise = Nothing

data Tile = Wall | Space deriving (Show, Eq)

instance Cell Tile where
  charMap = [('#', Wall), ('.', Space)]

canMoveTo :: Tile -> Bool
canMoveTo = (== Space)

type MundaneGrid = Grid Tile

door :: Direction -> MundaneGrid -> Point
door d g = fromMaybe (error ("No door on side " ++ show d)) (find (\p -> g <!> p == Space) (edgePoints d g))

shortestPathFrom :: Direction -> Direction -> MundaneGrid -> Maybe Integer
shortestPathFrom dStart dEnd g = shortestPath canMoveTo (== door dEnd g) (door dStart g) g

type RoomGraphEdge = ((Direction, Direction), Integer)

type RecursiveGrid = Grid RoomKey

data Room = Room {roomKey :: RoomKey, recursiveMap :: RecursiveGrid, mundaneMap :: MundaneGrid}
  deriving (Show, Eq)

instance Parse Room where
  parser = Room <$> parseKey <*> (string "\n\n" *> parser) <*> (string "\n\n" *> parser)
    where
      parseKey = RoomKey <$> (string "Room \"" *> parser <* string "\":")

newtype Rooms = Rooms (Map RoomKey Room) deriving (Show, Eq)

fromRoomList :: [Room] -> Rooms
fromRoomList rooms = Rooms (Map.fromList [(roomKey r, r) | r <- rooms])

instance Parse Rooms where
  parser = fromRoomList <$> (parser `sepBy` string "\n\n\n")

roomKeys :: Rooms -> [RoomKey]
roomKeys (Rooms rooms) = Map.keys rooms

roomMap :: (Room -> a) -> Rooms -> Map RoomKey a
roomMap f (Rooms rooms) = Map.map f rooms

roomList :: Rooms -> [Room]
roomList (Rooms rooms) = Map.elems rooms

type DoorNode = (Point, Direction)

sideDoors :: Point -> Direction -> [DoorNode]
sideDoors (Point maxRow maxCol) d = case d of
  North -> [(Point 0 c, North) | c <- [0 .. maxCol]]
  East -> [(Point r maxCol, East) | r <- [0 .. maxRow]]
  South -> [(Point maxRow c, South) | c <- [0 .. maxCol]]
  West -> [(Point r 0, West) | r <- [0 .. maxRow]]
  _ -> error "Only works for primary directions"

data RoomGraph = RoomGraph {roomBounds :: Point, roomGraph :: Graph DoorNode} deriving (Show, Eq)

type ConnTable = Map RoomKey [RoomGraphEdge]

roomGraphFrom :: ConnTable -> RecursiveGrid -> RoomGraph
roomGraphFrom connMap g = RoomGraph {roomBounds = mp, roomGraph = graph}
  where
    mp = maxPoint g
    graph = fromList $ concat [buildNodes p k | (p, k) <- walk g]
    buildNodes p key = [((p, d), edgesFrom d) | d <- primaryDirections]
      where
        conns = connMap Map.! key
        edgesFrom d = innerEdges d ++ outerEdges d
        innerEdges d = [((p, d2), w) | ((d1, d2), w) <- conns, d1 == d]
        outerEdges d = case move g d p of
          Just q -> [((q, opposite d), 1)]
          Nothing -> []

shortestCrossing :: RoomGraph -> Integer
shortestCrossing graph = fromMaybe (error "No crossing found!") $ shortestPathBetweenSides West East graph

shortestPathBetweenSides :: Direction -> Direction -> RoomGraph -> Maybe Integer
shortestPathBetweenSides startSide endSide graph = Graph.shortestPath onEndSide startNodes (roomGraph graph)
  where
    endSideSet = Set.fromList $ sideDoors (roomBounds graph) endSide
    onEndSide node = node `Set.member` endSideSet
    startNodes = sideDoors (roomBounds graph) startSide

-- Assumes sides are odd length so have a defined midpoint. If sides are even will take the point left of the midpoint.
shortestPathBetweenMidpointsOfSides :: Direction -> Direction -> RoomGraph -> Maybe Integer
shortestPathBetweenMidpointsOfSides startSide endSide graph = Graph.shortestPath (== midpoint endSide) [midpoint startSide] (roomGraph graph)
  where
    midpoint d =
      let ds = sideDoors (roomBounds graph) d
       in ds !! (length ds `div` 2)

levels :: Rooms -> [ConnTable]
levels rooms = iterate nextLevel base
  where
    base = roomMap (summarise shortestPathFrom . mundaneMap) rooms
    nextLevel conns = roomMap (summarise shortestPathBetweenMidpointsOfSides . roomGraphFrom conns . recursiveMap) rooms
    summarise pathMap g = mapMaybe connection primaryDirectionPairs
      where
        connection (d1, d2) = (,) (d1, d2) <$> pathMap d1 d2 g

recurseExpand :: Int -> Rooms -> RoomKey -> RoomGraph
recurseExpand n rooms@(Rooms rs) key = recurseExpandFromLevels n (levels rooms) (rs Map.! key)

recurseExpandFromLevels :: Int -> [ConnTable] -> Room -> RoomGraph
recurseExpandFromLevels n levelMap room = roomGraphFrom (levelMap !! n) (recursiveMap room)