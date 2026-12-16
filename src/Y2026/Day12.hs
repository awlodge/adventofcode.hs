module Y2026.Day12
  ( runner,
    RoomGraph,
    RoomKey (RoomKey),
    Rooms,
    recurseExpand,
    roomKeys,
    shortestCrossing,
    shortestPathBetweenMidpointsOfSides,
    shortestPathBetweenSides,
  )
where

import Data.Array (Ix (range))
import Data.Char (isSpace)
import Data.Foldable (find)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Helpers.Graph (Graph, fromList, maxNode)
import qualified Helpers.Graph as Graph
import Helpers.Grid (Cell (charMap, fromChar, toChar), Direction (East, North, South, West), Grid, Point (Point), maxPoint, move, opposite, primaryDirectionPairs, primaryDirections, shortestPath, walk, (<!>))
import Helpers.Parse (Parse (parser), sepBy, string)
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)

runner :: DayRunner
runner = mkRunner @Rooms

instance Run Rooms where
  rPart1 rooms = shortestCrossing (recurseExpand 8 rooms (RoomKey 'T'))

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
door d g = fromMaybe (error ("No door on side " ++ show d)) (find (\p -> g <!> p == Space) edges)
  where
    edges = case d of
      North -> range (Point 0 0, Point 0 maxCol)
      East -> range (Point 0 maxCol, Point maxRow maxCol)
      South -> range (Point maxRow 0, Point maxRow maxCol)
      West -> range (Point 0 0, Point maxRow 0)
      _ -> []
    Point maxRow maxCol = maxPoint g

shortestPathFrom :: Direction -> Direction -> MundaneGrid -> Maybe Integer
shortestPathFrom dStart dEnd g = shortestPath g canMoveTo (== door dEnd g) (door dStart g)

type RoomGraphEdge = ((Direction, Direction), Integer)

connections :: MundaneGrid -> [RoomGraphEdge]
connections g = mapMaybe connection primaryDirectionPairs
  where
    connection (d1, d2) = (,) (d1, d2) <$> shortestPathFrom d1 d2 g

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

type DoorNode = (Point, Direction)

type RoomGraph = Graph DoorNode

makeMundaneRoomGraph :: Rooms -> RecursiveGrid -> RoomGraph
makeMundaneRoomGraph rooms g = makeRoomGraph rooms g (connections . mundaneMap)

makeRoomGraph :: Rooms -> RecursiveGrid -> (Room -> [RoomGraphEdge]) -> RoomGraph
makeRoomGraph rooms g f = fromList $ concat [buildNodes p k | (p, k) <- walk g]
  where
    connMap = roomMap f rooms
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
shortestPathBetweenSides startSide endSide graph = Graph.shortestPath (onEndSide endSide) startNodes graph
  where
    (Point maxRow maxCol, _) = maxNode graph
    onEndSide North (Point 0 _, North) = True
    onEndSide North _ = False
    onEndSide East (Point _ c, East) = c == maxCol
    onEndSide East _ = False
    onEndSide South (Point c _, South) = c == maxRow
    onEndSide South _ = False
    onEndSide West (Point _ 0, West) = True
    onEndSide West _ = False
    onEndSide _ _ = error "Only works for primary directions"
    startNodes = case startSide of
      North -> [(Point 0 c, North) | c <- [0 .. maxCol]]
      East -> [(Point r maxCol, East) | r <- [0 .. maxRow]]
      South -> [(Point maxRow c, South) | c <- [0 .. maxCol]]
      West -> [(Point r 0, West) | r <- [0 .. maxRow]]
      _ -> error "Only works for primary directions"

-- Assumes sides are odd length so have a defined midpoint. If sides are even will take the point left of the midpoint.
shortestPathBetweenMidpointsOfSides :: Direction -> Direction -> RoomGraph -> Maybe Integer
shortestPathBetweenMidpointsOfSides startSide endSide graph = Graph.shortestPath (== midpoint endSide) [midpoint startSide] graph
  where
    (Point maxRow maxCol, _) = maxNode graph
    midpoint North = (Point 0 (maxCol `div` 2), North)
    midpoint East = (Point (maxRow `div` 2) maxCol, East)
    midpoint South = (Point maxRow (maxCol `div` 2), South)
    midpoint West = (Point (maxRow `div` 2) 0, West)
    midpoint _ = error "Only works for primary directions"

recurseExpand :: Integer -> Rooms -> RoomKey -> RoomGraph
recurseExpand n rooms key = recurseInner n Map.! key
  where
    recurseInner n'
      | n' < 0 = error "Cannot expand negative times"
      | n' == 0 = roomMap (makeMundaneRoomGraph rooms . recursiveMap) rooms
      | otherwise = roomMap (\room -> makeRoomGraph rooms (recursiveMap room) graphConnections) rooms
      where
        graphMap = recurseInner (n' - 1)
        connMap = Map.map (\gr -> mapMaybe (connection gr) primaryDirectionPairs) graphMap
        graphConnections room = connMap Map.! roomKey room
        connection graph (d1, d2) = (,) (d1, d2) <$> shortestPathBetweenMidpointsOfSides d1 d2 graph