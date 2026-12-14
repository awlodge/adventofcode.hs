module Y2026.Day12 where

import Data.Array (Ix (range))
import Data.Char (isSpace)
import Data.Foldable (find)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Helpers.Graph (Graph, fromList)
import qualified Helpers.Graph as Graph
import Helpers.Grid (Cell (charMap, fromChar, toChar), Direction (East, North, South, West), Grid, Point (Point), expandGrid, maxPoint, move, opposite, primaryDirections, shortestPath, walk, (<!>))
import Helpers.Parse (Parse (parser), sepBy, string)
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)

runner :: DayRunner
runner = mkRunner @Rooms

instance Run Rooms where
  rPart1 rooms = shortestCrossing rooms (recurseExpand rooms (recursiveMap (roomT rooms)))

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

connections :: MundaneGrid -> [((Direction, Direction), Integer)]
connections g = mapMaybe connection [(North, East), (North, South), (North, West), (East, South), (East, West), (South, West)]
  where
    connection (d1, d2) = case shortestPathFrom d1 d2 g of
      Just x -> Just ((d1, d2), x)
      Nothing -> Nothing

type RecursiveGrid = Grid RoomKey

data Room = Room {roomKey :: RoomKey, recursiveMap :: RecursiveGrid, mundaneMap :: MundaneGrid}
  deriving (Show, Eq)

instance Parse Room where
  parser = Room <$> parseKey <*> (string "\n\n" *> parser) <*> (string "\n\n" *> parser)
    where
      parseKey = RoomKey <$> (string "Room \"" *> parser <* string "\":")

buildNodes :: RecursiveGrid -> Point -> Room -> [(DoorNode, [(DoorNode, Integer)])]
buildNodes g p room = [((p, d), edgesFrom d) | d <- primaryDirections]
  where
    conns = connections (mundaneMap room)
    edgesFrom d = innerEdges d ++ outerEdges d
    innerEdges d = [((p, if d1 == d then d2 else d1), w) | ((d1, d2), w) <- conns, d1 == d || d2 == d]
    outerEdges d = case move g d p of
      Just q -> [((q, opposite d), 1)]
      Nothing -> []

newtype Rooms = Rooms (Map RoomKey Room) deriving (Show, Eq)

fromRoomList :: [Room] -> Rooms
fromRoomList rooms = Rooms (Map.fromList [(roomKey r, r) | r <- rooms])

instance Parse Rooms where
  parser = fromRoomList <$> (parser `sepBy` string "\n\n\n")

lookupRoom :: RoomKey -> Rooms -> Room
lookupRoom k (Rooms rooms) = rooms Map.! k

roomT :: Rooms -> Room
roomT = lookupRoom (RoomKey 'T')

type DoorNode = (Point, Direction)

type RoomGraph = Graph DoorNode

makeRoomGraph :: Rooms -> RecursiveGrid -> RoomGraph
makeRoomGraph (Rooms rooms) g = fromList $ concat [buildNodes g p (rooms Map.! k) | (p, k) <- walk g]

shortestCrossing :: Rooms -> RecursiveGrid -> Integer
shortestCrossing rooms g =
  let graph = makeRoomGraph rooms g
   in fromMaybe (error "No crossing found!") $ Graph.shortestPath onRightSide leftNodes graph
  where
    onRightSide (Point _ c, East) = c == maxCol
    onRightSide _ = False
    Point maxRow maxCol = maxPoint g
    leftNodes = [(Point r 0, West) | r <- [0 .. maxRow]]

recurseExpand :: Rooms -> RecursiveGrid -> RecursiveGrid
recurseExpand rooms = expandGrid (\k -> recursiveMap (k `lookupRoom` rooms))