module Y2026.Day12 where

import Data.Array (Ix (range))
import Data.Char (isSpace)
import Data.Foldable (find)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Helpers.Grid (Cell (charMap, fromChar, toChar), Direction (East, North, South, West), Grid, Point (Point), maxPoint, shortestPath, (<!>))
import Helpers.Parse (Parse (parser), sepBy, string)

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

newtype Rooms = Rooms (Map RoomKey Room) deriving (Show, Eq)

fromRoomList :: [Room] -> Rooms
fromRoomList rooms = Rooms (Map.fromList [(roomKey r, r) | r <- rooms])

lookupRoom :: RoomKey -> Rooms -> Maybe Room
lookupRoom k (Rooms rooms) = Map.lookup k rooms

instance Parse Rooms where
  parser = fromRoomList <$> (parser `sepBy` string "\n\n\n")
