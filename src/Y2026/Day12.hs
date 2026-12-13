module Y2026.Day12 where

import Data.Char (isSpace)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Helpers.Grid (Cell (charMap, fromChar, toChar), Grid)
import Helpers.Parse (Parse (parser), sepBy, string)

data Tile = Wall | Space deriving (Show, Eq)

instance Cell Tile where
  charMap = [('#', Wall), ('.', Space)]

canMoveTo :: Maybe Tile -> Bool
canMoveTo (Just Space) = True
canMoveTo _ = False

type MundaneGrid = Grid Tile

newtype RoomKey = RoomKey Char deriving (Show, Eq, Ord)

instance Cell RoomKey where
  toChar (RoomKey c) = c
  fromChar c
    | not (isSpace c) = Just (RoomKey c)
    | otherwise = Nothing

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
