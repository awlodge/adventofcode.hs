{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Helpers.Runner
  ( Run (..),
    Runner,
    DayRunner,
    dRun,
    mkRunner,
    Part (..),
    partFromInt,
    Day,
    mkDays,
    run,
    readInput,
  )
where

import Data.Ix (inRange)
import Text.Printf (printf)

type Runner = String -> Integer

data Part = Part1 | Part2 deriving (Eq, Show, Enum)

partFromInt :: Int -> Part
partFromInt 1 = Part1
partFromInt 2 = Part2
partFromInt x = error ("Invalid part: " ++ show x)

class (Read a) => Run a where
  rPart1 :: a -> Integer
  rPart1 _ = error "Part 1 not implemented"
  rPart2 :: a -> Integer
  rPart2 _ = error "Part 2 not implemented"

newtype DayRunner = DayRunner (Part -> Runner)

dRun :: DayRunner -> Part -> Runner
dRun (DayRunner f) = f

mkRunner :: forall a. (Run a) => DayRunner
mkRunner =
  DayRunner
    ( \case
        Part1 -> rPart1 . read @a
        Part2 -> rPart2 . read @a
    )

newtype Day = Day (Int, DayRunner)

mkDays :: [(Int, DayRunner)] -> Int -> Day
mkDays days x =
  if inRange (1, 12) x
    then case lookup x days of
      Just y -> Day (x, y)
      Nothing -> error ("No solution for day " ++ show x)
    else error ("Invalid day: " ++ show x)

instance Show Day where
  showsPrec _ (Day (x, _)) = shows ("Day " ++ show x)

inputFileName :: Day -> FilePath
inputFileName (Day (x, _)) = printf "day%02d.txt" x

run :: Day -> Part -> Runner
run (Day (_, r)) = dRun r

inputFilePath :: FilePath -> Day -> FilePath
inputFilePath baseDir day = baseDir ++ inputFileName day

readInput :: FilePath -> Day -> IO String
readInput baseDir day = readFile $ inputFilePath baseDir day
