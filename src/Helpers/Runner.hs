{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Helpers.Runner (Run (..), Runner, DayRunner, run, mkRunner, Part (..), partFromInteger) where

type Runner = String -> Integer

data Part = Part1 | Part2 deriving (Eq, Show, Enum)

partFromInteger :: Integer -> Part
partFromInteger 1 = Part1
partFromInteger 2 = Part2
partFromInteger x = error ("Invalid part: " ++ show x)

class (Read a) => Run a where
  rPart1 :: a -> Integer
  rPart1 _ = error "Part 1 not implemented"
  rPart2 :: a -> Integer
  rPart2 _ = error "Part 2 not implemented"

newtype DayRunner = DayRunner (Part -> Runner)

run :: DayRunner -> Part -> Runner
run (DayRunner f) = f

mkRunner :: forall a. (Run a) => DayRunner
mkRunner =
  DayRunner
    ( \case
        Part1 -> rPart1 . read @a
        Part2 -> rPart2 . read @a
    )
