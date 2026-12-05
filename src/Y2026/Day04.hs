module Y2026.Day04 (runner) where

import Control.Monad (replicateM)
import Data.Either (lefts)
import Data.List (nub)
import Helpers.Parse (Parse (tryParse))
import Helpers.Runner (DayRunner, Run (rPart1), mkRunner)

runner :: DayRunner
runner = mkRunner @Barcodes

newtype Barcodes = Barcodes [Barcode] deriving (Show, Eq)

instance Parse Barcodes where
  tryParse input = Barcodes <$> traverse tryParse (lines input)

instance Run Barcodes where
  rPart1 (Barcodes bs) = toInteger (sumShortestPrograms bs)

data Color = Red | Orange | Yellow | Green | Blue | Violet deriving (Show, Eq)

data Unknown = Unknown deriving (Show, Eq)

type BarcodeEntry = Either Color Unknown

fromChar :: Char -> Maybe BarcodeEntry
fromChar 'r' = Just (Left Red)
fromChar 'o' = Just (Left Orange)
fromChar 'y' = Just (Left Yellow)
fromChar 'g' = Just (Left Green)
fromChar 'b' = Just (Left Blue)
fromChar 'v' = Just (Left Violet)
fromChar '?' = Just (Right Unknown)
fromChar _ = Nothing

newtype Barcode = Barcode [BarcodeEntry] deriving (Show, Eq)

instance Parse Barcode where
  tryParse input = Barcode <$> traverse fromChar input

matchesInstructions :: [BarcodeEntry] -> [Color] -> Bool
matchesInstructions bs cs = and (zipWith isMatch bs (cycle cs))
  where
    isMatch (Left c1) c2 = c1 == c2
    isMatch (Right _) _ = True

allColors :: [BarcodeEntry] -> [Color]
allColors bs = nub (lefts bs)

programsUsing :: (Eq a) => [a] -> [[a]]
programsUsing xs = [s | n <- [length xs ..], s <- replicateM n xs, all (`elem` s) xs]

shortestProgram :: [BarcodeEntry] -> Int
shortestProgram bs
  | null colors = 1
  | otherwise = length (head (filter (matchesInstructions bs) (programsUsing colors)))
  where
    colors = allColors bs

sumShortestPrograms :: [Barcode] -> Int
sumShortestPrograms bs = sum ([shortestProgram b | (Barcode b) <- bs])