module Y2026.Day04 (runner) where

import Control.Monad (replicateM)
import Data.List (find, nub)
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

data BarcodeEntry = Known Color | Unknown deriving (Show, Eq)

fromChar :: Char -> Maybe BarcodeEntry
fromChar 'r' = Just (Known Red)
fromChar 'o' = Just (Known Orange)
fromChar 'y' = Just (Known Yellow)
fromChar 'g' = Just (Known Green)
fromChar 'b' = Just (Known Blue)
fromChar 'v' = Just (Known Violet)
fromChar '?' = Just Unknown
fromChar _ = Nothing

newtype Barcode = Barcode [BarcodeEntry] deriving (Show, Eq)

instance Parse Barcode where
  tryParse input = Barcode <$> traverse fromChar input

matchesInstructions :: [BarcodeEntry] -> [Color] -> Bool
matchesInstructions bs cs = and (zipWith isMatch bs (cycle cs))
  where
    isMatch (Known c1) c2 = c1 == c2
    isMatch Unknown _ = True

allColors :: [BarcodeEntry] -> [Color]
allColors bs = nub [c | Known c <- bs]

programsUsing :: (Eq a) => [a] -> [[a]]
programsUsing xs = [s | n <- [length xs ..], s <- replicateM n xs, all (`elem` s) xs]

shortestProgram :: [BarcodeEntry] -> Int
shortestProgram bs
  | null colors = 1
  | otherwise = case find (matchesInstructions bs) (programsUsing colors) of
      Just p -> length p
      Nothing -> error "unreachable: programsUsing is infinite"
  where
    colors = allColors bs

sumShortestPrograms :: [Barcode] -> Int
sumShortestPrograms bs = sum ([shortestProgram b | (Barcode b) <- bs])