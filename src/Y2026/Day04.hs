module Y2026.Day04 (runner) where

import Data.List (find, nub)
import Data.Map
import Helpers.Parse (Parse (tryParse))
import Helpers.Runner (DayRunner, Run (rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @Barcodes

data Barcodes = Barcodes [Barcode] Barcode deriving (Show, Eq)

instance Parse Barcodes where
  tryParse input =
    Barcodes
      <$> traverse tryParse (lines input)
      <*> tryParse (concat (lines input))

instance Run Barcodes where
  rPart1 (Barcodes bs _) = toInteger (sumShortestPrograms bs)
  rPart2 (Barcodes _ (Barcode b)) = toInteger (shortestProgram b)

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

allColors :: [BarcodeEntry] -> [Color]
allColors bs = nub [c | Known c <- bs]

allMatch :: (Eq a) => [a] -> Bool
allMatch [] = True
allMatch (x : xs) = all (== x) xs

groupNthEntries :: Int -> [a] -> Map Int [a]
groupNthEntries n xs = fromListWith (++) [(i, [x]) | (i, x) <- zip [j `mod` n | j <- [0 ..]] xs]

hasProgramOfLength :: Int -> [BarcodeEntry] -> Bool
hasProgramOfLength n bs = all allColorsMatch (elems (groupNthEntries n bs))
  where
    allColorsMatch cs = allMatch (allColors cs)

shortestProgram :: [BarcodeEntry] -> Int
shortestProgram bs = case find (`hasProgramOfLength` bs) [1 ..] of
  Just n -> n
  Nothing -> error "unreachable: programsUsing is infinite"

sumShortestPrograms :: [Barcode] -> Int
sumShortestPrograms bs = sum [shortestProgram b | (Barcode b) <- bs]