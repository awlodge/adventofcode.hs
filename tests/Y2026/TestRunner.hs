{-# LANGUAGE ExistentialQuantification #-}

module Y2026.TestRunner (Part (..), TestTree, DayTestCase (..), dayTestGroup, int, abbreviate, readInput) where

import Helpers.Display (Display, display)
import Helpers.Runner (Day, Part (..), inputFilePath, run)
import System.Directory (doesFileExist)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Y2026 (baseDir, dayFromInt)

abbreviate :: Int -> String -> String
abbreviate n s
  | length s <= n = s
  | otherwise = take (n - 3) s ++ "..."

testLabel :: Part -> String -> String
testLabel part input = show part ++ " " ++ abbreviate 15 (show input)

data DayTestCase = forall b. (Display b) => DayTestCase Part String b

dayTestGroup :: Int -> [DayTestCase] -> TestTree
dayTestGroup n cases =
  let day = Y2026.dayFromInt n
   in testGroup ("Run " ++ show day) (map (testRunner day) cases)

int :: Part -> String -> Integer -> DayTestCase
int = DayTestCase

testRunner :: Day -> DayTestCase -> TestTree
testRunner day (DayTestCase part input expected) =
  testCase (testLabel part input) $ run day part input @?= display expected

readInput :: Int -> IO (Maybe String)
readInput n = do
  let path = inputFilePath (Y2026.baseDir "input") (dayFromInt n)
  exists <- doesFileExist path
  if exists then Just <$> readFile path else pure Nothing
