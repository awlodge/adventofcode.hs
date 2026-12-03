module Y2026.TestRunner (Part (..), TestTree, DayTestRunner (..), dayTestGroup) where

import Helpers.Runner (Part (..), run)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Y2026 (dayFromInt)

abbreviate :: Int -> String -> String
abbreviate n s
  | length s <= n = s
  | otherwise = take (n - 3) s ++ "..."

testLabel :: Part -> String -> String
testLabel part input = show part ++ " " ++ abbreviate 15 (show input)

testRunner :: Int -> DayTestRunner -> TestTree
testRunner day (DayTestRunner part input expected) =
  let d = Y2026.dayFromInt day
   in testCase (testLabel part input) $
        run d part input @?= expected

data DayTestRunner = DayTestRunner Part String Integer

dayTestGroup :: Int -> [DayTestRunner] -> TestTree
dayTestGroup day tests = testGroup ("Day " ++ show day) (map (testRunner day) tests)