module Y2026.TestRunner (testRunner, Part (..), TestTree, dayTestGroup) where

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

testRunner :: Int -> Part -> String -> Integer -> TestTree
testRunner day part input expected =
  let d = Y2026.dayFromInt day
   in testCase (testLabel part input) $
        run d part input @?= expected

dayTestGroup :: Int -> [TestTree] -> TestTree
dayTestGroup day = testGroup ("Day " ++ show day)