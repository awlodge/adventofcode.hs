module Y2026.TestRunner (testRunner, dayFromInteger, Part (..), TestTree, dayTestGroup) where

import Helpers.Runner
import Test.Tasty
import Test.Tasty.HUnit
import Y2026

abbreviate :: Int -> String -> String
abbreviate n s
  | length s <= n = s
  | otherwise = take (n - 3) s ++ "..."

testLabel :: Part -> String -> String
testLabel part input = show part ++ " " ++ abbreviate 15 (show input)

testRunner :: Day -> Part -> String -> Integer -> TestTree
testRunner day part input expected =
  testCase (testLabel part input) $
    Y2026.run day part input @?= expected

dayTestGroup :: Day -> [TestTree] -> TestTree
dayTestGroup day = testGroup (show day)