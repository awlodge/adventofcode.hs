module Y2026.TestRunner (testRunner, dayFromInteger, Part (..)) where

import Helpers.Runner
import Test.HUnit
import Y2026

testRunner :: Day -> Part -> String -> Integer -> Test
testRunner day part input expected =
  TestLabel ("run Y2026 [" ++ show day ++ "] [" ++ show part ++ "]") (TestCase (assertEqual "" expected (Y2026.run day part input)))
