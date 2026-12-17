module Main where

import Test.Tasty (TestTree, defaultMain, testGroup)
import qualified Y2026.TestDay01
import qualified Y2026.TestDay02
import qualified Y2026.TestDay03
import qualified Y2026.TestDay04
import qualified Y2026.TestDay05
import qualified Y2026.TestDay06
import qualified Y2026.TestDay07
import qualified Y2026.TestDay08
import qualified Y2026.TestDay09
import qualified Y2026.TestDay10
import qualified Y2026.TestDay11
import qualified Y2026.TestDay12

allTests :: TestTree
allTests =
  testGroup
    "Y2026"
    [ Y2026.TestDay01.tests,
      Y2026.TestDay02.tests,
      Y2026.TestDay03.tests,
      Y2026.TestDay04.tests,
      Y2026.TestDay05.tests,
      Y2026.TestDay06.tests,
      Y2026.TestDay07.tests,
      Y2026.TestDay08.tests,
      Y2026.TestDay09.tests,
      Y2026.TestDay10.tests,
      Y2026.TestDay11.tests,
      Y2026.TestDay12.tests
    ]

inputTests :: IO TestTree
inputTests =
  testGroup "Y2026 (input)"
    <$> sequence
      [Y2026.TestDay12.inputTests]

main :: IO ()
main = do
  allInputTests <- inputTests
  defaultMain $ testGroup "All" [allTests, allInputTests]