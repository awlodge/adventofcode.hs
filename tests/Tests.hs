module Main where

import Test.Tasty
import Y2026.TestDay01
import Y2026.TestDay02

allTests :: TestTree
allTests =
  testGroup
    "Y2026"
    [ Y2026.TestDay01.tests,
      Y2026.TestDay02.tests
    ]

main :: IO ()
main = defaultMain $ allTests