module Main where

import Test.HUnit
import Y2026.TestDay01
import Y2026.TestDay02

allTests :: Test
allTests =
  TestList
    [ Y2026.TestDay01.tests,
      Y2026.TestDay02.tests
    ]

main :: IO ()
main = do
  runTestTTAndExit allTests
