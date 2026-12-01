module Main where

import Test.HUnit
import Y2026.TestDay01

allTests :: Test
allTests = TestList [Y2026.TestDay01.tests]

main :: IO ()
main = do
  runTestTTAndExit allTests
