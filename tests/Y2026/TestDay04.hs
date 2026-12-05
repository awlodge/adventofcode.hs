module Y2026.TestDay04 (tests) where

import Y2026.TestRunner (DayTestCase (DayTestCase), Part (Part1), TestTree, dayTestGroup)

tests :: TestTree
tests =
  dayTestGroup
    4
    [DayTestCase Part1 testBarcodes 16]

testBarcodes :: String
testBarcodes =
  """
  rgbrgbrgbr
  ?rv
  o??v???y
  ??bg?v??
  ??b?????
  ???
  """
