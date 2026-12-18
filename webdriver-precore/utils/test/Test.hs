{-|
Test suite for utils-internal library
-}
module Main where

import Data.Text (Text)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import WebDriverPreCore.Utils.Timeout (data MkTimeout, describe)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Utils Tests"
    [ testGroup "describe" $ describeTests describeCases
    ]

-- | Human readable descriptions for each duration, in microseconds.
describeCases :: [(Int, Text)]
describeCases =
  [ (0, "0 microseconds"),
    (1, "1 microsecond"),
    (999, "999 microseconds"),
    (1_000, "1 millisecond"),
    (1_234, "1 millisecond 234 microseconds"),
    (999_999, "999 milliseconds 999 microseconds"),
    (1_000_000, "1 second"),
    (1_500_000, "1 second 500 milliseconds"),
    (1_999_999, "1 second 999 milliseconds"),
    (3_599_999_000, "59 minutes 59 seconds 999 milliseconds"),
    (3_600_000_000, "1 hour"),
    (3_661_000_000, "1 hour 1 minute 1 second"),
    (5_400_000_000, "1 hour 30 minutes"),
    (90_061_000_000, "1 day 1 hour 1 minute 1 second"),
    (86_402_000_000, "1 day 2 seconds"),
    (183_845_006_000, "2 days 3 hours 4 minutes 5 seconds"),
    (-1, "(negative) 1 microsecond"),
    (-1_500, "(negative) 1 millisecond 500 microseconds"),
    (-1_000_000, "(negative) 1 second"),
    (-3_661_000_000, "(negative) 1 hour 1 minute 1 second")
  ]

describeTests :: [(Int, Text)] -> [TestTree]
describeTests =
  fmap
    ( \(timeout, expected) ->
        testCase (show timeout) $ describe (MkTimeout timeout) @?= expected
    )
