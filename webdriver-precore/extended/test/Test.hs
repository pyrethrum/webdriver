{-|
Test suite for webdriver-precore-extended library
-}
module Main where

import Test.Tasty (TestTree, defaultMain, testGroup)
import qualified Internal.ActionsTest as InternalActionsTest
import qualified Internal.LocatorsTest as InternalLocatorsTest
import qualified Internal.TextToLocatorTest as InternalTextToLocatorTest

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Extended Tests"
    [
      InternalActionsTest.tests,
      InternalLocatorsTest.tests,
      InternalTextToLocatorTest.tests
    ]







