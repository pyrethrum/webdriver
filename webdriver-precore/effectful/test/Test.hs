module Main where

import BiDi.Runner (withBidi)
import BiDi.SimpleDemo (bidi_login_demo)
import BiDi.BaseLocateTest qualified as BiDiBaseLocateTest
import BiDi.LocateCombinatorTest qualified as BiDiLocateCombinatorTest
import BiDi.MatchTypeTest qualified as BiDiMatchTypeTest
import HTTP.Runner (withHttp)
import HTTP.SimpleDemo (http_login_navigation_demo)
import HTTP.SetForm (http_set_form_demo_1, http_set_form_demo_2)
import HTTP.BaseLocateTest qualified as BaseLocateTest
import HTTP.LocateCombinatorTest qualified as LocateCombinatorTest
import HTTP.MatchTypeTest qualified as MatchTypeTest
import Common.LocatorCombinatorSanityTests qualified as LocatorCombinatorSanityTests
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Effectful Tests"
    [ testCase "HTTP login and navigation demo" (withHttp http_login_navigation_demo),
      testCase "HTTP set form demo 1" (withHttp http_set_form_demo_1),
      testCase "HTTP set form demo 2" (withHttp http_set_form_demo_2),
      testCase "BiDi login demo" (withBidi bidi_login_demo),
      BaseLocateTest.tests,
      BiDiBaseLocateTest.tests,
      MatchTypeTest.tests,
      BiDiMatchTypeTest.tests,
      LocatorCombinatorSanityTests.tests,
      LocateCombinatorTest.tests,
      BiDiLocateCombinatorTest.tests
    ]
