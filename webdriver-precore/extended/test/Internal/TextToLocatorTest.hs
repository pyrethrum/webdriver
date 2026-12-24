module Internal.TextToLocatorTest (tests) where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Falsify (Property, assert, gen, info)
import Test.Falsify.Generator qualified as G
import Test.Falsify.Predicate (satisfies, (.$))
import Test.Falsify.Range qualified as R
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify
  ( ExpectFailure (DontExpectFailure),
    TestOptions (..),
    Verbose (NotVerbose),
    testPropertyWith,
  )
import Test.Tasty.HUnit (testCase, (@?=))
import WebDriverPreCore.Extended.Common.Locate (Locator (..))
import WebDriverPreCore.Extended.TextToLocator (toLocator)

-- | Classify via the exposed `toLocator`, treating non-CSS/XPath text as a
--   `Default` locator (the natural fallback for an otherwise-unclassified id).
classify :: Text -> Locator
classify = toLocator Default

chkLoc :: Text -> Locator -> TestTree
chkLoc raw knd = testCase (T.unpack raw <> " -> " <> show knd) $ classify raw @?= knd

-- | The locator *kind*, discarding the preserved text so we can assert
--   classification invariants without depending on raw-text retention.
data LocKind = CSSKind | XPathKind | DefaultKind deriving (Eq, Show)

kind :: Locator -> LocKind
kind = \case
  CSS {} -> CSSKind
  XPath {} -> XPathKind
  _ -> DefaultKind

tests :: TestTree
tests =
  testGroup
    "TextToLocator.toLocator"
    [ unitTests,
      propertyTests
    ]

unitTests :: TestTree
unitTests =
  testGroup
    "Edge cases"
    $ uncurry chkLoc
      <$> [
            -- Empty & whitespace
            ("", Default ""),
            ("   \t\n  ", Default "   \t\n  "),
            ("  //div[@class='a']", XPath "  //div[@class='a']"),
            ("  .btn--primary", CSS "  .btn--primary"),
            -- Lone punctuation / invalid fragments
            ("#", Default "#"),
            (".", Default "."),
            ("@", Default "@"),
            (":", Default ":"),
            ("[]", CSS "[]"),
            -- Attribute & bracket collisions
            ("@href", XPath "@href"),
            ("[@href]", XPath "[@href]"),
            ("[ @data-id = '1' ]", XPath "[ @data-id = '1' ]"),
            ("[data-id='1']", CSS "[data-id='1']"),
            ("div[@id='x']", XPath "div[@id='x']"),
            -- Relative paths vs CSS classes
            ("./a", XPath "./a"),
            (".//a", XPath ".//a"),
            ("../div", XPath "../div"),
            (".btn.active", CSS ".btn.active"),
            -- Parenthesized XPath
            ("(//div)[1]", XPath "(//div)[1]"),
            ("(.//div)[1]", XPath "(.//div)[1]"),
            ("(/html/body)[1]", XPath "(/html/body)[1]"),
            ("(@href)", XPath "(@href)"),
            ("(invalid)", Default "(invalid)"),
            -- Axes, functions, and URL/colon traps
            ("ancestor::div", XPath "ancestor::div"),
            ("text()", XPath "text()"),
            ("normalize-space(.)", XPath "normalize-space(.)"),
            ("namespace-uri(/*)", XPath "namespace-uri(/*)"),
            ("contains(@href,'https://example.com:8080')", XPath "contains(@href,'https://example.com:8080')"),
            ("a[href='https://example.com']", CSS "a[href='https://example.com']"),
            (":nth-child(2n+1)", CSS ":nth-child(2n+1)"),
            ("div > p + span", CSS "div > p + span"),
            -- Universal *
            ("*", CSS "*"),
            ("* > div", CSS "* > div")
          ]

propertyTests :: TestTree
propertyTests =
  testGroup
    "Properties"
    [ testPropertyWith genOptions "leading whitespace invariance" prop_leadingSpaceInvariant,
      testPropertyWith genOptions "total (never bottoms out on arbitrary strings)" prop_total,
      testPropertyWith genOptions "absolute/descendant slash always XPath" prop_slashPrefix,
      testPropertyWith genOptions "relative dot-slash prefixes always XPath" prop_dotSlashPrefix
    ]

genOptions :: TestOptions
genOptions =
  TestOptions
    { expectFailure = DontExpectFailure,
      overrideVerbose = Just NotVerbose,
      overrideMaxShrinks = Nothing,
      overrideNumTests = Just 1_000,
      overrideMaxRatio = Nothing
    }

genText :: G.Gen Text
genText = T.pack <$> G.list (R.inclusive (0, 32)) (G.inRange $ R.enum (minBound, maxBound))

prop_leadingSpaceInvariant :: Property ()
prop_leadingSpaceInvariant = do
  s <- gen genText
  let t1 = s
      t2 = T.pack $ "  \t\n" <> dropWhile isSpace (T.unpack s)
      k1 = kind (classify t1)
      k2 = kind (classify t2)
  info $ show (t1, k1, t2, k2)
  assert $ satisfies ("leading-whitespace invariance", (== k1) . kind . classify) .$ ("input", t2)

prop_total :: Property ()
prop_total = do
  s <- gen genText
  seq (classify s) $ pure ()
  assert $ satisfies ("total", const True) .$ ("input", s)

prop_slashPrefix :: Property ()
prop_slashPrefix = do
  s <- gen genText
  let t = T.cons '/' s
  info $ show t
  assert $ satisfies ("slash prefix is XPath", (== XPath t) . classify) .$ ("input", t)

prop_dotSlashPrefix :: Property ()
prop_dotSlashPrefix = do
  s <- gen genText
  let variants =
        [ T.pack $ "./" <> T.unpack s,
          T.pack $ ".//" <> T.unpack s,
          T.pack $ "../" <> T.unpack s
        ]
  info $ show variants
  assert $ satisfies ("dot-slash prefix is XPath", all (\v -> classify v == XPath v)) .$ ("variants", variants)
