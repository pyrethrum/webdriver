{-# LANGUAGE OverloadedStrings #-}

module WebDriverPreCore.Extended.TextToLocator
  ( toLocator,
  ) where

import Data.Char (isAlpha, isSpace)
import Data.Text (Text, stripStart)
import qualified Data.Text as T
import qualified WebDriverPreCore.Extended.Common.Locate as L
import WebDriverPreCore.Extended.Common.Locate (Locator)

data SelectorType
  = CSS
  | XPath
  | Other
  deriving (Eq, Show, Read, Enum, Bounded)

-- | Best-of-both-worlds classifier:
--   * Prefix/O(k) fast path with leading-whitespace tolerance (no full strip)
--   * Catches @attr, [@attr], ../, (.//...), (//...), axes, and functions
--   * Avoids whole-string substring traps like `not (":" `isInfixOf` t)`
classifySelector :: Text -> SelectorType
classifySelector raw =
  case T.uncons (stripStart raw) of
    Nothing -> Other
    Just ('/', _) -> XPath
    Just ('@', rest) ->
      if T.null rest then Other else XPath
    Just ('[', rest) ->
      case T.uncons (stripStart rest) of
        Just ('@', _) -> XPath
        Nothing -> Other
        _ -> CSS
    Just (':', rest) ->
      if T.null rest then Other else CSS
    Just ('#', rest) ->
      if T.null rest then Other else CSS
    Just ('.', rest)
      | T.null rest -> Other
      | "/" `T.isPrefixOf` rest
     || "./" `T.isPrefixOf` rest
     || "../" `T.isPrefixOf` rest -> XPath
      | otherwise -> CSS
    Just ('(', rest) ->
      if isXPathParenExpr (stripStart rest)
        then XPath
        else Other
    Just ('*', rest)
      | T.null rest -> CSS
      | isCssStarFollow (T.head rest) -> CSS
      | otherwise -> XPath
    Just (c, rest)
      | isAlpha c || c == '_' ->
          classifyIdentifierPrefix c rest
      | otherwise -> Other

-- | Recognizes parenthesized XPath expressions like `(//div)[1]`, `(/a/b)`,
--   `(.//a)`, `(./a)`, `(//a | //b)` without scanning the whole input.
isXPathParenExpr :: Text -> Bool
isXPathParenExpr t =
  case T.uncons t of
    Just ('/', _) -> True
    Just ('.', rest) ->
      "/" `T.isPrefixOf` rest
        || "./" `T.isPrefixOf` rest
        || "../" `T.isPrefixOf` rest
    Just ('@', _) -> True
    Just (c, rest) | isAlpha c || c == '_' ->
      hasAxisPrefix (T.cons c rest)
    _ -> False

classifyIdentifierPrefix :: Char -> Text -> SelectorType
classifyIdentifierPrefix c rest =
  let (tailIdent, afterIdent) = T.span isIdentChar rest
      identLen = T.length tailIdent + 1
      -- Inspect only the immediate token boundary after the leading identifier.
      afterBoundary = stripStart afterIdent
   in case T.uncons afterBoundary of
        -- XPath axis: `child::`, `ancestor-or-self::`, etc.
        Just (':', rest') | ":" `T.isPrefixOf` rest' -> XPath
        -- Function call: `text()`, `contains(...)`, `count(...)`
        Just ('(', _) ->
          if isXPathFunc identLen c tailIdent
            then XPath
            else CSS
        -- Path step like `div/span` (while leaving `a://b` or `div.class` as CSS)
        Just ('/', rest') ->
          if "/" `T.isPrefixOf` rest'
            then XPath
            else
              -- Only treat single `/` as XPath if there's no `://` right after identifier
              if "://" `T.isPrefixOf` afterIdent then CSS else XPath
        -- Predicate like `div[@id='x']`
        Just ('[', predRest) ->
          case T.uncons (stripStart predRest) of
            Just ('@', _) -> XPath
            _ -> CSS
        _ -> CSS
  where
    isIdentChar ch = isAlpha ch || ch == '-' || ch == '_' || ch == '.'

hasAxisPrefix :: Text -> Bool
hasAxisPrefix t =
  let (_, afterIdent) = T.span isIdentChar t
   in "::" `T.isPrefixOf` afterIdent
  where
    isIdentChar ch = isAlpha ch || ch == '-' || ch == '_' || ch == '.'

-- | Fast check for standard XPath functions without allocating a full list
--   or doing global `isInfixOf` checks.
isXPathFunc :: Int -> Char -> Text -> Bool
isXPathFunc _len c tailIdent =
  case c of
    't' -> tailIdent == "ext"
    'n' -> tailIdent == "ode" || tailIdent == "ormalize-space" || tailIdent == "amespace-uri"
    'c' -> tailIdent == "ount" || tailIdent == "oncat" || tailIdent == "ontains" || tailIdent == "omment"
    's' -> tailIdent == "tarts-with" || tailIdent == "tring" || tailIdent == "tring-length" || tailIdent == "um"
    'l' -> tailIdent == "ast" || tailIdent == "ang" || tailIdent == "ocal-name"
    'p' -> tailIdent == "osition" || tailIdent == "rocessing-instruction"
    'i' -> tailIdent == "d"
    'k' -> tailIdent == "ey"
    'f' -> tailIdent == "loor"
    'r' -> tailIdent == "ound"
    _   -> False

isCssStarFollow :: Char -> Bool
isCssStarFollow ch =
  isSpace ch || ch `elem` (">+~.#[:*" :: String)

-- | Convert arbitrary text into a `Locator` by classifying it as CSS or XPath,
--   falling back to the supplied conversion function when neither applies.
toLocator :: (Text -> Locator) -> Text -> Locator
toLocator fallbackConv locText =
  case classifySelector locText of
    CSS -> L.CSS locText
    XPath -> L.XPath locText
    Other -> fallbackConv locText
