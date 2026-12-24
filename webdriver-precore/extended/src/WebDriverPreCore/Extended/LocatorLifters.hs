module WebDriverPreCore.Extended.LocatorLifters
  ( byCSS,
    byXPath,
    byElmId,
    byElmClass,
    byElmClass',
    byElemClassStarts,
    byAttribute,
    byAttribute',
    byAttributeStarts,
    byRoleName,
    byLink,
  )
where

import Data.Text (Text)
import WebDriverPreCore.Extended.Common.Locate
  ( CaseSensitivity,
    Locator (..),
    MatchType,
  )
import WebDriverPreCore.Extended.Locators
  ( attribute,
    attribute',
    attributeStarts,
    css,
    elemClassStarts,
    elmClass,
    elmClass',
    elmId,
    link,
    roleName,
    xpath,
  )

-- convenience functions to lift Locator constructors into actions

by :: (Text -> Locator) -> (Locator -> m c) -> Text -> m c
by f act = act . f

byCSS :: (Locator -> m c) -> Text -> m c
byCSS = by css

byXPath :: (Locator -> m c) -> Text -> m c
byXPath = by xpath

byElmId :: (Locator -> m c) -> Text -> m c
byElmId = by elmId

byElmClass :: (Locator -> m c) -> Text -> m c
byElmClass = by elmClass

byElmClass' :: (Locator -> m c) -> MatchType -> CaseSensitivity -> Text -> m c
byElmClass' act mt cs = by (elmClass' mt cs) act

byElemClassStarts :: (Locator -> m c) -> Text -> m c
byElemClassStarts = by elemClassStarts

byAttribute :: (Locator -> m c) -> Text -> Text -> m c
byAttribute act nm = by (attribute nm) act

byAttribute' :: (Locator -> m c) -> Text -> MatchType -> CaseSensitivity -> Text -> m c
byAttribute' act nm mt cs = by (attribute' nm mt cs) act

byAttributeStarts :: (Locator -> m c) -> Text -> Text -> m c
byAttributeStarts act nm = by (attributeStarts nm) act

byRoleName :: (Locator -> m c) -> Text -> m c
byRoleName = by roleName

byLink :: (Locator -> m c) -> Text -> m c
byLink = by link
