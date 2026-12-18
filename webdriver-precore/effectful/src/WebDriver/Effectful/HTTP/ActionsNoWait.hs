-- |
-- Module: WebDriver.Effectful.HTTP.ActionsNoWait
-- Description: Effectful-style HTTP WebDriver actions without implicit waiting
--
-- Compound actions that locate an element and act on it in a single step,
-- signalling failures through the 'Error' effect.
module WebDriver.Effectful.HTTP.ActionsNoWait
  ( -- * Locating
    locate',
    locate,
    locateFromElm,
    locateAll,
    locateAllFromElm,

    -- * Shadow Root
    shadowRoot,
    locateFromShadowElement,
    locateAllFromShadowElement,

    -- * Element Actions
    click,
    clear,
    sendKeys,
    screenshot,
    isSelected,
    getAttribute,
    getProperty,
    getCssValue,
    getShadowRoot,
    getText,
    getTagName,
    getRect,
    isEnabled,
    getComputedRole,
    getComputedLabel,
  )
where

import Data.Aeson (Value)
import Data.Bifunctor (Bifunctor (..))
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Dynamic (Error, throwError)
import Effectful.Exception (catch)
import Effectful.Reader.Static (Reader, ask)
import WebDriver.Effectful.HTTP.Base.Actions
  ( elementClear,
    elementClick,
    elementSendKeys,
    executeScript,
    findElement,
    findElementFromElement,
    findElementFromShadowRoot,
    findElements,
    findElementsFromElement,
    findElementsFromShadowRoot,
    getElementAttribute,
    getElementComputedLabel,
    getElementComputedRole,
    getElementCssValue,
    getElementProperty,
    getElementRect,
    getElementShadowRoot,
    getElementTagName,
    getElementText,
    isElementEnabled,
    isElementSelected,
    takeElementScreenshot,
  )
import WebDriver.Effectful.HTTP.Base.Effect (WebDriver)
import WebDriver.Effectful.Logger.Effect (Logger, logDebug)
import WebDriverPreCore.Extended.Common.Locatable (Locatable)
import WebDriverPreCore.Extended.Common.Locatable qualified as L
import WebDriverPreCore.Extended.Common.Locate (Locator)
import WebDriverPreCore.Extended.Common.NoWait (ActionException (..), fromLocateException)
import WebDriverPreCore.Extended.Common.NoWait qualified as CNW
import WebDriverPreCore.Extended.HTTP.Locate
  ( ExtendedRoleLocateSingleton (..),
    LocateActions (..),
    LocateException (..),
    LocateOpts (..),
    SingletonCardinality (..),
  )
import WebDriverPreCore.Extended.HTTP.Locate qualified as HL
import WebDriverPreCore.Extended.Locators (DisplayedCheck (..), elmId)
import WebDriverPreCore.HTTP.Protocol
  ( ElementId,
    ShadowRootElementId,
    WindowRect,
  )
import WebDriverPreCore.Utils.Utils (bindRight, throwLeft, txt)

-- | Default locate options for no-wait actions.
defHttpOpts :: LocateOpts
defHttpOpts =
  MkLocateOpts
    { extendedRoleLocation = ExtLocateNever,
      jsRecheckDisplayed = DisplayedCheckAlways,
      singletonCardinality = First,
      mkDefaultLoc = elmId
    }

-- | Build HTTP 'LocateActions' from the 'WebDriver' and 'Logger' effects.
locActions :: (WebDriver :> es, Logger :> es) => LocateActions (Eff es)
locActions =
  MkLocateActions
    { catch,
      trace = logDebug . txt,
      findElement,
      findElementFromElement,
      findElements,
      findElementsFromElement,
      executeScript,
      getElementAttribute,
      getElementText,
      getElementShadowRoot,
      findElementFromShadowRoot,
      findElementsFromShadowRoot
    }

elmActions :: (Reader LocateOpts :> es, WebDriver :> es, Logger :> es, Show t) => CNW.ElmActionHandles (Eff es) ElementId LocateOpts t
elmActions =
  CNW.MKElmActionHandles
    { ask,
      locate = locate',
      catch,
      trace = logDebug . txt
    }

applyLocate' :: forall loc es r. (Locatable loc r, WebDriver :> es, Logger :> es) => (LocateActions (Eff es) -> LocateOpts -> Locator -> Eff es (Either LocateException r)) -> LocateOpts -> loc -> Eff es (Either LocateException r)
applyLocate' locFn opts = L.applyLocate opts.mkDefaultLoc (locFn locActions opts)

applyLocate :: forall loc es r. (Locatable loc r, WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => (LocateActions (Eff es) -> LocateOpts -> Locator -> Eff es (Either LocateException r)) -> loc -> Eff es (Either LocateException r)
applyLocate locFn loc = ask @LocateOpts >>= \opts -> applyLocate' locFn opts loc

locAction' :: forall es r loc. (Locatable loc ElementId, Error ActionException :> es, Reader LocateOpts :> es, WebDriver :> es, Logger :> es) => LocateOpts -> (ElementId -> Eff es r) -> loc -> Eff es r
locAction' opts action loc =
  CNW.runLocElmAction' opts elmActions (fmap Right . action) loc >>= throwLeft throwError

locAction :: forall es r loc. (Locatable loc ElementId, Error ActionException :> es, Reader LocateOpts :> es, WebDriver :> es, Logger :> es) => (ElementId -> Eff es r) -> loc -> Eff es r
locAction action loc =
  CNW.runLocElmAction elmActions (fmap Right . action) loc >>= throwLeft throwError

-- | Locate an element, returning it or the locate error.
locate' :: forall loc es. (Locatable loc ElementId, WebDriver :> es, Logger :> es) => LocateOpts -> loc -> Eff es (Either LocateException ElementId)
locate' = applyLocate' HL.locate

-- | Locate an element, returning it or the locate error.
locate :: forall loc es. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => loc -> Eff es (Either LocateException ElementId)
locate = applyLocate HL.locate

-- | Locate an element, returning it or the locate error.
locateFromElm :: forall loc es. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => ElementId -> loc -> Eff es (Either LocateException ElementId)
locateFromElm el = applyLocate (\la opts -> HL.locateFromElement la opts el)

-- | Locate an element, returning it or the locate error.
locateAll :: forall loc es. (Locatable loc [ElementId], WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => loc -> Eff es (Either LocateException [ElementId])
locateAll = applyLocate HL.locateAll

-- | Locate an element, returning it or the locate error.
locateAllFromElm :: forall loc es. (Locatable loc [ElementId], WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => ElementId -> loc -> Eff es (Either LocateException [ElementId])
locateAllFromElm el = applyLocate (\la opts -> HL.locateAllFromElement la opts el)

-- https://hackage-content.haskell.org/package/base-4.22.0.0/docs/Control-Exception.html#g:2
shadowRoot :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => loc -> Eff es (Either ActionException ShadowRootElementId)
shadowRoot shadowLoc =
  CNW.runLocElmAction elmActions (pure . Right) shadowLoc
    >>= bindRight (fmap Right . getElementShadowRoot)

locateFromShadowElement :: forall es. (WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => Locator -> Locator -> Eff es (Either ActionException ElementId)
locateFromShadowElement shadowLoc loc = do
  opts <- ask
  shadowRoot shadowLoc
    >>= bindRight \sroot -> first fromLocateException <$> HL.locateFromShadowElement locActions opts sroot loc

locateAllFromShadowElement :: forall es. (WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => Locator -> Locator -> Eff es (Either ActionException [ElementId])
locateAllFromShadowElement shadowLoc loc = do
  opts <- ask @LocateOpts
  shadowRoot shadowLoc
    >>= bindRight \sroot -> first fromLocateException <$> HL.locateAllFromShadowElement locActions opts sroot loc

-- | Locate an element and click it, signalling any failure via 'Error'.
click :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Error ActionException :> es, Reader LocateOpts :> es, Logger :> es) => loc -> Eff es ()
click = locAction elementClick

-- | Locate an element and clear it, signalling any failure via 'Error'.
clear :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es ()
clear = locAction elementClear

-- | Locate an element and send keys to it, signalling any failure via 'Error'.
sendKeys :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es ()
sendKeys loc keys = locAction (`elementSendKeys` keys) loc

-- | Locate an element and take a screenshot of it, signalling any failure via 'Error'.
screenshot :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
screenshot = locAction takeElementScreenshot

-- | Locate an element and check whether it is selected, signalling any failure via 'Error'.
isSelected :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Bool
isSelected = locAction isElementSelected

-- | Locate an element and get one of its attributes, signalling any failure via 'Error'.
getAttribute :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es (Maybe Text)
getAttribute loc name = locAction (`getElementAttribute` name) loc

-- | Locate an element and get one of its properties, signalling any failure via 'Error'.
getProperty :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es (Maybe Value)
getProperty loc name = locAction (`getElementProperty` name) loc

-- | Locate an element and get one of its CSS values, signalling any failure via 'Error'.
getCssValue :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es Text
getCssValue loc prop = locAction (`getElementCssValue` prop) loc

-- | Locate an element and get its shadow root, signalling any failure via 'Error'.
getShadowRoot :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es ShadowRootElementId
getShadowRoot = locAction getElementShadowRoot

-- | Locate an element and get its text, signalling any failure via 'Error'.
getText :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
getText = locAction getElementText

-- | Locate an element and get its tag name, signalling any failure via 'Error'.
getTagName :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
getTagName = locAction getElementTagName

-- | Locate an element and get its bounding rectangle, signalling any failure via 'Error'.
getRect :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es WindowRect
getRect = locAction getElementRect

-- | Locate an element and check whether it is enabled, signalling any failure via 'Error'.
isEnabled :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Bool
isEnabled = locAction isElementEnabled

-- | Locate an element and get its computed role, signalling any failure via 'Error'.
getComputedRole :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
getComputedRole = locAction getElementComputedRole

-- | Locate an element and get its computed label, signalling any failure via 'Error'.
getComputedLabel :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
getComputedLabel = locAction getElementComputedLabel
