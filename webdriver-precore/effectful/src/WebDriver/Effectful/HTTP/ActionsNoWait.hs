-- |
-- Module: WebDriver.Effectful.HTTP.ActionsNoWait
-- Description: Effectful-style HTTP WebDriver actions without implicit waiting
--
-- Compound actions that locate an element and act on it in a single step,
-- signalling failures through the 'Error' effect.
module WebDriver.Effectful.HTTP.ActionsNoWait
  ( 
    -- * default opts
    defHttpOpts,
    
    -- * Locating
    locate',
    locate,
    locateFromElm',
    locateFromElm,
    locateAll',
    locateAll,
    locateAllFromElm',
    locateAllFromElm,

    -- * Shadow Root
    shadowRoot',
    shadowRoot,
    locateFromShadowElement',
    locateFromShadowElement,
    locateAllFromShadowElement',
    locateAllFromShadowElement,

    -- * Element Actions
    click',
    click,
    clear',
    clear,
    sendKeys',
    sendKeys,
    elementScreenshot',
    elementScreenshot,
    isSelected',
    isSelected,
    getAttribute',
    getAttribute,
    getProperty',
    getProperty,
    getCssValue',
    getCssValue,
    getShadowRoot',
    getShadowRoot,
    getText',
    getText,
    getTagName',
    getTagName,
    getRect',
    getRect,
    isEnabled',
    isEnabled,
    getComputedRole',
    getComputedRole,
    getComputedLabel',
    getComputedLabel,

    -- * User Actions / Prompts
    performActions,
    releaseActions,

    -- * Extended Actions
    setValue',
    setValue,
  )
where

import Data.Aeson (Value, toJSON)
import Data.Bifunctor (Bifunctor (..))
import Data.Functor (void)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Dynamic (Error, throwError)
import Effectful.Exception (catch)
import Effectful.Reader.Static (Reader, ask)
import WebDriver.Effectful.HTTP.Base.Actions
  ( 
    elementClear,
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
    performActions,
    releaseActions,
    takeElementScreenshot,
  )
import WebDriver.Effectful.HTTP.Base.Effect (WebDriver)
import WebDriver.Effectful.Logger.Effect (Logger, logDebug)
import WebDriverPreCore.Extended.Common.Locatable (Locatable)
import WebDriverPreCore.Extended.Common.Locatable qualified as L
import WebDriverPreCore.Extended.Common.Locate (Locator)
import WebDriverPreCore.Extended.Common.Action (ActionException, fromNoWaitException)
import WebDriverPreCore.Extended.Common.NoWait (fromLocateException)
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
    Script (..),
    ShadowRootElementId,
    WindowRect,
  )
import WebDriverPreCore.Utils.Utils (bindRight, bindRight', throwLeft, txt)

-- | Default locate options for no-wait actions.
defHttpOpts :: LocateOpts
defHttpOpts =
  MkLocateOpts
    { extendedRoleLocation = ExtLocateNever,
      jsRecheckDisplayed = DisplayedCheckDisambiguateUnique,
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

elmActions :: (WebDriver :> es, Logger :> es, Show t) => CNW.ElmActionHandles (Eff es) ElementId LocateOpts t
elmActions =
  CNW.MKElmActionHandles
    { locate = locate',
      catch,
      trace = logDebug . txt
    }

applyLocate' :: forall loc es r. (Locatable loc r, WebDriver :> es, Logger :> es) => (LocateActions (Eff es) -> LocateOpts -> Locator -> Eff es (Either LocateException r)) -> LocateOpts -> loc -> Eff es (Either LocateException r)
applyLocate' locFn opts = L.applyLocate opts.mkDefaultLoc (locFn locActions opts)

withLocateOpts :: (Reader LocateOpts :> es) => (LocateOpts -> Eff es a) -> Eff es a
withLocateOpts f = ask @LocateOpts >>= f

locAction' :: forall es r loc. (Locatable loc ElementId, Error ActionException :> es, WebDriver :> es, Logger :> es) => LocateOpts -> (ElementId -> Eff es r) -> loc -> Eff es r
locAction' opts action loc =
  CNW.runLocElmAction' opts elmActions (fmap Right . action) loc >>= throwLeft throwError . first fromNoWaitException

-- | Set an element's @value@ property via JavaScript.
--
-- WebDriver has no command to set a property directly, so this assigns the
-- value in-page by passing the located element reference as a script
-- argument.
setElementValue :: (WebDriver :> es) => ElementId -> Text -> Eff es ()
setElementValue el value =
  void $ executeScript $ MkScript "arguments[0].value = arguments[1];" [toJSON el, toJSON value]

-- | Locate an element, returning it or the locate error.
locate' :: forall loc es. (Locatable loc ElementId, WebDriver :> es, Logger :> es) => LocateOpts -> loc -> Eff es (Either LocateException ElementId)
locate' = applyLocate' HL.locate

-- | Locate an element, returning it or the locate error.
locate :: forall loc es. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => loc -> Eff es (Either LocateException ElementId)
locate loc = withLocateOpts $ \opts -> locate' opts loc

-- | Locate an element from another element, returning it or the locate error.
locateFromElm' :: forall loc es. (Locatable loc ElementId, WebDriver :> es, Logger :> es) => LocateOpts -> ElementId -> loc -> Eff es (Either LocateException ElementId)
locateFromElm' opts el = applyLocate' (\la o -> HL.locateFromElement la o el) opts

-- | Locate an element from another element, returning it or the locate error.
locateFromElm :: forall loc es. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => ElementId -> loc -> Eff es (Either LocateException ElementId)
locateFromElm el loc = withLocateOpts $ \opts -> locateFromElm' opts el loc

-- | Locate all matching elements, returning them or the locate error.
locateAll' :: forall loc es. (Locatable loc [ElementId], WebDriver :> es, Logger :> es) => LocateOpts -> loc -> Eff es (Either LocateException [ElementId])
locateAll' = applyLocate' HL.locateAll

-- | Locate all matching elements, returning them or the locate error.
locateAll :: forall loc es. (Locatable loc [ElementId], WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => loc -> Eff es (Either LocateException [ElementId])
locateAll loc = withLocateOpts $ \opts -> locateAll' opts loc

-- | Locate all matching elements from another element, returning them or the locate error.
locateAllFromElm' :: forall loc es. (Locatable loc [ElementId], WebDriver :> es, Logger :> es) => LocateOpts -> ElementId -> loc -> Eff es (Either LocateException [ElementId])
locateAllFromElm' opts el = applyLocate' (\la o -> HL.locateAllFromElement la o el) opts

-- | Locate all matching elements from another element, returning them or the locate error.
locateAllFromElm :: forall loc es. (Locatable loc [ElementId], WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => ElementId -> loc -> Eff es (Either LocateException [ElementId])
locateAllFromElm el loc = withLocateOpts $ \opts -> locateAllFromElm' opts el loc

-- https://hackage-content.haskell.org/package/base-4.22.0.0/docs/Control-Exception.html#g:2
shadowRoot' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es) => LocateOpts -> loc -> Eff es (Either ActionException ShadowRootElementId)
shadowRoot' opts shadowLoc =
  CNW.runLocElmAction' opts elmActions (pure . Right) shadowLoc
    >>= bindRight' fromNoWaitException (fmap Right . getElementShadowRoot)

-- https://hackage-content.haskell.org/package/base-4.22.0.0/docs/Control-Exception.html#g:2
shadowRoot :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => loc -> Eff es (Either ActionException ShadowRootElementId)
shadowRoot shadowLoc = withLocateOpts $ \opts -> shadowRoot' opts shadowLoc

locateFromShadowElement' :: forall es. (WebDriver :> es, Logger :> es) => LocateOpts -> Locator -> Locator -> Eff es (Either ActionException ElementId)
locateFromShadowElement' opts shadowLoc loc =
  shadowRoot' opts shadowLoc
    >>= bindRight \sroot -> first (fromNoWaitException . fromLocateException) <$> HL.locateFromShadowElement locActions opts sroot loc

locateFromShadowElement :: forall es. (WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => Locator -> Locator -> Eff es (Either ActionException ElementId)
locateFromShadowElement shadowLoc loc = withLocateOpts $ \opts -> locateFromShadowElement' opts shadowLoc loc

locateAllFromShadowElement' :: forall es. (WebDriver :> es, Logger :> es) => LocateOpts -> Locator -> Locator -> Eff es (Either ActionException [ElementId])
locateAllFromShadowElement' opts shadowLoc loc =
  shadowRoot' opts shadowLoc
    >>= bindRight \sroot -> first (fromNoWaitException . fromLocateException) <$> HL.locateAllFromShadowElement locActions opts sroot loc

locateAllFromShadowElement :: forall es. (WebDriver :> es, Logger :> es, Reader LocateOpts :> es) => Locator -> Locator -> Eff es (Either ActionException [ElementId])
locateAllFromShadowElement shadowLoc loc = withLocateOpts $ \opts -> locateAllFromShadowElement' opts shadowLoc loc

-- | Locate an element and click it, signalling any failure via 'Error'.
click' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Error ActionException :> es, Logger :> es) => LocateOpts -> loc -> Eff es ()
click' opts = locAction' opts elementClick

-- | Locate an element and click it, signalling any failure via 'Error'.
click :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Error ActionException :> es, Reader LocateOpts :> es, Logger :> es) => loc -> Eff es ()
click loc = withLocateOpts $ \opts -> click' opts loc

-- | Locate an element and clear it, signalling any failure via 'Error'.
clear' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es ()
clear' opts = locAction' opts elementClear

-- | Locate an element and clear it, signalling any failure via 'Error'.
clear :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es ()
clear loc = withLocateOpts $ \opts -> clear' opts loc

-- | Locate an element and send keys to it, signalling any failure via 'Error'.
sendKeys' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Text -> Eff es ()
sendKeys' opts loc keys = locAction' opts (`elementSendKeys` keys) loc

-- | Locate an element and send keys to it, signalling any failure via 'Error'.
sendKeys :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es ()
sendKeys loc keys = withLocateOpts $ \opts -> sendKeys' opts loc keys

-- | Locate an element and take a screenshot of it, signalling any failure via 'Error'.
elementScreenshot' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es Text
elementScreenshot' opts = locAction' opts takeElementScreenshot

-- | Locate an element and take a screenshot of it, signalling any failure via 'Error'.
elementScreenshot :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
elementScreenshot loc = withLocateOpts $ \opts -> elementScreenshot' opts loc

-- | Locate an element and check whether it is selected, signalling any failure via 'Error'.
isSelected' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es Bool
isSelected' opts = locAction' opts isElementSelected

-- | Locate an element and check whether it is selected, signalling any failure via 'Error'.
isSelected :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Bool
isSelected loc = withLocateOpts $ \opts -> isSelected' opts loc

-- | Locate an element and get one of its attributes, signalling any failure via 'Error'.
getAttribute' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Text -> Eff es (Maybe Text)
getAttribute' opts loc name = locAction' opts (`getElementAttribute` name) loc

-- | Locate an element and get one of its attributes, signalling any failure via 'Error'.
getAttribute :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es (Maybe Text)
getAttribute loc name = withLocateOpts $ \opts -> getAttribute' opts loc name

-- | Locate an element and get one of its properties, signalling any failure via 'Error'.
getProperty' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Text -> Eff es (Maybe Value)
getProperty' opts loc name = locAction' opts (`getElementProperty` name) loc

-- | Locate an element and get one of its properties, signalling any failure via 'Error'.
getProperty :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es (Maybe Value)
getProperty loc name = withLocateOpts $ \opts -> getProperty' opts loc name

-- | Locate an element and get one of its CSS values, signalling any failure via 'Error'.
getCssValue' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Text -> Eff es Text
getCssValue' opts loc prop = locAction' opts (`getElementCssValue` prop) loc

-- | Locate an element and get one of its CSS values, signalling any failure via 'Error'.
getCssValue :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es Text
getCssValue loc prop = withLocateOpts $ \opts -> getCssValue' opts loc prop

-- | Locate an element and get its shadow root, signalling any failure via 'Error'.
getShadowRoot' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es ShadowRootElementId
getShadowRoot' opts = locAction' opts getElementShadowRoot

-- | Locate an element and get its shadow root, signalling any failure via 'Error'.
getShadowRoot :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es ShadowRootElementId
getShadowRoot loc = withLocateOpts $ \opts -> getShadowRoot' opts loc

-- | Locate an element and get its text, signalling any failure via 'Error'.
getText' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es Text
getText' opts = locAction' opts getElementText

-- | Locate an element and get its text, signalling any failure via 'Error'.
getText :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
getText loc = withLocateOpts $ \opts -> getText' opts loc

-- | Locate an element and get its tag name, signalling any failure via 'Error'.
getTagName' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es Text
getTagName' opts = locAction' opts getElementTagName

-- | Locate an element and get its tag name, signalling any failure via 'Error'.
getTagName :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
getTagName loc = withLocateOpts $ \opts -> getTagName' opts loc

-- | Locate an element and get its bounding rectangle, signalling any failure via 'Error'.
getRect' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es WindowRect
getRect' opts = locAction' opts getElementRect

-- | Locate an element and get its bounding rectangle, signalling any failure via 'Error'.
getRect :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es WindowRect
getRect loc = withLocateOpts $ \opts -> getRect' opts loc

-- | Locate an element and check whether it is enabled, signalling any failure via 'Error'.
isEnabled' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es Bool
isEnabled' opts = locAction' opts isElementEnabled

-- | Locate an element and check whether it is enabled, signalling any failure via 'Error'.
isEnabled :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Bool
isEnabled loc = withLocateOpts $ \opts -> isEnabled' opts loc

-- | Locate an element and get its computed role, signalling any failure via 'Error'.
getComputedRole' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es Text
getComputedRole' opts = locAction' opts getElementComputedRole

-- | Locate an element and get its computed role, signalling any failure via 'Error'.
getComputedRole :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
getComputedRole loc = withLocateOpts $ \opts -> getComputedRole' opts loc

-- | Locate an element and get its computed label, signalling any failure via 'Error'.
getComputedLabel' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Eff es Text
getComputedLabel' opts = locAction' opts getElementComputedLabel

-- | Locate an element and get its computed label, signalling any failure via 'Error'.
getComputedLabel :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Eff es Text
getComputedLabel loc = withLocateOpts $ \opts -> getComputedLabel' opts loc

-- | Locate an element and set its value via JavaScript, signalling any failure via 'Error'.
setValue' :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es) => LocateOpts -> loc -> Text -> Eff es ()
setValue' opts loc value = locAction' opts (`setElementValue` value) loc

-- | Locate an element and set its value via JavaScript, signalling any failure via 'Error'.
setValue :: forall es loc. (Locatable loc ElementId, WebDriver :> es, Logger :> es, Error ActionException :> es, Reader LocateOpts :> es) => loc -> Text -> Eff es ()
setValue loc value = withLocateOpts $ \opts -> setValue' opts loc value
