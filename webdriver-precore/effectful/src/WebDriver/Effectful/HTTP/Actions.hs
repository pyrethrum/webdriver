-- |
-- Module: WebDriver.Effectful.HTTP.Actions
-- Description: High-level HTTP WebDriver actions with implicit waiting and retry
--
-- Compound actions built on "WebDriver.Effectful.HTTP.ActionsNoWait" that
-- locate an element and act on it, retrying retryable failures (see
-- "WebDriverPreCore.Extended.Common.Action") until a timeout is reached.
--
-- Three variants of each action are provided:
--
-- * @f@    — reads options from 'ActionsOpts' in the 'Reader' effect.
-- * @f'@   — takes a leading 'Timeout' that overrides 'defaultTimeout'.
-- * @f''@  — takes a leading 'Opts' (or 'WaitOpts' for the alert functions,
--   which do not locate), so any option may be overridden.
--
-- All actions, including the locate functions, signal the final failure as an
-- 'ActionException' through the 'Error' effect, as in
-- "WebDriver.Effectful.HTTP.ActionsNoWait".
--
-- In addition to the located actions above, this module re-exports the
-- non-locating operations from "WebDriver.Effectful.HTTP.Base.Actions"
-- unchanged ('navigateTo', 'getTitle', 'switchToFrame', 'addCookie',
-- 'performActions', 'takeScreenshot', 'acceptAlert', etc.). These take no
-- 'Locator' and never resolve or dereference an element, so there is no
-- locate-then-act race for the retry loop to fix: the retry here exists
-- solely to re-resolve a 'Locator' against the current DOM between attempts.
-- Many of these commands are also not idempotent — e.g. 'performActions' may
-- dispatch input events before reporting a failure, so re-sending a stale
-- payload would duplicate side effects rather than repair them. They are
-- therefore exposed as direct pass-throughs carrying only their original
-- @WebDriver :> es@ constraint, with no 'Timeout' / 'Opts' / 'Error'
-- involvement.
module WebDriver.Effectful.HTTP.Actions
  ( -- * Options
    WaitOpts (..),
    ActionsOpts (..),
    Opts (..),
    defActionsOpts,
    toOpts,
    toActionsOpts,

    -- * Locating
    locate'',
    locate',
    locate,
    locateFromElm'',
    locateFromElm',
    locateFromElm,
    locateAll'',
    locateAll',
    locateAll,
    locateAllFromElm'',
    locateAllFromElm',
    locateAllFromElm,

    -- * Shadow Root
    shadowRoot'',
    shadowRoot',
    shadowRoot,
    locateFromShadowElement'',
    locateFromShadowElement',
    locateFromShadowElement,
    locateAllFromShadowElement'',
    locateAllFromShadowElement',
    locateAllFromShadowElement,

    -- * Element Actions
    click'',
    click',
    click,
    clear'',
    clear',
    clear,
    sendKeys'',
    sendKeys',
    sendKeys,
    elementScreenshot'',
    elementScreenshot',
    elementScreenshot,
    isSelected'',
    isSelected',
    isSelected,
    getAttribute'',
    getAttribute',
    getAttribute,
    getProperty'',
    getProperty',
    getProperty,
    getCssValue'',
    getCssValue',
    getCssValue,
    getShadowRoot'',
    getShadowRoot',
    getShadowRoot,
    getText'',
    getText',
    getText,
    getTagName'',
    getTagName',
    getTagName,
    getRect'',
    getRect',
    getRect,
    isEnabled'',
    isEnabled',
    isEnabled,
    getComputedRole'',
    getComputedRole',
    getComputedRole,
    getComputedLabel'',
    getComputedLabel',
    getComputedLabel,
    setValue'',
    setValue',
    setValue,

    -- * Non-locating operations

    --
    -- Pass-throughs from "WebDriver.Effectful.HTTP.Base.Actions". These are
    -- re-exported unchanged: they do not locate an element, so the
    -- locate-and-retry machinery above does not apply (see the module
    -- description for why retrying them would be wrong).

    -- Root
    status,
    -- Session
    getTimeouts,
    setTimeouts,
    -- Navigation
    navigateTo,
    getCurrentUrl,
    back,
    forward,
    refresh,
    getTitle,
    -- Windows
    getWindowHandle,
    getWindowHandles,
    newWindow,
    closeWindow,
    switchToWindow'',
    switchToWindow',
    switchToWindow,
    getWindowRect,
    setWindowRect,
    maximizeWindow,
    minimizeWindow,
    fullScreenWindow,
    -- Frames
    switchToFrame'',
    switchToFrame',
    switchToFrame,
    switchToParentFrame,
    -- Page / Script
    getPageSource,
    executeScript,
    executeScriptAsync,
    -- Cookies
    addCookie,
    getAllCookies,
    getNamedCookie'',
    getNamedCookie',
    getNamedCookie,
    deleteCookie'',
    deleteCookie',
    deleteCookie,
    deleteAllCookies,
    -- User Actions / Prompts
    performActions,
    releaseActions,
    dismissAlert'',
    dismissAlert',
    dismissAlert,
    acceptAlert'',
    acceptAlert',
    acceptAlert,
    getAlertText'',
    getAlertText',
    getAlertText,
    sendAlertText'',
    sendAlertText',
    sendAlertText,
    -- Screenshots / Print
    takeScreenshot,
    printPage,
    -- Active Element
    getActiveElement'',
    getActiveElement',
    getActiveElement,

    -- * Convenience compound actions (locator lifters)

    -- locate
    locateByCSS,
    locateByCSS',
    locateByCSS'',
    locateByXPath,
    locateByXPath',
    locateByXPath'',
    locateByElmId,
    locateByElmId',
    locateByElmId'',
    locateByElmClass,
    locateByElmClass',
    locateByElmClass'',
    locateByElemClassStarts,
    locateByElemClassStarts',
    locateByElemClassStarts'',
    locateByAttribute,
    locateByAttribute',
    locateByAttribute'',
    locateByAttributeStarts,
    locateByAttributeStarts',
    locateByAttributeStarts'',
    locateByRoleName,
    locateByRoleName',
    locateByRoleName'',
    locateByLink,
    locateByLink',
    locateByLink'',

    -- shadowRoot
    shadowRootByCSS,
    shadowRootByCSS',
    shadowRootByCSS'',
    shadowRootByXPath,
    shadowRootByXPath',
    shadowRootByXPath'',
    shadowRootByElmId,
    shadowRootByElmId',
    shadowRootByElmId'',
    shadowRootByElmClass,
    shadowRootByElmClass',
    shadowRootByElmClass'',
    shadowRootByElemClassStarts,
    shadowRootByElemClassStarts',
    shadowRootByElemClassStarts'',
    shadowRootByAttribute,
    shadowRootByAttribute',
    shadowRootByAttribute'',
    shadowRootByAttributeStarts,
    shadowRootByAttributeStarts',
    shadowRootByAttributeStarts'',
    shadowRootByRoleName,
    shadowRootByRoleName',
    shadowRootByRoleName'',
    shadowRootByLink,
    shadowRootByLink',
    shadowRootByLink'',

    -- click
    clickByCSS,
    clickByCSS',
    clickByCSS'',
    clickByXPath,
    clickByXPath',
    clickByXPath'',
    clickByElmId,
    clickByElmId',
    clickByElmId'',
    clickByElmClass,
    clickByElmClass',
    clickByElmClass'',
    clickByElemClassStarts,
    clickByElemClassStarts',
    clickByElemClassStarts'',
    clickByAttribute,
    clickByAttribute',
    clickByAttribute'',
    clickByAttributeStarts,
    clickByAttributeStarts',
    clickByAttributeStarts'',
    clickByRoleName,
    clickByRoleName',
    clickByRoleName'',
    clickByLink,
    clickByLink',
    clickByLink'',

    -- clear
    clearByCSS,
    clearByCSS',
    clearByCSS'',
    clearByXPath,
    clearByXPath',
    clearByXPath'',
    clearByElmId,
    clearByElmId',
    clearByElmId'',
    clearByElmClass,
    clearByElmClass',
    clearByElmClass'',
    clearByElemClassStarts,
    clearByElemClassStarts',
    clearByElemClassStarts'',
    clearByAttribute,
    clearByAttribute',
    clearByAttribute'',
    clearByAttributeStarts,
    clearByAttributeStarts',
    clearByAttributeStarts'',
    clearByRoleName,
    clearByRoleName',
    clearByRoleName'',
    clearByLink,
    clearByLink',
    clearByLink'',

    -- sendKeys
    sendKeysByCSS,
    sendKeysByCSS',
    sendKeysByCSS'',
    sendKeysByXPath,
    sendKeysByXPath',
    sendKeysByXPath'',
    sendKeysByElmId,
    sendKeysByElmId',
    sendKeysByElmId'',
    sendKeysByElmClass,
    sendKeysByElmClass',
    sendKeysByElmClass'',
    sendKeysByElemClassStarts,
    sendKeysByElemClassStarts',
    sendKeysByElemClassStarts'',
    sendKeysByAttribute,
    sendKeysByAttribute',
    sendKeysByAttribute'',
    sendKeysByAttributeStarts,
    sendKeysByAttributeStarts',
    sendKeysByAttributeStarts'',
    sendKeysByRoleName,
    sendKeysByRoleName',
    sendKeysByRoleName'',
    sendKeysByLink,
    sendKeysByLink',
    sendKeysByLink'',

    -- elementScreenshot
    elementScreenshotByCSS,
    elementScreenshotByCSS',
    elementScreenshotByCSS'',
    elementScreenshotByXPath,
    elementScreenshotByXPath',
    elementScreenshotByXPath'',
    elementScreenshotByElmId,
    elementScreenshotByElmId',
    elementScreenshotByElmId'',
    elementScreenshotByElmClass,
    elementScreenshotByElmClass',
    elementScreenshotByElmClass'',
    elementScreenshotByElemClassStarts,
    elementScreenshotByElemClassStarts',
    elementScreenshotByElemClassStarts'',
    elementScreenshotByAttribute,
    elementScreenshotByAttribute',
    elementScreenshotByAttribute'',
    elementScreenshotByAttributeStarts,
    elementScreenshotByAttributeStarts',
    elementScreenshotByAttributeStarts'',
    elementScreenshotByRoleName,
    elementScreenshotByRoleName',
    elementScreenshotByRoleName'',
    elementScreenshotByLink,
    elementScreenshotByLink',
    elementScreenshotByLink'',

    -- isSelected
    isSelectedByCSS,
    isSelectedByCSS',
    isSelectedByCSS'',
    isSelectedByXPath,
    isSelectedByXPath',
    isSelectedByXPath'',
    isSelectedByElmId,
    isSelectedByElmId',
    isSelectedByElmId'',
    isSelectedByElmClass,
    isSelectedByElmClass',
    isSelectedByElmClass'',
    isSelectedByElemClassStarts,
    isSelectedByElemClassStarts',
    isSelectedByElemClassStarts'',
    isSelectedByAttribute,
    isSelectedByAttribute',
    isSelectedByAttribute'',
    isSelectedByAttributeStarts,
    isSelectedByAttributeStarts',
    isSelectedByAttributeStarts'',
    isSelectedByRoleName,
    isSelectedByRoleName',
    isSelectedByRoleName'',
    isSelectedByLink,
    isSelectedByLink',
    isSelectedByLink'',

    -- getAttribute
    getAttributeByCSS,
    getAttributeByCSS',
    getAttributeByCSS'',
    getAttributeByXPath,
    getAttributeByXPath',
    getAttributeByXPath'',
    getAttributeByElmId,
    getAttributeByElmId',
    getAttributeByElmId'',
    getAttributeByElmClass,
    getAttributeByElmClass',
    getAttributeByElmClass'',
    getAttributeByElemClassStarts,
    getAttributeByElemClassStarts',
    getAttributeByElemClassStarts'',
    getAttributeByAttribute,
    getAttributeByAttribute',
    getAttributeByAttribute'',
    getAttributeByAttributeStarts,
    getAttributeByAttributeStarts',
    getAttributeByAttributeStarts'',
    getAttributeByRoleName,
    getAttributeByRoleName',
    getAttributeByRoleName'',
    getAttributeByLink,
    getAttributeByLink',
    getAttributeByLink'',

    -- getProperty
    getPropertyByCSS,
    getPropertyByCSS',
    getPropertyByCSS'',
    getPropertyByXPath,
    getPropertyByXPath',
    getPropertyByXPath'',
    getPropertyByElmId,
    getPropertyByElmId',
    getPropertyByElmId'',
    getPropertyByElmClass,
    getPropertyByElmClass',
    getPropertyByElmClass'',
    getPropertyByElemClassStarts,
    getPropertyByElemClassStarts',
    getPropertyByElemClassStarts'',
    getPropertyByAttribute,
    getPropertyByAttribute',
    getPropertyByAttribute'',
    getPropertyByAttributeStarts,
    getPropertyByAttributeStarts',
    getPropertyByAttributeStarts'',
    getPropertyByRoleName,
    getPropertyByRoleName',
    getPropertyByRoleName'',
    getPropertyByLink,
    getPropertyByLink',
    getPropertyByLink'',

    -- getCssValue
    getCssValueByCSS,
    getCssValueByCSS',
    getCssValueByCSS'',
    getCssValueByXPath,
    getCssValueByXPath',
    getCssValueByXPath'',
    getCssValueByElmId,
    getCssValueByElmId',
    getCssValueByElmId'',
    getCssValueByElmClass,
    getCssValueByElmClass',
    getCssValueByElmClass'',
    getCssValueByElemClassStarts,
    getCssValueByElemClassStarts',
    getCssValueByElemClassStarts'',
    getCssValueByAttribute,
    getCssValueByAttribute',
    getCssValueByAttribute'',
    getCssValueByAttributeStarts,
    getCssValueByAttributeStarts',
    getCssValueByAttributeStarts'',
    getCssValueByRoleName,
    getCssValueByRoleName',
    getCssValueByRoleName'',
    getCssValueByLink,
    getCssValueByLink',
    getCssValueByLink'',

    -- getShadowRoot
    getShadowRootByCSS,
    getShadowRootByCSS',
    getShadowRootByCSS'',
    getShadowRootByXPath,
    getShadowRootByXPath',
    getShadowRootByXPath'',
    getShadowRootByElmId,
    getShadowRootByElmId',
    getShadowRootByElmId'',
    getShadowRootByElmClass,
    getShadowRootByElmClass',
    getShadowRootByElmClass'',
    getShadowRootByElemClassStarts,
    getShadowRootByElemClassStarts',
    getShadowRootByElemClassStarts'',
    getShadowRootByAttribute,
    getShadowRootByAttribute',
    getShadowRootByAttribute'',
    getShadowRootByAttributeStarts,
    getShadowRootByAttributeStarts',
    getShadowRootByAttributeStarts'',
    getShadowRootByRoleName,
    getShadowRootByRoleName',
    getShadowRootByRoleName'',
    getShadowRootByLink,
    getShadowRootByLink',
    getShadowRootByLink'',

    -- getText
    getTextByCSS,
    getTextByCSS',
    getTextByCSS'',
    getTextByXPath,
    getTextByXPath',
    getTextByXPath'',
    getTextByElmId,
    getTextByElmId',
    getTextByElmId'',
    getTextByElmClass,
    getTextByElmClass',
    getTextByElmClass'',
    getTextByElemClassStarts,
    getTextByElemClassStarts',
    getTextByElemClassStarts'',
    getTextByAttribute,
    getTextByAttribute',
    getTextByAttribute'',
    getTextByAttributeStarts,
    getTextByAttributeStarts',
    getTextByAttributeStarts'',
    getTextByRoleName,
    getTextByRoleName',
    getTextByRoleName'',
    getTextByLink,
    getTextByLink',
    getTextByLink'',

    -- getTagName
    getTagNameByCSS,
    getTagNameByCSS',
    getTagNameByCSS'',
    getTagNameByXPath,
    getTagNameByXPath',
    getTagNameByXPath'',
    getTagNameByElmId,
    getTagNameByElmId',
    getTagNameByElmId'',
    getTagNameByElmClass,
    getTagNameByElmClass',
    getTagNameByElmClass'',
    getTagNameByElemClassStarts,
    getTagNameByElemClassStarts',
    getTagNameByElemClassStarts'',
    getTagNameByAttribute,
    getTagNameByAttribute',
    getTagNameByAttribute'',
    getTagNameByAttributeStarts,
    getTagNameByAttributeStarts',
    getTagNameByAttributeStarts'',
    getTagNameByRoleName,
    getTagNameByRoleName',
    getTagNameByRoleName'',
    getTagNameByLink,
    getTagNameByLink',
    getTagNameByLink'',

    -- getRect
    getRectByCSS,
    getRectByCSS',
    getRectByCSS'',
    getRectByXPath,
    getRectByXPath',
    getRectByXPath'',
    getRectByElmId,
    getRectByElmId',
    getRectByElmId'',
    getRectByElmClass,
    getRectByElmClass',
    getRectByElmClass'',
    getRectByElemClassStarts,
    getRectByElemClassStarts',
    getRectByElemClassStarts'',
    getRectByAttribute,
    getRectByAttribute',
    getRectByAttribute'',
    getRectByAttributeStarts,
    getRectByAttributeStarts',
    getRectByAttributeStarts'',
    getRectByRoleName,
    getRectByRoleName',
    getRectByRoleName'',
    getRectByLink,
    getRectByLink',
    getRectByLink'',

    -- isEnabled
    isEnabledByCSS,
    isEnabledByCSS',
    isEnabledByCSS'',
    isEnabledByXPath,
    isEnabledByXPath',
    isEnabledByXPath'',
    isEnabledByElmId,
    isEnabledByElmId',
    isEnabledByElmId'',
    isEnabledByElmClass,
    isEnabledByElmClass',
    isEnabledByElmClass'',
    isEnabledByElemClassStarts,
    isEnabledByElemClassStarts',
    isEnabledByElemClassStarts'',
    isEnabledByAttribute,
    isEnabledByAttribute',
    isEnabledByAttribute'',
    isEnabledByAttributeStarts,
    isEnabledByAttributeStarts',
    isEnabledByAttributeStarts'',
    isEnabledByRoleName,
    isEnabledByRoleName',
    isEnabledByRoleName'',
    isEnabledByLink,
    isEnabledByLink',
    isEnabledByLink'',

    -- getComputedRole
    getComputedRoleByCSS,
    getComputedRoleByCSS',
    getComputedRoleByCSS'',
    getComputedRoleByXPath,
    getComputedRoleByXPath',
    getComputedRoleByXPath'',
    getComputedRoleByElmId,
    getComputedRoleByElmId',
    getComputedRoleByElmId'',
    getComputedRoleByElmClass,
    getComputedRoleByElmClass',
    getComputedRoleByElmClass'',
    getComputedRoleByElemClassStarts,
    getComputedRoleByElemClassStarts',
    getComputedRoleByElemClassStarts'',
    getComputedRoleByAttribute,
    getComputedRoleByAttribute',
    getComputedRoleByAttribute'',
    getComputedRoleByAttributeStarts,
    getComputedRoleByAttributeStarts',
    getComputedRoleByAttributeStarts'',
    getComputedRoleByRoleName,
    getComputedRoleByRoleName',
    getComputedRoleByRoleName'',
    getComputedRoleByLink,
    getComputedRoleByLink',
    getComputedRoleByLink'',

    -- getComputedLabel
    getComputedLabelByCSS,
    getComputedLabelByCSS',
    getComputedLabelByCSS'',
    getComputedLabelByXPath,
    getComputedLabelByXPath',
    getComputedLabelByXPath'',
    getComputedLabelByElmId,
    getComputedLabelByElmId',
    getComputedLabelByElmId'',
    getComputedLabelByElmClass,
    getComputedLabelByElmClass',
    getComputedLabelByElmClass'',
    getComputedLabelByElemClassStarts,
    getComputedLabelByElemClassStarts',
    getComputedLabelByElemClassStarts'',
    getComputedLabelByAttribute,
    getComputedLabelByAttribute',
    getComputedLabelByAttribute'',
    getComputedLabelByAttributeStarts,
    getComputedLabelByAttributeStarts',
    getComputedLabelByAttributeStarts'',
    getComputedLabelByRoleName,
    getComputedLabelByRoleName',
    getComputedLabelByRoleName'',
    getComputedLabelByLink,
    getComputedLabelByLink',
    getComputedLabelByLink'',

    -- setValue
    setValueByCSS,
    setValueByCSS',
    setValueByCSS'',
    setValueByXPath,
    setValueByXPath',
    setValueByXPath'',
    setValueByElmId,
    setValueByElmId',
    setValueByElmId'',
    setValueByElmClass,
    setValueByElmClass',
    setValueByElmClass'',
    setValueByElemClassStarts,
    setValueByElemClassStarts',
    setValueByElemClassStarts'',
    setValueByAttribute,
    setValueByAttribute',
    setValueByAttribute'',
    setValueByAttributeStarts,
    setValueByAttributeStarts',
    setValueByAttributeStarts'',
    setValueByRoleName,
    setValueByRoleName',
    setValueByRoleName'',
    setValueByLink,
    setValueByLink',
    setValueByLink''
  )
where

import Control.Exception (toException)
import Control.Monad ((>=>))
import Data.Aeson (Value)
import Data.Bifunctor (first)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Dynamic (Error, handleError, throwError)
import Effectful.Exception (throwIO)
import Effectful.Reader.Static (Reader, asks)
import WebDriver.Effectful.Common.Wait (WaitOpts (..), actionExceptionFromTimeout, retryBase'', runRetry)
import WebDriver.Effectful.HTTP.ActionsNoWait qualified as ANW
import WebDriver.Effectful.HTTP.Base.Actions
  ( addCookie,
    back,
    closeWindow,
    deleteAllCookies,
    executeScript,
    executeScriptAsync,
    forward,
    fullScreenWindow,
    getAllCookies,
    getCurrentUrl,
    getPageSource,
    getTimeouts,
    getTitle,
    getWindowHandle,
    getWindowHandles,
    getWindowRect,
    maximizeWindow,
    minimizeWindow,
    navigateTo,
    newWindow,
    performActions,
    printPage,
    refresh,
    releaseActions,
    setTimeouts,
    setWindowRect,
    status,
    switchToParentFrame,
    takeScreenshot,
  )
import WebDriver.Effectful.HTTP.Base.Actions qualified as BaseA
import WebDriver.Effectful.HTTP.Base.Effect (WebDriver)
import WebDriver.Effectful.Logger.Effect (Logger)
import WebDriver.Effectful.WaitPrimative qualified as WP
import WebDriverPreCore.Extended.Common.Action qualified as CA
import WebDriverPreCore.Extended.Common.Locatable (Locatable)
import WebDriverPreCore.Extended.Common.Locate (LocateException, Locator (..))
import WebDriverPreCore.Extended.Common.NoWait qualified as CNW
import WebDriverPreCore.Extended.HTTP.Locate
  ( ExtendedRoleLocateSingleton,
    LocateOpts (..),
    SingletonCardinality,
  )
import WebDriverPreCore.Extended.Locators (DisplayedCheck)
import WebDriverPreCore.HTTP.Protocol
  ( Cookie,
    ElementId,
    FrameReference,
    Handle,
    ShadowRootElementId,
    WindowRect,
  )
import WebDriverPreCore.Utils.Timeout (Timeout, milliseconds, seconds)
import Prelude
import WebDriverPreCore.Extended.LocatorLifters
  ( byAttribute,
    byAttributeStarts,
    byCSS,
    byElemClassStarts,
    byElmClass,
    byElmId,
    byLink,
    byRoleName,
    byXPath,
  )

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

-- | Reader environment for the high-level actions.
data ActionsOpts = MkActionsOpts
  { locateOpts :: LocateOpts,
    waitOpts :: WaitOpts
  }

-- | Explicit options bundle used by the double-primed actions. Unlike
-- 'ActionsOpts' it is not carried in a 'Reader' effect; its fields are the
-- flattened combination of 'LocateOpts' and 'WaitOpts'.
data Opts = MkOpts
  { jsRecheckDisplayed :: DisplayedCheck,
    extendedRoleLocation :: ExtendedRoleLocateSingleton,
    singletonCardinality :: SingletonCardinality,
    mkDefaultLoc :: Text -> Locator,
    defaultTimeout :: Timeout,
    defaultPauseDuration :: Timeout
  }

-- | Default options: no-wait HTTP locate options, a 10 second timeout and a
-- 100 millisecond pause between attempts.
defActionsOpts :: ActionsOpts
defActionsOpts =
  MkActionsOpts
    { locateOpts = ANW.defHttpOpts,
      waitOpts =
        MkWaitOpts
          { defaultTimeout = 10 * seconds,
            defaultPauseDuration = 100 * milliseconds
          }
    }

-- | Project the reader environment into an explicit 'Opts'.
toOpts :: ActionsOpts -> Opts
toOpts
  MkActionsOpts
    { locateOpts = MkLocateOpts {jsRecheckDisplayed, extendedRoleLocation, singletonCardinality, mkDefaultLoc},
      waitOpts = MkWaitOpts {defaultTimeout, defaultPauseDuration}
    } =
    MkOpts {jsRecheckDisplayed, extendedRoleLocation, singletonCardinality, mkDefaultLoc, defaultTimeout, defaultPauseDuration}

-- | Wrap an explicit 'Opts' back into a reader environment.
toActionsOpts :: Opts -> ActionsOpts
toActionsOpts MkOpts {jsRecheckDisplayed, extendedRoleLocation, singletonCardinality, mkDefaultLoc, defaultTimeout, defaultPauseDuration} =
  MkActionsOpts
    { locateOpts = MkLocateOpts {jsRecheckDisplayed, extendedRoleLocation, singletonCardinality, mkDefaultLoc},
      waitOpts = MkWaitOpts {defaultTimeout, defaultPauseDuration}
    }

-- | Project the locate properties out of an 'Opts'.
toLocateOpts :: Opts -> LocateOpts
toLocateOpts MkOpts {jsRecheckDisplayed, extendedRoleLocation, singletonCardinality, mkDefaultLoc} =
  MkLocateOpts {jsRecheckDisplayed, extendedRoleLocation, singletonCardinality, mkDefaultLoc}

-- | Override the default timeout of an 'Opts'.
setTimeout :: Timeout -> Opts -> Opts
setTimeout t MkOpts {jsRecheckDisplayed, extendedRoleLocation, singletonCardinality, mkDefaultLoc, defaultPauseDuration} =
  MkOpts {jsRecheckDisplayed, extendedRoleLocation, singletonCardinality, mkDefaultLoc, defaultTimeout = t, defaultPauseDuration}

-- ---------------------------------------------------------------------------
-- Retry helpers
-- ---------------------------------------------------------------------------

-- | Run an ActionsNoWait action that signals failure through the 'Error'
-- effect, retrying until timeout, with explicit 'Opts'.
retryThrow'' ::
  forall loc es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  Opts ->
  (LocateOpts -> loc -> Eff es r) ->
  loc ->
  Eff es r
retryThrow'' desc opts act loc =
  runRetry
    CA.retryable
    desc
    opts.defaultTimeout
    opts.defaultPauseDuration
    (handleError @CA.ActionException (\_ ex -> throwIO (toException ex)) (act (toLocateOpts opts) loc))
    >>= either (throwError . actionExceptionFromTimeout) pure

-- | 'retryThrow'' with a leading 'Timeout' that overrides 'defaultTimeout'.
retryThrow' ::
  forall loc es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Timeout ->
  (LocateOpts -> loc -> Eff es r) ->
  loc ->
  Eff es r
retryThrow' desc t act = runWithTimeout t $ \opts -> retryThrow'' desc opts act

-- | 'retryThrow' reading the options from the 'Reader' effect.
retryThrow ::
  forall loc es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  (LocateOpts -> loc -> Eff es r) ->
  loc ->
  Eff es r
retryThrow desc act = runWithDefaults $ \opts -> retryThrow'' desc opts act

-- | Run an ActionsNoWait action that returns 'Either' 'ActionException' @r@,
-- retrying until timeout and signaling the final failure through the 'Error'
-- effect, with explicit 'Opts'.
retryEitherThrow'' ::
  forall loc es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  Opts ->
  (LocateOpts -> loc -> Eff es (Either CA.ActionException r)) ->
  loc ->
  Eff es r
retryEitherThrow'' desc opts act =
  retryThrow'' desc opts \lo l -> act lo l >>= either throwError pure

-- | 'retryEitherThrow''' with a leading 'Timeout' that overrides
-- 'defaultTimeout'.
retryEitherThrow' ::
  forall loc es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Timeout ->
  (LocateOpts -> loc -> Eff es (Either CA.ActionException r)) ->
  loc ->
  Eff es r
retryEitherThrow' desc t act = runWithTimeout t $ \opts -> retryEitherThrow'' desc opts act

-- | 'retryEitherThrow''' reading the options from the 'Reader' effect.
retryEitherThrow ::
  forall loc es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  (LocateOpts -> loc -> Eff es (Either CA.ActionException r)) ->
  loc ->
  Eff es r
retryEitherThrow desc act = runWithDefaults $ \opts -> retryEitherThrow'' desc opts act

-- ---------------------------------------------------------------------------
-- Retry helpers for non-locating base actions
-- ---------------------------------------------------------------------------

-- | Run a non-locating 'WebDriver' action with retry, reading the 'WaitOpts'
-- from the 'Reader' 'ActionsOpts', with a leading 'Timeout' that overrides
-- 'defaultTimeout'.
retryBase' ::
  forall es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Timeout ->
  Eff es r ->
  Eff es r
retryBase' desc t action =
  asks @ActionsOpts (.waitOpts) >>= \opts -> retryBase'' desc (MkWaitOpts {defaultTimeout = t, defaultPauseDuration = opts.defaultPauseDuration}) action

-- | 'retryBase''' reading the options from the 'Reader' 'ActionsOpts'.
retryBase ::
  forall es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es r ->
  Eff es r
retryBase desc action =
  asks @ActionsOpts (.waitOpts) >>= \opts -> retryBase'' desc opts action

-- ---------------------------------------------------------------------------
-- Option plumbing (the three helpers, implemented in terms of each other)
-- ---------------------------------------------------------------------------

-- | Base helper: run an action with explicit 'Opts'. Used by the double-primed
-- functions.
runWithOpts :: Opts -> (Opts -> loc -> Eff es r) -> loc -> Eff es r
runWithOpts opts k = k opts

-- | Run an action with a leading 'Timeout' that overrides the default timeout,
-- reading the remaining options from the 'Reader'. Used by the single-primed
-- functions.
runWithTimeout ::
  forall loc es r.
  (Reader ActionsOpts :> es) =>
  Timeout ->
  (Opts -> loc -> Eff es r) ->
  loc ->
  Eff es r
runWithTimeout t k loc =
  asks @ActionsOpts toOpts >>= \opts -> runWithOpts (setTimeout t opts) k loc

-- | Run an action with the options read from the 'Reader'. Used by the
-- unprimed functions.
runWithDefaults ::
  forall loc es r.
  (Reader ActionsOpts :> es) =>
  (Opts -> loc -> Eff es r) ->
  loc ->
  Eff es r
runWithDefaults k loc =
  asks @ActionsOpts toOpts >>= \opts -> runWithTimeout opts.defaultTimeout k loc

fromLocException :: LocateException -> CA.ActionException
fromLocException = CA.fromNoWaitException . CNW.fromLocateException

fromLocExceptionM :: forall m a. (Monad m) => m (Either LocateException a) -> m (Either CA.ActionException a)
fromLocExceptionM = fmap (first fromLocException)

-- ---------------------------------------------------------------------------
-- Locating
-- ---------------------------------------------------------------------------

-- | Locate an element, retrying until it exists or the timeout elapses.
locate'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ElementId
locate'' opts = retryEitherThrow'' "locate" opts (\lo -> fromLocExceptionM . ANW.locate' lo)

locate' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ElementId
locate' t = retryEitherThrow' "locate" t (\lo -> fromLocExceptionM . ANW.locate' lo)

locate ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ElementId
locate = retryEitherThrow "locate" (\lo -> fromLocExceptionM . ANW.locate' lo)

-- | Locate an element from another element, retrying until it exists.
locateFromElm'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  ElementId ->
  loc ->
  Eff es ElementId
locateFromElm'' opts el = retryEitherThrow'' "locateFromElm" opts (\lo -> fromLocExceptionM . ANW.locateFromElm' lo el)

locateFromElm' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  ElementId ->
  loc ->
  Eff es ElementId
locateFromElm' t el = retryEitherThrow' "locateFromElm" t (\lo -> fromLocExceptionM . ANW.locateFromElm' lo el)

locateFromElm ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  ElementId ->
  loc ->
  Eff es ElementId
locateFromElm el = retryEitherThrow "locateFromElm" (\lo -> fromLocExceptionM . ANW.locateFromElm' lo el)

-- | Locate all matching elements, retrying until at least one exists.
locateAll'' ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es [ElementId]
locateAll'' opts = retryEitherThrow'' "locateAll" opts (\lo -> fromLocExceptionM . ANW.locateAll' lo)

locateAll' ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es [ElementId]
locateAll' t = retryEitherThrow' "locateAll" t (\lo -> fromLocExceptionM . ANW.locateAll' lo)

locateAll ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es [ElementId]
locateAll = retryEitherThrow "locateAll" (\lo -> fromLocExceptionM . ANW.locateAll' lo)

-- | Locate all matching elements from another element, retrying until at
-- least one exists.
locateAllFromElm'' ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  ElementId ->
  loc ->
  Eff es [ElementId]
locateAllFromElm'' opts el = retryEitherThrow'' "locateAllFromElm" opts (\lo -> fromLocExceptionM . ANW.locateAllFromElm' lo el)

locateAllFromElm' ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  ElementId ->
  loc ->
  Eff es [ElementId]
locateAllFromElm' t el = retryEitherThrow' "locateAllFromElm" t (\lo -> fromLocExceptionM . ANW.locateAllFromElm' lo el)

locateAllFromElm ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  ElementId ->
  loc ->
  Eff es [ElementId]
locateAllFromElm el = retryEitherThrow "locateAllFromElm" (\lo -> fromLocExceptionM . ANW.locateAllFromElm' lo el)

-- ---------------------------------------------------------------------------
-- Shadow Root
-- ---------------------------------------------------------------------------

shadowRoot'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ShadowRootElementId
shadowRoot'' opts = retryEitherThrow'' "shadowRoot" opts ANW.shadowRoot'

shadowRoot' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ShadowRootElementId
shadowRoot' t = retryEitherThrow' "shadowRoot" t ANW.shadowRoot'

shadowRoot ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ShadowRootElementId
shadowRoot = retryEitherThrow "shadowRoot" ANW.shadowRoot'

locateFromShadowElement'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Locator ->
  Locator ->
  Eff es ElementId
locateFromShadowElement'' opts shadowLoc = retryEitherThrow'' "locateFromShadowElement" opts (\lo -> ANW.locateFromShadowElement' lo shadowLoc)

locateFromShadowElement' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Locator ->
  Locator ->
  Eff es ElementId
locateFromShadowElement' t shadowLoc = retryEitherThrow' "locateFromShadowElement" t (\lo -> ANW.locateFromShadowElement' lo shadowLoc)

locateFromShadowElement ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Locator ->
  Locator ->
  Eff es ElementId
locateFromShadowElement shadowLoc = retryEitherThrow "locateFromShadowElement" (\lo -> ANW.locateFromShadowElement' lo shadowLoc)

locateAllFromShadowElement'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Locator ->
  Locator ->
  Eff es [ElementId]
locateAllFromShadowElement'' opts shadowLoc = retryEitherThrow'' "locateAllFromShadowElement" opts (\lo -> ANW.locateAllFromShadowElement' lo shadowLoc)

locateAllFromShadowElement' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Locator ->
  Locator ->
  Eff es [ElementId]
locateAllFromShadowElement' t shadowLoc = retryEitherThrow' "locateAllFromShadowElement" t (\lo -> ANW.locateAllFromShadowElement' lo shadowLoc)

locateAllFromShadowElement ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Locator ->
  Locator ->
  Eff es [ElementId]
locateAllFromShadowElement shadowLoc = retryEitherThrow "locateAllFromShadowElement" (\lo -> ANW.locateAllFromShadowElement' lo shadowLoc)

-- ---------------------------------------------------------------------------
-- Element Actions
-- ---------------------------------------------------------------------------

-- | Locate an element and click it, retrying until the action succeeds or the
-- timeout elapses.
click'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ()
click'' opts = retryThrow'' "click" opts ANW.click'

click' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ()
click' t = retryThrow' "click" t ANW.click'

click ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ()
click = retryThrow "click" ANW.click'

-- | Locate an element and clear it, retrying until the action succeeds.
clear'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ()
clear'' opts = retryThrow'' "clear" opts ANW.clear'

clear' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ()
clear' t = retryThrow' "clear" t ANW.clear'

clear ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ()
clear = retryThrow "clear" ANW.clear'

-- | Locate an element and send keys to it, retrying until the action succeeds.
sendKeys'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es ()
sendKeys'' opts loc keys = retryThrow'' "sendKeys" opts (\lo l -> ANW.sendKeys' lo l keys) loc

sendKeys' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es ()
sendKeys' t loc keys = retryThrow' "sendKeys" t (\lo l -> ANW.sendKeys' lo l keys) loc

sendKeys ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es ()
sendKeys loc keys = retryThrow "sendKeys" (\lo l -> ANW.sendKeys' lo l keys) loc

-- | Locate an element and take a screenshot of it, retrying until successful.
elementScreenshot'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
elementScreenshot'' opts = retryThrow'' "elementScreenshot" opts ANW.elementScreenshot'

elementScreenshot' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
elementScreenshot' t = retryThrow' "elementScreenshot" t ANW.elementScreenshot'

elementScreenshot ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
elementScreenshot = retryThrow "elementScreenshot" ANW.elementScreenshot'

-- | Locate an element and check whether it is selected, retrying until
-- successful.
isSelected'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Bool
isSelected'' opts = retryThrow'' "isSelected" opts ANW.isSelected'

isSelected' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Bool
isSelected' t = retryThrow' "isSelected" t ANW.isSelected'

isSelected ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Bool
isSelected = retryThrow "isSelected" ANW.isSelected'

-- | Locate an element and get one of its attributes, retrying until
-- successful.
getAttribute'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es (Maybe Text)
getAttribute'' opts loc name = retryThrow'' "getAttribute" opts (\lo l -> ANW.getAttribute' lo l name) loc

getAttribute' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es (Maybe Text)
getAttribute' t loc name = retryThrow' "getAttribute" t (\lo l -> ANW.getAttribute' lo l name) loc

getAttribute ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es (Maybe Text)
getAttribute loc name = retryThrow "getAttribute" (\lo l -> ANW.getAttribute' lo l name) loc

-- | Locate an element and get one of its properties, retrying until
-- successful.
getProperty'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es (Maybe Value)
getProperty'' opts loc name = retryThrow'' "getProperty" opts (\lo l -> ANW.getProperty' lo l name) loc

getProperty' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es (Maybe Value)
getProperty' t loc name = retryThrow' "getProperty" t (\lo l -> ANW.getProperty' lo l name) loc

getProperty ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es (Maybe Value)
getProperty loc name = retryThrow "getProperty" (\lo l -> ANW.getProperty' lo l name) loc

-- | Locate an element and get one of its CSS values, retrying until
-- successful.
getCssValue'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es Text
getCssValue'' opts loc prop = retryThrow'' "getCssValue" opts (\lo l -> ANW.getCssValue' lo l prop) loc

getCssValue' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es Text
getCssValue' t loc prop = retryThrow' "getCssValue" t (\lo l -> ANW.getCssValue' lo l prop) loc

getCssValue ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es Text
getCssValue loc prop = retryThrow "getCssValue" (\lo l -> ANW.getCssValue' lo l prop) loc

-- | Locate an element and get its shadow root, retrying until successful.
getShadowRoot'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ShadowRootElementId
getShadowRoot'' opts = retryThrow'' "getShadowRoot" opts ANW.getShadowRoot'

getShadowRoot' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ShadowRootElementId
getShadowRoot' t = retryThrow' "getShadowRoot" t ANW.getShadowRoot'

getShadowRoot ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ShadowRootElementId
getShadowRoot = retryThrow "getShadowRoot" ANW.getShadowRoot'

-- | Locate an element and get its text, retrying until successful.
getText'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
getText'' opts = retryThrow'' "getText" opts ANW.getText'

getText' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
getText' t = retryThrow' "getText" t ANW.getText'

getText ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
getText = retryThrow "getText" ANW.getText'

-- | Locate an element and get its tag name, retrying until successful.
getTagName'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
getTagName'' opts = retryThrow'' "getTagName" opts ANW.getTagName'

getTagName' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
getTagName' t = retryThrow' "getTagName" t ANW.getTagName'

getTagName ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
getTagName = retryThrow "getTagName" ANW.getTagName'

-- | Locate an element and get its bounding rectangle, retrying until
-- successful.
getRect'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es WindowRect
getRect'' opts = retryThrow'' "getRect" opts ANW.getRect'

getRect' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es WindowRect
getRect' t = retryThrow' "getRect" t ANW.getRect'

getRect ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es WindowRect
getRect = retryThrow "getRect" ANW.getRect'

-- | Locate an element and check whether it is enabled, retrying until
-- successful.
isEnabled'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Bool
isEnabled'' opts = retryThrow'' "isEnabled" opts ANW.isEnabled'

isEnabled' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Bool
isEnabled' t = retryThrow' "isEnabled" t ANW.isEnabled'

isEnabled ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Bool
isEnabled = retryThrow "isEnabled" ANW.isEnabled'

-- | Locate an element and get its computed role, retrying until successful.
getComputedRole'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
getComputedRole'' opts = retryThrow'' "getComputedRole" opts ANW.getComputedRole'

getComputedRole' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
getComputedRole' t = retryThrow' "getComputedRole" t ANW.getComputedRole'

getComputedRole ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
getComputedRole = retryThrow "getComputedRole" ANW.getComputedRole'

-- | Locate an element and get its computed label, retrying until successful.
getComputedLabel'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
getComputedLabel'' opts = retryThrow'' "getComputedLabel" opts ANW.getComputedLabel'

getComputedLabel' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
getComputedLabel' t = retryThrow' "getComputedLabel" t ANW.getComputedLabel'

getComputedLabel ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
getComputedLabel = retryThrow "getComputedLabel" ANW.getComputedLabel'

-- | Locate an element and set its value via JavaScript, retrying until the
-- action succeeds or the timeout elapses.
setValue'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es ()
setValue'' opts loc value = retryThrow'' "setValue" opts (\lo l -> ANW.setValue' lo l value) loc

setValue' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es ()
setValue' t loc value = retryThrow' "setValue" t (\lo l -> ANW.setValue' lo l value) loc

setValue ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es ()
setValue loc value = retryThrow "setValue" (\lo l -> ANW.setValue' lo l value) loc

-- ---------------------------------------------------------------------------
-- Alerts (retrying)
-- ---------------------------------------------------------------------------

-- | Dismiss a dialog, retrying on 'NoSuchAlert' until the timeout elapses,
-- with explicit 'WaitOpts'.
dismissAlert'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  Eff es ()
dismissAlert'' opts = retryBase'' "dismissAlert" opts BaseA.dismissAlert

-- | 'dismissAlert''' with a leading 'Timeout' that overrides 'defaultTimeout'.
dismissAlert' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Eff es ()
dismissAlert' t = retryBase' "dismissAlert" t BaseA.dismissAlert

-- | 'dismissAlert''' reading the options from the 'Reader' effect.
dismissAlert ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Eff es ()
dismissAlert = retryBase "dismissAlert" BaseA.dismissAlert

-- | Accept a dialog, retrying on 'NoSuchAlert' until the timeout elapses,
-- with explicit 'WaitOpts'.
acceptAlert'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  Eff es ()
acceptAlert'' opts = retryBase'' "acceptAlert" opts BaseA.acceptAlert

-- | 'acceptAlert''' with a leading 'Timeout' that overrides 'defaultTimeout'.
acceptAlert' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Eff es ()
acceptAlert' t = retryBase' "acceptAlert" t BaseA.acceptAlert

-- | 'acceptAlert''' reading the options from the 'Reader' effect.
acceptAlert ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Eff es ()
acceptAlert = retryBase "acceptAlert" BaseA.acceptAlert

-- | Get the text of a dialog, retrying on 'NoSuchAlert' until the timeout
-- elapses, with explicit 'WaitOpts'.
getAlertText'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  Eff es Text
getAlertText'' opts = retryBase'' "getAlertText" opts BaseA.getAlertText

-- | 'getAlertText''' with a leading 'Timeout' that overrides 'defaultTimeout'.
getAlertText' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Eff es Text
getAlertText' t = retryBase' "getAlertText" t BaseA.getAlertText

-- | 'getAlertText''' reading the options from the 'Reader' effect.
getAlertText ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Eff es Text
getAlertText = retryBase "getAlertText" BaseA.getAlertText

-- | Send text to a dialog, retrying on 'NoSuchAlert' until the timeout
-- elapses, with explicit 'WaitOpts'.
sendAlertText'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  Text ->
  Eff es ()
sendAlertText'' opts prompt = retryBase'' "sendAlertText" opts (BaseA.sendAlertText prompt)

-- | 'sendAlertText''' with a leading 'Timeout' that overrides 'defaultTimeout'.
sendAlertText' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
sendAlertText' t prompt = retryBase' "sendAlertText" t (BaseA.sendAlertText prompt)

-- | 'sendAlertText''' reading the options from the 'Reader' effect.
sendAlertText ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
sendAlertText prompt = retryBase "sendAlertText" (BaseA.sendAlertText prompt)

-- ---------------------------------------------------------------------------
-- Window / frame / cookie / active-element retrying pass-throughs
-- ---------------------------------------------------------------------------

-- | Switch to a window handle, retrying on 'NoSuchWindow' until the timeout
-- elapses, with explicit 'WaitOpts'.
switchToWindow'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  Handle ->
  Eff es ()
switchToWindow'' opts handle = retryBase'' "switchToWindow" opts (BaseA.switchToWindow handle)

-- | 'switchToWindow''' with a leading 'Timeout' that overrides 'defaultTimeout'.
switchToWindow' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Handle ->
  Eff es ()
switchToWindow' t handle = retryBase' "switchToWindow" t (BaseA.switchToWindow handle)

-- | 'switchToWindow''' reading the options from the 'Reader' effect.
switchToWindow ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Handle ->
  Eff es ()
switchToWindow handle = retryBase "switchToWindow" (BaseA.switchToWindow handle)

-- | Switch to a frame, retrying on 'NoSuchFrame' until the timeout elapses,
-- with explicit 'WaitOpts'.
switchToFrame'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  FrameReference ->
  Eff es ()
switchToFrame'' opts ref = retryBase'' "switchToFrame" opts (BaseA.switchToFrame ref)

-- | 'switchToFrame''' with a leading 'Timeout' that overrides 'defaultTimeout'.
switchToFrame' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  FrameReference ->
  Eff es ()
switchToFrame' t ref = retryBase' "switchToFrame" t (BaseA.switchToFrame ref)

-- | 'switchToFrame''' reading the options from the 'Reader' effect.
switchToFrame ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  FrameReference ->
  Eff es ()
switchToFrame ref = retryBase "switchToFrame" (BaseA.switchToFrame ref)

-- | Get a named cookie, retrying on 'NoSuchCookie' until the timeout elapses,
-- with explicit 'WaitOpts'.
getNamedCookie'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  Text ->
  Eff es Cookie
getNamedCookie'' opts name = retryBase'' "getNamedCookie" opts (BaseA.getNamedCookie name)

-- | 'getNamedCookie''' with a leading 'Timeout' that overrides 'defaultTimeout'.
getNamedCookie' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Cookie
getNamedCookie' t name = retryBase' "getNamedCookie" t (BaseA.getNamedCookie name)

-- | 'getNamedCookie''' reading the options from the 'Reader' effect.
getNamedCookie ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Cookie
getNamedCookie name = retryBase "getNamedCookie" (BaseA.getNamedCookie name)

-- | Delete a named cookie, retrying on 'NoSuchCookie' until the timeout
-- elapses, with explicit 'WaitOpts'.
deleteCookie'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  Text ->
  Eff es ()
deleteCookie'' opts name = retryBase'' "deleteCookie" opts (BaseA.deleteCookie name)

-- | 'deleteCookie''' with a leading 'Timeout' that overrides 'defaultTimeout'.
deleteCookie' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
deleteCookie' t name = retryBase' "deleteCookie" t (BaseA.deleteCookie name)

-- | 'deleteCookie''' reading the options from the 'Reader' effect.
deleteCookie ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
deleteCookie name = retryBase "deleteCookie" (BaseA.deleteCookie name)

-- | Get the active element, retrying on 'NoSuchElement' until the timeout
-- elapses, with explicit 'WaitOpts'.
getActiveElement'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  WaitOpts ->
  Eff es ElementId
getActiveElement'' opts = retryBase'' "getActiveElement" opts BaseA.getActiveElement

-- | 'getActiveElement''' with a leading 'Timeout' that overrides
-- 'defaultTimeout'.
getActiveElement' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Eff es ElementId
getActiveElement' t = retryBase' "getActiveElement" t BaseA.getActiveElement

-- | 'getActiveElement''' reading the options from the 'Reader' effect.
getActiveElement ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Eff es ElementId
getActiveElement = retryBase "getActiveElement" BaseA.getActiveElement



-- ---------------------------------------------------------------------------
-- Convenience compound actions (locator lifters)
-- ---------------------------------------------------------------------------

--
-- Each single-element action has @...By<Lifter>@ variants that build the
-- 'Locator' with a smart constructor from
-- "WebDriverPreCore.Extended.Locators" via
-- "WebDriverPreCore.Extended.LocatorLifters", e.g.
-- @clickByCSS "#btn"@ is @click (CSS "#btn")@. The primed variants mirror
-- the action variants: the single-prime takes a leading 'Timeout' and the
-- double-prime takes a leading 'Opts'.

locateByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ElementId
locateByCSS = byCSS locate

locateByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ElementId
locateByCSS' = byCSS . locate'

locateByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ElementId
locateByCSS'' = byCSS . locate''

locateByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ElementId
locateByXPath = byXPath locate

locateByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ElementId
locateByXPath' = byXPath . locate'

locateByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ElementId
locateByXPath'' = byXPath . locate''

locateByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ElementId
locateByElmId = byElmId locate

locateByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ElementId
locateByElmId' = byElmId . locate'

locateByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ElementId
locateByElmId'' = byElmId . locate''

locateByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ElementId
locateByElmClass = byElmClass locate

locateByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ElementId
locateByElmClass' = byElmClass . locate'

locateByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ElementId
locateByElmClass'' = byElmClass . locate''

locateByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ElementId
locateByElemClassStarts = byElemClassStarts locate

locateByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ElementId
locateByElemClassStarts' = byElemClassStarts . locate'

locateByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ElementId
locateByElemClassStarts'' = byElemClassStarts . locate''

locateByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ElementId
locateByAttribute = byAttribute locate

locateByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ElementId
locateByAttribute' = byAttribute . locate'

locateByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ElementId
locateByAttribute'' = byAttribute . locate''

locateByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ElementId
locateByAttributeStarts = byAttributeStarts locate

locateByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ElementId
locateByAttributeStarts' = byAttributeStarts . locate'

locateByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ElementId
locateByAttributeStarts'' = byAttributeStarts . locate''

locateByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ElementId
locateByRoleName = byRoleName locate

locateByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ElementId
locateByRoleName' = byRoleName . locate'

locateByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ElementId
locateByRoleName'' = byRoleName . locate''

locateByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ElementId
locateByLink = byLink locate

locateByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ElementId
locateByLink' = byLink . locate'

locateByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ElementId
locateByLink'' = byLink . locate''

shadowRootByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
shadowRootByCSS = byCSS shadowRoot

shadowRootByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByCSS' = byCSS . shadowRoot'

shadowRootByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByCSS'' = byCSS . shadowRoot''

shadowRootByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
shadowRootByXPath = byXPath shadowRoot

shadowRootByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByXPath' = byXPath . shadowRoot'

shadowRootByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByXPath'' = byXPath . shadowRoot''

shadowRootByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
shadowRootByElmId = byElmId shadowRoot

shadowRootByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByElmId' = byElmId . shadowRoot'

shadowRootByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByElmId'' = byElmId . shadowRoot''

shadowRootByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
shadowRootByElmClass = byElmClass shadowRoot

shadowRootByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByElmClass' = byElmClass . shadowRoot'

shadowRootByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByElmClass'' = byElmClass . shadowRoot''

shadowRootByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
shadowRootByElemClassStarts = byElemClassStarts shadowRoot

shadowRootByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByElemClassStarts' = byElemClassStarts . shadowRoot'

shadowRootByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByElemClassStarts'' = byElemClassStarts . shadowRoot''

shadowRootByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByAttribute = byAttribute shadowRoot

shadowRootByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByAttribute' = byAttribute . shadowRoot'

shadowRootByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByAttribute'' = byAttribute . shadowRoot''

shadowRootByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByAttributeStarts = byAttributeStarts shadowRoot

shadowRootByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByAttributeStarts' = byAttributeStarts . shadowRoot'

shadowRootByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByAttributeStarts'' = byAttributeStarts . shadowRoot''

shadowRootByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
shadowRootByRoleName = byRoleName shadowRoot

shadowRootByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByRoleName' = byRoleName . shadowRoot'

shadowRootByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByRoleName'' = byRoleName . shadowRoot''

shadowRootByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
shadowRootByLink = byLink shadowRoot

shadowRootByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByLink' = byLink . shadowRoot'

shadowRootByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
shadowRootByLink'' = byLink . shadowRoot''

clickByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clickByCSS = byCSS click

clickByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clickByCSS' = byCSS . click'

clickByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clickByCSS'' = byCSS . click''

clickByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clickByXPath = byXPath click

clickByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clickByXPath' = byXPath . click'

clickByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clickByXPath'' = byXPath . click''

clickByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clickByElmId = byElmId click

clickByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clickByElmId' = byElmId . click'

clickByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clickByElmId'' = byElmId . click''

clickByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clickByElmClass = byElmClass click

clickByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clickByElmClass' = byElmClass . click'

clickByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clickByElmClass'' = byElmClass . click''

clickByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clickByElemClassStarts = byElemClassStarts click

clickByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clickByElemClassStarts' = byElemClassStarts . click'

clickByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clickByElemClassStarts'' = byElemClassStarts . click''

clickByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
clickByAttribute = byAttribute click

clickByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
clickByAttribute' = byAttribute . click'

clickByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
clickByAttribute'' = byAttribute . click''

clickByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
clickByAttributeStarts = byAttributeStarts click

clickByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
clickByAttributeStarts' = byAttributeStarts . click'

clickByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
clickByAttributeStarts'' = byAttributeStarts . click''

clickByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clickByRoleName = byRoleName click

clickByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clickByRoleName' = byRoleName . click'

clickByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clickByRoleName'' = byRoleName . click''

clickByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clickByLink = byLink click

clickByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clickByLink' = byLink . click'

clickByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clickByLink'' = byLink . click''

clearByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clearByCSS = byCSS clear

clearByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clearByCSS' = byCSS . clear'

clearByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clearByCSS'' = byCSS . clear''

clearByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clearByXPath = byXPath clear

clearByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clearByXPath' = byXPath . clear'

clearByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clearByXPath'' = byXPath . clear''

clearByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clearByElmId = byElmId clear

clearByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clearByElmId' = byElmId . clear'

clearByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clearByElmId'' = byElmId . clear''

clearByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clearByElmClass = byElmClass clear

clearByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clearByElmClass' = byElmClass . clear'

clearByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clearByElmClass'' = byElmClass . clear''

clearByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clearByElemClassStarts = byElemClassStarts clear

clearByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clearByElemClassStarts' = byElemClassStarts . clear'

clearByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clearByElemClassStarts'' = byElemClassStarts . clear''

clearByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
clearByAttribute = byAttribute clear

clearByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
clearByAttribute' = byAttribute . clear'

clearByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
clearByAttribute'' = byAttribute . clear''

clearByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
clearByAttributeStarts = byAttributeStarts clear

clearByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
clearByAttributeStarts' = byAttributeStarts . clear'

clearByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
clearByAttributeStarts'' = byAttributeStarts . clear''

clearByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clearByRoleName = byRoleName clear

clearByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clearByRoleName' = byRoleName . clear'

clearByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clearByRoleName'' = byRoleName . clear''

clearByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ()
clearByLink = byLink clear

clearByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ()
clearByLink' = byLink . clear'

clearByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ()
clearByLink'' = byLink . clear''

sendKeysByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
sendKeysByCSS = byCSS sendKeys

sendKeysByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
sendKeysByCSS' = byCSS . sendKeys'

sendKeysByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
sendKeysByCSS'' = byCSS . sendKeys''

sendKeysByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
sendKeysByXPath = byXPath sendKeys

sendKeysByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
sendKeysByXPath' = byXPath . sendKeys'

sendKeysByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
sendKeysByXPath'' = byXPath . sendKeys''

sendKeysByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
sendKeysByElmId = byElmId sendKeys

sendKeysByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
sendKeysByElmId' = byElmId . sendKeys'

sendKeysByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
sendKeysByElmId'' = byElmId . sendKeys''

sendKeysByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
sendKeysByElmClass = byElmClass sendKeys

sendKeysByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
sendKeysByElmClass' = byElmClass . sendKeys'

sendKeysByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
sendKeysByElmClass'' = byElmClass . sendKeys''

sendKeysByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
sendKeysByElemClassStarts = byElemClassStarts sendKeys

sendKeysByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
sendKeysByElemClassStarts' = byElemClassStarts . sendKeys'

sendKeysByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
sendKeysByElemClassStarts'' = byElemClassStarts . sendKeys''

sendKeysByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es ()
sendKeysByAttribute = byAttribute sendKeys

sendKeysByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es ()
sendKeysByAttribute' = byAttribute . sendKeys'

sendKeysByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es ()
sendKeysByAttribute'' = byAttribute . sendKeys''

sendKeysByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es ()
sendKeysByAttributeStarts = byAttributeStarts sendKeys

sendKeysByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es ()
sendKeysByAttributeStarts' = byAttributeStarts . sendKeys'

sendKeysByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es ()
sendKeysByAttributeStarts'' = byAttributeStarts . sendKeys''

sendKeysByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
sendKeysByRoleName = byRoleName sendKeys

sendKeysByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
sendKeysByRoleName' = byRoleName . sendKeys'

sendKeysByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
sendKeysByRoleName'' = byRoleName . sendKeys''

sendKeysByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
sendKeysByLink = byLink sendKeys

sendKeysByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
sendKeysByLink' = byLink . sendKeys'

sendKeysByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
sendKeysByLink'' = byLink . sendKeys''

elementScreenshotByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
elementScreenshotByCSS = byCSS elementScreenshot

elementScreenshotByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
elementScreenshotByCSS' = byCSS . elementScreenshot'

elementScreenshotByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
elementScreenshotByCSS'' = byCSS . elementScreenshot''

elementScreenshotByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
elementScreenshotByXPath = byXPath elementScreenshot

elementScreenshotByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
elementScreenshotByXPath' = byXPath . elementScreenshot'

elementScreenshotByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
elementScreenshotByXPath'' = byXPath . elementScreenshot''

elementScreenshotByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
elementScreenshotByElmId = byElmId elementScreenshot

elementScreenshotByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
elementScreenshotByElmId' = byElmId . elementScreenshot'

elementScreenshotByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
elementScreenshotByElmId'' = byElmId . elementScreenshot''

elementScreenshotByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
elementScreenshotByElmClass = byElmClass elementScreenshot

elementScreenshotByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
elementScreenshotByElmClass' = byElmClass . elementScreenshot'

elementScreenshotByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
elementScreenshotByElmClass'' = byElmClass . elementScreenshot''

elementScreenshotByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
elementScreenshotByElemClassStarts = byElemClassStarts elementScreenshot

elementScreenshotByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
elementScreenshotByElemClassStarts' = byElemClassStarts . elementScreenshot'

elementScreenshotByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
elementScreenshotByElemClassStarts'' = byElemClassStarts . elementScreenshot''

elementScreenshotByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
elementScreenshotByAttribute = byAttribute elementScreenshot

elementScreenshotByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
elementScreenshotByAttribute' = byAttribute . elementScreenshot'

elementScreenshotByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
elementScreenshotByAttribute'' = byAttribute . elementScreenshot''

elementScreenshotByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
elementScreenshotByAttributeStarts = byAttributeStarts elementScreenshot

elementScreenshotByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
elementScreenshotByAttributeStarts' = byAttributeStarts . elementScreenshot'

elementScreenshotByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
elementScreenshotByAttributeStarts'' = byAttributeStarts . elementScreenshot''

elementScreenshotByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
elementScreenshotByRoleName = byRoleName elementScreenshot

elementScreenshotByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
elementScreenshotByRoleName' = byRoleName . elementScreenshot'

elementScreenshotByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
elementScreenshotByRoleName'' = byRoleName . elementScreenshot''

elementScreenshotByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
elementScreenshotByLink = byLink elementScreenshot

elementScreenshotByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
elementScreenshotByLink' = byLink . elementScreenshot'

elementScreenshotByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
elementScreenshotByLink'' = byLink . elementScreenshot''

isSelectedByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isSelectedByCSS = byCSS isSelected

isSelectedByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isSelectedByCSS' = byCSS . isSelected'

isSelectedByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isSelectedByCSS'' = byCSS . isSelected''

isSelectedByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isSelectedByXPath = byXPath isSelected

isSelectedByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isSelectedByXPath' = byXPath . isSelected'

isSelectedByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isSelectedByXPath'' = byXPath . isSelected''

isSelectedByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isSelectedByElmId = byElmId isSelected

isSelectedByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isSelectedByElmId' = byElmId . isSelected'

isSelectedByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isSelectedByElmId'' = byElmId . isSelected''

isSelectedByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isSelectedByElmClass = byElmClass isSelected

isSelectedByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isSelectedByElmClass' = byElmClass . isSelected'

isSelectedByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isSelectedByElmClass'' = byElmClass . isSelected''

isSelectedByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isSelectedByElemClassStarts = byElemClassStarts isSelected

isSelectedByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isSelectedByElemClassStarts' = byElemClassStarts . isSelected'

isSelectedByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isSelectedByElemClassStarts'' = byElemClassStarts . isSelected''

isSelectedByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Bool
isSelectedByAttribute = byAttribute isSelected

isSelectedByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Bool
isSelectedByAttribute' = byAttribute . isSelected'

isSelectedByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Bool
isSelectedByAttribute'' = byAttribute . isSelected''

isSelectedByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Bool
isSelectedByAttributeStarts = byAttributeStarts isSelected

isSelectedByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Bool
isSelectedByAttributeStarts' = byAttributeStarts . isSelected'

isSelectedByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Bool
isSelectedByAttributeStarts'' = byAttributeStarts . isSelected''

isSelectedByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isSelectedByRoleName = byRoleName isSelected

isSelectedByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isSelectedByRoleName' = byRoleName . isSelected'

isSelectedByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isSelectedByRoleName'' = byRoleName . isSelected''

isSelectedByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isSelectedByLink = byLink isSelected

isSelectedByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isSelectedByLink' = byLink . isSelected'

isSelectedByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isSelectedByLink'' = byLink . isSelected''

getAttributeByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByCSS = byCSS getAttribute

getAttributeByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByCSS' = byCSS . getAttribute'

getAttributeByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByCSS'' = byCSS . getAttribute''

getAttributeByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByXPath = byXPath getAttribute

getAttributeByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByXPath' = byXPath . getAttribute'

getAttributeByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByXPath'' = byXPath . getAttribute''

getAttributeByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElmId = byElmId getAttribute

getAttributeByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElmId' = byElmId . getAttribute'

getAttributeByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElmId'' = byElmId . getAttribute''

getAttributeByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElmClass = byElmClass getAttribute

getAttributeByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElmClass' = byElmClass . getAttribute'

getAttributeByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElmClass'' = byElmClass . getAttribute''

getAttributeByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElemClassStarts = byElemClassStarts getAttribute

getAttributeByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElemClassStarts' = byElemClassStarts . getAttribute'

getAttributeByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByElemClassStarts'' = byElemClassStarts . getAttribute''

getAttributeByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByAttribute = byAttribute getAttribute

getAttributeByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByAttribute' = byAttribute . getAttribute'

getAttributeByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByAttribute'' = byAttribute . getAttribute''

getAttributeByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByAttributeStarts = byAttributeStarts getAttribute

getAttributeByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByAttributeStarts' = byAttributeStarts . getAttribute'

getAttributeByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByAttributeStarts'' = byAttributeStarts . getAttribute''

getAttributeByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByRoleName = byRoleName getAttribute

getAttributeByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByRoleName' = byRoleName . getAttribute'

getAttributeByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByRoleName'' = byRoleName . getAttribute''

getAttributeByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByLink = byLink getAttribute

getAttributeByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByLink' = byLink . getAttribute'

getAttributeByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Text)
getAttributeByLink'' = byLink . getAttribute''

getPropertyByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByCSS = byCSS getProperty

getPropertyByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByCSS' = byCSS . getProperty'

getPropertyByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByCSS'' = byCSS . getProperty''

getPropertyByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByXPath = byXPath getProperty

getPropertyByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByXPath' = byXPath . getProperty'

getPropertyByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByXPath'' = byXPath . getProperty''

getPropertyByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElmId = byElmId getProperty

getPropertyByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElmId' = byElmId . getProperty'

getPropertyByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElmId'' = byElmId . getProperty''

getPropertyByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElmClass = byElmClass getProperty

getPropertyByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElmClass' = byElmClass . getProperty'

getPropertyByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElmClass'' = byElmClass . getProperty''

getPropertyByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElemClassStarts = byElemClassStarts getProperty

getPropertyByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElemClassStarts' = byElemClassStarts . getProperty'

getPropertyByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByElemClassStarts'' = byElemClassStarts . getProperty''

getPropertyByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByAttribute = byAttribute getProperty

getPropertyByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByAttribute' = byAttribute . getProperty'

getPropertyByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByAttribute'' = byAttribute . getProperty''

getPropertyByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByAttributeStarts = byAttributeStarts getProperty

getPropertyByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByAttributeStarts' = byAttributeStarts . getProperty'

getPropertyByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByAttributeStarts'' = byAttributeStarts . getProperty''

getPropertyByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByRoleName = byRoleName getProperty

getPropertyByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByRoleName' = byRoleName . getProperty'

getPropertyByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByRoleName'' = byRoleName . getProperty''

getPropertyByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByLink = byLink getProperty

getPropertyByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByLink' = byLink . getProperty'

getPropertyByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es (Maybe Value)
getPropertyByLink'' = byLink . getProperty''

getCssValueByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getCssValueByCSS = byCSS getCssValue

getCssValueByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getCssValueByCSS' = byCSS . getCssValue'

getCssValueByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getCssValueByCSS'' = byCSS . getCssValue''

getCssValueByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getCssValueByXPath = byXPath getCssValue

getCssValueByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getCssValueByXPath' = byXPath . getCssValue'

getCssValueByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getCssValueByXPath'' = byXPath . getCssValue''

getCssValueByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getCssValueByElmId = byElmId getCssValue

getCssValueByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getCssValueByElmId' = byElmId . getCssValue'

getCssValueByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getCssValueByElmId'' = byElmId . getCssValue''

getCssValueByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getCssValueByElmClass = byElmClass getCssValue

getCssValueByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getCssValueByElmClass' = byElmClass . getCssValue'

getCssValueByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getCssValueByElmClass'' = byElmClass . getCssValue''

getCssValueByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getCssValueByElemClassStarts = byElemClassStarts getCssValue

getCssValueByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getCssValueByElemClassStarts' = byElemClassStarts . getCssValue'

getCssValueByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getCssValueByElemClassStarts'' = byElemClassStarts . getCssValue''

getCssValueByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es Text
getCssValueByAttribute = byAttribute getCssValue

getCssValueByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es Text
getCssValueByAttribute' = byAttribute . getCssValue'

getCssValueByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es Text
getCssValueByAttribute'' = byAttribute . getCssValue''

getCssValueByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es Text
getCssValueByAttributeStarts = byAttributeStarts getCssValue

getCssValueByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es Text
getCssValueByAttributeStarts' = byAttributeStarts . getCssValue'

getCssValueByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es Text
getCssValueByAttributeStarts'' = byAttributeStarts . getCssValue''

getCssValueByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getCssValueByRoleName = byRoleName getCssValue

getCssValueByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getCssValueByRoleName' = byRoleName . getCssValue'

getCssValueByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getCssValueByRoleName'' = byRoleName . getCssValue''

getCssValueByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getCssValueByLink = byLink getCssValue

getCssValueByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getCssValueByLink' = byLink . getCssValue'

getCssValueByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getCssValueByLink'' = byLink . getCssValue''

getShadowRootByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
getShadowRootByCSS = byCSS getShadowRoot

getShadowRootByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByCSS' = byCSS . getShadowRoot'

getShadowRootByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByCSS'' = byCSS . getShadowRoot''

getShadowRootByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
getShadowRootByXPath = byXPath getShadowRoot

getShadowRootByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByXPath' = byXPath . getShadowRoot'

getShadowRootByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByXPath'' = byXPath . getShadowRoot''

getShadowRootByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElmId = byElmId getShadowRoot

getShadowRootByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElmId' = byElmId . getShadowRoot'

getShadowRootByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElmId'' = byElmId . getShadowRoot''

getShadowRootByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElmClass = byElmClass getShadowRoot

getShadowRootByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElmClass' = byElmClass . getShadowRoot'

getShadowRootByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElmClass'' = byElmClass . getShadowRoot''

getShadowRootByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElemClassStarts = byElemClassStarts getShadowRoot

getShadowRootByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElemClassStarts' = byElemClassStarts . getShadowRoot'

getShadowRootByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByElemClassStarts'' = byElemClassStarts . getShadowRoot''

getShadowRootByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByAttribute = byAttribute getShadowRoot

getShadowRootByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByAttribute' = byAttribute . getShadowRoot'

getShadowRootByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByAttribute'' = byAttribute . getShadowRoot''

getShadowRootByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByAttributeStarts = byAttributeStarts getShadowRoot

getShadowRootByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByAttributeStarts' = byAttributeStarts . getShadowRoot'

getShadowRootByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByAttributeStarts'' = byAttributeStarts . getShadowRoot''

getShadowRootByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
getShadowRootByRoleName = byRoleName getShadowRoot

getShadowRootByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByRoleName' = byRoleName . getShadowRoot'

getShadowRootByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByRoleName'' = byRoleName . getShadowRoot''

getShadowRootByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es ShadowRootElementId
getShadowRootByLink = byLink getShadowRoot

getShadowRootByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByLink' = byLink . getShadowRoot'

getShadowRootByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es ShadowRootElementId
getShadowRootByLink'' = byLink . getShadowRoot''

getTextByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTextByCSS = byCSS getText

getTextByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTextByCSS' = byCSS . getText'

getTextByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTextByCSS'' = byCSS . getText''

getTextByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTextByXPath = byXPath getText

getTextByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTextByXPath' = byXPath . getText'

getTextByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTextByXPath'' = byXPath . getText''

getTextByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTextByElmId = byElmId getText

getTextByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTextByElmId' = byElmId . getText'

getTextByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTextByElmId'' = byElmId . getText''

getTextByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTextByElmClass = byElmClass getText

getTextByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTextByElmClass' = byElmClass . getText'

getTextByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTextByElmClass'' = byElmClass . getText''

getTextByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTextByElemClassStarts = byElemClassStarts getText

getTextByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTextByElemClassStarts' = byElemClassStarts . getText'

getTextByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTextByElemClassStarts'' = byElemClassStarts . getText''

getTextByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getTextByAttribute = byAttribute getText

getTextByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getTextByAttribute' = byAttribute . getText'

getTextByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getTextByAttribute'' = byAttribute . getText''

getTextByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getTextByAttributeStarts = byAttributeStarts getText

getTextByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getTextByAttributeStarts' = byAttributeStarts . getText'

getTextByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getTextByAttributeStarts'' = byAttributeStarts . getText''

getTextByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTextByRoleName = byRoleName getText

getTextByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTextByRoleName' = byRoleName . getText'

getTextByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTextByRoleName'' = byRoleName . getText''

getTextByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTextByLink = byLink getText

getTextByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTextByLink' = byLink . getText'

getTextByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTextByLink'' = byLink . getText''

getTagNameByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTagNameByCSS = byCSS getTagName

getTagNameByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTagNameByCSS' = byCSS . getTagName'

getTagNameByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTagNameByCSS'' = byCSS . getTagName''

getTagNameByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTagNameByXPath = byXPath getTagName

getTagNameByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTagNameByXPath' = byXPath . getTagName'

getTagNameByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTagNameByXPath'' = byXPath . getTagName''

getTagNameByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTagNameByElmId = byElmId getTagName

getTagNameByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTagNameByElmId' = byElmId . getTagName'

getTagNameByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTagNameByElmId'' = byElmId . getTagName''

getTagNameByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTagNameByElmClass = byElmClass getTagName

getTagNameByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTagNameByElmClass' = byElmClass . getTagName'

getTagNameByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTagNameByElmClass'' = byElmClass . getTagName''

getTagNameByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTagNameByElemClassStarts = byElemClassStarts getTagName

getTagNameByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTagNameByElemClassStarts' = byElemClassStarts . getTagName'

getTagNameByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTagNameByElemClassStarts'' = byElemClassStarts . getTagName''

getTagNameByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getTagNameByAttribute = byAttribute getTagName

getTagNameByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getTagNameByAttribute' = byAttribute . getTagName'

getTagNameByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getTagNameByAttribute'' = byAttribute . getTagName''

getTagNameByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getTagNameByAttributeStarts = byAttributeStarts getTagName

getTagNameByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getTagNameByAttributeStarts' = byAttributeStarts . getTagName'

getTagNameByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getTagNameByAttributeStarts'' = byAttributeStarts . getTagName''

getTagNameByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTagNameByRoleName = byRoleName getTagName

getTagNameByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTagNameByRoleName' = byRoleName . getTagName'

getTagNameByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTagNameByRoleName'' = byRoleName . getTagName''

getTagNameByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getTagNameByLink = byLink getTagName

getTagNameByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getTagNameByLink' = byLink . getTagName'

getTagNameByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getTagNameByLink'' = byLink . getTagName''

getRectByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es WindowRect
getRectByCSS = byCSS getRect

getRectByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es WindowRect
getRectByCSS' = byCSS . getRect'

getRectByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es WindowRect
getRectByCSS'' = byCSS . getRect''

getRectByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es WindowRect
getRectByXPath = byXPath getRect

getRectByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es WindowRect
getRectByXPath' = byXPath . getRect'

getRectByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es WindowRect
getRectByXPath'' = byXPath . getRect''

getRectByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es WindowRect
getRectByElmId = byElmId getRect

getRectByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es WindowRect
getRectByElmId' = byElmId . getRect'

getRectByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es WindowRect
getRectByElmId'' = byElmId . getRect''

getRectByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es WindowRect
getRectByElmClass = byElmClass getRect

getRectByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es WindowRect
getRectByElmClass' = byElmClass . getRect'

getRectByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es WindowRect
getRectByElmClass'' = byElmClass . getRect''

getRectByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es WindowRect
getRectByElemClassStarts = byElemClassStarts getRect

getRectByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es WindowRect
getRectByElemClassStarts' = byElemClassStarts . getRect'

getRectByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es WindowRect
getRectByElemClassStarts'' = byElemClassStarts . getRect''

getRectByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es WindowRect
getRectByAttribute = byAttribute getRect

getRectByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es WindowRect
getRectByAttribute' = byAttribute . getRect'

getRectByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es WindowRect
getRectByAttribute'' = byAttribute . getRect''

getRectByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es WindowRect
getRectByAttributeStarts = byAttributeStarts getRect

getRectByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es WindowRect
getRectByAttributeStarts' = byAttributeStarts . getRect'

getRectByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es WindowRect
getRectByAttributeStarts'' = byAttributeStarts . getRect''

getRectByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es WindowRect
getRectByRoleName = byRoleName getRect

getRectByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es WindowRect
getRectByRoleName' = byRoleName . getRect'

getRectByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es WindowRect
getRectByRoleName'' = byRoleName . getRect''

getRectByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es WindowRect
getRectByLink = byLink getRect

getRectByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es WindowRect
getRectByLink' = byLink . getRect'

getRectByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es WindowRect
getRectByLink'' = byLink . getRect''

isEnabledByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isEnabledByCSS = byCSS isEnabled

isEnabledByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isEnabledByCSS' = byCSS . isEnabled'

isEnabledByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isEnabledByCSS'' = byCSS . isEnabled''

isEnabledByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isEnabledByXPath = byXPath isEnabled

isEnabledByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isEnabledByXPath' = byXPath . isEnabled'

isEnabledByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isEnabledByXPath'' = byXPath . isEnabled''

isEnabledByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isEnabledByElmId = byElmId isEnabled

isEnabledByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isEnabledByElmId' = byElmId . isEnabled'

isEnabledByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isEnabledByElmId'' = byElmId . isEnabled''

isEnabledByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isEnabledByElmClass = byElmClass isEnabled

isEnabledByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isEnabledByElmClass' = byElmClass . isEnabled'

isEnabledByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isEnabledByElmClass'' = byElmClass . isEnabled''

isEnabledByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isEnabledByElemClassStarts = byElemClassStarts isEnabled

isEnabledByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isEnabledByElemClassStarts' = byElemClassStarts . isEnabled'

isEnabledByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isEnabledByElemClassStarts'' = byElemClassStarts . isEnabled''

isEnabledByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Bool
isEnabledByAttribute = byAttribute isEnabled

isEnabledByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Bool
isEnabledByAttribute' = byAttribute . isEnabled'

isEnabledByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Bool
isEnabledByAttribute'' = byAttribute . isEnabled''

isEnabledByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Bool
isEnabledByAttributeStarts = byAttributeStarts isEnabled

isEnabledByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Bool
isEnabledByAttributeStarts' = byAttributeStarts . isEnabled'

isEnabledByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Bool
isEnabledByAttributeStarts'' = byAttributeStarts . isEnabled''

isEnabledByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isEnabledByRoleName = byRoleName isEnabled

isEnabledByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isEnabledByRoleName' = byRoleName . isEnabled'

isEnabledByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isEnabledByRoleName'' = byRoleName . isEnabled''

isEnabledByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Bool
isEnabledByLink = byLink isEnabled

isEnabledByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Bool
isEnabledByLink' = byLink . isEnabled'

isEnabledByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Bool
isEnabledByLink'' = byLink . isEnabled''

getComputedRoleByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedRoleByCSS = byCSS getComputedRole

getComputedRoleByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedRoleByCSS' = byCSS . getComputedRole'

getComputedRoleByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedRoleByCSS'' = byCSS . getComputedRole''

getComputedRoleByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedRoleByXPath = byXPath getComputedRole

getComputedRoleByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedRoleByXPath' = byXPath . getComputedRole'

getComputedRoleByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedRoleByXPath'' = byXPath . getComputedRole''

getComputedRoleByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedRoleByElmId = byElmId getComputedRole

getComputedRoleByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedRoleByElmId' = byElmId . getComputedRole'

getComputedRoleByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedRoleByElmId'' = byElmId . getComputedRole''

getComputedRoleByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedRoleByElmClass = byElmClass getComputedRole

getComputedRoleByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedRoleByElmClass' = byElmClass . getComputedRole'

getComputedRoleByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedRoleByElmClass'' = byElmClass . getComputedRole''

getComputedRoleByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedRoleByElemClassStarts = byElemClassStarts getComputedRole

getComputedRoleByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedRoleByElemClassStarts' = byElemClassStarts . getComputedRole'

getComputedRoleByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedRoleByElemClassStarts'' = byElemClassStarts . getComputedRole''

getComputedRoleByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getComputedRoleByAttribute = byAttribute getComputedRole

getComputedRoleByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getComputedRoleByAttribute' = byAttribute . getComputedRole'

getComputedRoleByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getComputedRoleByAttribute'' = byAttribute . getComputedRole''

getComputedRoleByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getComputedRoleByAttributeStarts = byAttributeStarts getComputedRole

getComputedRoleByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getComputedRoleByAttributeStarts' = byAttributeStarts . getComputedRole'

getComputedRoleByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getComputedRoleByAttributeStarts'' = byAttributeStarts . getComputedRole''

getComputedRoleByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedRoleByRoleName = byRoleName getComputedRole

getComputedRoleByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedRoleByRoleName' = byRoleName . getComputedRole'

getComputedRoleByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedRoleByRoleName'' = byRoleName . getComputedRole''

getComputedRoleByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedRoleByLink = byLink getComputedRole

getComputedRoleByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedRoleByLink' = byLink . getComputedRole'

getComputedRoleByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedRoleByLink'' = byLink . getComputedRole''

getComputedLabelByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedLabelByCSS = byCSS getComputedLabel

getComputedLabelByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedLabelByCSS' = byCSS . getComputedLabel'

getComputedLabelByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedLabelByCSS'' = byCSS . getComputedLabel''

getComputedLabelByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedLabelByXPath = byXPath getComputedLabel

getComputedLabelByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedLabelByXPath' = byXPath . getComputedLabel'

getComputedLabelByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedLabelByXPath'' = byXPath . getComputedLabel''

getComputedLabelByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedLabelByElmId = byElmId getComputedLabel

getComputedLabelByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedLabelByElmId' = byElmId . getComputedLabel'

getComputedLabelByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedLabelByElmId'' = byElmId . getComputedLabel''

getComputedLabelByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedLabelByElmClass = byElmClass getComputedLabel

getComputedLabelByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedLabelByElmClass' = byElmClass . getComputedLabel'

getComputedLabelByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedLabelByElmClass'' = byElmClass . getComputedLabel''

getComputedLabelByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedLabelByElemClassStarts = byElemClassStarts getComputedLabel

getComputedLabelByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedLabelByElemClassStarts' = byElemClassStarts . getComputedLabel'

getComputedLabelByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedLabelByElemClassStarts'' = byElemClassStarts . getComputedLabel''

getComputedLabelByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getComputedLabelByAttribute = byAttribute getComputedLabel

getComputedLabelByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getComputedLabelByAttribute' = byAttribute . getComputedLabel'

getComputedLabelByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getComputedLabelByAttribute'' = byAttribute . getComputedLabel''

getComputedLabelByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es Text
getComputedLabelByAttributeStarts = byAttributeStarts getComputedLabel

getComputedLabelByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es Text
getComputedLabelByAttributeStarts' = byAttributeStarts . getComputedLabel'

getComputedLabelByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es Text
getComputedLabelByAttributeStarts'' = byAttributeStarts . getComputedLabel''

getComputedLabelByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedLabelByRoleName = byRoleName getComputedLabel

getComputedLabelByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedLabelByRoleName' = byRoleName . getComputedLabel'

getComputedLabelByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedLabelByRoleName'' = byRoleName . getComputedLabel''

getComputedLabelByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Eff es Text
getComputedLabelByLink = byLink getComputedLabel

getComputedLabelByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Eff es Text
getComputedLabelByLink' = byLink . getComputedLabel'

getComputedLabelByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Eff es Text
getComputedLabelByLink'' = byLink . getComputedLabel''

setValueByCSS ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
setValueByCSS = byCSS setValue

setValueByCSS' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
setValueByCSS' = byCSS . setValue'

setValueByCSS'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
setValueByCSS'' = byCSS . setValue''

setValueByXPath ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
setValueByXPath = byXPath setValue

setValueByXPath' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
setValueByXPath' = byXPath . setValue'

setValueByXPath'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
setValueByXPath'' = byXPath . setValue''

setValueByElmId ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
setValueByElmId = byElmId setValue

setValueByElmId' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
setValueByElmId' = byElmId . setValue'

setValueByElmId'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
setValueByElmId'' = byElmId . setValue''

setValueByElmClass ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
setValueByElmClass = byElmClass setValue

setValueByElmClass' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
setValueByElmClass' = byElmClass . setValue'

setValueByElmClass'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
setValueByElmClass'' = byElmClass . setValue''

setValueByElemClassStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
setValueByElemClassStarts = byElemClassStarts setValue

setValueByElemClassStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
setValueByElemClassStarts' = byElemClassStarts . setValue'

setValueByElemClassStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
setValueByElemClassStarts'' = byElemClassStarts . setValue''

setValueByAttribute ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es ()
setValueByAttribute = byAttribute setValue

setValueByAttribute' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es ()
setValueByAttribute' = byAttribute . setValue'

setValueByAttribute'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es ()
setValueByAttribute'' = byAttribute . setValue''

setValueByAttributeStarts ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Text ->
  Eff es ()
setValueByAttributeStarts = byAttributeStarts setValue

setValueByAttributeStarts' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Text ->
  Eff es ()
setValueByAttributeStarts' = byAttributeStarts . setValue'

setValueByAttributeStarts'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Text ->
  Eff es ()
setValueByAttributeStarts'' = byAttributeStarts . setValue''

setValueByRoleName ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
setValueByRoleName = byRoleName setValue

setValueByRoleName' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
setValueByRoleName' = byRoleName . setValue'

setValueByRoleName'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
setValueByRoleName'' = byRoleName . setValue''

setValueByLink ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Text ->
  Eff es ()
setValueByLink = byLink setValue

setValueByLink' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Text ->
  Text ->
  Eff es ()
setValueByLink' = byLink . setValue'

setValueByLink'' ::
  forall es.
  (WebDriver :> es, Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Text ->
  Text ->
  Eff es ()
setValueByLink'' = byLink . setValue''
