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
  )
where

import Control.Exception (SomeException, toException)
import Data.Aeson (Value)
import Data.Bifunctor (first)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Dynamic (Error, handleError, throwError)
import Effectful.Exception (catch, throwIO)
import Effectful.Reader.Static (Reader, asks)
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
import WebDriver.Effectful.Logger.Effect (Logger, logDebug)
import WebDriver.Effectful.WaitPrimative qualified as WP
import WebDriverPreCore.Error (WebDriverException)
import WebDriverPreCore.Extended.Common.Action qualified as CA
import WebDriverPreCore.Extended.Common.Locatable (Locatable)
import WebDriverPreCore.Extended.Common.Locate (LocateException, Locator)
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
import WebDriverPreCore.Utils.Utils (txt)
import WebDriverPreCore.Utils.Wait qualified as W

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

-- | Wait options for the high-level actions.
data WaitOpts = MkWaitOpts
  { defaultTimeout :: Timeout,
    defaultPauseDuration :: Timeout
  }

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

-- | Run an action with retry, where the action reports failure by throwing an
-- 'Exception'. The 'retryable' predicate decides whether another attempt is
-- worthwhile; 'pauseDuration' is slept between attempts and 'timeout' bounds
-- the whole retry loop.
runRetry ::
  forall es r.
  (Logger :> es, WP.WaitPrimative :> es) =>
  (SomeException -> Bool) ->
  Text ->
  Timeout ->
  Timeout ->
  Eff es r ->
  Eff es (Either W.RetryException r)
runRetry retryable' desc timeout pauseDuration action =
  W.retry
    W.MkRetryParams
      { catch = catch,
        retryable = retryable',
        getMonotonicTime = WP.getMonotonicTime,
        delay = WP.sleep,
        trace = logDebug . txt,
        pauseDuration = pauseDuration,
        timeout = timeout,
        description = desc,
        action = action
      }

-- | Recover the final 'ActionException' from a failed retry loop.
actionExceptionFromTimeout :: W.RetryException -> CA.ActionException
actionExceptionFromTimeout = \case
  W.RetryTimout {lastException} -> CA.fromSomeException lastException
  W.UnexpectedException e -> CA.fromSomeException e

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

-- | 'retryThrow''' with a leading 'Timeout' that overrides 'defaultTimeout'.
retryThrow' ::
  forall loc es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Timeout ->
  (LocateOpts -> loc -> Eff es r) ->
  loc ->
  Eff es r
retryThrow' desc t act = runWithTimeout t $ \opts -> retryThrow'' desc opts act

-- | 'retryThrow''' reading the options from the 'Reader' effect.
retryThrow ::
  forall loc es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  (LocateOpts -> loc -> Eff es r) ->
  loc ->
  Eff es r
retryThrow desc act = runWithDefaults $ \opts -> retryThrow'' desc opts act

-- | Run an ActionsNoWait action that returns 'Either' 'ActionException' @r@,
-- retrying until timeout and signalling the final failure through the 'Error'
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

-- | Convert a session-level driver failure into an 'CA.ActionException' with a
-- 'CNW.SessionTarget', so the retry predicate in
-- "WebDriverPreCore.Extended.Common.Action" can classify it (no locator or
-- element is involved in these commands).
sessionTargetException :: WebDriverException -> CA.ActionException
sessionTargetException e = CA.DriverException e CNW.SessionTarget

-- | Run a non-locating 'WebDriver' action with retry, re-raising driver
-- failures as 'CA.ActionException' so they are classified by 'CA.retryable',
-- with explicit 'WaitOpts'.
retryBase'' ::
  forall es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  WaitOpts ->
  Eff es r ->
  Eff es r
retryBase'' desc opts action =
  runRetry
    CA.retryable
    desc
    opts.defaultTimeout
    opts.defaultPauseDuration
    (catch action (throwIO . toException . sessionTargetException))
    >>= either (throwError . actionExceptionFromTimeout) pure

-- | 'retryBase''' with a leading 'Timeout' that overrides 'defaultTimeout'.
retryBase' ::
  forall es r.
  (Error CA.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Text ->
  Timeout ->
  Eff es r ->
  Eff es r
retryBase' desc t action =
  asks @ActionsOpts (.waitOpts) >>= \opts -> retryBase'' desc (MkWaitOpts {defaultTimeout = t, defaultPauseDuration = opts.defaultPauseDuration}) action

-- | 'retryBase''' reading the options from the 'Reader' effect.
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
