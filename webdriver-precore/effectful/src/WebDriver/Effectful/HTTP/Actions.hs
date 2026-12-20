-- |
-- Module: WebDriver.Effectful.HTTP.Actions
-- Description: High-level HTTP WebDriver actions with implicit waiting and retry
--
-- Compound actions built on "WebDriver.Effectful.HTTP.ActionsNoWait" that
-- locate an element and act on it, retrying retryable failures (see
-- "WebDriverPreCore.Extended.Common.NoWait") until a timeout is reached.
--
-- Three variants of each action are provided:
--
-- * @f@    — reads options from 'ActionsOpts' in the 'Reader' effect.
-- * @f'@   — takes a leading 'Timeout' that overrides 'defaultTimeout'.
-- * @f''@  — takes a leading 'Opts', so any option may be overridden.
--
-- All actions, including the locate functions, signal the final failure as an
-- 'ActionException' through the 'Error' effect, as in
-- "WebDriver.Effectful.HTTP.ActionsNoWait".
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
    screenshot'',
    screenshot',
    screenshot,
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
  )
where

import Control.Exception (SomeException, fromException, toException)
import Data.Aeson (Value)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Dynamic (Error, throwError, tryError)
import Effectful.Exception (catch, throwIO)
import Effectful.Reader.Static (Reader, asks)
import WebDriver.Effectful.HTTP.ActionsNoWait qualified as ANW
import WebDriver.Effectful.HTTP.Base.Effect (WebDriver)
import WebDriver.Effectful.Logger.Effect (Logger, logDebug)
import WebDriver.Effectful.WaitPrimative qualified as WP
import WebDriverPreCore.Extended.Common.Locatable (Locatable)
import WebDriverPreCore.Extended.Common.Locate (Locator)
import WebDriverPreCore.Extended.Common.NoWait qualified as CNW
import WebDriverPreCore.Extended.HTTP.Locate
  ( ExtendedRoleLocateSingleton,
    LocateOpts (..),
    SingletonCardinality,
  )
import WebDriverPreCore.Extended.Locators (DisplayedCheck)
import WebDriverPreCore.HTTP.Protocol
  ( ElementId,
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
  Eff es (Either W.RetryTimoutException r)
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
actionExceptionFromTimeout :: W.RetryTimoutException -> CNW.ActionException
actionExceptionFromTimeout = \case
  W.RetryTimout {lastException} -> fromMaybe (CNW.UnknownException lastException) (fromException lastException)
  W.UnexpectedException e -> fromMaybe (CNW.UnknownException e) (fromException e)

-- | Run an ActionsNoWait action that signals failure through the 'Error'
-- effect, retrying until timeout.
retryThrow ::
  forall loc es r.
  (Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  Opts ->
  (LocateOpts -> loc -> Eff es r) ->
  loc ->
  Eff es r
retryThrow desc opts act loc =
  runRetry
    CNW.retryable
    desc
    opts.defaultTimeout
    opts.defaultPauseDuration
    (tryError @CNW.ActionException (act (toLocateOpts opts) loc) >>= either (\(_, ex) -> throwIO (toException ex)) pure)
    >>= either (throwError . actionExceptionFromTimeout) pure

-- | Run an ActionsNoWait action that returns 'Either' 'ActionException' @r@,
-- retrying until timeout and signalling the final failure through the 'Error'
-- effect.
retryEitherThrow ::
  forall loc es r.
  (Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  Opts ->
  (LocateOpts -> loc -> Eff es (Either CNW.ActionException r)) ->
  loc ->
  Eff es r
retryEitherThrow desc opts act loc =
  runRetry
    CNW.retryable
    desc
    opts.defaultTimeout
    opts.defaultPauseDuration
    ( act (toLocateOpts opts) loc
        >>= either (\ex -> throwIO (toException ex)) pure
    )
    >>= either (throwError . actionExceptionFromTimeout) pure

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

-- ---------------------------------------------------------------------------
-- Locating
-- ---------------------------------------------------------------------------

-- | Locate an element, retrying until it exists or the timeout elapses.
locate'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ElementId
locate'' opts = retryEitherThrow "locate" opts (\lo l -> first CNW.fromLocateException <$> ANW.locate' lo l)

locate' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ElementId
locate' t = runWithTimeout t $ \opts -> retryEitherThrow "locate" opts (\lo l -> first CNW.fromLocateException <$> ANW.locate' lo l)

locate ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ElementId
locate = runWithDefaults $ \opts -> retryEitherThrow "locate" opts (\lo l -> first CNW.fromLocateException <$> ANW.locate' lo l)

-- | Locate an element from another element, retrying until it exists.
locateFromElm'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  ElementId ->
  loc ->
  Eff es ElementId
locateFromElm'' opts el = retryEitherThrow "locateFromElm" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateFromElm' lo el l)

locateFromElm' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  ElementId ->
  loc ->
  Eff es ElementId
locateFromElm' t el = runWithTimeout t $ \opts -> retryEitherThrow "locateFromElm" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateFromElm' lo el l)

locateFromElm ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  ElementId ->
  loc ->
  Eff es ElementId
locateFromElm el = runWithDefaults $ \opts -> retryEitherThrow "locateFromElm" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateFromElm' lo el l)

-- | Locate all matching elements, retrying until at least one exists.
locateAll'' ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es [ElementId]
locateAll'' opts = retryEitherThrow "locateAll" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateAll' lo l)

locateAll' ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es [ElementId]
locateAll' t = runWithTimeout t $ \opts -> retryEitherThrow "locateAll" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateAll' lo l)

locateAll ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es [ElementId]
locateAll = runWithDefaults $ \opts -> retryEitherThrow "locateAll" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateAll' lo l)

-- | Locate all matching elements from another element, retrying until at
-- least one exists.
locateAllFromElm'' ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  ElementId ->
  loc ->
  Eff es [ElementId]
locateAllFromElm'' opts el = retryEitherThrow "locateAllFromElm" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateAllFromElm' lo el l)

locateAllFromElm' ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  ElementId ->
  loc ->
  Eff es [ElementId]
locateAllFromElm' t el = runWithTimeout t $ \opts -> retryEitherThrow "locateAllFromElm" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateAllFromElm' lo el l)

locateAllFromElm ::
  forall loc es.
  (Locatable loc [ElementId], WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  ElementId ->
  loc ->
  Eff es [ElementId]
locateAllFromElm el = runWithDefaults $ \opts -> retryEitherThrow "locateAllFromElm" opts (\lo l -> first CNW.fromLocateException <$> ANW.locateAllFromElm' lo el l)

-- ---------------------------------------------------------------------------
-- Shadow Root
-- ---------------------------------------------------------------------------

shadowRoot'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ShadowRootElementId
shadowRoot'' opts = retryEitherThrow "shadowRoot" opts ANW.shadowRoot'

shadowRoot' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ShadowRootElementId
shadowRoot' t = runWithTimeout t $ \opts -> retryEitherThrow "shadowRoot" opts ANW.shadowRoot'

shadowRoot ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ShadowRootElementId
shadowRoot = runWithDefaults $ \opts -> retryEitherThrow "shadowRoot" opts ANW.shadowRoot'

locateFromShadowElement'' ::
  forall es.
  (WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Locator ->
  Locator ->
  Eff es ElementId
locateFromShadowElement'' opts shadowLoc = retryEitherThrow "locateFromShadowElement" opts (\lo l -> ANW.locateFromShadowElement' lo shadowLoc l)

locateFromShadowElement' ::
  forall es.
  (WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Locator ->
  Locator ->
  Eff es ElementId
locateFromShadowElement' t shadowLoc = runWithTimeout t $ \opts -> retryEitherThrow "locateFromShadowElement" opts (\lo l -> ANW.locateFromShadowElement' lo shadowLoc l)

locateFromShadowElement ::
  forall es.
  (WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Locator ->
  Locator ->
  Eff es ElementId
locateFromShadowElement shadowLoc = runWithDefaults $ \opts -> retryEitherThrow "locateFromShadowElement" opts (\lo l -> ANW.locateFromShadowElement' lo shadowLoc l)

locateAllFromShadowElement'' ::
  forall es.
  (WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  Locator ->
  Locator ->
  Eff es [ElementId]
locateAllFromShadowElement'' opts shadowLoc = retryEitherThrow "locateAllFromShadowElement" opts (\lo l -> ANW.locateAllFromShadowElement' lo shadowLoc l)

locateAllFromShadowElement' ::
  forall es.
  (WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  Locator ->
  Locator ->
  Eff es [ElementId]
locateAllFromShadowElement' t shadowLoc = runWithTimeout t $ \opts -> retryEitherThrow "locateAllFromShadowElement" opts (\lo l -> ANW.locateAllFromShadowElement' lo shadowLoc l)

locateAllFromShadowElement ::
  forall es.
  (WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Locator ->
  Locator ->
  Eff es [ElementId]
locateAllFromShadowElement shadowLoc = runWithDefaults $ \opts -> retryEitherThrow "locateAllFromShadowElement" opts (\lo l -> ANW.locateAllFromShadowElement' lo shadowLoc l)

-- ---------------------------------------------------------------------------
-- Element Actions
-- ---------------------------------------------------------------------------

-- | Locate an element and click it, retrying until the action succeeds or the
-- timeout elapses.
click'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ()
click'' opts = retryThrow "click" opts ANW.click'

click' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ()
click' t = runWithTimeout t $ \opts -> retryThrow "click" opts ANW.click'

click ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ()
click = runWithDefaults $ \opts -> retryThrow "click" opts ANW.click'

-- | Locate an element and clear it, retrying until the action succeeds.
clear'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ()
clear'' opts = retryThrow "clear" opts ANW.clear'

clear' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ()
clear' t = runWithTimeout t $ \opts -> retryThrow "clear" opts ANW.clear'

clear ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ()
clear = runWithDefaults $ \opts -> retryThrow "clear" opts ANW.clear'

-- | Locate an element and send keys to it, retrying until the action succeeds.
sendKeys'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es ()
sendKeys'' opts loc keys = retryThrow "sendKeys" opts (\lo l -> ANW.sendKeys' lo l keys) loc

sendKeys' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es ()
sendKeys' t loc keys = runWithTimeout t (\opts -> retryThrow "sendKeys" opts (\lo l -> ANW.sendKeys' lo l keys)) loc

sendKeys ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es ()
sendKeys loc keys = runWithDefaults (\opts -> retryThrow "sendKeys" opts (\lo l -> ANW.sendKeys' lo l keys)) loc

-- | Locate an element and take a screenshot of it, retrying until successful.
screenshot'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
screenshot'' opts = retryThrow "screenshot" opts ANW.screenshot'

screenshot' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
screenshot' t = runWithTimeout t $ \opts -> retryThrow "screenshot" opts ANW.screenshot'

screenshot ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
screenshot = runWithDefaults $ \opts -> retryThrow "screenshot" opts ANW.screenshot'

-- | Locate an element and check whether it is selected, retrying until
-- successful.
isSelected'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Bool
isSelected'' opts = retryThrow "isSelected" opts ANW.isSelected'

isSelected' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Bool
isSelected' t = runWithTimeout t $ \opts -> retryThrow "isSelected" opts ANW.isSelected'

isSelected ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Bool
isSelected = runWithDefaults $ \opts -> retryThrow "isSelected" opts ANW.isSelected'

-- | Locate an element and get one of its attributes, retrying until
-- successful.
getAttribute'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es (Maybe Text)
getAttribute'' opts loc name = retryThrow "getAttribute" opts (\lo l -> ANW.getAttribute' lo l name) loc

getAttribute' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es (Maybe Text)
getAttribute' t loc name = runWithTimeout t (\opts -> retryThrow "getAttribute" opts (\lo l -> ANW.getAttribute' lo l name)) loc

getAttribute ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es (Maybe Text)
getAttribute loc name = runWithDefaults (\opts -> retryThrow "getAttribute" opts (\lo l -> ANW.getAttribute' lo l name)) loc

-- | Locate an element and get one of its properties, retrying until
-- successful.
getProperty'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es (Maybe Value)
getProperty'' opts loc name = retryThrow "getProperty" opts (\lo l -> ANW.getProperty' lo l name) loc

getProperty' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es (Maybe Value)
getProperty' t loc name = runWithTimeout t (\opts -> retryThrow "getProperty" opts (\lo l -> ANW.getProperty' lo l name)) loc

getProperty ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es (Maybe Value)
getProperty loc name = runWithDefaults (\opts -> retryThrow "getProperty" opts (\lo l -> ANW.getProperty' lo l name)) loc

-- | Locate an element and get one of its CSS values, retrying until
-- successful.
getCssValue'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Text ->
  Eff es Text
getCssValue'' opts loc prop = retryThrow "getCssValue" opts (\lo l -> ANW.getCssValue' lo l prop) loc

getCssValue' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Text ->
  Eff es Text
getCssValue' t loc prop = runWithTimeout t (\opts -> retryThrow "getCssValue" opts (\lo l -> ANW.getCssValue' lo l prop)) loc

getCssValue ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Text ->
  Eff es Text
getCssValue loc prop = runWithDefaults (\opts -> retryThrow "getCssValue" opts (\lo l -> ANW.getCssValue' lo l prop)) loc

-- | Locate an element and get its shadow root, retrying until successful.
getShadowRoot'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es ShadowRootElementId
getShadowRoot'' opts = retryThrow "getShadowRoot" opts ANW.getShadowRoot'

getShadowRoot' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es ShadowRootElementId
getShadowRoot' t = runWithTimeout t $ \opts -> retryThrow "getShadowRoot" opts ANW.getShadowRoot'

getShadowRoot ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es ShadowRootElementId
getShadowRoot = runWithDefaults $ \opts -> retryThrow "getShadowRoot" opts ANW.getShadowRoot'

-- | Locate an element and get its text, retrying until successful.
getText'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
getText'' opts = retryThrow "getText" opts ANW.getText'

getText' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
getText' t = runWithTimeout t $ \opts -> retryThrow "getText" opts ANW.getText'

getText ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
getText = runWithDefaults $ \opts -> retryThrow "getText" opts ANW.getText'

-- | Locate an element and get its tag name, retrying until successful.
getTagName'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
getTagName'' opts = retryThrow "getTagName" opts ANW.getTagName'

getTagName' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
getTagName' t = runWithTimeout t $ \opts -> retryThrow "getTagName" opts ANW.getTagName'

getTagName ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
getTagName = runWithDefaults $ \opts -> retryThrow "getTagName" opts ANW.getTagName'

-- | Locate an element and get its bounding rectangle, retrying until
-- successful.
getRect'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es WindowRect
getRect'' opts = retryThrow "getRect" opts ANW.getRect'

getRect' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es WindowRect
getRect' t = runWithTimeout t $ \opts -> retryThrow "getRect" opts ANW.getRect'

getRect ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es WindowRect
getRect = runWithDefaults $ \opts -> retryThrow "getRect" opts ANW.getRect'

-- | Locate an element and check whether it is enabled, retrying until
-- successful.
isEnabled'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Bool
isEnabled'' opts = retryThrow "isEnabled" opts ANW.isEnabled'

isEnabled' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Bool
isEnabled' t = runWithTimeout t $ \opts -> retryThrow "isEnabled" opts ANW.isEnabled'

isEnabled ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Bool
isEnabled = runWithDefaults $ \opts -> retryThrow "isEnabled" opts ANW.isEnabled'

-- | Locate an element and get its computed role, retrying until successful.
getComputedRole'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
getComputedRole'' opts = retryThrow "getComputedRole" opts ANW.getComputedRole'

getComputedRole' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
getComputedRole' t = runWithTimeout t $ \opts -> retryThrow "getComputedRole" opts ANW.getComputedRole'

getComputedRole ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
getComputedRole = runWithDefaults $ \opts -> retryThrow "getComputedRole" opts ANW.getComputedRole'

-- | Locate an element and get its computed label, retrying until successful.
getComputedLabel'' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es) =>
  Opts ->
  loc ->
  Eff es Text
getComputedLabel'' opts = retryThrow "getComputedLabel" opts ANW.getComputedLabel'

getComputedLabel' ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  Timeout ->
  loc ->
  Eff es Text
getComputedLabel' t = runWithTimeout t $ \opts -> retryThrow "getComputedLabel" opts ANW.getComputedLabel'

getComputedLabel ::
  forall loc es.
  (Locatable loc ElementId, WebDriver :> es, Error CNW.ActionException :> es, Logger :> es, WP.WaitPrimative :> es, Reader ActionsOpts :> es) =>
  loc ->
  Eff es Text
getComputedLabel = runWithDefaults $ \opts -> retryThrow "getComputedLabel" opts ANW.getComputedLabel'
