-- |
-- Module: WebDriver.Effectful.Common.Wait
-- Description: Effectful retry and wait combinators
--
-- Effectful wrappers around "WebDriverPreCore.Utils.Wait" that thread the
-- 'Logger' and 'WaitPrimative' effects, together with 'ActionException'-aware
-- retry helpers for non-locating commands (see
-- "WebDriverPreCore.Extended.Common.Action").
module WebDriver.Effectful.Common.Wait
  ( -- * Wait options
    WaitOpts (..),

    -- * Retry, signalling the final failure through 'Error'
    retryBase'',

    -- * Retry, returning 'Either' 'SomeException' ('Maybe' a)
    retryMaybe,
    retryMaybe',
    retryMaybe'',

    -- * Wait, predicate-based
    wait,
    wait',
    wait'',

    -- * Wait, Just-based
    waitJust,
    waitJust',
    waitJust'',

    -- * Low-level runners
    runRetry,
    runRetryOpt,
    runWait,
    runWaitJust,

    -- * Helpers
    actionExceptionFromTimeout,
  )
where

import Control.Exception (SomeException, toException)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Dynamic (Error, throwError)
import Effectful.Exception (catch, throwIO)
import Effectful.Reader.Static (Reader, ask)
import WebDriver.Effectful.Logger.Effect (Logger, logDebug)
import WebDriver.Effectful.WaitPrimative qualified as WP
import WebDriverPreCore.Error (WebDriverException)
import WebDriverPreCore.Extended.Common.Action qualified as CA
import WebDriverPreCore.Extended.Common.NoWait qualified as CNW
import WebDriverPreCore.Utils.Timeout (Timeout)
import WebDriverPreCore.Utils.Utils (txt)
import WebDriverPreCore.Utils.Wait qualified as W

-- | Wait options: the timeout that bounds a retry/wait loop and the pause
-- between attempts.
data WaitOpts = MkWaitOpts
  { defaultTimeout :: Timeout,
    defaultPauseDuration :: Timeout
  }

-- ---------------------------------------------------------------------------
-- Low-level runners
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

-- | 'runRetry' via 'W.retryOpt': a timeout yields 'Right' 'Nothing', success
-- yields 'Right' ('Just' r), and an unretryable exception yields 'Left' of
-- that exception.
runRetryOpt ::
  forall es r.
  (Logger :> es, WP.WaitPrimative :> es) =>
  (SomeException -> Bool) ->
  Text ->
  Timeout ->
  Timeout ->
  Eff es r ->
  Eff es (Either SomeException (Maybe r))
runRetryOpt retryable' desc timeout pauseDuration action =
  W.retryOpt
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

-- | Run an action repeatedly until 'complete' holds on its result.
runWait ::
  forall es a.
  (Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  Timeout ->
  Timeout ->
  (a -> Eff es Bool) ->
  Eff es a ->
  Eff es (Either W.TimoutException a)
runWait desc timeout pauseDuration complete action =
  W.wait
    W.MkWaitParams
      { getMonotonicTime = WP.getMonotonicTime,
        delay = WP.sleep,
        trace = logDebug . txt,
        pauseDuration = pauseDuration,
        timeout = timeout,
        description = desc,
        action = action,
        complete = complete
      }

-- | Run an action repeatedly until it returns 'Just'.
runWaitJust ::
  forall es a.
  (Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  Timeout ->
  Timeout ->
  Eff es (Maybe a) ->
  Eff es (Either W.TimoutException a)
runWaitJust desc timeout pauseDuration action =
  W.waitJust
    W.MkWaitJustParams
      { getMonotonicTime = WP.getMonotonicTime,
        delay = WP.sleep,
        trace = logDebug . txt,
        pauseDuration = pauseDuration,
        timeout = timeout,
        description = desc,
        action = action
      }

-- ---------------------------------------------------------------------------
-- ActionException-aware retry
-- ---------------------------------------------------------------------------

-- | Convert a session-level driver failure into an 'CA.ActionException' with a
-- 'CNW.SessionTarget', so the retry predicate in
-- "WebDriverPreCore.Extended.Common.Action" can classify it (no locator or
-- element is involved in these commands).
sessionTargetException :: WebDriverException -> CA.ActionException
sessionTargetException e = CA.DriverException e CNW.SessionTarget

-- | Recover the final 'CA.ActionException' from a failed retry loop.
actionExceptionFromTimeout :: W.RetryException -> CA.ActionException
actionExceptionFromTimeout = \case
  W.RetryTimout {lastException} -> CA.fromSomeException lastException
  W.UnexpectedException e -> CA.fromSomeException e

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

-- | 'retryBase' but returning 'Either' 'SomeException' ('Maybe' r) instead of
-- throwing through 'Error': 'Right' 'Nothing' on timeout, 'Right' ('Just' r)
-- on success, and 'Left' of the unretryable exception otherwise.
retryMaybe'' ::
  forall es r.
  (Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  WaitOpts ->
  Eff es r ->
  Eff es (Either SomeException (Maybe r))
retryMaybe'' desc opts action =
  runRetryOpt
    CA.retryable
    desc
    opts.defaultTimeout
    opts.defaultPauseDuration
    (catch action (throwIO . toException . sessionTargetException))

-- | 'retryMaybe''' with a leading 'Timeout' that overrides 'defaultTimeout'.
retryMaybe' ::
  forall es r.
  (Logger :> es, WP.WaitPrimative :> es, Reader WaitOpts :> es) =>
  Text ->
  Timeout ->
  Eff es r ->
  Eff es (Either SomeException (Maybe r))
retryMaybe' desc t action =
  ask @WaitOpts >>= \opts -> retryMaybe'' desc (MkWaitOpts {defaultTimeout = t, defaultPauseDuration = opts.defaultPauseDuration}) action

-- | 'retryMaybe''' reading the options from the 'Reader' effect.
retryMaybe ::
  forall es r.
  (Logger :> es, WP.WaitPrimative :> es, Reader WaitOpts :> es) =>
  Text ->
  Eff es r ->
  Eff es (Either SomeException (Maybe r))
retryMaybe desc action =
  ask @WaitOpts >>= \opts -> retryMaybe'' desc opts action

-- ---------------------------------------------------------------------------
-- Wait
-- ---------------------------------------------------------------------------

-- | Run an action repeatedly until 'complete' holds, with explicit 'WaitOpts'.
wait'' ::
  forall es a.
  (Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  WaitOpts ->
  (a -> Eff es Bool) ->
  Eff es a ->
  Eff es (Either W.TimoutException a)
wait'' desc opts complete action =
  runWait desc opts.defaultTimeout opts.defaultPauseDuration complete action

-- | 'wait''' with a leading 'Timeout' that overrides 'defaultTimeout'.
wait' ::
  forall es a.
  (Logger :> es, WP.WaitPrimative :> es, Reader WaitOpts :> es) =>
  Text ->
  Timeout ->
  (a -> Eff es Bool) ->
  Eff es a ->
  Eff es (Either W.TimoutException a)
wait' desc t complete action =
  ask @WaitOpts >>= \opts -> wait'' desc (MkWaitOpts {defaultTimeout = t, defaultPauseDuration = opts.defaultPauseDuration}) complete action

-- | 'wait''' reading the options from the 'Reader' effect.
wait ::
  forall es a.
  (Logger :> es, WP.WaitPrimative :> es, Reader WaitOpts :> es) =>
  Text ->
  (a -> Eff es Bool) ->
  Eff es a ->
  Eff es (Either W.TimoutException a)
wait desc complete action =
  ask @WaitOpts >>= \opts -> wait'' desc opts complete action

-- | Run an action repeatedly until it returns 'Just', with explicit 'WaitOpts'.
waitJust'' ::
  forall es a.
  (Logger :> es, WP.WaitPrimative :> es) =>
  Text ->
  WaitOpts ->
  Eff es (Maybe a) ->
  Eff es (Either W.TimoutException a)
waitJust'' desc opts action =
  runWaitJust desc opts.defaultTimeout opts.defaultPauseDuration action

-- | 'waitJust''' with a leading 'Timeout' that overrides 'defaultTimeout'.
waitJust' ::
  forall es a.
  (Logger :> es, WP.WaitPrimative :> es, Reader WaitOpts :> es) =>
  Text ->
  Timeout ->
  Eff es (Maybe a) ->
  Eff es (Either W.TimoutException a)
waitJust' desc t action =
  ask @WaitOpts >>= \opts -> waitJust'' desc (MkWaitOpts {defaultTimeout = t, defaultPauseDuration = opts.defaultPauseDuration}) action

-- | 'waitJust''' reading the options from the 'Reader' effect.
waitJust ::
  forall es a.
  (Logger :> es, WP.WaitPrimative :> es, Reader WaitOpts :> es) =>
  Text ->
  Eff es (Maybe a) ->
  Eff es (Either W.TimoutException a)
waitJust desc action =
  ask @WaitOpts >>= \opts -> waitJust'' desc opts action
