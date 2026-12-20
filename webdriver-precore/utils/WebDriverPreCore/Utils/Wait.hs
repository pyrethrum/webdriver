module WebDriverPreCore.Utils.Wait
  ( TimoutException (..),
    RetryException (..),
    wait,
    waitOpt,
    waitJust,
    waitJustOpt,
    retry,
    retryOpt,
    WaitParams (..),
    WaitJustParams (..),
    RetryParams (..),
  )
where

import Control.Exception (displayException)
import Data.Maybe (fromJust, isJust)
import Data.Text (Text, pack)
import GHC.Stack (HasCallStack)
import UnliftIO (Exception, SomeException)
import WebDriverPreCore.Utils.Timeout (Timeout (..), describe)
import WebDriverPreCore.Utils.Utils (txt)
import Data.Function ((&))

data TimoutException = MkTimoutException
  { action :: Text,
    fullDescription :: Text,
    tryCount :: Word,
    timeout :: Timeout
  }
  deriving (Show, Eq)

instance Exception TimoutException

-- | Failure reported by 'retry': either the timeout was reached while the
-- action kept throwing retryable exceptions, or the action threw an exception
-- that 'retryable' did not consider retryable.
data RetryException
  = RetryTimout
      { action :: Text,
        fullDescription :: Text,
        tryCount :: Word,
        timeout :: Timeout,
        lastException :: SomeException
      }
  | UnexpectedException SomeException
  deriving (Show)

instance Exception RetryException

-- wait params
data WaitParams m a = MkWaitParams
  { getMonotonicTime :: m Double,
    delay :: Timeout -> m (),
    trace :: Text -> m (),
    pauseDuration :: Timeout,
    timeout :: Timeout,
    description :: Text,
    action :: m a,
    complete :: a -> m Bool
  }

-- wait

wait :: forall m a. (Monad m) => WaitParams m a -> m (Either TimoutException a)
wait MkWaitParams {..} =
  waitLoop
    MkWaitLoopParams
      { getMonotonicTime,
        delay,
        trace,
        pauseDuration,
        timeout,
        description,
        action,
        complete,
        failMessage = const timeoutMsg,
        onFail = \_ nTry -> pure . Left $ MkTimoutException {action = description, fullDescription = timeoutMsg nTry, tryCount = nTry, timeout}
      }
  where
    timeoutMsg :: Word -> Text
    timeoutMsg atmps =
      "Timed out waiting for: "
        <> description
        <> " after "
        <> txt atmps
        <> " attempts in "
        <> describe timeout
        <> "."

data WaitJustParams m a = MkWaitJustParams
  { getMonotonicTime :: m Double,
    delay :: Timeout -> m (),
    trace :: Text -> m (),
    pauseDuration :: Timeout,
    timeout :: Timeout,
    description :: Text,
    action :: m (Maybe a)
  }

-- | Like 'wait', but the action returns a 'Maybe' and completion is fixed to
-- 'isJust': the wait finishes with the value inside 'Just' and the 'complete'
-- field of the params is ignored.
waitJust :: (Monad m) => WaitJustParams m a -> m (Either TimoutException a)
waitJust MkWaitJustParams {..} =
  fmap fromJust
    <$> wait
      MkWaitParams
        { getMonotonicTime,
          delay,
          trace,
          pauseDuration,
          timeout,
          description,
          action,
          complete = pure . isJust
        }

hushM :: forall e m a. (Monad m) => m (Either e a) -> m (Maybe a)
hushM = fmap (either (const Nothing) Just)

-- | Like 'wait', but returns 'Nothing' on timeout instead of 'Left'.
waitOpt :: (Monad m) => WaitParams m a -> m (Maybe a)
waitOpt = hushM . wait

-- | Like 'waitJust', but returns 'Nothing' on timeout instead of 'Left'.
waitJustOpt :: (Monad m) => WaitJustParams m a -> m (Maybe a)
waitJustOpt = hushM . waitJust

-- retry
data RetryParams m a = MkRetryParams
  { catch :: forall b e. (HasCallStack, Exception e) => m b -> (e -> m b) -> m b,
    retryable :: SomeException -> Bool,
    getMonotonicTime :: m Double,
    delay :: Timeout -> m (),
    trace :: Text -> m (),
    pauseDuration :: Timeout,
    timeout :: Timeout,
    description :: Text,
    action :: m a
  }

retry :: forall m a. (Monad m) => RetryParams m a -> m (Either RetryException a)
retry MkRetryParams {..} = do
  result <-
    waitLoop
      MkWaitLoopParams
        { getMonotonicTime,
          delay,
          trace,
          pauseDuration,
          timeout,
          description,
          action = catch (Right <$> action) (pure . Left),
          complete = either (pure . not . retryable) (const (pure True)),
          failMessage = retryFailMessage,
          onFail = retryFail
        }
  pure $ case result of
    Left e -> Left e
    Right (Right a) -> Right a
    Right (Left e) -> Left $ UnexpectedException e
  where
    retryFailMessage :: Either SomeException a -> Word -> Text
    retryFailMessage r nTry =
      "Timed out retrying: "
        <> description
        <> " after "
        <> txt nTry
        <> " attempts in "
        <> describe timeout
        <> "; last exception: "
        <> either (pack . displayException) (const "") r

    retryFail :: Either SomeException a -> Word -> m (Either RetryException (Either SomeException a))
    retryFail r nTry =
      pure . Left $
        RetryTimout
          { action = description,
            fullDescription = retryFailMessage r nTry,
            tryCount = nTry,
            timeout,
            lastException =
              r & either id (const $ error "retry: timed out after a successful action")
          }

-- | Like 'retry', but a timeout yields 'Right' 'Nothing', success yields
-- 'Right' ('Just' a), and an unretryable exception is returned as 'Left' of
-- the original exception.
retryOpt :: (Monad m) => RetryParams m a -> m (Either SomeException (Maybe a))
retryOpt = fmap (either toResult (Right . Just)) . retry
  where
    toResult :: RetryException -> Either SomeException (Maybe a)
    toResult = \case
      RetryTimout {} -> Right Nothing
      UnexpectedException e -> Left e

-- | Retry loop shared by 'wait' and 'retry'. It runs 'action' until
-- 'complete' returns 'True' or the 'timeout' is exceeded. When the timeout is
-- reached the 'failMessage' is traced and the failure is delegated to
-- 'onFail'.
data WaitLoopParams m a e = MkWaitLoopParams
  { getMonotonicTime :: m Double,
    delay :: Timeout -> m (),
    trace :: Text -> m (),
    pauseDuration :: Timeout,
    timeout :: Timeout,
    description :: Text,
    action :: m a,
    complete :: a -> m Bool,
    failMessage :: a -> Word -> Text,
    onFail :: a -> Word -> m (Either e a)
  }

waitLoop :: forall m a e. (Monad m) => WaitLoopParams m a e -> m (Either e a)
waitLoop MkWaitLoopParams {..} =
  do
    trace $ "Waiting for: " <> description
    now <- getNow
    wait' $ now + timeout
  where
    getNow :: m Timeout
    getNow = MkTimeout . round . (* 1_000_000) <$> getMonotonicTime

    wait' :: Timeout -> m (Either e a)
    wait' maxTime = rewait 1
      where
        rewait :: Word -> m (Either e a)
        rewait nTry = do
          result <- action
          done <- complete result
          if done
            then pure $ Right result
            else do
              now <- getNow
              if now > maxTime
                then do
                  trace $ failMessage result nTry
                  onFail result nTry
                else do
                  delay pauseDuration
                  rewait $ succ nTry
