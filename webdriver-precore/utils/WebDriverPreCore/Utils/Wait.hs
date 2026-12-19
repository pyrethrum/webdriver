module WebDriverPreCore.Utils.Wait
  ( TimoutException (..),
    wait,
    waitOpt,
    waitJust,
    waitJustOpt,
    WaitParams (..),
    WaitJustParams (..),
  )
where

import Data.Maybe (fromJust, isJust)
import Data.Text (Text)
import GHC.Stack (HasCallStack)
import UnliftIO (Exception, SomeException)
import WebDriverPreCore.Utils.Timeout (Timeout (..), describe)
import WebDriverPreCore.Utils.Utils (txt)

data TimoutException = MkTimoutException
  { action :: Text,
    fullDescription :: Text,
    tryCount :: Word,
    timeout :: Timeout
  }
  deriving (Show, Eq)

instance Exception TimoutException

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

-- wait result

-- wait

wait :: forall m a. (Monad m) => WaitParams m a -> m (Either TimoutException a)
wait MkWaitParams {..} =
  do
    trace $ "Waiting for: " <> description
    now <- getNow
    wait' $ now + timeout
  where
    getNow :: m Timeout
    getNow = MkTimeout . round . (* 1_000_000) <$> getMonotonicTime

    wait' :: Timeout -> m (Either TimoutException a)
    wait' maxTime = rewait 1
      where
        rewait :: Word -> m (Either TimoutException a)
        rewait nTry = do
          result <- action
          done <- complete result
          if done
            then pure $ Right result
            else do
              now <- getNow
              if now > maxTime
                then do
                  trace $ timeoutMsg nTry
                  timeoutFail nTry
                else do
                  delay pauseDuration
                  rewait $ succ nTry

    timeoutMsg :: Word -> Text
    timeoutMsg atmps =
      "Timed out waiting for: "
        <> description
        <> " after "
        <> txt atmps
        <> " attempts in "
        <> describe timeout
        <> "."

    timeoutFail :: Word -> m (Either TimoutException a)
    timeoutFail nTry =
      pure . Left $
        MkTimoutException
          { action = description,
            fullDescription = timeoutMsg nTry,
            tryCount = nTry,
            timeout
          }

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
  { catch :: forall a e. (HasCallStack, Exception e) => m a -> (e -> m a) -> m a,
    retryable :: SomeException -> Bool,
    getMonotonicTime :: m Double,
    delay :: Timeout -> m (),
    trace :: Text -> m (),
    pauseDuration :: Timeout,
    timeout :: Timeout,
    description :: Text,
    action :: m a
  }

retry :: (Monad m) => RetryParams m a -> m (Either TimoutException a)
retry MkRetryParams {..} =
