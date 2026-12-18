module WebDriverPreCore.Extended.Common.Wait
  ( TimoutException (..),
    wait,
    WaitParams (..),
  )
where

import Data.Text (Text)
import UnliftIO (Exception)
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
  { getMonotonicTime :: m Timeout,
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
    now <- getMonotonicTime
    wait' $ now + timeout
  where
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
              now <- getMonotonicTime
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

-- waitJust

-- retry