{-# OPTIONS_HADDOCK hide #-}

module WebDriverPreCore.Utils.Utils
  ( txt,
    bindRight,
    bindRight',
    enumerate,
    logRethrow,
    logSupress,
    ioThrow,
    throwLeft,
    db,
    loopForever,
  )
where

import Control.Monad (when)
import Data.Text (Text, pack, unpack)
import Debug.Trace (trace)
import Text.Show.Pretty qualified as P
import UnliftIO (Async, AsyncCancelled, Exception (displayException), Handler (Handler), MonadIO, MonadUnliftIO, SomeException, async, catches, throwIO)

txt :: (Show a) => a -> Text
txt = pack . P.ppShow

enumerate :: (Enum a, Bounded a) => [a]
enumerate = [minBound ..]

throwLeft :: forall l r m. (Applicative m) => (l -> m r) -> Either l r -> m r
throwLeft throw = either throw pure

ioThrow :: (Exception l, MonadIO m) => Either l r -> m r
ioThrow = throwLeft throwIO

bindRight' ::
  (Monad m) =>
  -- | map left
  (e' -> e) ->
  -- | bind right action
  (a -> m (Either e b)) ->
  -- | input either value
  (Either e' a) ->
  m (Either e b)
bindRight' f = either (pure . Left . f)

bindRight :: (Monad m) => (a -> m (Either e b)) -> (Either e a) -> m (Either e b)
bindRight = bindRight' id

-- | Logs exceptions thrown in a thread and rethrows synchronous exceptions
logRethrow ::
  (MonadUnliftIO m) =>
  -- | logger
  (Text -> m ()) ->
  -- | name of the thread
  Text ->
  -- | action to be executed
  m () ->
  m ()
logRethrow = catchLog' True

-- | Logs exceptions thrown in a thread and suppresses synchronous exceptions
logSupress ::
  (MonadUnliftIO m) =>
  -- | logger
  (Text -> m ()) ->
  -- | name of the thread
  Text ->
  -- | action to be executed
  m () ->
  m ()
logSupress = catchLog' False

catchLog' :: (MonadUnliftIO m) => Bool -> (Text -> m ()) -> Text -> m () -> m ()
catchLog' rethrowSynchExceptions logger name action =
  action
    `catches` [ Handler $ \(e :: AsyncCancelled) -> do
                  logger $ name <> " thread cancelled"
                  throwIO e,
                Handler $ \(e :: SomeException) -> do
                  logger $ "Exception thrown in " <> name <> " thread" <> ": " <> (pack $ displayException e)
                  when rethrowSynchExceptions $ throwIO e
              ]

-- | like forever but, unlike forever, it fails if an exception is thrown
loopForever :: (MonadUnliftIO m) => (Text -> m ()) -> Text -> m () -> m (Async ())
loopForever logger name action = async $ do
  logger $ "Starting " <> name <> " thread"
  loop
  where
    loop = logRethrow logger name action >> loop

-- debugging
db :: (Show a) => Text -> a -> a
db label value = trace (unpack $ label <> ":\n" <> txt value) value
