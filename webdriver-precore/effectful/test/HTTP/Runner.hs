module HTTP.Runner
  ( withHttp,
    testUrl,
    HttpBaseEffs,
    WDSession (..),
    runHttp,
    runWith,
  )
where

import Common.SessionInit (WDSession (..), closeWDSession, getWDSession, testUrl)
import Data.Text (Text, unpack)
import Effectful (Eff, IOE, runEff, (:>))
import Effectful.Error.Dynamic (Error, runErrorNoCallStack)
import Effectful.Reader.Static (Reader, runReader)
import UnliftIO (finally, throwIO)

import WebDriver.Effectful.HTTP.Actions (ActionsOpts, defActionsOpts)
import WebDriver.Effectful.HTTP.Base.Effect (WebDriver)
import WebDriver.Effectful.HTTP.Base.Interpreter (HttpParams (..), runWebDriverHttp)
import WebDriver.Effectful.Logger (Logger, runLogger)
import WebDriver.Effectful.WaitPrimative (WaitPrimative, runWaitPrimative)
import WebDriverPreCore.Extended.Common.Action qualified as CA

-- | Run an action against a fresh session, providing the full effect stack
-- required by both the base HTTP actions and the high-level actions in
-- "WebDriver.Effectful.HTTP.Actions" (which additionally need
-- 'Error' 'CA.ActionException' and 'Reader' 'ActionsOpts').
withHttp ::
  ( forall es.
    (IOE :> es, Logger :> es, WaitPrimative :> es, WebDriver :> es, Error CA.ActionException :> es, Reader ActionsOpts :> es) =>
    Eff es ()
  ) ->
  IO ()
withHttp action = do
  sess <- getWDSession False
  runHttp action sess `finally` closeWDSession sess

-- | Interpret the full effect stack for the HTTP actions, throwing any
-- 'CA.ActionException' as an 'IO' exception.
runHttp ::
  forall a.
  ( forall es.
    (IOE :> es, Logger :> es, WaitPrimative :> es, WebDriver :> es, Error CA.ActionException :> es, Reader ActionsOpts :> es) =>
    Eff es a
  ) ->
  WDSession ->
  IO a
runHttp action MkWDSession {loggerEnv, session, endpoint} = do
  result <-
    runEff
      $ runWaitPrimative
      $ runLogger loggerEnv
      $ runWebDriverHttp (MkHttpParams {session, endpoint})
      $ runErrorNoCallStack @CA.ActionException
      $ runReader defActionsOpts
      action
  either throwIO pure result

-- | Run an 'HttpBaseEffs' action against a shared session, throwing any
-- dynamic 'Error' as an 'IO' exception.
runWith :: IO WDSession -> forall a. Eff HttpBaseEffs a -> IO a
runWith ses act = do
  MkWDSession {loggerEnv, session, endpoint} <- ses
  res <-
    runEff
      $ runWaitPrimative
      $ runLogger loggerEnv
      $ runWebDriverHttp (MkHttpParams {session = session, endpoint = endpoint})
      $ runErrorNoCallStack @Text act
  case res of
    Left err -> throwIO (userError (unpack err))
    Right a -> pure a

-- | Base effect stack for tests using the shared 'WebDriver' abstraction over
-- HTTP, with the dynamic 'Error' effect first.
type HttpBaseEffs = '[Error Text, WebDriver, Logger, WaitPrimative, IOE]
