-- |
-- Module: WebDriverPreCore.Extended.Common.NoWait
-- Description: Common compound actions composed from the Base action functions
module WebDriverPreCore.Extended.Common.NoWait
  ( ElmActionHandles (..),
    ActionException (..),
    DriverTarget (..),
    fromLocateException,
    runLocElmAction',
    runLocElmAction,
    retryable,
    retryableActionException,
  )
where

import Control.Exception (Exception, SomeException)
import Data.Text (Text)
import GHC.Generics (Generic)
import GHC.Records
import GHC.Stack (HasCallStack)
import WebDriverPreCore.Error (ErrorType (..), WebDriverException (..))
import WebDriverPreCore.Extended.Common.Locatable (Locatable (..))
import WebDriverPreCore.Extended.Common.Locate (LocateException, Locator)
import WebDriverPreCore.Extended.Common.Locate qualified as L
import WebDriverPreCore.Extended.HTTP.Base.Protocol (ElementId)
import WebDriverPreCore.Utils.Utils (bindRight')
import UnliftIO (Exception(..))

-- ActionException extends LocateException
fromLocateException :: LocateException -> ActionException
fromLocateException = \case
  L.AmbiguousLocator d l -> AmbiguousLocator d l
  L.ElementNotFound d l -> ElementNotFound d l
  L.InvalidLocator d l -> InvalidLocator d l
  L.DriverException e l -> DriverException e $ Locator l

data DriverTarget
  = Locator Locator
  | ElementId ElementId
  deriving (Show, Eq)

data ActionException
  = AmbiguousLocator
      { description :: Text,
        locator :: Locator
      }
  | ElementNotFound
      { description :: Text,
        locator :: Locator
      }
  | InvalidLocator
      { description :: Text,
        locator :: Locator
      }
  | DriverException
      { driverException :: WebDriverException,
        driverTarget :: DriverTarget
      }
  | UnknownException SomeException
  deriving (Show, Generic)

instance Exception ActionException

retryable :: SomeException -> Bool
retryable = maybe False retryableActionException . fromException

retryableActionException :: ActionException -> Bool
retryableActionException = \case
  AmbiguousLocator {} -> True
  ElementNotFound {} -> True
  InvalidLocator {} -> False
  UnknownException {} -> False
  DriverException {driverException} -> retryableDriverException driverException

retryableDriverException :: WebDriverException -> Bool
retryableDriverException = \case
  ResponseParseException {} -> False
  UnrecognisedErrorTypeException {} -> False
  JSONEncodeException {} -> False
  ProtocolException {error = e} -> retryableError e

retryableError :: ErrorType -> Bool
retryableError = \case
  ElementClickIntercepted -> True
  ElementNotInteractable -> True
  InsecureCertificate -> False
  InvalidArgument -> False
  InvalidCookieDomain -> False
  InvalidElementState -> True
  InvalidSelector -> False
  InvalidSessionId -> False
  JavascriptError -> False
  MoveTargetOutOfBounds -> True
  NoSuchAlert -> True
  NoSuchCookie -> True
  NoSuchElement -> True
  NoSuchFrame -> True
  NoSuchWindow -> True
  NoSuchShadowRoot -> True
  ScriptTimeout -> True
  SessionNotCreated -> False
  StaleElementReference -> True
  DetachedShadowRoot -> True
  Timeout -> True
  UnableToSetCookie -> False
  UnableToCaptureScreen -> False
  UnexpectedAlertOpen -> True
  UnknownCommand -> False
  UnknownError -> False
  UnknownMethod -> False
  UnsupportedOperation -> False
  -- Bidi
  InvalidWebExtension -> False
  NoSuchClientWindow -> True
  NoSuchHandle -> False
  NoSuchHistoryEntry -> True
  NoSuchNetworkCollector -> False
  NoSuchIntercept -> False
  NoSuchNetworkData -> True
  NoSuchNode -> False
  NoSuchRequest -> False
  NoSuchScript -> False
  NoSuchStoragePartition -> True
  NoSuchUserContext -> True
  NoSuchWebExtension -> True
  UnableToCloseBrowser -> False
  UnableToSetFileInput -> False
  UnavailableNetworkData -> False
  UnderspecifiedStoragePartition -> False

data ElmActionHandles m elm opts t = MKElmActionHandles
  { locate :: opts -> Locator -> m (Either LocateException elm),
    catch :: forall a e. (HasCallStack, Exception e) => m a -> (e -> m a) -> m a,
    trace :: t -> m ()
  }

runLocElmAction' :: forall m elm opts t loc r. (Monad m, Locatable loc elm, HasField "mkDefaultLoc" opts (Text -> Locator)) => opts -> ElmActionHandles m elm opts t -> (elm -> m (Either ActionException r)) -> loc -> m (Either ActionException r)
runLocElmAction' opts ah@MKElmActionHandles {catch} action loc =
  catch
    (applyLocate opts.mkDefaultLoc (ah.locate opts) loc >>= bindRight' fromLocateException action)
    (pure . Left . UnknownException)

runLocElmAction :: forall m elm opts t loc r. (Monad m, Locatable loc elm, HasField "mkDefaultLoc" opts (Text -> Locator)) => m opts -> ElmActionHandles m elm opts t -> (elm -> m (Either ActionException r)) -> loc -> m (Either ActionException r)
runLocElmAction getOpts ah action loc =
  getOpts >>= \opts -> runLocElmAction' opts ah action loc
