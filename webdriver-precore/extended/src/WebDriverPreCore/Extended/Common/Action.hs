-- |
-- Module: WebDriverPreCore.Extended.Common.Action
-- Description: Action exception types and retryability classification
module WebDriverPreCore.Extended.Common.Action
  ( ActionException (..),
    fromNoWaitException,
    fromSomeException,
    retryable,
    retryableActionException,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (Exception, SomeException, fromException)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)
import WebDriverPreCore.Error (ErrorType (..), WebDriverException (..))
import WebDriverPreCore.Extended.Common.Locate (Locator)
import WebDriverPreCore.Extended.Common.NoWait (DriverTarget)
import WebDriverPreCore.Extended.Common.NoWait qualified as NoWait
import WebDriverPreCore.Utils.Wait (RetryException, TimoutException)

-- | The complete action exception: no-wait failures ('NoWaitException') plus
-- wait and retry timeouts.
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
  | WaitException TimoutException
  | RetryException RetryException
  | UnknownException SomeException
  deriving (Show, Generic)

instance Exception ActionException

-- | Lift a no-wait failure into the complete 'ActionException'.
fromNoWaitException :: NoWait.NoWaitException -> ActionException
fromNoWaitException = \case
  NoWait.AmbiguousLocator d l -> AmbiguousLocator d l
  NoWait.ElementNotFound d l -> ElementNotFound d l
  NoWait.InvalidLocator d l -> InvalidLocator d l
  NoWait.DriverException e t -> DriverException e t
  NoWait.UnknownException ex -> fromSomeException ex

-- | Recover an 'ActionException' from a 'SomeException', recognising
-- 'ActionException', wait ('TimoutException') and retry ('RetryException')
-- failures before defaulting to 'UnknownException'.
fromSomeException :: SomeException -> ActionException
fromSomeException ex =
  fromMaybe (UnknownException ex) $
    (fromException ex :: Maybe ActionException)
      <|> (WaitException <$> fromException ex)
      <|> (RetryException <$> fromException ex)

-- | Whether an exception is worth retrying: 'True' for retryable
-- 'ActionException's, 'False' for anything else.
retryable :: SomeException -> Bool
retryable = maybe False retryableActionException . fromException

-- | Whether an 'ActionException' is worth retrying.
retryableActionException :: ActionException -> Bool
retryableActionException = \case
  AmbiguousLocator {} -> True
  ElementNotFound {} -> True
  InvalidLocator {} -> False
  UnknownException {} -> False
  DriverException {driverException} -> retryableDriverException driverException
  WaitException {} -> False
  RetryException {} -> False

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
