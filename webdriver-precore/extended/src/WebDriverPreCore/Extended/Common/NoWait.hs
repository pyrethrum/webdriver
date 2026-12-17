-- |
-- Module: WebDriverPreCore.Extended.Common.NoWait
-- Description: Common compound actions composed from the Base action functions
--
-- TODO: implementation pending.
module WebDriverPreCore.Extended.Common.NoWait
  ( ElmActionHandles (..),
    ActionException (..),
    DriverTarget (..),
    fromLocateException,
    runLocElmAction',
    runLocElmAction,
  )
where

import Control.Exception (Exception, SomeException)
import Data.Text (Text)
import GHC.Stack (HasCallStack)
import WebDriverPreCore.Error (WebDriverException)
import WebDriverPreCore.Extended.Common.Locatable (Locatable (..))
import WebDriverPreCore.Extended.Common.Locate (LocateException, Locator)
import WebDriverPreCore.Extended.Common.Locate qualified as L
import WebDriverPreCore.Extended.HTTP.Base.Protocol (ElementId)
import WebDriverPreCore.Utils.Utils (bindRight')
import GHC.Records

-- ActionException extends LocateException
fromLocateException :: LocateException -> ActionException
fromLocateException = \case
  L.AmbiguousLocator d l -> AmbiguousLocator d l
  L.ElementNotFound d l -> ElementNotFound d l
  L.InvalidLocator d l -> InvalidLocator d l
  L.DriverException e l -> DriverException e $ Locator l

-- TODO MOVE THESE TO PROTOCOL SPECIFIC MODULES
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
  deriving (Show)

data ElmActionHandles m elm opts t = MKElmActionHandles
  { ask :: m opts,
    locate :: opts -> Locator -> m (Either LocateException elm),
    catch :: forall a e. (HasCallStack, Exception e) => m a -> (e -> m a) -> m a,
    trace :: t -> m ()
  }

runLocElmAction' :: forall m elm opts t loc r. (Monad m, Locatable loc elm, HasField "mkDefaultLoc" opts (Text -> Locator)) => opts -> ElmActionHandles m elm opts t -> (elm -> m (Either ActionException r)) -> loc -> m (Either ActionException r)
runLocElmAction' opts ah@MKElmActionHandles {catch} action loc =
  catch
    (applyLocate opts.mkDefaultLoc (ah.locate opts) loc >>= bindRight' fromLocateException action)
    (pure . Left . UnknownException)

runLocElmAction :: forall m elm opts t loc r. (Monad m, Locatable loc elm, HasField "mkDefaultLoc" opts (Text -> Locator)) => ElmActionHandles m elm opts t -> (elm -> m (Either ActionException r)) -> loc -> m (Either ActionException r)
runLocElmAction ah@MKElmActionHandles {ask} action loc =
  ask >>= \opts -> runLocElmAction' opts ah action loc
