-- |
-- Module: WebDriverPreCore.Extended.Common.NoWait
-- Description: Common compound actions composed from the Base action functions
--
-- TODO: implementation pending.
module WebDriverPreCore.Extended.Common.NoWait
  ( ElmActionHandles (..),
    ActionException (..),
    runLocElmAction,
  )
where

import Control.Exception (Exception, SomeException)
import Data.Text (Text)
import GHC.Stack (HasCallStack)
import WebDriverPreCore.Error (WebDriverException)
import WebDriverPreCore.Extended.Common.Locatable (Locatable (..))
import WebDriverPreCore.Extended.Common.Locate (LocateException, Locator)

data ActionException
  = AmbiguousLocator
      { description :: Text,
        locator :: Locator
      }
  | ElementNotFound
      { description :: Text,
        locator :: Locator
      }
  | InvalidLocator InvalidLocator
  | DriverException
      { driverException :: WebDriverException,
        locator :: Locator
      }
  | UnknownException SomeException
  deriving (Show)

data ElmActionHandles m elm t = MKElmActionHandles
  { locate :: Locator -> m (Either LocateException elm),
    mkDefaultLoc :: Text -> Locator,
    catch :: forall a e. (HasCallStack, Exception e) => m a -> (e -> m a) -> m a,
    trace :: t -> m ()
  }

runLocElmAction :: forall m elm r t loc. (Monad m, Locatable loc elm) => ElmActionHandles m elm t -> (elm -> m (Either ActionException r)) -> loc -> m (Either ActionException r)
runLocElmAction ah@MKElmActionHandles {catch} action loc =
  catch
    (applyLocate ah.mkDefaultLoc ah.locate loc >>= either (pure . Left . LocateException) action)
    (pure . Left . UnknownException)
