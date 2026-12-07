-- |
-- Module: WebDriverPreCore.Extended.Common.NoWait
-- Description: Common compound actions composed from the Base action functions
--
-- TODO: implementation pending.
module WebDriverPreCore.Extended.HTTP.NoWait
  ( ElmActionHandles (..),
    ActionException (..),
    DriverTarget (..),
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



-- UP TO HERE NEED A MORE SPECIFIC ACION EXCEPTION WITH TERGET
-- REINSTATE ABSTRACT SHADOWLOCATE CODE CODE 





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
    (applyLocate ah.mkDefaultLoc ah.locate loc >>= bindRight' fromLocateException action)
    (pure . Left . UnknownException)
