module WebDriverPreCore.Extended.Common.Locatable
  ( Locatable (..),
    ShadowLocatable (..),
    ShadowLocatableParam (..),
  )
where

import Data.Text (Text)
import WebDriverPreCore.Extended.Common.Locate (LocateException, Locator)
import WebDriverPreCore.HTTP.Protocol (ElementId, ShadowRootElementId)

class Locatable l r where
  applyLocate :: (Monad m) => (Text -> Locator) -> (Locator -> m (Either LocateException r)) -> l -> m (Either LocateException r)

-- HTTP element singleton locatable instances (locate)
instance Locatable Text ElementId where
  applyLocate :: (Text -> Locator) -> (Locator -> m (Either LocateException ElementId)) -> Text -> m (Either LocateException ElementId)
  applyLocate defaultLoc locateFn = locateFn . defaultLoc

instance Locatable Locator ElementId where
  applyLocate :: (Text -> Locator) -> (Locator -> m (Either LocateException ElementId)) -> Locator -> m (Either LocateException ElementId)
  applyLocate _defaultLoc locateFn = locateFn

instance Locatable ElementId ElementId where
  applyLocate :: (Monad m) => (Text -> Locator) -> (Locator -> m (Either LocateException ElementId)) -> ElementId -> m (Either LocateException ElementId)
  applyLocate _defaultLoc _locateFn = pure . Right

-- HTTP element multiple locatable instances
instance Locatable Text [ElementId] where
  applyLocate :: (Text -> Locator) -> (Locator -> m (Either LocateException [ElementId])) -> Text -> m (Either LocateException [ElementId])
  applyLocate defaultLoc locateAllFn = locateAllFn . defaultLoc

instance Locatable Locator [ElementId] where
  applyLocate :: (Text -> Locator) -> (Locator -> m (Either LocateException [ElementId])) -> Locator -> m (Either LocateException [ElementId])
  applyLocate _defaultLoc locateAllFn = locateAllFn

data ShadowLocatableParam
  = Locator Locator
  | ElementId ElementId
  | ShadowRootElementId ShadowRootElementId
  deriving (Show, Eq)

class ShadowLocatable a where
  extractShadowLocatable :: a -> ShadowLocatableParam

instance ShadowLocatable Locator where
  extractShadowLocatable :: Locator -> ShadowLocatableParam
  extractShadowLocatable = Locator

instance ShadowLocatable ElementId where
  extractShadowLocatable :: ElementId -> ShadowLocatableParam
  extractShadowLocatable = ElementId

instance ShadowLocatable ShadowRootElementId where
  extractShadowLocatable :: ShadowRootElementId -> ShadowLocatableParam
  extractShadowLocatable = ShadowRootElementId