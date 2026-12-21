module WebDriverPreCore.Test.Config
  ( Config (..),
    DemoBrowser (..),
    isFirefox
  )
where

import Data.Text as T (Text)
import Dhall (FromDhall, Generic, ToDhall)
import Data.Word (Word16)
import Data.Aeson.Types (FromJSON)
import Data.Aeson (ToJSON)

isFirefox :: DemoBrowser -> Bool
isFirefox = \case
  Firefox {} -> True
  Chrome {} -> False

data DemoBrowser = Chrome {headless :: Bool} | Firefox {headless :: Bool, profilePath :: Maybe Text}
  deriving (Eq, Show, Generic)

instance FromDhall DemoBrowser

instance ToDhall DemoBrowser

instance FromJSON DemoBrowser

instance ToJSON DemoBrowser

data Config = MkConfig
  { browser :: DemoBrowser,
    httpUrl :: Text,
    httpPort :: Word16,
    logging :: Bool,
    -- TODO: REMOVE PAUSEMS and cascade
    pauseMS :: Word
  }
  deriving (Eq, Generic, Show)

instance FromJSON Config

instance ToJSON Config

instance FromDhall Config

instance ToDhall Config
