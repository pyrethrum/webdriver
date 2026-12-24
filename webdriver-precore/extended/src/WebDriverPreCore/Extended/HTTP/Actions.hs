-- |
-- Module: WebDriverPreCore.Extended.HTTP.Actions
-- Description: Compound HTTP WebDriver actions using the Runner pattern
--
-- Compound actions composed from the command-level functions in
-- "WebDriverPreCore.Extended.HTTP.Base.Actions".
module WebDriverPreCore.Extended.HTTP.Actions
  ( -- * Element values
    ElementValue (..),
    setElementValue,
    setElementValueWith,
  )
where

import Control.Monad (void)
import Data.Aeson (Value, toJSON)
import Data.Text (Text)
import WebDriverPreCore.Common.Protocol (Session)
import WebDriverPreCore.Extended.Common.Types (Runner)
import WebDriverPreCore.Extended.HTTP.Base.Actions (executeScript)
import WebDriverPreCore.Extended.HTTP.Base.Protocol (ElementId, Script (..))
import WebDriverPreCore.Extended.HTTP.Protocol (Command)

-- | Values that can be assigned to a form control.
--
-- Each instance chooses the JavaScript property assigned: 'Text' sets
-- @value@, 'Bool' sets @checked@ (for checkboxes and radio buttons).
class ElementValue a where
  assignScript :: a -> Script

instance ElementValue String where
  assignScript :: String -> Script
  assignScript value =
    MkScript "arguments[0].value = arguments[1];" [toJSON value]
instance ElementValue Text where
  assignScript :: Text -> Script
  assignScript value =
    MkScript "arguments[0].value = arguments[1];" [toJSON value]

instance ElementValue Bool where
  assignScript :: Bool -> Script
  assignScript value =
    MkScript "arguments[0].checked = arguments[1];" [toJSON value]

-- | Set an element's value via JavaScript.
--
-- WebDriver has no command to set a property directly, so this assigns the
-- value in-page by passing the element reference as a script argument.
setElementValue :: forall m a. (Functor m, ElementValue a) => Runner Command m Value -> Session -> ElementId -> a -> m ()
setElementValue r sess = setElementValueWith $ executeScript r sess

-- | Set an element's value via JavaScript using the given script-executing
-- function.
--
-- This is the session-free form of 'setElementValue', for callers that run
-- scripts through an effect or other abstraction instead of a 'Runner'.
setElementValueWith :: forall m a. (Functor m, ElementValue a) => (Script -> m Value) -> ElementId -> a -> m ()
setElementValueWith runScript el value =
  void . runScript $
    case assignScript value of
      MkScript src vals -> MkScript src (toJSON el : vals)

-- locate :: forall m. Runner Command m ElementId -> Session -> Selector -> m ElementId
-- locate r sess = r . API.findElement sess

-- locateAll :: forall m. Runner Command m [ElementId] -> Session -> Selector -> m [ElementId]
-- locateAll r sess = r . API.findElements sess
