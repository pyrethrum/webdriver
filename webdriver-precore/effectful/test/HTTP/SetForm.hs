module HTTP.SetForm where

import Data.Aeson (ToJSON (..))
import Data.Text (Text)
import Effectful (Eff, IOE, (:>))
import Effectful.Error.Dynamic (Error)
import Effectful.Reader.Static (Reader)
import HTTP.Runner (testUrl, withHttp)
import WebDriver.Effectful.HTTP.Actions
  ( ActionsOpts,
    click,
    executeScript,
    maximizeWindow,
    navigateTo,
    sendKeys,
    setValue,
  )
import WebDriver.Effectful.HTTP.Base.Effect (WebDriver)
import WebDriver.Effectful.Logger (Logger, log)
import WebDriver.Effectful.WaitPrimative (WaitPrimative, sleep)
import WebDriverPreCore.Extended.Common.Action qualified as CA
import WebDriverPreCore.Extended.Locators (css, elmId)
import WebDriverPreCore.HTTP.Protocol (Script (..))
import WebDriverPreCore.Test.TestData (form1WithIdsUrl)
import WebDriverPreCore.Utils.Timeout (seconds)
import Prelude hiding (log)

-- | Run the demo through 'HTTP.Runner' 'withHttp'; entry point for the HLS
-- eval plugin comment below.
_runSetFormDemo ::
  ( forall es.
    ( IOE :> es,
      Logger :> es,
      WaitPrimative :> es,
      WebDriver :> es,
      Error CA.ActionException :> es,
      Reader ActionsOpts :> es
    ) =>
    Eff es ()
  ) ->
  IO ()
_runSetFormDemo = withHttp

http_set_form_demo_1 ::
  forall es.
  ( IOE :> es,
    Logger :> es,
    WaitPrimative :> es,
    WebDriver :> es,
    Error CA.ActionException :> es,
    Reader ActionsOpts :> es
  ) =>
  Eff es ()
http_set_form_demo_1 = do
  log "=== Navigate to form 1 ==="
  formUrl <- testUrl form1WithIdsUrl
  navigateTo formUrl
  maximizeWindow

  log "=== Fill in text fields ==="
  sendKeys ("first-name" :: Text) "Ada"
  sendKeys (elmId "last-name") "Lovelace"
  sendKeys (elmId "email") "ada.lovelace@example.com"
  sendKeys (elmId "comments") "Wrote the first algorithm."

  log "=== Pick a country (single select) ==="
  click (css "#country option[value='au']")

  log "=== Pick languages (multiple select) ==="
  click (css "#languages option[value='en']")
  click (css "#languages option[value='fr']")

  log "=== Choose preferred contact method ==="
  click (elmId "contact-phone")

  log "=== Choose interests ==="
  click (elmId "interest-coding")
  click (elmId "interest-testing")

  log "=== Subscribe to the newsletter ==="
  click (elmId "subscribe")

  log "=== Set the start date ==="
  -- Date inputs interpret keystrokes according to the browser locale, so set
  -- the value directly rather than relying on sendKeys to match that format.
  executeScript $
    MkScript
      "document.getElementById('start-date').value = arguments[0];"
      [toJSON ("2026-12-21" :: Text)]

  sleep $ 10 * seconds

http_set_form_demo_2 ::
  forall es.
  ( IOE :> es,
    Logger :> es,
    WaitPrimative :> es,
    WebDriver :> es,
    Error CA.ActionException :> es,
    Reader ActionsOpts :> es
  ) =>
  Eff es ()
http_set_form_demo_2 = do
  log "=== Navigate to form 1 ==="
  formUrl <- testUrl form1WithIdsUrl
  navigateTo formUrl
  maximizeWindow

  log "=== Fill in text fields ==="
  -- would double up need setWithKeys - to clear first
  sendKeys "first-name" "Ada"
  sendKeys "first-name" "Ada"

    -- overwrites the value
  setValue "first-name" "Ada"

  setValue "last-name" "Lovelace"
  setValue "email" "ada.lovelace@example.com"
  setValue "comments" "Wrote the first algorithm."

  log "=== Pick a country (single select) ==="
  click $ css "#country option[value='au']"

  log "=== Pick languages (multiple select) ==="
  click $ css "#languages option[value='en']"
  click $ css "#languages option[value='fr']"

  log "=== Choose preferred contact method ==="
  click "contact-phone"

  log "=== Choose interests ==="
  click "interest-coding"
  click "interest-testing"

  log "=== Subscribe to the newsletter ==="
  click "subscribe"

  log "=== Set the start date ==="
  -- Date inputs interpret keystrokes according to the browser locale, so set
  -- the value directly rather than relying on sendKeys to match that format.
  setValue "start-date" "2026-12-21"

  sleep $ 10 * seconds

-- >>> _runSetFormDemo http_set_form_demo_2
-- 2026-12-21T07:00:34.161550Z | Info | Live bytes: 332.29MB Heap size: 2389.70MB
-- Using debug local config
-- MkConfig
--   { browser =
--       Firefox
--         { headless = False
--         , profilePath = Just "/home/john-walker/firefox-test-profile"
--         }
--   , httpUrl = "127.0.0.1"
--   , httpPort = 4444
--   , logging = True
--   , pauseMS = 1000
--   }

{- TODOs
- navigate to
- set value
- set form
- evil form
- tagged locator
- post failure scan
- visual log


move js into extended
setElementValue :: (WebDriver :> es) => ElementId -> Text -> Eff es ()
setElementValue el value =
  void $ executeScript $ MkScript "arguments[0].value = arguments[1];" [toJSON el, toJSON value]


-}
