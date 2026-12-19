-- |
-- Test suite for utils-internal library
module Main where

import Control.Monad.State.Strict (StateT, get, modify', runStateT)
import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import Data.Function ((&))
import Data.Text (Text)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import WebDriverPreCore.Utils.Timeout (Timeout (MkTimeout), describe, second)
import WebDriverPreCore.Utils.Wait (TimoutException (..), WaitJustParams (..), WaitParams (..), wait, waitJust, waitJustOpt, waitOpt)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Utils Tests"
    [ testGroup "describe" $ describeTests describeCases,
      testGroup "wait" waitTests
    ]

-- | Human readable descriptions for each duration, in microseconds.
describeCases :: [(Int, Text)]
describeCases =
  [ (0, "0 microseconds"),
    (1, "1 microsecond"),
    (999, "999 microseconds"),
    (1_000, "1 millisecond"),
    (1_234, "1 millisecond 234 microseconds"),
    (999_999, "999 milliseconds 999 microseconds"),
    (1_000_000, "1 second"),
    (1_500_000, "1 second 500 milliseconds"),
    (1_999_999, "1 second 999 milliseconds"),
    (3_599_999_000, "59 minutes 59 seconds 999 milliseconds"),
    (3_600_000_000, "1 hour"),
    (3_661_000_000, "1 hour 1 minute 1 second"),
    (5_400_000_000, "1 hour 30 minutes"),
    (90_061_000_000, "1 day 1 hour 1 minute 1 second"),
    (86_402_000_000, "1 day 2 seconds"),
    (183_845_006_000, "2 days 3 hours 4 minutes 5 seconds"),
    (-1, "(negative) 1 microsecond"),
    (-1_500, "(negative) 1 millisecond 500 microseconds"),
    (-1_000_000, "(negative) 1 second"),
    (-3_661_000_000, "(negative) 1 hour 1 minute 1 second")
  ]

describeTests :: [(Int, Text)] -> [TestTree]
describeTests =
  fmap
    ( \(timeout, expected) ->
        testCase (show timeout) $ describe (MkTimeout timeout) @?= expected
    )

-- | Pure monad for testing 'wait': the current time is the state and log
-- messages are collected in a 'Writer'.
type WaitM = StateT Timeout (Writer [Text])

data WaitResult a = MkWaitResult
  { result :: a,
    endTime :: Timeout,
    messages :: [Text]
  }

runWait :: WaitM a -> WaitResult a
runWait m =
  let ((result, endTime), messages) = runWriter (runStateT m (MkTimeout 0))
   in MkWaitResult {result, endTime, messages}

-- | Each 'delay' advances the clock by one second.
delayOneSecond :: Timeout -> WaitM ()
delayOneSecond _ = modify' (+ second)

-- | The test clock's state is in microseconds, but the 'getMonotonicTime'
-- handle reports seconds as a 'Double' to match the real monotonic clock.
getMonotonicTimeSeconds :: WaitM Double
getMonotonicTimeSeconds = do
  MkTimeout us <- get
  pure (fromIntegral us / 1_000_000)

mkParams :: Text -> Timeout -> WaitM a -> (a -> WaitM Bool) -> WaitParams WaitM a
mkParams description timeout action complete =
  MkWaitParams
    { getMonotonicTime = getMonotonicTimeSeconds,
      delay = delayOneSecond,
      trace = tell . (: []),
      pauseDuration = second,
      timeout = timeout,
      description = description,
      action = action,
      complete = complete
    }

mkJustParams :: Text -> Timeout -> WaitM (Maybe a) -> WaitJustParams WaitM a
mkJustParams description timeout action =
  MkWaitJustParams
    { getMonotonicTime = getMonotonicTimeSeconds,
      delay = delayOneSecond,
      trace = tell . (: []),
      pauseDuration = second,
      timeout = timeout,
      description = description,
      action = action
    }

expectedFailMsg :: Text
expectedFailMsg = "Timed out waiting for: fail action after 3 attempts in 1 second."

waitTests :: [TestTree]
waitTests =
  [ testCase "passes immediately" test_waitPasses,
    testCase "passes after retrying" test_waitPassesAfterRetry,
    testCase "fails when the timeout is exceeded" test_waitFails,
    testCase "succeeds exactly at the timeout bound" test_waitBounds,
    testCase "logs the timeout message" test_waitLogContent,
    testCase "reports the timeout exception" test_waitException,
    testCase "waitJust passes when action returns Just" test_waitJustPasses,
    testCase "waitJust fails when action returns Nothing" test_waitJustFails,
    testCase "waitOpt passes returning Just" test_waitOptPasses,
    testCase "waitOpt fails returning Nothing" test_waitOptFails,
    testCase "waitJustOpt passes returning Just" test_waitJustOptPasses,
    testCase "waitJustOpt fails returning Nothing" test_waitJustOptFails
  ]

test_waitPasses :: IO ()
test_waitPasses =
  let params = mkParams "pass action" (MkTimeout 1_000_000) (pure ()) (pure . const True)
      MkWaitResult {result} = runWait (wait params)
   in result @?= Right ()

test_waitPassesAfterRetry :: IO ()
test_waitPassesAfterRetry =
  let params = mkParams "retry action" (MkTimeout 3_000_000) get (pure . (>= MkTimeout 1_000_000))
      MkWaitResult {result} = runWait (wait params)
   in result @?= Right (MkTimeout 1_000_000)

test_waitFails :: IO ()
test_waitFails =
  let params = mkParams "fail action" (MkTimeout 1_000_000) (pure ()) (pure . const False)
      MkWaitResult {result} = runWait (wait params)
   in result & either (\ex -> ex.tryCount @?= 3) (const $ assertFailure "expected wait to time out")

test_waitBounds :: IO ()
test_waitBounds =
  let params = mkParams "bound action" (MkTimeout 1_000_000) get (pure . (>= MkTimeout 1_000_000))
      MkWaitResult {result} = runWait (wait params)
   in result @?= Right (MkTimeout 1_000_000)

test_waitLogContent :: IO ()
test_waitLogContent =
  let params = mkParams "fail action" (MkTimeout 1_000_000) (pure ()) (pure . const False)
      MkWaitResult {messages} = runWait (wait params)
   in messages @?= [expectedFailMsg]

test_waitException :: IO ()
test_waitException =
  let params = mkParams "fail action" (MkTimeout 1_000_000) (pure ()) (pure . const False)
      MkWaitResult {result} = runWait (wait params)
   in result
        & either
          ( \ex ->
              ex
                @?= MkTimoutException
                  { action = "fail action",
                    fullDescription = expectedFailMsg,
                    tryCount = 3,
                    timeout = MkTimeout 1_000_000
                  }
          )
          (const $ assertFailure "expected wait to time out")

test_waitJustPasses :: IO ()
test_waitJustPasses =
  let params = mkJustParams "just action" (MkTimeout 1_000_000) (pure (Just ()))
      MkWaitResult {result} = runWait (waitJust params)
   in result @?= Right ()

test_waitJustFails :: IO ()
test_waitJustFails =
  let params = mkJustParams "nothing action" (MkTimeout 1_000_000) (pure Nothing)
      MkWaitResult {result} = runWait (waitJust params)
   in result & either (\ex -> ex.tryCount @?= 3) (const $ assertFailure "expected waitJust to time out")

test_waitOptPasses :: IO ()
test_waitOptPasses =
  let params = mkParams "opt pass action" (MkTimeout 1_000_000) (pure ()) (pure . const True)
      MkWaitResult {result} = runWait (waitOpt params)
   in result @?= Just ()

test_waitOptFails :: IO ()
test_waitOptFails =
  let params = mkParams "fail action" (MkTimeout 1_000_000) (pure ()) (pure . const False)
      MkWaitResult {result, messages} = runWait (waitOpt params)
   in do
        result @?= Nothing
        messages @?= [expectedFailMsg]

test_waitJustOptPasses :: IO ()
test_waitJustOptPasses =
  let params = mkJustParams "just opt action" (MkTimeout 1_000_000) (pure (Just ()))
      MkWaitResult {result} = runWait (waitJustOpt params)
   in result @?= Just ()

test_waitJustOptFails :: IO ()
test_waitJustOptFails =
  let params = mkJustParams "nothing action" (MkTimeout 1_000_000) (pure Nothing)
      MkWaitResult {result} = runWait (waitJustOpt params)
   in result @?= Nothing

