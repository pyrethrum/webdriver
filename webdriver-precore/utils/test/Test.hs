-- |
-- Test suite for utils-internal library
module Main where

import Control.Exception (Exception, SomeException, fromException, toException)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError)
import Control.Monad.State.Strict (StateT, get, lift, modify', runStateT)
import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import Data.Function ((&))
import Data.Text (Text)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import WebDriverPreCore.Utils.Timeout (Timeout (MkTimeout), describe, second)
import WebDriverPreCore.Utils.Wait
  ( RetryParams (..),
    RetryTimoutException (..),
    TimoutException (..),
    WaitJustParams (..),
    WaitParams (..),
    retry,
    wait,
    waitJust,
    waitJustOpt,
    waitOpt,
  )

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Utils Tests"
    [ testGroup "describe" $ describeTests describeCases,
      testGroup "wait" waitTests,
      testGroup "retry" retryTests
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
  let params = mkParams "pass action" (1 * second) (pure ()) (pure . const True)
      MkWaitResult {result} = runWait (wait params)
   in result @?= Right ()

test_waitPassesAfterRetry :: IO ()
test_waitPassesAfterRetry =
  let params = mkParams "retry action" (MkTimeout 3_000_000) get (pure . (>= 1 * second))
      MkWaitResult {result} = runWait (wait params)
   in result @?= Right (1 * second)

test_waitFails :: IO ()
test_waitFails =
  let params = mkParams "fail action" (1 * second) (pure ()) (pure . const False)
      MkWaitResult {result} = runWait (wait params)
   in result & either (\ex -> ex.tryCount @?= 3) (const $ assertFailure "expected wait to time out")

test_waitBounds :: IO ()
test_waitBounds =
  let params = mkParams "bound action" (1 * second) get (pure . (>= 1 * second))
      MkWaitResult {result} = runWait (wait params)
   in result @?= Right (1 * second)

test_waitLogContent :: IO ()
test_waitLogContent =
  let params = mkParams "fail action" (1 * second) (pure ()) (pure . const False)
      MkWaitResult {messages} = runWait (wait params)
   in messages @?= ["Waiting for: fail action", expectedFailMsg]

test_waitException :: IO ()
test_waitException =
  let params = mkParams "fail action" (1 * second) (pure ()) (pure . const False)
      MkWaitResult {result} = runWait (wait params)
   in result
        & either
          ( \ex ->
              ex
                @?= MkTimoutException
                  { action = "fail action",
                    fullDescription = expectedFailMsg,
                    tryCount = 3,
                    timeout = 1 * second
                  }
          )
          (const $ assertFailure "expected wait to time out")

test_waitJustPasses :: IO ()
test_waitJustPasses =
  let params = mkJustParams "just action" (1 * second) (pure (Just ()))
      MkWaitResult {result} = runWait (waitJust params)
   in result @?= Right ()

test_waitJustFails :: IO ()
test_waitJustFails =
  let params = mkJustParams "nothing action" (1 * second) (pure Nothing)
      MkWaitResult {result} = runWait (waitJust params)
   in result & either (\ex -> ex.tryCount @?= 3) (const $ assertFailure "expected waitJust to time out")

test_waitOptPasses :: IO ()
test_waitOptPasses =
  let params = mkParams "opt pass action" (1 * second) (pure ()) (pure . const True)
      MkWaitResult {result} = runWait (waitOpt params)
   in result @?= Just ()

test_waitOptFails :: IO ()
test_waitOptFails =
  let params = mkParams "fail action" (1 * second) (pure ()) (pure . const False)
      MkWaitResult {result, messages} = runWait (waitOpt params)
   in do
        result @?= Nothing
        messages @?= ["Waiting for: fail action", expectedFailMsg]

test_waitJustOptPasses :: IO ()
test_waitJustOptPasses =
  let params = mkJustParams "just opt action" (1 * second) (pure (Just ()))
      MkWaitResult {result} = runWait (waitJustOpt params)
   in result @?= Just ()

test_waitJustOptFails :: IO ()
test_waitJustOptFails =
  let params = mkJustParams "nothing action" (1 * second) (pure Nothing)
      MkWaitResult {result} = runWait (waitJustOpt params)
   in result @?= Nothing

-- | Exception type used by the 'retry' tests: retryable exceptions are
-- retried until the timeout and fatal exceptions stop the retry immediately.
data RetryError = RetryableError | FatalError
  deriving (Show, Eq)

instance Exception RetryError

-- | Pure monad for testing 'retry': an 'ExceptT' layer for exceptions over
-- the same clock/log stack used for 'wait'.
type RetryM = ExceptT SomeException (StateT Timeout (Writer [Text]))

data RetryResult a = MkRetryResult
  { outcome :: Either RetryTimoutException a,
    endTime :: Timeout,
    messages :: [Text]
  }

runRetry :: RetryM (Either RetryTimoutException a) -> RetryResult a
runRetry m =
  let ((eitherOutcome, endTime), messages) = runWriter (runStateT (runExceptT m) (MkTimeout 0))
      outcome =
        case eitherOutcome of
          Right r -> r
          Left e -> error $ "retry escaped with exception: " ++ show e
   in MkRetryResult {outcome, endTime, messages}

delayOneSecondR :: Timeout -> RetryM ()
delayOneSecondR _ = lift $ modify' (+ second)

getMonotonicTimeSecondsR :: RetryM Double
getMonotonicTimeSecondsR = do
  MkTimeout us <- lift get
  pure (fromIntegral us / 1_000_000)

traceR :: Text -> RetryM ()
traceR = lift . tell . (: [])

-- | 'catch' capability for 'RetryM': catches the specific exception type and
-- rethrows (as 'ExceptT' errors) anything else.
catchR :: forall a e. (Exception e) => RetryM a -> (e -> RetryM a) -> RetryM a
catchR action handler =
  action `catchError` \someException ->
    case fromException someException of
      Just e -> handler e
      Nothing -> throwError someException

retryableR :: SomeException -> Bool
retryableR = maybe False (== RetryableError) . fromException

mkRetryParams :: Text -> Timeout -> RetryM a -> RetryParams RetryM a
mkRetryParams description timeout action =
  MkRetryParams
    { catch = catchR,
      retryable = retryableR,
      getMonotonicTime = getMonotonicTimeSecondsR,
      delay = delayOneSecondR,
      trace = traceR,
      pauseDuration = 1 * second,
      timeout,
      description,
      action
    }

-- | Throws 'RetryableError' until the clock reaches one second, then succeeds
-- with the current time.
retryActionAfterOneSecond :: RetryM Timeout
retryActionAfterOneSecond = do
  now <- lift get
  if now >= 1 * second
    then pure now
    else throwError (toException RetryableError)

expectedRetryFailMsg :: Text
expectedRetryFailMsg = "Timed out retrying: fail action after 3 attempts in 1 second; last exception: RetryableError"

retryTests :: [TestTree]
retryTests =
  [ testCase "passes immediately" test_retryPasses,
    testCase "passes after retrying" test_retryPassesAfterRetry,
    testCase "fails when the timeout is exceeded" test_retryFails,
    testCase "reports the timeout exception with the last exception" test_retryException,
    testCase "stops immediately on an unexpected exception" test_retryUnexpected
  ]

test_retryPasses :: IO ()
test_retryPasses =
  let params = mkRetryParams "pass action" (1 * second) (pure ())
      MkRetryResult {outcome} = runRetry (retry params)
   in case outcome of
        Right () -> pure ()
        _ -> assertFailure "expected retry to pass"

test_retryPassesAfterRetry :: IO ()
test_retryPassesAfterRetry =
  let params = mkRetryParams "retry action" (MkTimeout 3_000_000) retryActionAfterOneSecond
      MkRetryResult {outcome, endTime} = runRetry (retry params)
   in do
        case outcome of
          Right t -> t @?= 1 * second
          _ -> assertFailure "expected retry to pass"
        endTime @?= 1 * second

test_retryFails :: IO ()
test_retryFails =
  let params = mkRetryParams "fail action" (1 * second) (throwError (toException RetryableError))
      MkRetryResult {outcome} = runRetry (retry params)
   in case outcome of
        Left ex ->
          case ex of
            -- note on trycount: timout 1 s, pause 1 s => 
            -- try 1 immediate, now > maxTime == 0 > 1s (False continue)
            -- pause 1 s
            -- try 2, now > maxTime == 1 > 1s (False continue)
            -- pause 1 s
            -- try 3, now > maxTime == 2 > 1s (True fail)
            RetryTimout {tryCount} -> tryCount @?= 3
            UnexpectedException _ -> assertFailure "expected a retry timeout, got an unexpected exception"
        _ -> assertFailure "expected retry to time out"

test_retryException :: IO ()
test_retryException =
  let params = mkRetryParams "fail action" (1 * second) (throwError (toException RetryableError))
      MkRetryResult {outcome, messages} = runRetry (retry params)
   in do
        case outcome of
          Left ex ->
            case ex of
              RetryTimout {action, fullDescription, tryCount, timeout, lastException} -> do
                action @?= "fail action"
                fullDescription @?= expectedRetryFailMsg
                tryCount @?= 3
                timeout @?= 1 * second
                fromException lastException @?= Just RetryableError
              UnexpectedException _ -> assertFailure "expected a retry timeout, got an unexpected exception"
          _ -> assertFailure "expected retry to time out"
        messages @?= ["Waiting for: fail action", expectedRetryFailMsg]

test_retryUnexpected :: IO ()
test_retryUnexpected =
  let params = mkRetryParams "fatal action" (1 * second) (throwError (toException FatalError))
      MkRetryResult {outcome, endTime, messages} = runRetry (retry params)
   in case outcome of
        Left (UnexpectedException e) -> do
          fromException e @?= Just FatalError
          endTime @?= MkTimeout 0
          messages @?= ["Waiting for: fatal action"]
        _ -> assertFailure "expected an unexpected exception"
