module WebDriverPreCore.Utils.Timeout
  ( Timeout (..),
    millisecond,
    milliseconds,
    second,
    seconds,
    minute,
    minutes,
    hour,
    hours,
    day,
    days,
    describe,
  )
where

import Data.Text (Text, intercalate, pack)
import Data.Coerce (coerce)

-- | Timeout in microseconds
newtype Timeout = MkTimeout {microseconds :: Int}
  deriving (Show, Eq)
  deriving newtype (Num, Ord)

millisecond :: Timeout
millisecond = MkTimeout 1_000

milliseconds :: Timeout
milliseconds = millisecond

second :: Timeout
second = 1_000 * milliseconds

seconds :: Timeout
seconds = second

minute :: Timeout
minute = 60 * seconds

minutes :: Timeout
minutes = minute

hour :: Timeout
hour = 60 * minutes

hours :: Timeout
hours = hour

day :: Timeout
day = 24 * hours

days :: Timeout
days = day

-- | A human readable description of a 'Timeout'.
--
-- Smallest units are only shown for small durations: microseconds only for
-- durations of less than a second and milliseconds only for durations of less
-- than an hour. Units whose value is zero are omitted. A zero duration is
-- described as @0 microseconds@ and negative durations are prefixed with
-- @(negative)@.
describe :: Timeout -> Text
describe (MkTimeout us)
  | us == 0 = "0 microseconds"
  | otherwise =
      let neg = us < 0
          n = abs (fromIntegral us :: Int)
          (d, rd) = n `quotRem` coerce day
          (h, rh) = rd `quotRem` coerce hour
          (m, rm) = rh `quotRem` coerce minute
          (s, rs) = rm `quotRem` coerce second
          (ms, mus) = rs `quotRem` 1_000
          parts
            | n < coerce second = [(ms, "millisecond"), (mus, "microsecond")]
            | n < coerce hour = [(d, "day"), (h, "hour"), (m, "minute"), (s, "second"), (ms, "millisecond")]
            | otherwise = [(d, "day"), (h, "hour"), (m, "minute"), (s, "second")]
          desc = intercalate " " [unit k name | (k, name) <- parts, k /= 0]
       in (if neg then "(negative) " else "") <> desc


unit :: Int -> Text -> Text
unit 1 name = "1 " <> name
unit k name = pack (show k) <> " " <> name <> "s"
