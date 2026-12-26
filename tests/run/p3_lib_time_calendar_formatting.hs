module Main where

import Data.Time.Calendar
import Data.Time.Clock
import Data.Time.Format
import Data.Time.LocalTime

-- Covers Data.Time.Calendar (leap years, Gregorian arithmetic, dayOfWeek),
-- Clock (UTCTime, addUTCTime, diffUTCTime), LocalTime (TimeZone conversions),
-- and Format (formatTime / parseTimeM roundtrip).

main :: IO ()
main = do
  let d1 = fromGregorian 2024 2 29  -- leap day
      d2 = addGregorianYearsClip 1 d1
      d3 = addGregorianYearsRollOver 1 d1
      d4 = addDays 100 d1
  print (isLeapYear 2024, isLeapYear 2025, isLeapYear 2100, isLeapYear 2000)
  print (toGregorian d2, toGregorian d3, toGregorian d4, diffDays d4 d1)
  print (dayOfWeek d1, dayOfWeek d2)

  let utc1 = UTCTime d1 (secondsToDiffTime (14 * 3600 + 30 * 60 + 15))
      utc2 = addUTCTime 3665 utc1
      tz   = minutesToTimeZone (-300)  -- UTC-05:00
      lt   = utcToLocalTime tz utc1
      back = localTimeToUTC tz lt
  print (diffUTCTime utc2 utc1, back == utc1)
  let formatted = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" utc1
      parsed    = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" formatted :: Maybe UTCTime
  putStrLn formatted
  print (parsed == Just utc1)
