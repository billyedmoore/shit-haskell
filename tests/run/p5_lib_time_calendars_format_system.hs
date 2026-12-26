module Main (main) where

import Data.Time.Calendar
import Data.Time.Calendar.Easter (gregorianEaster, orthodoxEaster)
import Data.Time.Calendar.Julian (fromJulian, toJulian, isJulianLeapYear)
import Data.Time.Calendar.MonthDay (monthAndDayToDayOfYear, dayOfYearToMonthAndDay)
import Data.Time.Calendar.Quarter (QuarterOfYear(..), dayQuarter)
import Data.Time.Clock (UTCTime(..), secondsToDiffTime)
import Data.Time.Clock.System (SystemTime(..), systemToUTCTime, utcToSystemTime)
import Data.Time.Format (formatTime, parseTimeM, defaultTimeLocale)

main :: IO ()
main = do
  let d = fromGregorian 2024 2 29
  print (toGregorian d, isLeapYear 2024, isLeapYear 2023, isLeapYear 1900, isLeapYear 2000)
  print (toGregorian (addDays 1 d), diffDays (fromGregorian 2024 3 1) d)
  print (toGregorian (addGregorianDurationClip (CalendarDiffDays 1 5) (fromGregorian 2024 1 31)))

  -- Easter, Julian, MonthDay, Quarter, Week
  print (toGregorian (gregorianEaster 2024), toGregorian (orthodoxEaster 2024))
  let jd = fromJulian 2024 2 29
  print (toJulian jd, isJulianLeapYear 1900, isJulianLeapYear 2024)
  print (monthAndDayToDayOfYear True 3 1, dayOfYearToMonthAndDay True 60)
  print (dayQuarter (fromGregorian 2024 5 15), dayOfWeek d, toGregorian (firstDayOfWeekOnAfter Monday d))

  -- Format & Parse & SystemTime
  let ut = UTCTime d (secondsToDiffTime 45296) -- 12:34:56
      fmt = formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" ut
      parsed :: Maybe UTCTime
      parsed = parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M:%S" fmt
  print (fmt, parsed == Just ut)
  let st = utcToSystemTime ut
  print (systemSeconds st, systemNanoseconds st, systemToUTCTime st == ut)
