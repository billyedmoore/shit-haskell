module Main where

import Data.Time.Calendar
import Data.Time.Clock
import Data.Time.Format
import Data.Time.LocalTime

main :: IO ()
main = do
  let d1 = fromGregorian 2024 2 28
      d2 = addDays 2 d1
      diff = diffDays d2 d1
      u = UTCTime d2 (secondsToDiffTime 3661)
      tz = minutesToTimeZone 120
      lt = utcToLocalTime tz u
      uBack = localTimeToUTC tz lt
      fmt = formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" lt
      parsed = parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M:%S" fmt :: Maybe LocalTime
  print (toGregorian d2, diff, u == uBack, fmt, parsed == Just lt)
