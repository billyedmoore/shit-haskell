module Main where
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock
import Data.Time.LocalTime

main :: IO ()
main = do
  let utcT = UTCTime (fromGregorian 2025 3 10) (secondsToDiffTime (14 * 3600 + 30 * 60))
      tz   = minutesToTimeZone 120
      lt   = utcToLocalTime tz utcT
      zt   = utcToZonedTime tz utcT
  print (lt, localTimeToUTC tz lt == utcT)
  print (zonedTimeToUTC zt == utcT, timeZoneOffsetString tz)
  print (timeOfDayToTime (TimeOfDay 12 34 56))
