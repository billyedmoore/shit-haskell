module Main where
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock
import Data.Time.Format
import Data.Time.Format.ISO8601

main :: IO ()
main = do
  let d = fromGregorian 2025 12 26
      t = UTCTime d (secondsToDiffTime (9 * 3600 + 5 * 60 + 7))
  putStrLn (formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" t)
  print (parseTimeM True defaultTimeLocale "%Y-%m-%d" "2025-12-26" :: Maybe Day)
  putStrLn (iso8601Show d)
  putStrLn (iso8601Show t)
  print (iso8601ParseM "2025-12-26" :: Maybe Day)
