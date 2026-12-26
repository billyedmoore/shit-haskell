module Main where
import Data.Time.Calendar
import Data.Time.Format

main :: IO ()
main = do
  let d1 = fromGregorian 2024 2 28
      d2 = addDays 2 d1
      d3 = addDays (-30) d2
  print (d1, d2, diffDays d2 d1, d3)
  putStrLn (formatTime defaultTimeLocale "%Y/%m/%d" d2)
  print (parseTimeM True defaultTimeLocale "%Y-%m-%d" "2026-12-26" :: Maybe Day)
