module Main where
import Data.Time.Calendar
import Data.Time.Calendar.Julian
import Data.Time.Calendar.MonthDay
import Data.Time.Calendar.OrdinalDate
import Data.Time.Calendar.Quarter
import Data.Time.Calendar.WeekDate

main :: IO ()
main = do
  let d = fromGregorian 2024 2 29
  print (toGregorian d, isLeapYear 2024, isLeapYear 2023, gregorianMonthLength 2024 2)
  print (toOrdinalDate d, fromOrdinalDate 2024 60 == d)
  print (toWeekDate d, dayOfWeek d)
  print (dayOfYearToMonthAndDay True 60, monthAndDayToDayOfYear True 2 29)
  print (dayQuarter d, toJulian d)
  print (addDays 1 d, diffDays (fromGregorian 2025 1 1) d)
