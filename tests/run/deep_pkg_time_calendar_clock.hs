module Main where

import Data.Time.Calendar
  ( addDays
  , addGregorianMonthsClip
  , diffDays
  , fromGregorian
  , isLeapYear
  , toGregorian
  )
import Data.Time.Calendar.OrdinalDate (fromOrdinalDate, toOrdinalDate)
import Data.Time.Calendar.WeekDate (fromWeekDate, toWeekDate)
import Data.Time.Clock
  ( UTCTime (..)
  , addUTCTime
  , diffTimeToPicoseconds
  , diffUTCTime
  , picosecondsToDiffTime
  , secondsToDiffTime
  )

main :: IO ()
main = do
  let d1 = fromGregorian 2024 1 31
      d2 = fromGregorian 2024 2 29
      d3 = fromGregorian 2025 3 15
  print (toGregorian d1, toGregorian d2)
  print (isLeapYear 1900, isLeapYear 2000, isLeapYear 2024, isLeapYear 2025)
  print (addGregorianMonthsClip 1 d1, addGregorianMonthsClip 12 d2)
  print (diffDays d3 d2, addDays 100 d1)

  -- OrdinalDate and WeekDate round-trips
  let ord2 = toOrdinalDate d2
      wk2 = toWeekDate d2
  print (ord2, uncurry fromOrdinalDate ord2 == d2)
  print (wk2, (\(y, w, d) -> fromWeekDate y w d) wk2 == d2)

  -- Pure DiffTime and UTCTime arithmetic
  let dtSec = secondsToDiffTime 3661
      dtPico = picosecondsToDiffTime 1500000000000
      t0 = UTCTime d1 dtSec
      t1 = addUTCTime 86400 t0
      t2 = addUTCTime (-3600) t1
  print (diffTimeToPicoseconds dtSec, diffTimeToPicoseconds dtPico)
  print (utctDay t0, utctDay t1, utctDay t2)
  print (diffUTCTime t1 t0, diffUTCTime t2 t0)
