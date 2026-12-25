module Main where

import Data.Time.Calendar
import qualified System.FilePath.Posix as FP

main :: IO ()
main = do
  -- System.FilePath.Posix
  let p = "/usr/local/share/archive.tar.gz"
  print (FP.takeDirectory p, FP.takeFileName p, FP.takeBaseName p)
  print (FP.takeExtensions p, FP.dropExtensions p, FP.addExtension "/tmp/out" "log")
  print (FP.splitPath p, FP.joinPath ["/", "var", "log", "app.txt"])
  print (FP.normalise "/a//b/./c/", FP.makeRelative "/home/user" "/home/user/docs/notes.md")
  print (FP.combine "/etc" "hosts", FP.combine "/etc" "/var/tmp")

  -- Data.Time.Calendar
  let leap = fromGregorian 2024 2 29
      d1   = fromGregorian 2023 1 31
  print (toGregorian leap, dayOfWeek leap)
  print (isLeapYear 2000, isLeapYear 1900, isLeapYear 2024, isLeapYear 2025)
  print (gregorianMonthLength 2024 2, gregorianMonthLength 2025 2, gregorianMonthLength 2025 11)
  print (fromGregorianValid 2024 2 29, fromGregorianValid 2025 2 29, fromGregorianValid 2025 13 1)
  print (addDays 10 leap, addDays (-30) leap, diffDays (fromGregorian 2025 3 1) leap)
  print (addGregorianYearsClip 1 leap, addGregorianMonthsRollOver 1 d1)
