module Main where
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock
import Data.Time.Clock.TAI

main :: IO ()
main = do
  let t1 = UTCTime (fromGregorian 2025 6 15) (secondsToDiffTime 3600)
      t2 = addUTCTime (90 :: NominalDiffTime) t1
  print (diffUTCTime t2 t1, utctDay t2, utctDayTime t2)
  print (nominalDay)
  let a1 = addAbsoluteTime (secondsToDiffTime 0 `seq` 120) taiEpoch
  print (diffAbsoluteTime a1 taiEpoch)
