module Main where

main :: IO ()
main = do
  let nan = (0.0 / 0.0) :: Double
      pinf = (1.0 / 0.0) :: Double
      ninf = (-1.0 / 0.0) :: Double
      p0 = 0.0 :: Double
      n0 = -0.0 :: Double
  print (nan == nan, nan /= nan, nan < 0, nan <= 0, nan > 0, nan >= 0)
  print (isNaN nan, isInfinite pinf, isInfinite ninf, isNegativeZero n0, isNegativeZero p0)
  print (p0 == n0, p0 < n0, n0 < p0, 1.0 / n0 == ninf, 1.0 / p0 == pinf)
  print (pinf > ninf, pinf == pinf, ninf == ninf, pinf + ninf /= pinf + ninf)
  let fnan = (0.0 / 0.0) :: Float
      fn0 = -0.0 :: Float
  print (fnan == fnan, fnan /= fnan, isNaN fnan, isNegativeZero fn0)
