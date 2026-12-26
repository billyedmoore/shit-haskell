module Main where
import Control.Exception (ArithException, evaluate, try)
import Data.Ratio

main :: IO ()
main = do
  let r1 = 6 % (-9) :: Rational
      r2 = (-4) % (-6) :: Rational
  print (r1, numerator r1, denominator r1)
  print (r2, r1 + r2, r1 - r2, r1 * r2, r1 / r2)
  print (compare r1 r2, abs r1, signum r1)
  print (approxRational (3.141592653589793 :: Double) 0.001)
  res <- try (evaluate (1 % (0 :: Integer))) :: IO (Either ArithException Rational)
  print (either (const "DIV0") show res)
