module Main where

{-# NOINLINE negZero #-}
negZero :: Double
negZero = negate 0.0

{-# NOINLINE nanVal #-}
nanVal :: Double
nanVal = 0.0 / 0.0

{-# NOINLINE posInf #-}
posInf :: Double
posInf = 1.0 / 0.0

main :: IO ()
main = do
  print (isNegativeZero negZero, isNegativeZero (0.0 :: Double))
  print (negZero == 0.0, 1.0 / negZero < 0, isInfinite (1.0 / negZero))
  print (isNaN nanVal, nanVal == nanVal, nanVal /= nanVal, nanVal < 0, nanVal > 0, nanVal <= 0)
  print (isInfinite posInf, posInf > 1e308, negate posInf < -1e308)
