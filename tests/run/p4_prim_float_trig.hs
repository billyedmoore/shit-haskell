{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

q :: Float# -> Int
q f = round (F# f * 1e5)

main :: IO ()
main = do
  print (q (sinFloat# 0.0#), q (sinFloat# 0.5#))
  print (q (cosFloat# 0.0#), q (cosFloat# 0.5#))
  print (q (tanFloat# 0.0#), q (tanFloat# 0.5#))
  print (q (asinFloat# 0.0#), q (asinFloat# 0.5#))
  print (q (acosFloat# 1.0#), q (acosFloat# 0.5#))
  print (q (atanFloat# 0.0#), q (atanFloat# 1.0#))
  print (q (sinhFloat# 0.0#), q (sinhFloat# 0.5#))
  print (q (coshFloat# 0.0#), q (coshFloat# 0.5#))
  print (q (tanhFloat# 0.0#), q (tanhFloat# 0.5#))
  print (q (asinhFloat# 0.0#), q (asinhFloat# 0.5#))
  print (q (acoshFloat# 1.0#), q (acoshFloat# 2.0#))
  print (q (atanhFloat# 0.0#), q (atanhFloat# 0.5#))
