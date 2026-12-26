{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

q :: Double# -> Int
q d = round (D# d * 1e6)

main :: IO ()
main = do
  print (q (sinDouble# 0.0##), q (sinDouble# 0.5##))
  print (q (cosDouble# 0.0##), q (cosDouble# 0.5##))
  print (q (tanDouble# 0.0##), q (tanDouble# 0.5##))
  print (q (asinDouble# 0.0##), q (asinDouble# 0.5##))
  print (q (acosDouble# 1.0##), q (acosDouble# 0.5##))
  print (q (atanDouble# 0.0##), q (atanDouble# 1.0##))
  print (q (sinhDouble# 0.0##), q (sinhDouble# 0.5##))
  print (q (coshDouble# 0.0##), q (coshDouble# 0.5##))
  print (q (tanhDouble# 0.0##), q (tanhDouble# 0.5##))
  print (q (asinhDouble# 0.0##), q (asinhDouble# 0.5##))
  print (q (acoshDouble# 1.0##), q (acoshDouble# 2.0##))
  print (q (atanhDouble# 0.0##), q (atanhDouble# 0.5##))
