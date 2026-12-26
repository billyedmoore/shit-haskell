{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

q :: Double# -> Int
q d = round (D# d * 1e6)

main :: IO ()
main = do
  print (q (expDouble# 0.0##), q (expDouble# 1.0##))
  print (q (expm1Double# 0.0##), q (expm1Double# 0.25##))
  print (q (logDouble# 1.0##), q (logDouble# 2.0##))
  print (q (log1pDouble# 0.0##), q (log1pDouble# 0.5##))
  print (D# (fabsDouble# (-3.25##)), D# (fabsDouble# 2.5##))
  print (q (2.0## **## 3.0##), q (9.0## **## 0.5##))
  print (I# (1.0## <## 2.0##), I# (2.0## <## 1.0##), I# (1.0## <## 1.0##))
  print (I# (1.0## <=## 1.0##), I# (2.0## <=## 1.0##))
  print (I# (2.0## >=## 2.0##), I# (1.0## >=## 2.0##))
  print (D# (word2Double# 42##), D# (word2Double# 0##))
