{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

q :: Float# -> Int
q f = round (F# f * 1e5)

main :: IO ()
main = do
  print (q (expFloat# 0.0#), q (expFloat# 1.0#))
  print (q (expm1Float# 0.0#), q (expm1Float# 0.25#))
  print (q (logFloat# 1.0#), q (logFloat# 2.0#))
  print (q (log1pFloat# 0.0#), q (log1pFloat# 0.5#))
  print (F# (fabsFloat# (-3.25#)), F# (fabsFloat# 2.5#))
  print (q (powerFloat# 2.0# 3.0#), q (powerFloat# 9.0# 0.5#))
  print (I# (eqFloat# 1.5# 1.5#), I# (eqFloat# 1.5# 2.5#))
  print (I# (neFloat# 1.5# 2.5#), I# (neFloat# 1.5# 1.5#))
  print (I# (ltFloat# 1.0# 2.0#), I# (ltFloat# 2.0# 1.0#))
  print (I# (leFloat# 1.0# 1.0#), I# (leFloat# 2.0# 1.0#))
  print (I# (gtFloat# 2.0# 1.0#), I# (gtFloat# 1.0# 2.0#))
  print (I# (geFloat# 2.0# 2.0#), I# (geFloat# 1.0# 2.0#))
  print (F# (int2Float# (-7#)), F# (word2Float# 19##))
