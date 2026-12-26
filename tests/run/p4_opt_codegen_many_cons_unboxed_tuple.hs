{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts

-- 12 constructors (>8, exceeding 3-bit pointer tag space)
data Wide
  = W0 | W1 Int | W2 Int Int | W3 Bool | W4 Char | W5 Double
  | W6 Int | W7 Int Int | W8 String | W9 Int | W10 Bool Int | W11 Int Int Int

{-# NOINLINE scoreWide #-}
scoreWide :: Wide -> Int
scoreWide W0            = 0
scoreWide (W1 a)        = 10 + a
scoreWide (W2 a b)      = 20 + a + b
scoreWide (W3 b)        = if b then 31 else 30
scoreWide (W4 c)        = 40 + fromEnum c
scoreWide (W5 d)        = 50 + round d
scoreWide (W6 a)        = 60 + a
scoreWide (W7 a b)      = 70 + a * b
scoreWide (W8 s)        = 80 + length s
scoreWide (W9 a)        = 90 + a
scoreWide (W10 b a)     = (if b then 100 else 105) + a
scoreWide (W11 a b c)   = 110 + a + b + c

{-# NOINLINE ret5 #-}
ret5 :: Int# -> Double# -> (# Int#, Double#, Int, Int#, Bool #)
ret5 n# d# = (# n# +# 1#, d# *## 2.0##, I# (n# *# 3#), n# -# 1#, isTrue# (n# ># 0#) #)

main :: IO ()
main = do
  let ws = [W0, W1 1, W2 2 3, W3 True, W4 'A', W5 3.0, W6 6, W7 3 4, W8 "hi", W9 9, W10 False 2, W11 1 2 3]
      (# a#, b#, c, d#, e #) = ret5 7# 2.5##
  print (map scoreWide ws, (I# a#, D# b#, c, I# d#, e))
