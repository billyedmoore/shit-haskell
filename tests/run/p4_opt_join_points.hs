{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts

data Tag = TA Int | TB Int Int | TC Bool | TD

{-# NOINLINE classify #-}
classify :: Tag -> Int -> Int
classify t base =
  let joinVal k = (k + base) * 3 - 1
  in case t of
       TA n     -> if n > 0 then joinVal n else joinVal (-n)
       TB x y   -> if x > y then joinVal (x - y) else joinVal (y - x)
       TC True  -> joinVal 100
       TC False -> joinVal 0
       TD       -> joinVal 7

{-# NOINLINE unboxedJoin #-}
unboxedJoin :: Int# -> Int# -> (# Int#, Int# #)
unboxedJoin a# b# =
  let done x# y# = (# x# +# y#, x# -# y# #)
  in case a# ># b# of
       1# -> done (a# *# 2#) b#
       _  -> done a# (b# *# 3#)

main :: IO ()
main = do
  let xs = map (`classify` 5) [TA 4, TA (-3), TB 9 2, TB 1 8, TC True, TC False, TD]
      (# p#, q# #) = unboxedJoin 10# 3#
      (# r#, s# #) = unboxedJoin 2# 5#
  print (xs, I# p#, I# q#, I# r#, I# s#)
