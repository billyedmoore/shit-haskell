{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts

u0 :: Int -> (# #)
u0 _ = (# #)

u1 :: Int# -> (# Int# #)
u1 x = (# x +# 10# #)

u3 :: Int# -> Double# -> (# Int#, Double#, Int #)
u3 a b = (# a *# 2#, b +## 0.5##, I# a + 1 #)

u8 :: Int# -> (# Int#, Int#, Int#, Int#, Int#, Int#, Int#, Int# #)
u8 x = (# x, x +# 1#, x +# 2#, x +# 3#, x +# 4#, x +# 5#, x +# 6#, x +# 7# #)

main :: IO ()
main = do
  let (# #) = u0 1
      (# r1 #) = u1 32#
      (# a, b, c #) = u3 7# 1.25##
      (# x0, x1, x2, x3, x4, x5, x6, x7 #) = u8 10#
  print (I# r1)
  print (I# a, D# b, c)
  print [I# x0, I# x1, I# x2, I# x3, I# x4, I# x5, I# x6, I# x7]
