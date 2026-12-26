{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts

{-# NOINLINE f12 #-}
f12 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
f12 a b c d e f g h i j k l =
  a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j + 11*k + 12*l

{-# NOINLINE rec10 #-}
rec10 :: Int -> Int# -> Double# -> Int -> Int# -> Double# -> Int -> Int -> Int -> Int -> Int
rec10 0 a _ b c _ d e f g = I# (a +# c) + b + d + e + f + g
rec10 n a d1 b c d2 d e f g =
  rec10 (n - 1) (a +# 1#) (d1 +## 0.5##) (b + 1) (c +# 2#) (d2 +## 1.0##) (d + 1) (e + 2) (f + 3) (g + 4)

main :: IO ()
main = do
  print (f12 1 2 3 4 5 6 7 8 9 10 11 12)
  print (rec10 20 1# 1.0## 2 3# 2.0## 4 5 6 7)
