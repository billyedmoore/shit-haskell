{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts

loop :: Int# -> Int# -> Double# -> (# Int#, Double# #)
loop 0# s d = (# s, d #)
loop n s d  = loop (n -# 1#) (s +# n) (d +## int2Double# n *## 0.5##)

wrap :: (a -> Int) -> a -> (Int, Double)
wrap f x = case f x of
  I# n -> case loop n 0# 0.0## of
            (# s, d #) -> (I# s, D# d)

main :: IO ()
main = print (wrap length [1..50 :: Int], wrap id 20)
