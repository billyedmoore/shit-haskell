{-# LANGUAGE UnboxedTuples, MagicHash #-}
module Main where
import GHC.Exts

unary :: a -> (# a #)
unary x = (# x #)

swapU :: (# a, b #) -> (# b, a #)
swapU (# a, b #) = (# b, a #)

nested :: Int -> (# (# Int#, Int# #), String #)
nested (I# n) = (# (# n, n *# 2# #), "ok" #)

main :: IO ()
main = do
  let (# u #) = unary (42 :: Int)
      (# s, n #) = swapU (# 10 :: Int, "hi" #)
      (# (# a, b #), tag #) = nested 7
  print (u, s, n, I# a, I# b, tag)
