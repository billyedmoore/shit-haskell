{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts

{-# NOINLINE runMutual #-}
runMutual :: Int -> Int -> Int -> [Int]
runMutual seed step lim =
  let !(I# s#) = seed
      f :: Int -> [Int]
      f n | n <= 0 = []
          | otherwise = (n + I# s#) : g (n - step)
      g :: Int -> [Int]
      g n | n <= 0 = [I# s#]
          | otherwise = (n * 2 + seed) : f (n - 1)
  in f lim

main :: IO ()
main = print (runMutual 3 2 15, runMutual 7 3 20)
