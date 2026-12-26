{-# LANGUAGE BangPatterns #-}
module Main where

data Acc = Acc !Int !Int !Int deriving Show

stepLoop :: Int -> Acc -> Acc
stepLoop 0 acc = acc
stepLoop n (Acc a b c) =
  let !a' = a + n
      !b' = b + (n `mod` 7)
      !c' = c + if even n then 1 else -1
  in stepLoop (n - 1) (Acc a' b' c')

main :: IO ()
main = print (stepLoop 10000 (Acc 0 0 0))
