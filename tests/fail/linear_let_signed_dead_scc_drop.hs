{-# LANGUAGE LinearTypes #-}
module Main where

dropLinSigned :: a %1 -> Int
dropLinSigned x =
  let a = let d1 = b in x
      b :: Int
      b = let d2 = a in (1 :: Int)
  in b

main :: IO ()
main = print (dropLinSigned (1 :: Int))
