{-# LANGUAGE LinearTypes #-}
module Main where

dropLinNoAnn :: a %1 -> Int
dropLinNoAnn x =
  let a = let d1 = b in x
      b = let d2 = a in (1 :: Int)
  in b

main :: IO ()
main = print (dropLinNoAnn (1 :: Int))
