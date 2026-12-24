{-# LANGUAGE LinearTypes #-}
module Main where

dupWithAnn :: a %1 -> ([a], [a], Int)
dupWithAnn x =
  let a = let d1 = b in [x]
      %1 b = let d2 = a in (1 :: Int)
  in (a, a, b)

main :: IO ()
main = print (dupWithAnn (1 :: Int))
