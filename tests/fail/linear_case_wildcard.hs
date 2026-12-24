{-# LANGUAGE LinearTypes #-}
module Main where

f :: a %1 -> ()
f x = case x of
  _ -> ()

main :: IO ()
main = print (f (1 :: Int))
