{-# LANGUAGE LinearTypes, ScopedTypeVariables #-}
module Main where

badDupSigned :: forall a. a %1 -> (a, a)
badDupSigned x = let y = g (); g :: () -> a; g () = y `seq` x in (x, y)

main :: IO ()
main = print (badDupSigned (1 :: Int))
