{-# LANGUAGE LinearTypes #-}
module Main where

badSigned :: Int -> (Int, Int)
badSigned x = let %1 y = x; f :: () -> Int; f () = y in (y, f ())

main :: IO ()
main = print (badSigned 1)
