{-# LANGUAGE LinearTypes #-}
module Main where

badSignedRec :: Int -> Int
badSignedRec _ = let %1 y = g (); g :: () -> Int; g () = y in y

main :: IO ()
main = print (badSignedRec 1)
