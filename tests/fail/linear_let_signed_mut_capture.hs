{-# LANGUAGE LinearTypes, ScopedTypeVariables #-}
module Main where

badSignedCapture :: forall a. a %1 -> [a]
badSignedCapture x = let y = g (); g :: () -> [a]; g () = x : y in y

main :: IO ()
main = print (take 2 (badSignedCapture (1 :: Int)))
