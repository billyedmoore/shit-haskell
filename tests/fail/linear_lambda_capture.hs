{-# LANGUAGE LinearTypes #-}
module Main where

applyM :: (() -> a) -> a
applyM f = f ()

badCapture :: a %1 -> a
badCapture x = applyM (\_ -> x)

main :: IO ()
main = print (badCapture (1 :: Int))
