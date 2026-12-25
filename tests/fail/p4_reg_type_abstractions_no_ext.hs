{-# LANGUAGE NoTypeAbstractions, ExplicitForAll #-}
module Main where

f :: forall a. a -> a
f @t x = x

main :: IO ()
main = print (f (1 :: Int))
