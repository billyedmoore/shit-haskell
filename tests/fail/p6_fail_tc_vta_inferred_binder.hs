{-# LANGUAGE TypeApplications, ScopedTypeVariables #-}
module Main where
f :: forall {a}. a -> a
f x = x
bad :: Int
bad = f @Int 1
main :: IO ()
main = print bad
