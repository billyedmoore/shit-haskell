{-# LANGUAGE ScopedTypeVariables #-}
module Main where
f :: forall a. a -> a
f x = (x :: Int)
main :: IO ()
main = pure ()
