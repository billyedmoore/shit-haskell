{-# LANGUAGE ScopedTypeVariables #-}
module Main where
f :: forall a. a -> a
f _ = a
main :: IO ()
main = pure ()
