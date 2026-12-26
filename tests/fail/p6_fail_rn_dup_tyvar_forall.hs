{-# LANGUAGE RankNTypes #-}
module Main where
f :: forall a a. a -> a
f x = x
main :: IO ()
main = pure ()
