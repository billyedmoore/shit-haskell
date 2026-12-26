{-# LANGUAGE GADTs #-}
module Main where
data Ex where
  MkEx :: Show a => a -> Ex
escape :: Ex -> b
escape (MkEx x) = x
main :: IO ()
main = pure ()
