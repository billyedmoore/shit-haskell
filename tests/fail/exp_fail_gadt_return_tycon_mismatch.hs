{-# LANGUAGE GADTs #-}
module Main where
data Other a = Other a
data Bad a where
  MkBad :: Int -> Other Int
main :: IO ()
main = pure ()
