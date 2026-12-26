{-# LANGUAGE NoRecursiveDo #-}
module Main where
m :: Maybe Int
m = mdo
  x <- Just 1
  return x
main :: IO ()
main = print m
