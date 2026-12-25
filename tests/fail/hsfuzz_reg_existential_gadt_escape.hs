{-# LANGUAGE GADTs #-}
module Main where

data SomeShow where
  SomeShow :: Show a => a -> SomeShow

leak (SomeShow x) = [x]

main :: IO ()
main = print (length (leak (SomeShow (42 :: Int))))
