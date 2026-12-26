{-# LANGUAGE LambdaCase #-}
module Main where
f :: Maybe Int -> Int
f = \case
  Just x -> x
main :: IO ()
main = print (f (Just 1))
