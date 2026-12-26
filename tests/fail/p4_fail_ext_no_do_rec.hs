{-# LANGUAGE NoDoRec #-}
module Main where
m :: Maybe Int
m = do
  rec x <- Just 1
  return x
main :: IO ()
main = print m
