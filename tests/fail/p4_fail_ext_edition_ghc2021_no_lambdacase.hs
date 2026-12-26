{-# LANGUAGE GHC2021 #-}
module Main where
f :: Maybe Int -> Int
f = \case
  Nothing -> 0
  Just x -> x
main :: IO ()
main = print (f (Just 1))
