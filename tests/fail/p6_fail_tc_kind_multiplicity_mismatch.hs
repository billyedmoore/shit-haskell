{-# LANGUAGE LinearTypes, DataKinds #-}
module Main where
bad :: Int %Int -> Int
bad x = x
main :: IO ()
main = pure ()
