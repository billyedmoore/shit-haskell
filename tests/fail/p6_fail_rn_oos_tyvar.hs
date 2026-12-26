{-# LANGUAGE ScopedTypeVariables #-}
module Main where
f :: Int -> Int
f x = (x :: nonexistentTyVar)
main :: IO ()
main = print (f 1)
