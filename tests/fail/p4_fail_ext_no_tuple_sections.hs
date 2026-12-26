{-# LANGUAGE NoTupleSections #-}
module Main where
f :: Int -> (Int, Int)
f = (, 1)
main :: IO ()
main = print (f 2)
