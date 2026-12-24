{-# LANGUAGE LinearTypes #-}
module Main where

badWhere :: Int -> (Int, Int)
badWhere x = (y, z)
  where
    %1 y = x
    z = y

main :: IO ()
main = print (badWhere 1)
