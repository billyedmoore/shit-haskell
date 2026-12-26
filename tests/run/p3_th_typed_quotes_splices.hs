{-# LANGUAGE TemplateHaskell #-}
module Main where

import TypedTHHelper (stagedPow)

pow5 :: Int -> Int
pow5 n = $$(stagedPow 5 [|| n ||])

pow8 :: Int -> Int
pow8 n = $$(stagedPow 8 [|| n ||])

main :: IO ()
main = do
  print (pow5 3)
  print (pow8 2)
  print $$([|| (10 :: Int) + 32 ||])
