{-# LANGUAGE TemplateHaskell #-}
module Main where

import P4THHelpers

main :: IO ()
main = do
  let x :: Int
      x = 100
      f :: Int -> Int
      f = $(hygienicWrap [| x |])
  print (f 5)
