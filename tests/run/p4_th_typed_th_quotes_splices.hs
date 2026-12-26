{-# LANGUAGE TemplateHaskell #-}
module Main where

import P4THHelpers

cube :: Int -> Int
cube x = $$(tPow 3 [|| x ||])

main :: IO ()
main = do
  print $$(tAdd [|| 10 ||] [|| 32 ||])
  print (cube 4)
  print ($$(tPow 0 [|| 99 ||]))
