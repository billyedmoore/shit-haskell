{-# LANGUAGE TemplateHaskell #-}
module Main where

import ReifyHelper (recordAndAdd, inspectAll)

addedVal :: Int
addedVal = $(recordAndAdd)

summary :: String
summary = $(inspectAll)

main :: IO ()
main = do
  putStrLn summary
  print addedVal
