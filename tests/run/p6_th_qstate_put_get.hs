{-# LANGUAGE TemplateHaskell #-}
module Main where
import THHelper

t1 :: String
t1 = $(recordTag "alpha")

t2 :: String
t2 = $(recordTag "beta")

allTags :: [String]
allTags = $(readTags)

main :: IO ()
main = print (t1, t2, allTags)
