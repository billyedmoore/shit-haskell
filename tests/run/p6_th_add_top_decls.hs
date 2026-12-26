{-# LANGUAGE TemplateHaskell #-}
module Main where
import THHelper

$(genHelper)

main :: IO ()
main = print (p6UseAdded 23, p6UseAdded 5)
