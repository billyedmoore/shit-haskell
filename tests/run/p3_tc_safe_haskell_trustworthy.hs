{-# LANGUAGE Safe #-}
module Main where

import SafeBridge (safeDouble)

main :: IO ()
main = print (safeDouble 21)
