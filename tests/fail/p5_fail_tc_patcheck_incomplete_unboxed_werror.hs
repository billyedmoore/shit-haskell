{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

f :: Int# -> Int
f 0# = 1
f 1# = 2

main :: IO ()
main = print (f 0#)
