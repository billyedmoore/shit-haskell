{-# LANGUAGE Safe #-}
module Main where

-- Illegal: Safe module cannot import an Unsafe module.
import BadUnsafe (boom)

main :: IO ()
main = print boom
