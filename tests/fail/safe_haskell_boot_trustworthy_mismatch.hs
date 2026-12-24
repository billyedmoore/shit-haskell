{-# LANGUAGE Haskell2010, Safe #-}
module Main where

import {-# SOURCE #-} TrustworthyBoot (bootVal)

main :: IO ()
main = print bootVal
