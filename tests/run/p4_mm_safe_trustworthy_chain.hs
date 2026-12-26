{-# LANGUAGE Safe #-}
module Main where

import TrustworthyMid (trustedVal)

main :: IO ()
main = print trustedVal
