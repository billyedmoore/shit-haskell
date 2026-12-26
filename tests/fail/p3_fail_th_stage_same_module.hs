{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH

localGen :: Q Exp
localGen = [| 42 :: Int |]

-- Illegal: GHC stage restriction forbids calling a same-module binding in a TH splice.
val :: Int
val = $(localGen)

main :: IO ()
main = print val
