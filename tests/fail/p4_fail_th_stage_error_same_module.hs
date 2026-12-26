{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH

sameModuleHelper :: Q Exp
sameModuleHelper = [| 1 :: Int |]

main :: IO ()
main = print $(sameModuleHelper)
