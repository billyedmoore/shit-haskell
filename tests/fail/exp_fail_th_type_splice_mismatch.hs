{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH

badVal :: $([t| Int |])
badVal = "not an int"

main :: IO ()
main = print badVal
