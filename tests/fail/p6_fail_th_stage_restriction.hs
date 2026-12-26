{-# LANGUAGE TemplateHaskell #-}
module Main where
import Language.Haskell.TH
localVal :: Q Exp
localVal = [| 42 :: Int |]
main :: IO ()
main = print $(localVal)
