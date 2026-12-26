{-# LANGUAGE TypeApplications, ScopedTypeVariables #-}
module Main where
import GHC.Magic.Dict (withDict)
bad :: Int
bad = withDict @(Int ~ Int) () 42
main :: IO ()
main = print bad
