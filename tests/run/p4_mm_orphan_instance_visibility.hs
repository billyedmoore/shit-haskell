module Main where

import ReExport

main :: IO ()
main = putStrLn (tagOf (Item 42))
