module Main where
import HideMod hiding (exportedFn)
main :: IO ()
main = print exportedFn
