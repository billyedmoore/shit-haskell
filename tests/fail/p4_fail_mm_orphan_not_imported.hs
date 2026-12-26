module Main where

import HiddenCls
import HiddenTy

main :: IO ()
main = putStrLn (hiddenTag (HiddenItem 1))
