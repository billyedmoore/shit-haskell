{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

f :: Addr# -> Int
f "abc"# = 1
f _ = 0

main :: IO ()
main = pure ()
