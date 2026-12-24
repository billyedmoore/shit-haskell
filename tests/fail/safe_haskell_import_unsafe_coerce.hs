{-# LANGUAGE Safe #-}
module Main where

import Unsafe.Coerce (unsafeCoerce)

main :: IO ()
main = print (unsafeCoerce (42 :: Int) :: Int)
