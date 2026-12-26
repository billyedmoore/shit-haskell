{-# LANGUAGE LinearTypes #-}
module Main where

-- Illegal: linear parameter is discarded without being consumed.
discard :: a %1 -> ()
discard _ = ()

main :: IO ()
main = print (discard (1 :: Int))
