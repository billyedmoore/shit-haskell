{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE EmptyDataDecls #-}
module Main where

data Void

badEmptyMany :: a %1 -> Void %1 -> ()
badEmptyMany x v = const () (case v of {})

main :: IO ()
main = putStrLn "unreachable"
