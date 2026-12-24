{-# LANGUAGE Haskell2010, Safe #-}
module Main where

{-# NOINLINE f #-}
f :: Int -> Int
f x = x + 1

{-# RULES "f/id" forall x. f x = x #-}

main :: IO ()
main = print (f 1)
