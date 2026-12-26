{-# LANGUAGE NoNamedFieldPuns #-}
module Main where
data R = R { rx :: Int }
f :: R -> Int
f R{rx} = rx
main :: IO ()
main = print (f (R 1))
