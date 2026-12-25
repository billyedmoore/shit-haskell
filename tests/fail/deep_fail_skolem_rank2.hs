{-# LANGUAGE RankNTypes #-}
module Main where

runPoly :: (forall a. a -> a) -> Int
runPoly f = f 1

bad :: Int
bad = runPoly (\x -> x + (1 :: Int))

main :: IO ()
main = print bad
