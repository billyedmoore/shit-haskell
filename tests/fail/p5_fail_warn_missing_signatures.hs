module Main (main) where

noSig x = x + (1 :: Int)

main :: IO ()
main = print (noSig 5)
