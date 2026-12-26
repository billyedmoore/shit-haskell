{-# LANGUAGE NoHexFloatLiterals #-}
module Main where
x :: Double
x = 0x1.fp2
main :: IO ()
main = print x
