{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
foreign export ccall "123bad" f :: Int -> Int
f :: Int -> Int
f x = x
main :: IO ()
main = pure ()
