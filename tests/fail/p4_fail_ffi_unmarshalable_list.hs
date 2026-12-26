{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

foreign import ccall "abs" badRet :: Int -> IO [Int]

main :: IO ()
main = print =<< badRet 1
