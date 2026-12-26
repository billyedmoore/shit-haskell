{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

foreign export ccall "bad_export" badExport :: Maybe Int -> IO ()

badExport :: Maybe Int -> IO ()
badExport _ = pure ()

main :: IO ()
main = pure ()
