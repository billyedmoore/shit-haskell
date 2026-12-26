{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
foreign export ccall "ok_fn" noSuchFn :: Int -> Int
main :: IO ()
main = pure ()
