{-# LANGUAGE LinearTypes #-}
module Main where
unr :: a -> Int
unr _ = 1
bad :: a %1 -> Int
bad x = unr x
main :: IO ()
main = print (bad ())
