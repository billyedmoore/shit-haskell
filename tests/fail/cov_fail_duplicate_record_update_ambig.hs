{-# LANGUAGE DuplicateRecordFields #-}
module Main where
data A = A { f :: Int }
data B = B { f :: Int }
bad x = x { f = 1 }
main :: IO ()
main = pure ()
