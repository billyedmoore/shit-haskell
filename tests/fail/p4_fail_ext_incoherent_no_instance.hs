{-# LANGUAGE FlexibleInstances, IncoherentInstances #-}
module Main where
class Only a where only :: a -> Int
instance Only Int where only x = x
main :: IO ()
main = print (only True)
