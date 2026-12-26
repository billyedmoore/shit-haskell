{-# LANGUAGE MultiParamTypeClasses #-}
module Main where
class C a b where f :: a -> b -> Int
instance C Int where f x _ = x
main :: IO ()
main = pure ()
