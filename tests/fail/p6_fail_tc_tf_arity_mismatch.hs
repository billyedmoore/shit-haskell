{-# LANGUAGE TypeFamilies #-}
module Main where
type family F a b
type instance F Int = Bool
main :: IO ()
main = pure ()
