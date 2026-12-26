{-# LANGUAGE TypeFamilies #-}
module Main where
type family F a
type instance F Int = Bool
type instance F Int = Char
main :: IO ()
main = pure ()
